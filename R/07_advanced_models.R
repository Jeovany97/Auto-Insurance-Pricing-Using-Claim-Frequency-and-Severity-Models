# =============================================================================
# 07_advanced_models.R -- Stage 7: do more complex models earn their keep?
#   (a) Tweedie GLM (one model for pure premium)
#   (b) Gradient boosting for frequency (gbm, Poisson with exposure offset)
#   Tuning uses the VALIDATION set only; all comparisons are on the TEST set.
# =============================================================================
source("R/00_setup.R"); library(gbm); library(statmod)
dat <- readRDS(file.path(P$clean, "policy_level.rds"))
sm  <- readRDS(file.path(P$clean, "model_severity.rds")); LL <- sm$ll_load
pp  <- read.csv(file.path(P$clean, "pred_pure_premium.csv")) |> mutate(IDpol = as.character(IDpol)) |>
  select(IDpol, freq, sev_capped, exp_loss_capped)
TW_P <- as.numeric(readLines(file.path(P$tab, "04_implied_tweedie_p.txt")))
train <- dat |> filter(set == "train"); valid <- dat |> filter(set == "valid")
te <- dat |> filter(set == "test") |> left_join(pp, by = "IDpol")
t0 <- Sys.time(); tick <- function(msg) cat(sprintf("[%5.1f min] %s\n", as.numeric(difftime(Sys.time(), t0, units = "mins")), msg))

# ---- (a) Tweedie GLM on capped pure premium (loss per exposure-year, exposure weights) -------------
train$rate <- train$loss_capped / train$Exposure
tw <- glm(reformulate(RATING_VARS, "rate"), data = train[, c(RATING_VARS, "rate", "Exposure")], weights = Exposure,
          family = tweedie(var.power = TW_P, link.power = 0), start = c(log(mean(train$rate)), rep(0, 60)))
tw_coef <- coef(tw); te$tw_pp <- exp(predict_lp(tw_coef, te)) * te$Exposure          # expected capped loss over exposure
rm(tw); gc(); saveRDS(tw_coef, file.path(P$clean, "model_tweedie_coef.rds")); tick("Tweedie GLM done")

# ---- (b) Gradient boosting for FREQUENCY ---------------------------------------------------------------
# Raw (unbanded) variables: the GBM finds its own cut points and interactions.
gb_vars <- c("DrivAge", "VehAge", "BonusMalus", "VehPower", "Density", "VehBrand", "VehGas", "Area", "Region")
gb_formula <- reformulate(c(gb_vars, "offset(log(Exposure))"), response = "ClaimNb_cap")
gtrain <- train[, c(gb_vars, "Exposure", "ClaimNb_cap")]; gc()
fit_gbm <- function(depth, trees = 600, shrink = 0.08) {
  set.seed(SEED)   # gbm subsamples rows (bag.fraction), so fix the seed for reproducibility
  gbm(gb_formula, data = gtrain, distribution = "poisson", n.trees = trees, interaction.depth = depth,
      shrinkage = shrink, bag.fraction = 0.5, n.minobsinnode = 200, verbose = FALSE, keep.data = FALSE)
}
gbm_mu <- function(m, d, k) d$Exposure * exp(predict(m, d, n.trees = k, type = "link"))
grid <- list(); best <- list(dev = Inf)
for (depth in c(2, 4)) {
  m <- fit_gbm(depth); ks <- seq(50, 600, by = 50)
  devs <- sapply(ks, function(k) poisson_dev(valid$ClaimNb_cap, gbm_mu(m, valid, k)))
  grid[[length(grid) + 1]] <- data.frame(Depth = depth, Trees = ks, Valid_Poisson_deviance = devs)
  if (min(devs) < best$dev) best <- list(dev = min(devs), depth = depth, k = ks[which.min(devs)], model = m)
  tick(sprintf("GBM depth %d: best %d trees, valid deviance %.1f", depth, ks[which.min(devs)], min(devs)))
}
grid <- do.call(rbind, grid); write.csv(grid, file.path(P$tab, "07_gbm_tuning_validation.csv"), row.names = FALSE)
te$mu_gbm <- gbm_mu(best$model, te, best$k)
imp <- summary(best$model, n.trees = best$k, plotit = FALSE); write.csv(imp, file.path(P$tab, "07_gbm_importance.csv"), row.names = FALSE)
# hybrid: GBM frequency x the same Gamma severity and load as the GLM
te$gbm_pp <- te$mu_gbm * te$sev_capped
saveRDS(list(depth = best$depth, trees = best$k), file.path(P$clean, "model_gbm_settings.rds"))
write.csv(te |> select(IDpol, Exposure, mu_gbm, gbm_pp, tw_pp), file.path(P$clean, "pred_advanced_test.csv"), row.names = FALSE)

# ---- Compare on the TEST set ------------------------------------------------------------------------------------
base_pp_capped <- sum(train$loss_capped) / sum(train$Exposure); base_freq <- sum(train$ClaimNb_cap) / sum(train$Exposure)
te$const_pp <- base_pp_capped * te$Exposure; te$mu_const <- base_freq * te$Exposure; te$mu_glm <- te$freq * te$Exposure
set.seed(SEED); B <- 300; idx <- replicate(B, sample(nrow(te), replace = TRUE), simplify = FALSE)
tdev <- function(d, col) tweedie_dev(d$loss_capped / d$Exposure, d[[col]] / d$Exposure, TW_P, d$Exposure)
gin  <- function(d, col) gini_lorenz(d$loss_capped, d[[col]] / d$Exposure, d$Exposure)
ci <- function(x) round(quantile(x, c(.025, .975)), 4)

# Frequency only
fq <- data.frame(Model = c("Constant", "NegBin GLM", "Gradient boosting (Poisson)"), col = c("mu_const", "mu_glm", "mu_gbm"))
fq$Poisson_deviance <- sapply(fq$col, function(m) poisson_dev(te$ClaimNb_cap, te[[m]]))
fq$Improvement_pct <- 100 * (1 - fq$Poisson_deviance / fq$Poisson_deviance[1])
fq$Gini <- sapply(fq$col, function(m) gini_lorenz(te$ClaimNb_cap, te[[m]] / te$Exposure, te$Exposure))
fq$AE <- sum(te$ClaimNb_cap) / sapply(fq$col, function(m) sum(te[[m]]))
bd <- sapply(idx, function(i) { d <- te[i, ]
  c(poisson_dev(d$ClaimNb_cap, d$mu_glm) - poisson_dev(d$ClaimNb_cap, d$mu_gbm),
    gini_lorenz(d$ClaimNb_cap, d$mu_gbm / d$Exposure, d$Exposure) - gini_lorenz(d$ClaimNb_cap, d$mu_glm / d$Exposure, d$Exposure)) })
fq$col <- NULL; write.csv(fq, file.path(P$tab, "07_frequency_comparison_test.csv"), row.names = FALSE); print(fq, digits = 4)
cat("GBM minus GLM, Poisson deviance reduction (+ = GBM better):", mean(bd[1, ]), ci(bd[1, ]), "\n")
cat("GBM minus GLM, frequency Gini difference:", mean(bd[2, ]), ci(bd[2, ]), "\n")

# Pure premium (capped)
pm <- data.frame(Model = c("Constant rate", "NegBin x Gamma GLMs (selected)", "Tweedie GLM", "GBM frequency x Gamma severity"),
                 col = c("const_pp", "exp_loss_capped", "tw_pp", "gbm_pp"))
pm$Tweedie_deviance <- sapply(pm$col, function(m) tdev(te, m)); pm$Improvement_pct <- 100 * (1 - pm$Tweedie_deviance / pm$Tweedie_deviance[1])
pm$Gini <- sapply(pm$col, function(m) gin(te, m)); pm$AE_capped_loss <- sum(te$loss_capped) / sapply(pm$col, function(m) sum(te[[m]]))
bt <- sapply(idx, function(i) { d <- te[i, ]
  c(tdev(d, "exp_loss_capped") - tdev(d, "tw_pp"), tdev(d, "exp_loss_capped") - tdev(d, "gbm_pp"),
    gin(d, "tw_pp") - gin(d, "exp_loss_capped"), gin(d, "gbm_pp") - gin(d, "exp_loss_capped")) })
pm$Gini_diff_vs_GLM <- c(NA, 0, mean(bt[3, ]), mean(bt[4, ]))
pm$Gini_diff_lo <- c(NA, NA, ci(bt[3, ])[1], ci(bt[4, ])[1]); pm$Gini_diff_hi <- c(NA, NA, ci(bt[3, ])[2], ci(bt[4, ])[2])
pm$col <- NULL; write.csv(pm, file.path(P$tab, "07_pure_premium_comparison_test.csv"), row.names = FALSE); print(pm, digits = 4)
cat("Tweedie deviance reduction vs GLM pair, 95% CI:", ci(bt[1, ]), " GBM hybrid:", ci(bt[2, ]), "\n")

# ---- Business implications ---------------------------------------------------------------------------------------------
# 1. How different are the prices?  GBM-hybrid price relative to the GLM price, policy by policy.
te$ratio <- te$gbm_pp / te$exp_loss_capped
rt <- data.frame(Statistic = c("Median ratio GBM/GLM", "10th percentile", "90th percentile", "Share of policies priced >10% differently",
                               "Share priced >25% differently", "Correlation of the two prices"),
  Value = c(median(te$ratio), quantile(te$ratio, .1), quantile(te$ratio, .9), mean(abs(te$ratio - 1) > .10),
            mean(abs(te$ratio - 1) > .25), cor(te$gbm_pp, te$exp_loss_capped)))
write.csv(rt, file.path(P$tab, "07_price_difference.csv"), row.names = FALSE); print(rt, digits = 3)
# 2. Adverse-selection test: an informed competitor (GBM) takes the policies where GLM looks too expensive.
#    If the GLM insurer keeps the rest, how does its actual/expected on the retained book look?
te$sel <- cut(te$ratio, c(0, .85, .95, 1.05, 1.15, Inf), labels = c("GBM <85% of GLM", "85-95%", "95-105%", "105-115%", "GBM >115% of GLM"))
adv <- te |> group_by(`GBM price vs GLM price` = sel) |>
  summarise(Policies = n(), Exposure = sum(Exposure), Claims = sum(ClaimNb), Actual_capped = sum(loss_capped),
            GLM_expected = sum(exp_loss_capped), GBM_expected = sum(gbm_pp), .groups = "drop") |>
  mutate(AE_vs_GLM = Actual_capped / GLM_expected, AE_vs_GBM = Actual_capped / GBM_expected)
write.csv(adv, file.path(P$tab, "07_adverse_selection.csv"), row.names = FALSE); print(adv, digits = 3)
keep_book <- te$ratio >= 0.95   # competitor poaches policies where GBM price < 95% of GLM price
cat(sprintf("If GLM insurer loses policies with GBM<95%% of GLM: retained-book A/E vs GLM = %.3f (share of exposure lost %.1f%%)\n",
            sum(te$loss_capped[keep_book]) / sum(te$exp_loss_capped[keep_book]), 100 * (1 - sum(te$Exposure[keep_book]) / sum(te$Exposure))))

# ---- Graphs -------------------------------------------------------------------------------------------------------------------
p <- ggplot(grid, aes(Trees, Valid_Poisson_deviance, colour = factor(Depth))) + geom_line() + geom_point(size = 1) +
  labs(title = "GBM tuning on the validation set", x = "Number of trees", y = "Validation Poisson deviance", colour = "Tree depth")
save_fig(p, "07_gbm_tuning.png", w = 7.5, h = 4)
imp$var <- factor(imp$var, levels = rev(imp$var))
p <- ggplot(imp, aes(rel.inf, var)) + geom_col(fill = "#2b6cb0") + labs(title = "GBM variable importance (frequency)", x = "Relative influence (%)", y = NULL)
save_fig(p, "07_gbm_importance.png", w = 7, h = 4)
p <- ggplot(adv, aes(`GBM price vs GLM price`, AE_vs_GLM)) + geom_hline(yintercept = 1, linetype = 2) + geom_col(fill = "#c05621", alpha = .85, width = .65) +
  geom_text(aes(label = sprintf("%.2f\n(%s policies)", AE_vs_GLM, comma(Policies))), vjust = -.2, size = 3) +
  coord_cartesian(ylim = c(0, max(adv$AE_vs_GLM) * 1.3)) +
  labs(title = "Where the GBM disagrees with the GLM, who is right? (test set)",
       subtitle = "Actual / GLM-expected capped loss. Bars far from 1 mean the GLM misprices that group", x = NULL, y = "Actual / GLM expected")
save_fig(p, "07_adverse_selection.png", w = 9, h = 4.8)
tick("all done")

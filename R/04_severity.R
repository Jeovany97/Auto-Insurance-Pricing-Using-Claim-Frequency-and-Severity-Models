# =============================================================================
# 04_severity.R -- Stage 4: claim severity modelling
#   Gamma GLM (log link) on capped average claim, weighted by claim count;
#   heavy-tail analysis; explicit large-loss load (large claims are NOT deleted)
# =============================================================================
source("R/00_setup.R"); library(patchwork)
dat    <- readRDS(file.path(P$clean, "policy_level.rds"))
claims <- read.csv(file.path(P$clean, "claims_level.csv")) |> mutate(IDpol = as.character(IDpol)) |>
  left_join(dat |> select(IDpol, set), by = "IDpol")
train <- dat |> filter(set == "train"); valid <- dat |> filter(set == "valid")

# ---- 1. Large-claim analysis (all claims; descriptive) ---------------------------------
cs <- sort(claims$ClaimAmount); n <- length(cs)
th <- c(10000, 25000, 50000, 100000, 250000, 500000, 1000000)
tail_tab <- data.frame(Threshold = th,
  Claims_above = sapply(th, function(t) sum(cs > t)),
  Pct_of_claims = sapply(th, function(t) 100 * mean(cs > t)),
  Pct_of_total_cost = sapply(th, function(t) 100 * sum(pmax(cs - t, 0)) / sum(cs)),   # cost ABOVE threshold
  Mean_excess = sapply(th, function(t) mean(cs[cs > t] - t)))
write.csv(tail_tab, file.path(P$tab, "04_large_claim_tail.csv"), row.names = FALSE)
top20 <- claims |> arrange(desc(ClaimAmount)) |> head(20) |> select(IDpol, ClaimAmount, set)
write.csv(top20, file.path(P$tab, "04_top20_claims.csv"), row.names = FALSE)

# Tail index: Hill estimator on the claims above a EUR 25k threshold (k = number above threshold).
# alpha < 2 implies infinite variance; alpha < 1 infinite mean. It shows how heavy the tail is.
u <- 25000; exc <- cs[cs > u]; hill_alpha <- 1 / mean(log(exc / u))
cat(sprintf("Hill tail index above EUR %s: %.2f (n=%d)\n", u, hill_alpha, length(exc)))

# ---- 2. Policy-level severity data (capped) ---------------------------------------------
sev_tr <- train |> filter(n_claims_sev > 0) |> mutate(avg_capped = loss_capped / n_claims_sev)
sev_va <- valid |> filter(n_claims_sev > 0) |> mutate(avg_capped = loss_capped / n_claims_sev)
cat("Policies with claims: train", nrow(sev_tr), " valid", nrow(sev_va), "\n")

f_sev_full <- reformulate(RATING_VARS, response = "avg_capped")
sev_full <- glm(f_sev_full, family = Gamma(link = "log"), weights = n_claims_sev, data = sev_tr)
phi_full <- summary(sev_full)$dispersion

# ---- 3. Variable selection ----------------------------------------------------------------
# (a) Drop-one F tests on the full model, for information. With heavy-tailed data these flag effects
#     that are statistically detectable in-sample but TOO SMALL to help out of sample (see CV below).
d1 <- drop1(sev_full, test = "F")
sig <- data.frame(Variable = rownames(d1)[-1], Df = d1$Df[-1], F_value = d1$`F value`[-1], p_value = d1$`Pr(>F)`[-1])
write.csv(sig, file.path(P$tab, "04_severity_variable_significance.csv"), row.names = FALSE)
print(sig)

# (b) SELECTION CRITERION: 5-fold cross-validated Gamma deviance on the TRAINING set only.
#     Forward selection from a constant; a variable is added only if it lowers CV deviance by >= 0.05%.
set.seed(SEED); sev_tr$fold <- sample(1:5, nrow(sev_tr), replace = TRUE)
cv_dev <- function(vars) {
  dev <- 0
  for (k in 1:5) {
    tr <- sev_tr[sev_tr$fold != k, ]; te <- sev_tr[sev_tr$fold == k, ]
    m <- glm(reformulate(if (length(vars)) vars else "1", "avg_capped"), Gamma("log"), weights = n_claims_sev, data = tr)
    mu <- if (length(vars)) exp(predict_lp(coef(m), te, vars)) else rep(exp(coef(m)[1]), nrow(te))
    dev <- dev + gamma_dev(te$avg_capped, mu, te$n_claims_sev)
  }
  dev / sum(sev_tr$n_claims_sev)
}
cur <- character(0); best <- cv_dev(cur)
path <- data.frame(Step = 0, Added = "(constant)", CV_gamma_deviance = best)
repeat {
  cand <- setdiff(RATING_VARS, cur); if (!length(cand)) break
  sc <- sapply(cand, function(v) cv_dev(c(cur, v)))
  if (min(sc) < best * (1 - 0.0005)) {
    cur <- c(cur, names(which.min(sc))); best <- min(sc)
    path <- rbind(path, data.frame(Step = nrow(path), Added = names(which.min(sc)), CV_gamma_deviance = best))
  } else break
}
path$Improvement_vs_constant_pct <- 100 * (1 - path$CV_gamma_deviance / path$CV_gamma_deviance[1])
path$Full_model_CV_deviance <- cv_dev(RATING_VARS)
write.csv(path, file.path(P$tab, "04_severity_cv_selection.csv"), row.names = FALSE)
print(path, digits = 5)
keep <- cur
if (length(keep) == 0) keep <- "DrivAgeBand"   # a pure constant is not a rating model; keep the strongest single variable
f_sev <- reformulate(keep, response = "avg_capped")
sev_glm <- glm(f_sev, family = Gamma(link = "log"), weights = n_claims_sev, data = sev_tr)
phi <- summary(sev_glm)$dispersion
cat("Severity model variables (CV-selected):", paste(keep, collapse = ", "), "\n")

# ---- 4. Validation: constant severity vs Gamma GLM -------------------------------------
base_sev <- sum(sev_tr$loss_capped) / sum(sev_tr$n_claims_sev)
sev_va$mu_glm  <- predict_lp(coef(sev_glm), sev_va, keep) |> exp()
sev_va$mu_full <- predict_lp(coef(sev_full), sev_va) |> exp()
sev_va$mu_const <- base_sev
cmp <- data.frame(
  Model = c("Constant severity (baseline)", "Gamma GLM (selected variables)", "Gamma GLM (all variables)"),
  Variables = c(0, length(keep), length(RATING_VARS)),
  Valid_gamma_deviance = c(gamma_dev(sev_va$avg_capped, sev_va$mu_const, sev_va$n_claims_sev),
                           gamma_dev(sev_va$avg_capped, sev_va$mu_glm, sev_va$n_claims_sev),
                           gamma_dev(sev_va$avg_capped, sev_va$mu_full, sev_va$n_claims_sev)),
  Valid_total_expected = c(sum(sev_va$mu_const * sev_va$n_claims_sev), sum(sev_va$mu_glm * sev_va$n_claims_sev),
                           sum(sev_va$mu_full * sev_va$n_claims_sev)),
  Valid_total_actual = sum(sev_va$loss_capped))
cmp$Deviance_vs_baseline_pct <- 100 * (1 - cmp$Valid_gamma_deviance / cmp$Valid_gamma_deviance[1])
write.csv(cmp, file.path(P$tab, "04_severity_model_comparison.csv"), row.names = FALSE)
print(cmp, digits = 5)

# Is the validation gap distinguishable from zero? Paired bootstrap of per-policy deviance differences
# (positive = GLM better than constant). With heavy-tailed data a single split is noisy.
dcontrib <- function(y, mu, w) w * 2 * (-log(y / mu) + (y - mu) / mu)
diff_i <- dcontrib(sev_va$avg_capped, sev_va$mu_const, sev_va$n_claims_sev) -
          dcontrib(sev_va$avg_capped, sev_va$mu_glm, sev_va$n_claims_sev)
set.seed(SEED)
bd <- replicate(2000, mean(diff_i[sample(length(diff_i), replace = TRUE)])) * length(diff_i)
gap <- data.frame(Item = c("Deviance reduction vs constant (validation)", "Bootstrap 2.5%", "Bootstrap 97.5%",
                           "Share of claims below EUR 100 (inflate gamma deviance)"),
                  Value = c(sum(diff_i), quantile(bd, c(.025, .975)), mean(sev_va$avg_capped < 100)))
write.csv(gap, file.path(P$tab, "04_severity_validation_gap.csv"), row.names = FALSE)
print(gap)
mse_c <- sum(sev_va$n_claims_sev * (sev_va$avg_capped - sev_va$mu_const)^2) / sum(sev_va$n_claims_sev)
mse_g <- sum(sev_va$n_claims_sev * (sev_va$avg_capped - sev_va$mu_glm)^2) / sum(sev_va$n_claims_sev)
cat(sprintf("Validation claim-weighted MSE: constant %.0f, GLM %.0f (%.2f%% change)\n", mse_c, mse_g, 100 * (mse_g / mse_c - 1)))

# ---- 5. Why cap?  Same model on UNCAPPED claims --------------------------------------
sev_tr$avg_unc <- sev_tr$loss_total / sev_tr$n_claims_sev
sev_unc <- glm(reformulate(keep, response = "avg_unc"), family = Gamma(link = "log"),
               weights = n_claims_sev, data = sev_tr)
cap_cmp <- data.frame(
  Item = c("Gamma dispersion (CV^2 per claim)", "Max |change| in any coefficient, log scale (capped vs uncapped)",
           "Median standard error of coefficients", "Largest single claim in training data"),
  Capped_at_100k = c(phi, NA, median(summary(sev_glm)$coefficients[-1, 2]), min(max(sev_tr$max_claim), LARGE_CAP)),
  Uncapped = c(summary(sev_unc)$dispersion, max(abs(coef(sev_glm) - coef(sev_unc)[names(coef(sev_glm))])),
               median(summary(sev_unc)$coefficients[-1, 2]), max(sev_tr$max_claim)))
write.csv(cap_cmp, file.path(P$tab, "04_capped_vs_uncapped.csv"), row.names = FALSE)
print(cap_cmp, digits = 4)

# ---- 6. Large-loss load -----------------------------------------------------------------
# Cost above the cap is spread over all claims as a multiplicative load, so the premium covers the
# whole tail. Load = excess cost / capped cost. It is ONE portfolio-wide number (not tuned on the
# validation set), estimated on development data = train + validation; the TEST set stays untouched.
dev_data <- dat |> filter(set %in% c("train", "valid"))
ll_load <- sum(dev_data$loss_excess) / sum(dev_data$loss_capped)
set.seed(SEED)
cl <- dev_data |> filter(n_claims_sev > 0) |> select(loss_excess, loss_capped)
boot <- replicate(1000, { i <- sample(nrow(cl), replace = TRUE); sum(cl$loss_excess[i]) / sum(cl$loss_capped[i]) })
ll_ci <- quantile(boot, c(.025, .975))
ll_by_set <- dat |> group_by(set) |> summarise(Claims = sum(n_claims_sev),
  Claims_over_cap = sum(loss_excess > 0), Excess_cost = sum(loss_excess),
  Capped_cost = sum(loss_capped), Load = Excess_cost / Capped_cost, .groups = "drop")
write.csv(ll_by_set, file.path(P$tab, "04_large_loss_load_by_set.csv"), row.names = FALSE)
write.csv(data.frame(Item = c("Large-loss load (train+valid)", "Bootstrap 2.5%", "Bootstrap 97.5%"),
                     Value = c(ll_load, ll_ci)), file.path(P$tab, "04_large_loss_load.csv"), row.names = FALSE)
cat(sprintf("Large-loss load = %.3f  (95%% bootstrap interval %.3f - %.3f)\n", ll_load, ll_ci[1], ll_ci[2]))
print(ll_by_set)

# ---- 7. Relativities, predictions for ALL policies ------------------------------------
rel <- coef_table(sev_glm, sev_tr, vars = keep)
write.csv(rel, file.path(P$tab, "04_severity_relativities.csv"), row.names = FALSE)
dat$sev_capped <- exp(predict_lp(coef(sev_glm), dat, keep))      # EUR per claim, capped at 100k
dat$sev_total  <- dat$sev_capped * (1 + ll_load)                  # EUR per claim incl. large-loss load
write.csv(dat |> select(IDpol, set, sev_capped, sev_total), file.path(P$clean, "pred_severity.csv"), row.names = FALSE)
saveRDS(list(coef = coef(sev_glm), vcov = vcov(sev_glm), ll_boot = boot, vars = keep, phi = phi, base_sev = base_sev, ll_load = ll_load,
             ll_ci = ll_ci, hill = hill_alpha, formula = f_sev), file.path(P$clean, "model_severity.rds"))

# Implied Tweedie power from Gamma dispersion: compound Poisson-Gamma with gamma shape a = 1/phi
# is Tweedie with p = (a + 2) / (a + 1)
tw_p <- ((1 / phi) + 2) / ((1 / phi) + 1)
cat(sprintf("Gamma dispersion phi = %.2f -> shape %.3f -> implied Tweedie p = %.2f\n", phi, 1 / phi, tw_p))
writeLines(sprintf("%.4f", tw_p), file.path(P$tab, "04_implied_tweedie_p.txt"))

# ---- 8. Graphs -------------------------------------------------------------------------------
# 8a. Heavy tail: survival function on log-log axes
sv <- data.frame(x = cs, s = (n:1) / n)
p1 <- ggplot(sv, aes(x, s)) + geom_line(colour = "#c05621", linewidth = .9) + scale_x_log10(labels = comma) + scale_y_log10(labels = percent) +
  geom_vline(xintercept = LARGE_CAP, linetype = 2) +
  labs(title = "Claim-size tail (log-log)", subtitle = sprintf("Roughly straight in the tail = power-law behaviour; Hill index about %.1f", hill_alpha),
       x = "Claim amount x, EUR", y = "Share of claims larger than x")
# 8b. Cost by size layer
lay <- data.frame(Layer = c("Up to 1k", "1k-5k", "5k-25k", "25k-100k", "Above 100k"),
  Cost = c(sum(pmin(cs, 1000)), sum(pmax(pmin(cs, 5000) - 1000, 0)), sum(pmax(pmin(cs, 25000) - 5000, 0)),
           sum(pmax(pmin(cs, 100000) - 25000, 0)), sum(pmax(cs - 100000, 0))),
  Claims = c(n, sum(cs > 1000), sum(cs > 5000), sum(cs > 25000), sum(cs > 100000)))
lay$Share <- lay$Cost / sum(lay$Cost); lay$Layer <- factor(lay$Layer, levels = lay$Layer)
write.csv(lay, file.path(P$tab, "04_cost_by_layer.csv"), row.names = FALSE)
p2 <- ggplot(lay, aes(Layer, Share)) + geom_col(fill = "#c05621", alpha = .85) +
  geom_text(aes(label = paste0(percent(Share, accuracy = 1), "\n(", comma(Claims), " claims reach layer)")), vjust = -.2, size = 3) +
  scale_y_continuous(labels = percent, limits = c(0, .5)) + labs(title = "Where the claim cost sits, by layer of claim size", x = NULL, y = "Share of total cost")
save_fig(p1 + p2, "04_severity_tail_and_layers.png", w = 12, h = 4.8)

# 8c. Severity relativities
r <- rel |> mutate(Lab = factor(paste0(Variable, ": ", Level), levels = rev(paste0(Variable, ": ", Level))))
p <- ggplot(r, aes(Relativity, Lab, colour = Variable)) + geom_vline(xintercept = 1, linetype = 2, colour = "grey50") +
  geom_pointrange(aes(xmin = Lower95, xmax = Upper95), size = .35) + scale_x_log10() + theme(legend.position = "none") +
  labs(title = "Gamma GLM severity relativities (capped claims, base = 1.00)",
       subtitle = "Wide intervals: severity is much harder to predict than frequency", x = "Relativity (log scale), 95% CI", y = NULL)
save_fig(p, "04_severity_relativities.png", w = 8.5, h = max(4, 0.28 * nrow(r) + 1.5))

# 8d. Validation: actual vs fitted average severity by driver age band
v <- sev_va |> group_by(DrivAgeBand) |> summarise(Claims = sum(n_claims_sev), Actual = sum(loss_capped) / sum(n_claims_sev),
       Gamma_GLM = sum(mu_glm * n_claims_sev) / sum(n_claims_sev), .groups = "drop")
p <- v |> pivot_longer(c(Actual, Gamma_GLM)) |> ggplot(aes(DrivAgeBand, value, colour = name, group = name)) + geom_line() + geom_point() +
  scale_colour_manual(values = c(Actual = "black", Gamma_GLM = "#c53030"), name = NULL) +
  labs(title = "Validation set: actual vs fitted capped severity by driver age", x = NULL, y = "EUR per claim")
save_fig(p, "04_severity_actual_vs_fitted.png", w = 8, h = 4.2)

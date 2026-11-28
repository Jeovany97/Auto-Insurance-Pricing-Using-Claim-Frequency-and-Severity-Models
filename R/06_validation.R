# =============================================================================
# 06_validation.R -- Stage 6: evaluation on the held-out TEST set
#   No model choice below is revisited after seeing these numbers.
#   Frequency and severity are evaluated separately, then pure premium.
# =============================================================================
source("R/00_setup.R")
dat <- readRDS(file.path(P$clean, "policy_level.rds"))
fm  <- readRDS(file.path(P$clean, "model_frequency.rds"))
sm  <- readRDS(file.path(P$clean, "model_severity.rds"))
pp  <- read.csv(file.path(P$clean, "pred_pure_premium.csv")) |> mutate(IDpol = as.character(IDpol)) |>
  select(IDpol, freq, sev_capped, exp_claims, exp_loss_capped, exp_loss)
pf  <- read.csv(file.path(P$clean, "pred_frequency.csv")) |> mutate(IDpol = as.character(IDpol)) |> select(IDpol, freq_pois)
TW_P <- as.numeric(readLines(file.path(P$tab, "04_implied_tweedie_p.txt")))
LL <- sm$ll_load
train <- dat |> filter(set == "train")
te <- dat |> filter(set == "test") |> left_join(pp, by = "IDpol") |> left_join(pf, by = "IDpol")
B <- 300; set.seed(SEED)

# ---- Constant-rate baselines (all estimated on TRAINING data) --------------------------
base_freq <- sum(train$ClaimNb_cap) / sum(train$Exposure)
base_sev  <- sum(train$loss_capped) / sum(train$n_claims_sev)
base_pp_capped <- sum(train$loss_capped) / sum(train$Exposure)          # EUR per policy-year
te <- te |> mutate(mu_freq_const = base_freq * Exposure, mu_freq_pois = freq_pois * Exposure,
                   mu_freq_nb = freq * Exposure,
                   exp_loss_capped_const = base_pp_capped * Exposure,
                   exp_loss_capped_pois = freq_pois * Exposure * sev_capped)

boot_idx <- replicate(B, sample(nrow(te), replace = TRUE), simplify = FALSE)
ci <- function(x) quantile(x, c(.025, .975), na.rm = TRUE)

# ---- 1. FREQUENCY (test) -------------------------------------------------------------------
fdev <- function(d, mu) poisson_dev(d$ClaimNb_cap, d[[mu]])
fre <- data.frame(Model = c("Constant frequency", "Poisson GLM", "Negative binomial GLM (selected)"),
                  col = c("mu_freq_const", "mu_freq_pois", "mu_freq_nb"))
fre$Poisson_deviance <- sapply(fre$col, function(m) fdev(te, m))
fre$Improvement_pct <- 100 * (1 - fre$Poisson_deviance / fre$Poisson_deviance[1])
bs <- sapply(boot_idx, function(i) { d <- te[i, ]; b0 <- fdev(d, "mu_freq_const")
  c(100 * (1 - fdev(d, "mu_freq_pois") / b0), 100 * (1 - fdev(d, "mu_freq_nb") / b0)) })
fre$Improvement_lo <- c(NA, ci(bs[1, ])[1], ci(bs[2, ])[1]); fre$Improvement_hi <- c(NA, ci(bs[1, ])[2], ci(bs[2, ])[2])
fre$Expected_claims <- sapply(fre$col, function(m) sum(te[[m]])); fre$Actual_claims <- sum(te$ClaimNb_cap)
fre$AE <- fre$Actual_claims / fre$Expected_claims
fre$Gini <- sapply(fre$col, function(m) gini_lorenz(te$ClaimNb_cap, te[[m]] / te$Exposure, te$Exposure))
fre$col <- NULL
write.csv(fre, file.path(P$tab, "06_frequency_test_performance.csv"), row.names = FALSE); print(fre, digits = 4)

# ---- 2. SEVERITY (test; policies with >= 1 claim) -------------------------------------------
ts <- te |> filter(n_claims_sev > 0) |> mutate(avg = loss_capped / n_claims_sev, mu_glm = sev_capped, mu_const = base_sev)
gd <- function(d, m) gamma_dev(d$avg, d[[m]], d$n_claims_sev)
wmse <- function(d, m) sum(d$n_claims_sev * (d$avg - d[[m]])^2) / sum(d$n_claims_sev)
bsv <- replicate(B, { d <- ts[sample(nrow(ts), replace = TRUE), ]
  c(100 * (1 - gd(d, "mu_glm") / gd(d, "mu_const")), 100 * (1 - wmse(d, "mu_glm") / wmse(d, "mu_const"))) })
sev_tab <- data.frame(Model = c("Constant severity", "Gamma GLM"),
  Gamma_deviance = c(gd(ts, "mu_const"), gd(ts, "mu_glm")), Weighted_MSE = c(wmse(ts, "mu_const"), wmse(ts, "mu_glm")),
  Expected_capped_cost = c(sum(ts$n_claims_sev * ts$mu_const), sum(ts$n_claims_sev * ts$mu_glm)),
  Actual_capped_cost = sum(ts$loss_capped))
sev_tab$Deviance_improvement_pct <- 100 * (1 - sev_tab$Gamma_deviance / sev_tab$Gamma_deviance[1])
sev_tab$Dev_impr_lo <- c(NA, ci(bsv[1, ])[1]); sev_tab$Dev_impr_hi <- c(NA, ci(bsv[1, ])[2])
sev_tab$MSE_improvement_pct <- 100 * (1 - sev_tab$Weighted_MSE / sev_tab$Weighted_MSE[1])
sev_tab$MSE_impr_lo <- c(NA, ci(bsv[2, ])[1]); sev_tab$MSE_impr_hi <- c(NA, ci(bsv[2, ])[2])
write.csv(sev_tab, file.path(P$tab, "06_severity_test_performance.csv"), row.names = FALSE); print(sev_tab, digits = 4)

# ---- 3. PURE PREMIUM on capped losses (attritional layer; the layer the GLMs actually model) ----
y_rate <- te$loss_capped / te$Exposure
tdev <- function(d, col) tweedie_dev(d$loss_capped / d$Exposure, d[[col]] / d$Exposure, TW_P, d$Exposure)
mods <- c("Constant rate" = "exp_loss_capped_const", "Poisson freq x Gamma sev" = "exp_loss_capped_pois",
          "NegBin freq x Gamma sev (selected)" = "exp_loss_capped")
pm <- data.frame(Model = names(mods), col = unname(mods))
pm$Tweedie_deviance <- sapply(pm$col, function(m) tdev(te, m))
pm$Improvement_pct <- 100 * (1 - pm$Tweedie_deviance / pm$Tweedie_deviance[1])
pm$Gini <- sapply(pm$col, function(m) gini_lorenz(te$loss_capped, te[[m]] / te$Exposure, te$Exposure))
bp <- sapply(boot_idx, function(i) { d <- te[i, ]; b0 <- tdev(d, mods[1])
  c(100 * (1 - tdev(d, mods[2]) / b0), 100 * (1 - tdev(d, mods[3]) / b0),
    gini_lorenz(d$loss_capped, d[[mods[2]]] / d$Exposure, d$Exposure), gini_lorenz(d$loss_capped, d[[mods[3]]] / d$Exposure, d$Exposure)) })
pm$Improvement_lo <- c(NA, ci(bp[1, ])[1], ci(bp[2, ])[1]); pm$Improvement_hi <- c(NA, ci(bp[1, ])[2], ci(bp[2, ])[2])
pm$Gini_lo <- c(NA, ci(bp[3, ])[1], ci(bp[4, ])[1]); pm$Gini_hi <- c(NA, ci(bp[3, ])[2], ci(bp[4, ])[2])
pm$Expected_loss <- sapply(pm$col, function(m) sum(te[[m]])); pm$Actual_capped_loss <- sum(te$loss_capped)
pm$AE <- pm$Actual_capped_loss / pm$Expected_loss
pm$col <- NULL
write.csv(pm, file.path(P$tab, "06_pure_premium_test_performance.csv"), row.names = FALSE); print(pm, digits = 4)

# Sensitivity of the conclusion to the Tweedie power used for scoring
sens <- do.call(rbind, lapply(c(1.3, 1.5, 1.7, TW_P), function(p) {
  d0 <- tweedie_dev(y_rate, te$exp_loss_capped_const / te$Exposure, p, te$Exposure)
  d1 <- tweedie_dev(y_rate, te$exp_loss_capped / te$Exposure, p, te$Exposure)
  data.frame(Tweedie_p = p, GLM_improvement_pct = 100 * (1 - d1 / d0)) }))
write.csv(sens, file.path(P$tab, "06_tweedie_power_sensitivity.csv"), row.names = FALSE)

# ---- 4. Calibration by risk decile (equal-exposure deciles of PREDICTED pure premium) ------------
dec <- decile_table(te, "exp_loss_capped", "loss_capped")
dec$AE_lo <- NA; dec$AE_hi <- NA
te$dec <- as.integer({ o <- order(te$exp_loss_capped / te$Exposure); g <- integer(nrow(te))
  g[o] <- as.integer(cut(cumsum(te$Exposure[o]) / sum(te$Exposure), seq(0, 1, length.out = 11), labels = 1:10, include.lowest = TRUE)); g })
for (k in 1:10) { dk <- te[te$dec == k, ]
  bb <- replicate(B, { d <- dk[sample(nrow(dk), replace = TRUE), ]; sum(d$loss_capped) / sum(d$exp_loss_capped) })
  dec$AE_lo[k] <- ci(bb)[1]; dec$AE_hi[k] <- ci(bb)[2] }
dec$Claims_actual <- sapply(1:10, function(k) sum(te$ClaimNb[te$dec == k]))
dec$Claims_expected <- sapply(1:10, function(k) sum(te$exp_claims[te$dec == k]))
write.csv(dec, file.path(P$tab, "06_decile_calibration_test.csv"), row.names = FALSE); print(dec, digits = 4)
# Top-vs-bottom decile lift
lift <- dec$Actual_PP[10] / dec$Actual_PP[1]; cat(sprintf("Actual capped PP, decile 10 vs 1: %.1fx (expected %.1fx)\n", lift, dec$Expected_PP[10] / dec$Expected_PP[1]))

# ---- 5. Segment A/E (actual vs expected) ------------------------------------------------------------
te$ExposureBand <- cut(te$Exposure, c(0, .25, .5, .999, 1), include.lowest = TRUE,
                       labels = c("<=0.25 yr", "0.25-0.5", "0.5-<1", "full year"))
seg_ae <- function(v) te |> group_by(Level = as.character(.data[[v]])) |>
  summarise(Exposure = sum(Exposure), Claims = sum(ClaimNb), Exp_claims = sum(exp_claims),
            Act_capped = sum(loss_capped), Exp_capped = sum(exp_loss_capped), .groups = "drop") |>
  mutate(Variable = v, AE_claims = Claims / Exp_claims, AE_capped_loss = Act_capped / Exp_capped,
         Credible = Claims >= 100)
seg <- bind_rows(lapply(c("DrivAgeBand", "VehAgeBand", "BMBand", "VehPowerF", "VehGas", "Area", "Region", "ExposureBand"), seg_ae)) |>
  relocate(Variable)
write.csv(seg, file.path(P$tab, "06_segment_AE_test.csv"), row.names = FALSE)
cred <- seg |> filter(Credible)
cat(sprintf("Credible segments: %d; with capped-loss A/E within 0.8-1.2: %d\n", nrow(cred), sum(cred$AE_capped_loss > .8 & cred$AE_capped_loss < 1.2)))
print(seg |> filter(Variable %in% c("BMBand", "DrivAgeBand", "ExposureBand")) |> select(Variable, Level, Claims, AE_claims, AE_capped_loss), digits = 3)

# ---- 6. Total loss including the large-loss layer --------------------------------------------------------
exc_act <- sum(te$loss_excess); exp_exc <- sum(te$exp_loss) - sum(te$exp_loss_capped)
tot <- data.frame(
  Layer = c("Attritional (capped at 100k)", "Large-loss layer (above 100k)", "Total"),
  Actual = c(sum(te$loss_capped), exc_act, sum(te$loss_total)),
  Expected = c(sum(te$exp_loss_capped), exp_exc, sum(te$exp_loss)))
tot$AE <- tot$Actual / tot$Expected
# what the load would have needed to be to balance on the test set, vs the bootstrap range
tot$Note <- c("", sprintf("Load used %.3f (95%% interval %.3f-%.3f); test data imply %.3f",
                          LL, quantile(sm$ll_boot, .025), quantile(sm$ll_boot, .975), exc_act / sum(te$loss_capped)), "")
write.csv(tot, file.path(P$tab, "06_total_loss_layers_test.csv"), row.names = FALSE); print(tot)

# ---- 7. Graphs -----------------------------------------------------------------------------------------------
p <- ggplot(dec, aes(Decile)) + geom_col(aes(y = Actual_PP), fill = "grey75", width = .7) +
  geom_line(aes(y = Expected_PP, group = 1), colour = "#c53030", linewidth = 1) + geom_point(aes(y = Expected_PP), colour = "#c53030", size = 2) +
  labs(title = "Test set: actual vs expected capped pure premium by risk decile",
       subtitle = "Grey bars = actual; red line = model expected. Deciles hold equal exposure, ranked by predicted pure premium",
       x = "Predicted-risk decile (1 = lowest)", y = "EUR per policy-year")
save_fig(p, "06_decile_actual_vs_expected.png", w = 9, h = 4.8)
p <- ggplot(dec, aes(Decile, AE, group = 1)) + geom_hline(yintercept = 1, linetype = 2) +
  geom_pointrange(aes(ymin = AE_lo, ymax = AE_hi), colour = "#2b6cb0") + geom_line(colour = "#2b6cb0") +
  coord_cartesian(ylim = c(0.4, 1.8)) +
  labs(title = "Test set: actual / expected by decile, with 95% bootstrap interval", x = "Predicted-risk decile", y = "Actual / expected (capped loss)")
save_fig(p, "06_decile_AE.png", w = 8, h = 4.2)

lor <- function(col, nm) { o <- order(te[[col]] / te$Exposure)
  data.frame(x = c(0, cumsum(te$Exposure[o]) / sum(te$Exposure)), y = c(0, cumsum(te$loss_capped[o]) / sum(te$loss_capped)), Model = nm) }
lc <- bind_rows(lor("exp_loss_capped", "GLM (NB x Gamma)"), lor("exp_loss_capped_const", "Constant rate"))
p <- ggplot(lc, aes(x, y, colour = Model)) + geom_line(linewidth = 1) + geom_abline(linetype = 3) +
  scale_colour_manual(values = c("GLM (NB x Gamma)" = "#c53030", "Constant rate" = "grey40")) +
  labs(title = "Test set Lorenz curve (policies ranked by predicted risk)", subtitle = sprintf("Gini = %.3f. Further below the diagonal means better risk separation", pm$Gini[3]),
       x = "Cumulative share of exposure", y = "Cumulative share of capped loss")
save_fig(p, "06_lorenz.png", w = 6.5, h = 5)

s2 <- seg |> filter(Variable %in% c("DrivAgeBand", "BMBand", "VehAgeBand", "Area", "ExposureBand")) |>
  mutate(Level = factor(Level, levels = unique(Level)))
p <- ggplot(s2, aes(Level, AE_capped_loss, fill = Credible)) + geom_col() + geom_hline(yintercept = 1, linetype = 2) +
  facet_wrap(~ Variable, scales = "free_x", nrow = 2) + scale_fill_manual(values = c(`TRUE` = "#2b6cb0", `FALSE` = "#a0aec0")) +
  coord_cartesian(ylim = c(0, 2)) + theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Test set: actual / expected capped loss by segment", subtitle = "Grey = fewer than 100 claims. Note the exposure-band misfit (offset assumption)", x = NULL, y = "Actual / expected")
save_fig(p, "06_segment_AE.png", w = 11, h = 6.5)

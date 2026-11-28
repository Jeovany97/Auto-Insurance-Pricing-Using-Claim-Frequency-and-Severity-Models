# =============================================================================
# 03_frequency.R -- Stage 3: claim frequency modelling
#   Poisson GLM with log(Exposure) offset -> overdispersion tests ->
#   negative binomial alternative -> expected claims per policy-year
# =============================================================================
source("R/00_setup.R")
dat   <- readRDS(file.path(P$clean, "policy_level.rds"))
train <- dat |> filter(set == "train"); valid <- dat |> filter(set == "valid")

f_freq <- reformulate(c(RATING_VARS, "offset(log(Exposure))"), response = "ClaimNb_cap")
cat("Frequency model:\n"); print(f_freq)

# ---- 1. Poisson GLM ------------------------------------------------------------
# E[N_i] = e_i * exp(x_i' beta)  <=>  log E[N_i] = log(e_i) + x_i' beta
# The offset makes a 3-month policy expected to produce 1/4 of the claims of an
# otherwise identical 12-month policy, so beta is a rate per policy-YEAR.
pois <- glm(f_freq, family = poisson(link = "log"), data = train)
mu_tr <- fitted(pois); y_tr <- train$ClaimNb_cap

# ---- 2. Overdispersion diagnostics --------------------------------------------
# (a) Pearson dispersion: should be ~1 if Poisson holds (Var = Mean)
phi_pearson <- sum((y_tr - mu_tr)^2 / mu_tr) / pois$df.residual
# (b) Cameron-Trivedi (1990) auxiliary regression for NB2-type overdispersion:
#     z = ((y-mu)^2 - y)/mu regressed on mu (no intercept); H0: slope = 0 (Poisson)
z <- ((y_tr - mu_tr)^2 - y_tr) / mu_tr
ct <- summary(lm(z ~ 0 + mu_tr)); ct_slope <- ct$coefficients[1, 1]; ct_t <- ct$coefficients[1, 3]
ct_p <- pnorm(ct_t, lower.tail = FALSE)             # one-sided: alpha > 0
# (c) Zero-count check: observed vs Poisson-expected share of zero-claim policies
zero_obs <- mean(y_tr == 0); zero_pois <- mean(dpois(0, mu_tr))

# (d) Robustness: the Pearson statistic is dominated by very short policies, where a single
#     claim against a tiny expected count gives an enormous residual
pear_contrib <- (y_tr - mu_tr)^2 / mu_tr
phi_long <- sum(pear_contrib[train$Exposure >= 0.25]) / sum(train$Exposure >= 0.25)
top100_share <- sum(sort(pear_contrib, decreasing = TRUE)[1:100]) / sum(pear_contrib)
disp_by_expo <- train |> mutate(mu = mu_tr, pc = pear_contrib,
    Exposure_band = cut(Exposure, c(0, .1, .25, .5, .75, .999, 1), include.lowest = TRUE)) |>
  group_by(Exposure_band) |> summarise(Policies = n(), Claims = sum(ClaimNb_cap), Expected = sum(mu),
                                       Pearson_dispersion = mean(pc), .groups = "drop")
write.csv(disp_by_expo, file.path(P$tab, "03_dispersion_by_exposure.csv"), row.names = FALSE)

# ---- 3. Negative binomial (NB2): Var = mu + mu^2/theta ---------------------
nb <- glm.nb(f_freq, data = train, init.theta = 10, control = glm.control(maxit = 50))
theta <- nb$theta
zero_nb <- mean(dnbinom(0, size = theta, mu = fitted(nb)))
lr_stat <- 2 * (as.numeric(logLik(nb)) - as.numeric(logLik(pois)))   # boundary test: halve p-value
lr_p <- 0.5 * pchisq(lr_stat, df = 1, lower.tail = FALSE)

# ---- 4. Out-of-sample (validation) comparison --------------------------------
lp_pois <- predict_lp(coef(pois), valid); lp_nb <- predict_lp(coef(nb), valid)
valid$mu_pois <- valid$Exposure * exp(lp_pois); valid$mu_nb <- valid$Exposure * exp(lp_nb)
base_rate <- sum(train$ClaimNb_cap) / sum(train$Exposure)
valid$mu_const <- base_rate * valid$Exposure
yv <- valid$ClaimNb_cap
nb_loglik <- function(mu) sum(dnbinom(yv, size = theta, mu = mu, log = TRUE))
po_loglik <- function(mu) sum(dpois(yv, mu, log = TRUE))
cmp <- data.frame(
  Model = c("Constant frequency (baseline)", "Poisson GLM", "Negative binomial GLM"),
  Parameters = c(1, length(coef(pois)), length(coef(nb)) + 1),
  Train_AIC = c(NA, AIC(pois), AIC(nb)),
  Valid_Poisson_deviance = c(poisson_dev(yv, valid$mu_const), poisson_dev(yv, valid$mu_pois),
                             poisson_dev(yv, valid$mu_nb)),
  Valid_loglik = c(po_loglik(valid$mu_const), po_loglik(valid$mu_pois), nb_loglik(valid$mu_nb)),
  Valid_total_expected = c(sum(valid$mu_const), sum(valid$mu_pois), sum(valid$mu_nb)),
  Valid_total_actual = sum(yv))
cmp$Deviance_vs_baseline_pct <- 100 * (1 - cmp$Valid_Poisson_deviance / cmp$Valid_Poisson_deviance[1])
write.csv(cmp, file.path(P$tab, "03_frequency_model_comparison.csv"), row.names = FALSE)

diag <- data.frame(
  Diagnostic = c("Pearson dispersion (Poisson GLM, train)", "Cameron-Trivedi slope (alpha)", "Cameron-Trivedi t-stat",
                 "Cameron-Trivedi one-sided p-value", "NB theta (size)", "Implied NB alpha = 1/theta",
                 "LR test Poisson vs NB: statistic", "LR test p-value (boundary-adjusted)",
                 "Zero-claim share: observed", "Zero-claim share: Poisson expects", "Zero-claim share: NB expects",
                 "Pearson dispersion, policies with exposure >= 0.25 only", "Share of Pearson statistic from worst 100 policies"),
  Value = c(phi_pearson, ct_slope, ct_t, ct_p, theta, 1 / theta, lr_stat, lr_p, zero_obs, zero_pois, zero_nb,
            phi_long, top100_share))
write.csv(diag, file.path(P$tab, "03_overdispersion_diagnostics.csv"), row.names = FALSE)
nb_mu_tr <- fitted(nb)
cnt <- data.frame(Claims_per_policy = c("0", "1", "2", "3+"))
cnt$Observed <- c(sum(y_tr == 0), sum(y_tr == 1), sum(y_tr == 2), sum(y_tr >= 3))
cnt$Poisson_expected <- c(sum(dpois(0, mu_tr)), sum(dpois(1, mu_tr)), sum(dpois(2, mu_tr)), sum(ppois(2, mu_tr, lower.tail = FALSE)))
cnt$NegBin_expected <- c(sum(dnbinom(0, size = theta, mu = nb_mu_tr)), sum(dnbinom(1, size = theta, mu = nb_mu_tr)),
                         sum(dnbinom(2, size = theta, mu = nb_mu_tr)), sum(pnbinom(2, size = theta, mu = nb_mu_tr, lower.tail = FALSE)))
write.csv(cnt, file.path(P$tab, "03_claim_count_fit.csv"), row.names = FALSE)
print(diag, digits = 5); print(cnt, digits = 6); print(disp_by_expo); print(cmp, digits = 6)

# ---- 4b. Sensitivity: is claim frequency really proportional to exposure? -------------
# The offset forces the exponent on exposure to be exactly 1. Test it by ALSO adding log(Exposure)
# as a free covariate: coefficient gamma = 0 would confirm proportionality (E[N] ~ e^(1+gamma)).
f_freq_dur <- reformulate(c(RATING_VARS, "log(Exposure)", "offset(log(Exposure))"), response = "ClaimNb_cap")
pois_dur <- glm(f_freq_dur, family = poisson, data = train)
g <- summary(pois_dur)$coefficients["log(Exposure)", ]
mu_dur <- fitted(pois_dur)
valid$mu_dur <- predict(pois_dur, valid, type = "response")
expo_ae <- valid |>
  mutate(Exposure_band = cut(Exposure, c(0, .1, .25, .5, .75, .999, 1), include.lowest = TRUE)) |>
  group_by(Exposure_band) |>
  summarise(Policies = n(), Exposure = sum(Exposure), Actual = sum(ClaimNb_cap),
            Expected_offset_model = sum(mu_pois), Expected_with_duration_term = sum(mu_dur),
            .groups = "drop") |>
  mutate(Actual_freq = Actual / Exposure, AE_offset_model = Actual / Expected_offset_model,
         AE_with_duration_term = Actual / Expected_with_duration_term)
write.csv(expo_ae, file.path(P$tab, "03_exposure_proportionality.csv"), row.names = FALSE)
cf_a <- coef(pois); cf_b <- coef(pois_dur)[names(cf_a)]
dur_sens <- data.frame(
  Item = c("gamma: coefficient on log(Exposure) beyond the offset", "gamma standard error", "gamma z-value",
           "Implied exponent on exposure (1 + gamma)", "Validation Poisson deviance: offset model",
           "Validation Poisson deviance: with duration term", "Pearson dispersion: offset model",
           "Pearson dispersion: with duration term", "Largest change in any rating coefficient (log scale)",
           "Median absolute change in rating coefficients (log scale)"),
  Value = c(g[1], g[2], g[3], 1 + g[1], poisson_dev(yv, valid$mu_pois), poisson_dev(yv, valid$mu_dur), phi_pearson,
            sum((y_tr - mu_dur)^2 / mu_dur) / pois_dur$df.residual,
            max(abs(cf_a[-1] - cf_b[-1])), median(abs(cf_a[-1] - cf_b[-1]))))
write.csv(dur_sens, file.path(P$tab, "03_exposure_duration_sensitivity.csv"), row.names = FALSE)
print(dur_sens, digits = 4); print(as.data.frame(expo_ae), digits = 3)

# ---- 5. Relativities, significance -----------------------------------------
# Selected model = negative binomial (see decision note at the end of the script)
rel <- coef_table(nb, train)
rel_p <- coef_table(pois, train, dispersion = phi_pearson) |> select(Variable, Level, Relativity_Poisson = Relativity)
rel <- rel |> left_join(rel_p, by = c("Variable", "Level"))
write.csv(rel, file.path(P$tab, "03_frequency_relativities.csv"), row.names = FALSE)
d1 <- drop1(pois, test = "Chisq")
sig <- data.frame(Variable = rownames(d1)[-1], Df = d1$Df[-1], LR_chisq = d1$LRT[-1], p_value = d1$`Pr(>Chi)`[-1])
write.csv(sig, file.path(P$tab, "03_frequency_variable_significance.csv"), row.names = FALSE)
print(sig)

# ---- 6. Expected claim frequency per policy-year, ALL policies ------------
dat$freq_pois <- exp(predict_lp(coef(pois), dat))   # claims per policy-year
dat$freq_nb   <- exp(predict_lp(coef(nb), dat))
write.csv(dat |> select(IDpol, set, Exposure, freq_pois, freq_nb),
          file.path(P$clean, "pred_frequency.csv"), row.names = FALSE)
saveRDS(list(pois = list(coef = coef(pois), phi = phi_pearson), nb = list(coef = coef(nb), theta = theta, vcov = vcov(nb)),
             base_rate = base_rate, formula = f_freq), file.path(P$clean, "model_frequency.rds"))

# ---- 7. Graphs ----------------------------------------------------------------
# 7a. Relativity forest plot for the main variables
main <- rel |> filter(Variable %in% c("DrivAgeBand","BMBand","VehAgeBand","Area","VehGas","VehPowerF")) |>
  mutate(Lab = paste0(Variable, ": ", Level), Lab = factor(Lab, levels = rev(Lab)))
p <- ggplot(main, aes(Relativity, Lab, colour = Variable)) +
  geom_vline(xintercept = 1, linetype = 2, colour = "grey50") +
  geom_pointrange(aes(xmin = Lower95, xmax = Upper95), size = .35) + scale_x_log10(breaks = c(.5, .75, 1, 1.5, 2, 3, 4)) +
  labs(title = "Negative binomial frequency model: relativities (base level = 1.00)", x = "Relativity (log scale), 95% CI", y = NULL) +
  theme(legend.position = "none")
save_fig(p, "03_frequency_relativities.png", h = 8, w = 8.5)

# 7b. Actual vs fitted frequency on VALIDATION data, by key variable
ov <- bind_rows(lapply(c("DrivAgeBand", "BMBand", "VehAgeBand", "Area"), function(v)
  valid |> group_by(Level = as.character(.data[[v]])) |>
    summarise(Exposure = sum(Exposure), Actual = sum(ClaimNb_cap) / sum(Exposure),
              Poisson = sum(mu_pois) / sum(Exposure), .groups = "drop") |> mutate(Variable = v)))
lv_order <- unlist(lapply(c("DrivAgeBand", "BMBand", "VehAgeBand", "Area"), function(v) levels(dat[[v]])))
ov <- ov |> mutate(Level = factor(Level, levels = unique(c(levels(dat$DrivAgeBand), levels(dat$BMBand),
                                                          levels(dat$VehAgeBand), levels(dat$Area)))))
p <- ov |> pivot_longer(c(Actual, Poisson), names_to = "Series", values_to = "Freq") |>
  ggplot(aes(Level, Freq, colour = Series, group = Series)) + geom_line() + geom_point() +
  facet_wrap(~ Variable, scales = "free", nrow = 2) +
  scale_colour_manual(values = c(Actual = "black", Poisson = "#c53030")) + scale_y_continuous(labels = percent_format(accuracy = 1)) +
  labs(title = "Validation set: actual vs Poisson-GLM expected frequency", x = NULL, y = "Claims per policy-year")
save_fig(p, "03_frequency_actual_vs_fitted.png", w = 10, h = 6.5)

# ---- 8. Decision note -------------------------------------------------------------
# Poisson is rejected on distribution grounds (LR test; zero- and multi-claim counts; validation
# log-likelihood), so the NEGATIVE BINOMIAL GLM is the selected frequency model. Mean predictions
# of the two models are almost identical (correlation > 0.9999), so the choice barely moves prices;
# what it changes is the variance (Var = mu + mu^2/theta), hence standard errors and any
# risk margin built on the volatility of claim counts.
cat("\nCorrelation of Poisson and NB means:", cor(valid$mu_pois, valid$mu_nb), "\n")

# Exposure-proportionality note: the tested offset assumption FAILS (gamma ~ -0.38): short policies
# have a much higher annualised claim frequency than full-year policies. The offset model is retained
# as the pricing model because a pro-rata earned premium needs a pooled break-even rate per unit of
# exposure; but it OVERSTATES the frequency of full-year policies and understates very short ones
# (see 03_exposure_proportionality.csv), and part of the apparent overdispersion is this misfit.

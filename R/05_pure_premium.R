# =============================================================================
# 05_pure_premium.R -- Stage 5: expected loss cost
#   Pure premium per policy-year = frequency x severity x (1 + large-loss load)
# =============================================================================
source("R/00_setup.R")
dat <- readRDS(file.path(P$clean, "policy_level.rds"))
fm  <- readRDS(file.path(P$clean, "model_frequency.rds"))
sm  <- readRDS(file.path(P$clean, "model_severity.rds"))
LL  <- sm$ll_load

# ---- 1. Policy-level expected loss cost ---------------------------------------------------
# Frequency model: selected negative binomial GLM (claims per policy-year).
# Severity model:  Gamma GLM on claims capped at EUR 100k, times (1 + large-loss load).
# Independence of frequency and severity given the rating variables is ASSUMED (tested below).
dat <- dat |> mutate(
  freq        = exp(predict_lp(fm$nb$coef, dat)),                  # expected claims per policy-year
  sev_capped  = exp(predict_lp(sm$coef, dat, sm$vars)),            # expected capped claim cost
  sev_total   = sev_capped * (1 + LL),                              # incl. large-loss load
  pp_attr     = freq * sev_capped,                                  # attritional pure premium / year
  pp_large    = freq * sev_capped * LL,                             # large-loss component / year
  pp_total    = pp_attr + pp_large,                                 # TOTAL expected annual loss cost
  exp_claims  = freq * Exposure, exp_loss_capped = pp_attr * Exposure,
  exp_loss    = pp_total * Exposure)                                # expected loss over actual exposure
write.csv(dat |> select(IDpol, set, Exposure, freq, sev_capped, sev_total, pp_attr, pp_large, pp_total,
                        exp_claims, exp_loss_capped, exp_loss),
          file.path(P$clean, "pred_pure_premium.csv"), row.names = FALSE)

# ---- 2. Check the independence assumption --------------------------------------------------------
# If claim counts and severities were dependent, multiplying them would be biased.
ind <- dat |> filter(n_claims_sev > 0) |> mutate(avg = loss_capped / n_claims_sev,
         Count = ifelse(n_claims_sev >= 2, "2+ claims", "1 claim")) |>
  group_by(Count) |> summarise(Policies = n(), Mean_capped_severity = weighted.mean(avg, n_claims_sev), .groups = "drop")
write.csv(ind, file.path(P$tab, "05_independence_check.csv"), row.names = FALSE); print(ind)

# ---- 3. Portfolio-level summary --------------------------------------------------------------------
tot <- dat |> summarise(Exposure = sum(Exposure), Exp_claims = sum(exp_claims), Act_claims = sum(ClaimNb),
  Exp_loss_attritional = sum(exp_loss_capped), Exp_loss_total = sum(exp_loss),
  Act_loss_capped = sum(loss_capped), Act_loss_total = sum(loss_total)) |>
  mutate(Avg_pure_premium_total = Exp_loss_total / Exposure, Avg_pure_premium_attritional = Exp_loss_attritional / Exposure,
         Large_loss_load = LL)
write.csv(tot, file.path(P$tab, "05_portfolio_summary.csv"), row.names = FALSE); print(t(tot))

# ---- 4. Risk-group tables -----------------------------------------------------------------------------
grp_sum <- function(d, ...) d |> group_by(...) |>
  summarise(Policies = n(), Exposure = sum(Exposure), Claims = sum(ClaimNb),
            Exp_frequency = sum(exp_claims) / sum(Exposure), Obs_frequency = sum(ClaimNb) / sum(Exposure),
            Exp_severity = sum(exp_loss) / sum(exp_claims),
            Obs_severity_capped = sum(loss_capped) / sum(n_claims_sev),
            Exp_pure_premium = sum(exp_loss) / sum(Exposure),
            Obs_pure_premium_capped = sum(loss_capped) / sum(Exposure),
            Exp_pure_premium_capped = sum(exp_loss_capped) / sum(Exposure), .groups = "drop")
# (a) driver age x vehicle age: the headline deliverable
t_dv <- grp_sum(dat, DrivAgeBand, VehAgeBand) |> mutate(Credible = Claims >= 100)
write.csv(t_dv, file.path(P$tab, "05_loss_cost_driver_by_vehicle_age.csv"), row.names = FALSE)
# (b) one-way tables
one <- bind_rows(lapply(c("DrivAgeBand","VehAgeBand","BMBand","VehPowerF","VehGas","VehBrand","Area","Region"),
  function(v) grp_sum(dat, Level = as.character(dat[[v]])) |> mutate(Variable = v) |> relocate(Variable)))
write.csv(one, file.path(P$tab, "05_loss_cost_one_way.csv"), row.names = FALSE)
# (c) driver age x bonus-malus
t_db <- grp_sum(dat, DrivAgeBand, BMBand) |> mutate(Credible = Claims >= 100)
write.csv(t_db, file.path(P$tab, "05_loss_cost_driver_by_bonusmalus.csv"), row.names = FALSE)

# ---- 5. Example policyholders: answers to the three project questions --------------------------
mk <- function(name, DrivAge, VehAge, BonusMalus, VehPower, VehBrand, VehGas, Area, Region) {
  data.frame(Profile = name, DrivAge = DrivAge, VehAge = VehAge, BonusMalus = BonusMalus, VehPower = VehPower, Exposure = 1,
    DrivAgeBand = factor(as.character(band_driv_age(DrivAge)), levels(dat$DrivAgeBand)),
    VehAgeBand = factor(as.character(band_veh_age(VehAge)), levels(dat$VehAgeBand)),
    BMBand = factor(as.character(band_bm(BonusMalus)), levels(dat$BMBand)),
    VehPowerF = factor(as.character(band_veh_pow(VehPower)), levels(dat$VehPowerF)),
    VehBrand = factor(VehBrand, levels(dat$VehBrand)), VehGas = factor(VehGas, levels(dat$VehGas)),
    Area = factor(Area, levels(dat$Area)), Region = factor(Region, levels(dat$Region)))
}
prof <- bind_rows(
  mk("A. Young driver, high malus, Paris region", 20, 4, 105, 7, "B12", "Diesel", "E", "Ile-de-France"),
  mk("B. Young driver, bonus, rural",             23, 8, 60, 5, "B1", "Regular", "B", "Bretagne"),
  mk("C. Mid-age driver, max bonus",              45, 7, 50, 6, "B12", "Regular", "C", "Centre"),
  mk("D. Mid-age driver, malus, urban",           45, 7, 95, 6, "B12", "Diesel", "E", "Provence-Alpes-Cotes-D'Azur"),
  mk("E. Senior driver, max bonus, older car",    72, 13, 50, 5, "B1", "Regular", "B", "Bretagne"),
  mk("F. Family diesel, mid-age, mild malus",     38, 3, 70, 8, "B2", "Diesel", "D", "Rhone-Alpes"))
vars_s <- sm$vars
lp_f <- predict_lp(fm$nb$coef, prof); lp_s <- predict_lp(sm$coef, prof, vars_s)
prof$Exp_claims_per_year <- exp(lp_f)
prof$Exp_severity_capped <- exp(lp_s); prof$Exp_severity_incl_load <- exp(lp_s) * (1 + LL)
prof$Pure_premium <- prof$Exp_claims_per_year * prof$Exp_severity_incl_load
th <- fm$nb$theta   # NB claim-count distribution for one policy-year
prof$P_no_claim <- dnbinom(0, size = th, mu = prof$Exp_claims_per_year)
prof$P_one_claim <- dnbinom(1, size = th, mu = prof$Exp_claims_per_year)
prof$P_two_plus  <- 1 - prof$P_no_claim - prof$P_one_claim
# parameter uncertainty only (coefficients + large-loss load); excludes process risk
set.seed(SEED); B <- 3000
bf <- mvrnorm(B, fm$nb$coef, fm$nb$vcov); colnames(bf) <- names(fm$nb$coef)
bs <- mvrnorm(B, sm$coef, sm$vcov); colnames(bs) <- names(sm$coef)
mmf <- model.matrix(reformulate(RATING_VARS), prof); mms <- model.matrix(reformulate(vars_s), prof)
ldr <- sample(sm$ll_boot, B, replace = TRUE)
stopifnot(all(colnames(mmf) %in% colnames(bf)), ncol(mmf) == length(fm$nb$coef))
sim <- exp(mmf %*% t(bf[, colnames(mmf)])) * exp(mms %*% t(bs[, colnames(mms)])) * rep(1 + ldr, each = nrow(prof))
prof$PP_lo90 <- apply(sim, 1, quantile, .05); prof$PP_hi90 <- apply(sim, 1, quantile, .95)
write.csv(prof, file.path(P$tab, "05_example_profiles.csv"), row.names = FALSE)
print(prof |> select(Profile, Exp_claims_per_year, Exp_severity_incl_load, Pure_premium, PP_lo90, PP_hi90, P_no_claim), digits = 3)

# ---- 6. Graphs --------------------------------------------------------------------------------------------
p <- ggplot(t_db |> mutate(Pp = ifelse(Credible, Exp_pure_premium, NA)), aes(BMBand, DrivAgeBand, fill = Pp)) +
  geom_tile(colour = "white") + geom_text(aes(label = ifelse(is.na(Pp), "", round(Pp))), size = 3) +
  scale_fill_gradient(low = "#f0fff4", high = "#c53030", na.value = "grey92", name = "EUR / year") +
  labs(title = "Expected annual loss cost (pure premium) by driver age and bonus-malus",
       subtitle = "EUR per policy-year, incl. large-loss load. Grey = fewer than 100 claims in the cell", x = "Bonus-malus band", y = "Driver age band")
save_fig(p, "05_pure_premium_heatmap.png", w = 9, h = 5)

p <- ggplot(dat |> filter(set == "test"), aes(pp_total)) + geom_histogram(bins = 60, fill = "#2b6cb0", alpha = .85) +
  scale_x_log10(labels = comma) + geom_vline(xintercept = tot$Avg_pure_premium_total, linetype = 2) +
  labs(title = "Distribution of model pure premiums (test-set policies)", subtitle = "Dashed line = portfolio average",
       x = "Expected annual loss cost, EUR (log scale)", y = "Policies")
save_fig(p, "05_pure_premium_distribution.png", w = 8, h = 4.2)

pr <- prof |> mutate(Profile = factor(Profile, levels = rev(Profile)))
p <- ggplot(pr, aes(Pure_premium, Profile)) + geom_col(fill = "#2b6cb0", alpha = .85, width = .6) +
  geom_errorbarh(aes(xmin = PP_lo90, xmax = PP_hi90), height = .25) +
  geom_text(aes(label = paste0("EUR ", round(Pure_premium))), hjust = -.2, nudge_x = 5, size = 3.2) +
  scale_x_continuous(expand = expansion(mult = c(0, .25))) +
  labs(title = "Expected annual claim cost for example policyholders", subtitle = "Bars = point estimate; whiskers = 90% parameter-uncertainty interval",
       x = "EUR per policy-year", y = NULL)
save_fig(p, "05_example_profiles.png", w = 9, h = 4.4)

# =============================================================================
# 00_setup.R  --  shared configuration and helper functions
# Auto Insurance Pricing: frequency / severity GLMs on freMTPL2 (French MTPL)
# =============================================================================
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(ggplot2); library(scales); library(MASS)
})
select <- dplyr::select   # MASS masks dplyr::select

# ---- Project paths (run scripts from the project root) ----------------------
P <- list(raw = "data/raw", clean = "data/clean", tab = "output/tables",
          fig = "output/figures", rep = "reports")
for (d in unlist(P)) dir.create(d, showWarnings = FALSE, recursive = TRUE)

# ---- Modelling conventions (documented in the report) -----------------------
SEED        <- 2026
LARGE_CAP   <- 100000   # per-claim cap (EUR) for the attritional severity model
CLAIMNB_CAP <- 4        # cap on claim counts for frequency modelling
EXPO_CAP    <- 1        # annual policies: exposure > 1 year is treated as data error
SPLIT       <- c(train = 0.6, valid = 0.2, test = 0.2)

# ---- Rating-variable banding (fixed a priori from actuarial judgement, ------
# ---- NOT fitted to the data, so there is no leakage across the split) -------
band_driv_age <- function(x) cut(x, c(17, 20, 25, 30, 40, 50, 60, 70, Inf),
  labels = c("18-20","21-25","26-30","31-40","41-50","51-60","61-70","71+"))
band_veh_age  <- function(x) cut(x, c(-1, 0, 2, 5, 10, 15, Inf),
  labels = c("0","1-2","3-5","6-10","11-15","16+"))
band_bm       <- function(x) cut(x, c(0, 50, 59, 69, 79, 99, 109, Inf),
  labels = c("50 (max bonus)","51-59","60-69","70-79","80-99","100-109","110+"))
band_veh_pow  <- function(x) factor(pmin(x, 9), levels = 4:9,
  labels = c("4","5","6","7","8","9+"))

# ---- Deviance / loss functions ----------------------------------------------
poisson_dev <- function(y, mu, w = 1) {
  d <- 2 * (ifelse(y > 0, y * log(y / mu), 0) - (y - mu)); sum(w * d)
}
gamma_dev <- function(y, mu, w = 1) sum(w * 2 * (-log(y / mu) + (y - mu) / mu))
tweedie_dev <- function(y, mu, p, w = 1) {            # 1 < p < 2, y >= 0
  d <- 2 * (ifelse(y > 0, y^(2 - p) / ((1 - p) * (2 - p)), 0) -
            y * mu^(1 - p) / (1 - p) + mu^(2 - p) / (2 - p))
  sum(w * d)
}

# ---- Exposure-weighted Gini (ordered Lorenz) ---------------------------------
# Policies are sorted by predicted pure premium (low -> high); the curve compares
# cumulative exposure with cumulative actual loss. 0 = no lift; higher = better.
gini_lorenz <- function(actual_loss, pred_rate, expo) {
  o <- order(pred_rate); x <- cumsum(expo[o]) / sum(expo)
  y <- cumsum(actual_loss[o]) / sum(actual_loss)
  x <- c(0, x); y <- c(0, y)
  1 - 2 * sum(diff(x) * (head(y, -1) + tail(y, -1)) / 2)
}

# ---- Exposure-balanced deciles, actual vs expected ---------------------------
decile_table <- function(df, pred_col, actual_col = "loss_capped", n = 10) {
  df <- df[order(df[[pred_col]] / df$Exposure), ]
  df$grp <- cut(cumsum(df$Exposure) / sum(df$Exposure),
                breaks = seq(0, 1, length.out = n + 1), labels = 1:n,
                include.lowest = TRUE)
  df |> group_by(Decile = grp) |>
    summarise(Policies = n(), Exposure = sum(Exposure),
              Claims = sum(n_claims_sev), Actual = sum(.data[[actual_col]]),
              Expected = sum(.data[[pred_col]]), .groups = "drop") |>
    mutate(Actual_PP = Actual / Exposure, Expected_PP = Expected / Exposure,
           AE = Actual / Expected)
}

save_fig <- function(p, name, w = 9, h = 5.2)
  ggsave(file.path(P$fig, name), p, width = w, height = h, dpi = 150, bg = "white")

theme_set(theme_minimal(base_size = 11) +
          theme(plot.title = element_text(face = "bold"),
                panel.grid.minor = element_blank()))

# ---- Rating variables used by the GLMs --------------------------------------
RATING_VARS <- c("DrivAgeBand","VehAgeBand","BMBand","VehPowerF","VehGas",
                 "VehBrand","Area","Region")

# Light-weight prediction from stored coefficients (full glm objects on ~400k rows
# are hundreds of MB, so scripts store only coefficients and score with this).
predict_lp <- function(coefs, newdata, vars = RATING_VARS) {
  mm <- model.matrix(reformulate(vars), newdata)
  b  <- coefs[colnames(mm)]; b[is.na(b)] <- 0
  drop(mm %*% b)
}

# Tidy coefficient table with relativities (exp(coef)); base level = 1.000
coef_table <- function(fit, data, vars = RATING_VARS, dispersion = NULL) {
  sm <- if (is.null(dispersion)) summary(fit) else summary(fit, dispersion = dispersion)
  cf <- as.data.frame(sm$coefficients); cf$Term <- rownames(cf)
  names(cf)[1:4] <- c("Coef", "SE", "z", "p")
  rows <- lapply(vars, function(v) {
    lv <- levels(data[[v]])
    data.frame(Variable = v, Level = lv, Term = paste0(v, lv))
  }) |> bind_rows()
  out <- rows |> left_join(cf, by = "Term") |>
    mutate(Is_base = is.na(SE), Coef = ifelse(is.na(Coef), 0, Coef), SE = ifelse(Is_base, 0, SE),
           Relativity = exp(Coef),
           Lower95 = exp(Coef - 1.96 * SE), Upper95 = exp(Coef + 1.96 * SE))
  ex <- bind_rows(lapply(vars, function(v)
    data |> group_by(Level = as.character(.data[[v]])) |>
      summarise(Train_exposure = sum(Exposure), Train_claims = sum(n_claims_sev), .groups = "drop") |>
      mutate(Variable = v)))
  out |> left_join(ex, by = c("Variable", "Level"))
}

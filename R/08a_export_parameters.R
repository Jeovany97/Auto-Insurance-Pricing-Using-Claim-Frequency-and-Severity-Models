# Export model parameters for the Excel rating calculator / dashboard
source("R/00_setup.R")
fm <- readRDS(file.path(P$clean, "model_frequency.rds")); sm <- readRDS(file.path(P$clean, "model_severity.rds"))
par <- data.frame(
  Parameter = c("freq_intercept", "freq_theta", "sev_intercept", "large_loss_load", "large_loss_load_lo95",
                "large_loss_load_hi95", "sev_cap", "severity_variables"),
  Value = c(fm$nb$coef[["(Intercept)"]], fm$nb$theta, sm$coef[["(Intercept)"]], sm$ll_load,
            quantile(sm$ll_boot, .025), quantile(sm$ll_boot, .975), LARGE_CAP, paste(sm$vars, collapse = ";")))
write.csv(par, file.path(P$tab, "08_model_parameters.csv"), row.names = FALSE)
print(par)

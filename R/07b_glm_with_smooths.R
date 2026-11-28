# =============================================================================
# 07b_glm_with_smooths.R -- Can a better-specified GLM close the gap to the GBM?
# NOTE: exploratory and POST-HOC (run after seeing the test-set GBM result). The headline
# comparison is therefore the VALIDATION set; test numbers are shown for completeness.
# =============================================================================
source("R/00_setup.R"); library(splines)
dat <- readRDS(file.path(P$clean, "policy_level.rds"))
gp  <- readRDS(file.path(P$clean, "model_gbm_settings.rds"))
adv <- read.csv(file.path(P$clean, "pred_advanced_test.csv")) |> mutate(IDpol = as.character(IDpol))
fm  <- readRDS(file.path(P$clean, "model_frequency.rds"))
keep <- c("IDpol","set","ClaimNb_cap","Exposure","DrivAge","VehAge","BonusMalus","Density","VehPowerF","VehBrand","VehGas","Region",
          "DrivAgeBand","VehAgeBand","BMBand","Area")
d <- dat[, keep]; d$BM <- pmin(d$BonusMalus, 150); d$VA <- pmin(d$VehAge, 25); d$LD <- log(d$Density)
train <- d[d$set == "train", ]; valid <- d[d$set == "valid", ]; te <- d[d$set == "test", ]
f_s <- ClaimNb_cap ~ ns(DrivAge, 6) + ns(BM, 6) + ns(VA, 4) + ns(LD, 3) + VehPowerF + VehBrand + VehGas + Region + offset(log(Exposure))
sm <- glm(f_s, poisson, data = train)
f_i <- update(f_s, . ~ . + DrivAgeBand:BMBand)           # plus the most plausible interaction
sm2 <- glm(f_i, poisson, data = train)
# banded GLM refit as Poisson on the same columns for a like-for-like comparison
f_b <- reformulate(c(RATING_VARS, "offset(log(Exposure))"), "ClaimNb_cap")
bm <- glm(f_b, poisson, data = dat[dat$set == "train", c(RATING_VARS, "ClaimNb_cap", "Exposure")])
ev <- function(d, mu) c(dev = poisson_dev(d$ClaimNb_cap, mu), gini = gini_lorenz(d$ClaimNb_cap, mu / d$Exposure, d$Exposure))
# GBM validation predictions need re-fitting; reuse the saved test predictions for the test column only
res <- rbind(
 data.frame(Model = "Banded GLM (selected structure)", Set = "validation", t(ev(valid, predict(bm, dat[dat$set == "valid", ], type = "response")))),
 data.frame(Model = "GLM with splines", Set = "validation", t(ev(valid, predict(sm, valid, type = "response")))),
 data.frame(Model = "GLM with splines + age x BM interaction", Set = "validation", t(ev(valid, predict(sm2, valid, type = "response")))),
 data.frame(Model = "Banded GLM (selected structure)", Set = "test", t(ev(te, predict(bm, dat[dat$set == "test", ], type = "response")))),
 data.frame(Model = "GLM with splines", Set = "test", t(ev(te, predict(sm, te, type = "response")))),
 data.frame(Model = "GLM with splines + age x BM interaction", Set = "test", t(ev(te, predict(sm2, te, type = "response")))))
tt <- te |> left_join(adv[, c("IDpol", "mu_gbm")], by = "IDpol")
res <- rbind(res, data.frame(Model = "Gradient boosting", Set = "test", t(ev(tt, tt$mu_gbm))))
base <- c(validation = poisson_dev(valid$ClaimNb_cap, sum(train$ClaimNb_cap) / sum(train$Exposure) * valid$Exposure),
          test = poisson_dev(te$ClaimNb_cap, sum(train$ClaimNb_cap) / sum(train$Exposure) * te$Exposure))
res$Improvement_vs_constant_pct <- 100 * (1 - res$dev / base[res$Set])
res$Parameters <- c(length(coef(bm)), length(coef(sm)), length(coef(sm2)), length(coef(bm)), length(coef(sm)), length(coef(sm2)), NA)
write.csv(res, file.path(P$tab, "07b_glm_smooths_vs_gbm.csv"), row.names = FALSE); print(res, digits = 4)

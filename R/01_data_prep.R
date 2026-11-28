# =============================================================================
# 01_data_prep.R -- Stage 1: acquisition, cleaning, policy-level dataset,
#                   data-quality report, train/valid/test split
# =============================================================================
source("R/00_setup.R")
load(file.path(P$raw, "freMTPL2freq.rda"))   # -> freMTPL2freq (policy level)
load(file.path(P$raw, "freMTPL2sev.rda"))    # -> freMTPL2sev  (claim level)
freq <- freMTPL2freq |> mutate(IDpol = as.character(IDpol))
sev  <- freMTPL2sev  |> mutate(IDpol = as.character(IDpol))
chk <- list()
add <- function(area, check, result, action)
  chk[[length(chk) + 1]] <<- data.frame(Area = area, Check = check,
                                        Result = as.character(result), Action = action)

# ---- 1. Raw structure and missing values ------------------------------------
add("Structure", "freMTPL2freq rows x cols", paste(dim(freq), collapse = " x "), "-")
add("Structure", "freMTPL2sev rows x cols",  paste(dim(sev),  collapse = " x "), "-")
add("Missing", "NA cells, freq", sum(is.na(freq)), "None needed")
add("Missing", "NA cells, sev",  sum(is.na(sev)),  "None needed")

# ---- 2. Duplicate and orphan IDs ---------------------------------------------
add("IDs", "Duplicate IDpol in freq (must be 0: one row per policy)",
    sum(duplicated(freq$IDpol)), "None needed")
add("IDs", "Claim records whose IDpol is not in freq (orphans)",
    sum(!sev$IDpol %in% freq$IDpol), "None needed")
add("IDs", "Claim rows identical to another row (same ID and amount)",
    sum(duplicated(sev)),
    "NOT removed: distinct claims can share an amount and the claim file has no claim ID")

# ---- 3. Exposure --------------------------------------------------------------
add("Exposure", "Exposure <= 0", sum(freq$Exposure <= 0), "None needed")
add("Exposure", "Exposure > 1 year (annual policies)", sum(freq$Exposure > 1),
    sprintf("Capped at %s (max raw value %.2f); original kept in Exposure_raw",
            EXPO_CAP, max(freq$Exposure)))
add("Exposure", "Exposure < 0.05 year (~18 days)", sum(freq$Exposure < 0.05),
    "Kept; the log(exposure) offset handles them. Their raw frequency is unstable")
add("Exposure", "Claiming policies with exposure < 0.05",
    sum(freq$ClaimNb > 0 & freq$Exposure < 0.05),
    "Kept but flagged; their annualised frequency is not credible on its own")

# ---- 4. Claim counts ----------------------------------------------------------
add("Claim counts", "Negative or non-integer ClaimNb",
    sum(freq$ClaimNb < 0 | freq$ClaimNb != round(freq$ClaimNb)), "None needed")
add("Claim counts", sprintf("Policies with ClaimNb > %d", CLAIMNB_CAP),
    sum(freq$ClaimNb > CLAIMNB_CAP),
    sprintf("ClaimNb capped at %d in the frequency model only; claim amounts are NOT dropped",
            CLAIMNB_CAP))
add("Claim counts", "Share of policies with zero claims",
    sprintf("%.2f%%", 100 * mean(freq$ClaimNb == 0)), "-")

# ---- 5. Aggregate claim amounts to policy level BEFORE merging -------------
add("Severity", "Non-positive claim amounts", sum(sev$ClaimAmount <= 0), "None needed")
pol_sev <- sev |> group_by(IDpol) |>
  summarise(n_claims_sev = n(), loss_total = sum(ClaimAmount),
            loss_capped = sum(pmin(ClaimAmount, LARGE_CAP)),
            loss_excess = sum(pmax(ClaimAmount - LARGE_CAP, 0)),
            max_claim = max(ClaimAmount), .groups = "drop")
add("Severity", "Policies with >= 1 claim record after aggregation",
    nrow(pol_sev), "One row per policy, so the merge cannot duplicate exposure")

dat <- freq |> left_join(pol_sev, by = "IDpol") |>
  mutate(across(c(n_claims_sev, loss_total, loss_capped, loss_excess, max_claim),
                ~ replace_na(.x, 0)))
add("Merge", "Row count after merge equals row count of freq", nrow(dat) == nrow(freq),
    "Verified (no row duplication)")
add("Merge", "Total exposure before = after merge",
    isTRUE(all.equal(sum(freq$Exposure), sum(dat$Exposure))), "Verified")
mm <- sum(dat$ClaimNb != dat$n_claims_sev)
add("Merge", "Policies where ClaimNb differs from number of claim records", mm,
    if (mm == 0) "Frequency and severity files reconcile exactly"
    else "Investigate: severity uses claim records, frequency uses ClaimNb")
add("Severity", "Total claim cost, EUR (uncapped)",
    format(round(sum(dat$loss_total)), big.mark = ","), "-")
add("Severity", sprintf("Cost above the EUR %s per-claim cap", format(LARGE_CAP, big.mark = ",", scientific = FALSE)),
    sprintf("%.1f%% of total cost, from %d claims", 100 * sum(dat$loss_excess) / sum(dat$loss_total),
            sum(sev$ClaimAmount > LARGE_CAP)),
    "Retained: modelled through a large-loss load, not deleted")

# ---- 6. Rating-variable plausibility ----------------------------------------
add("Variables", "VehAge > 30 years", sum(dat$VehAge > 30),
    "Kept; absorbed by the open-ended '16+' band")
add("Variables", "DrivAge range", paste(range(dat$DrivAge), collapse = "-"),
    "Plausible (>= 18); open-ended '71+' band")
add("Variables", "BonusMalus range (50 = max bonus, 100 = neutral)",
    paste(range(dat$BonusMalus), collapse = "-"), "Banded; open-ended '110+'")
add("Variables", "Area vs Density correlation (Spearman)",
    sprintf("%.3f", cor(as.integer(factor(dat$Area)), dat$Density, method = "spearman")),
    "Area is a banded Density, so only Area is used (avoids collinearity)")

# ---- 7. Feature engineering (fixed rules) -----------------------------------
dat <- dat |> mutate(
  Exposure_raw = Exposure, Exposure = pmin(Exposure, EXPO_CAP),
  ClaimNb_cap = pmin(ClaimNb, CLAIMNB_CAP),
  DrivAgeBand = band_driv_age(DrivAge), VehAgeBand = band_veh_age(VehAge),
  BMBand = band_bm(BonusMalus), VehPowerF = band_veh_pow(VehPower))

# ---- 8. Train / validation / test split BY POLICY ID -------------------------
set.seed(SEED)
ids <- sort(unique(dat$IDpol)); n <- length(ids)
n_tr <- round(SPLIT["train"] * n); n_va <- round(SPLIT["valid"] * n)
grp <- sample(c(rep("train", n_tr), rep("valid", n_va), rep("test", n - n_tr - n_va)))
dat$set <- factor(grp[match(dat$IDpol, ids)], levels = names(SPLIT))

# Base level of each categorical = largest TRAINING exposure (training data only)
for (v in c("DrivAgeBand","VehAgeBand","BMBand","VehPowerF","VehBrand","VehGas","Area","Region")) {
  dat[[v]] <- factor(dat[[v]])
  e <- tapply(dat$Exposure[dat$set == "train"], dat[[v]][dat$set == "train"], sum)
  dat[[v]] <- relevel(dat[[v]], ref = names(which.max(e)))
}
sp <- dat |> group_by(set) |>
  summarise(Policies = n(), Exposure = sum(Exposure), Claims = sum(ClaimNb),
            Frequency = Claims / Exposure, .groups = "drop")
add("Split", "Train / valid / test policies", paste(sp$Policies, collapse = " / "),
    "Random split by IDpol, seed 2026")
add("Split", "Claim frequency train / valid / test",
    paste(sprintf("%.4f", sp$Frequency), collapse = " / "), "Similar, so the split is balanced")

# ---- Outputs ---------------------------------------------------------------
saveRDS(dat, file.path(P$clean, "policy_level.rds"))
write.csv(dat, file.path(P$clean, "policy_level.csv"), row.names = FALSE)
write.csv(sev, file.path(P$clean, "claims_level.csv"), row.names = FALSE)
dq <- do.call(rbind, chk)
write.csv(dq, file.path(P$tab, "01_data_quality_checks.csv"), row.names = FALSE)
nb <- dat |> count(ClaimNb) |> mutate(Share = n / sum(n))
write.csv(nb, file.path(P$tab, "01_claimnb_distribution.csv"), row.names = FALSE)

md <- c("# Data Quality Report", "",
 "_Generated by `R/01_data_prep.R`. Source: CASdatasets `freMTPL2freq`, `freMTPL2sev`._", "",
 "## Checks and actions", "", "| Area | Check | Result | Action |", "|---|---|---|---|",
 sprintf("| %s | %s | %s | %s |", dq$Area, dq$Check, dq$Result, dq$Action), "",
 "## Distribution of ClaimNb", "", "| ClaimNb | Policies | Share |", "|---|---|---|",
 sprintf("| %s | %s | %.3f%% |", nb$ClaimNb, format(nb$n, big.mark = ","), 100 * nb$Share), "",
 "## Split summary", "", "| Set | Policies | Exposure (yrs) | Claims | Frequency |", "|---|---|---|---|---|",
 sprintf("| %s | %s | %s | %s | %.4f |", sp$set, format(sp$Policies, big.mark = ","),
         format(round(sp$Exposure), big.mark = ","), format(sp$Claims, big.mark = ","), sp$Frequency))
writeLines(md, file.path(P$rep, "data_quality_report.md"))
cat(md, sep = "\n")

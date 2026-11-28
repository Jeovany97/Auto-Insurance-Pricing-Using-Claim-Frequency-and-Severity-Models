# Auto-Insurance-Pricing-Using-Claim-Frequency-and-Severity-Models

An property & casualty pricing project on French motor third party liability data
(`freMTPL2freq`, `freMTPL2sev` from the CASdatasets repository). It answers three questions:

1. How many claims should we expect from a policyholder?  (frequency: negative binomial GLM with exposure offset)
2. How expensive will those claims be?  (severity: Gamma GLM on capped claims + explicit large loss load)
3. What should the insurer expect to spend per policy year?  (pure premium = frequency x severity x (1 + load))

**Start with `reports/actuarial_report.html`** (the written report), then open `excel/auto_pricing_dashboard.xlsx`.

## Results at a glance (held out test set, 135,598 policies)

| | Result |
|---|---|
| Portfolio | 677,991 policies, 358,343 policy years, 26,444 claims; frequency 7.4%, expected pure premium about EUR 170 per policy year |
| Frequency model | 4.9% Poisson deviance reduction vs a flat rate (95% bootstrap interval 4.4-5.4%); Gini 0.30 |
| Severity model | 0.3% improvement (interval -1.2 to +1.9%): **statistically indistinguishable from a constant severity** |
| Pure premium | Gini 0.34 (interval 0.28-0.39); riskiest decile costs 6.5x the least risky, as predicted |
| Large claims | 41 claims above EUR 100k are 0.16% of claims but 17.7% of cost; load = 0.25 (bootstrap interval 0.09-0.52) |
| Gradient boosting (frequency) | 5.9% vs 4.9% deviance reduction; Gini +0.022 (interval 0.016-0.027); about 40% of the gap can be recovered by adding an age x bonus malus interaction to the GLM |

Findings that a reviewer should know about (all documented in the report):

* The `log(exposure)` offset assumption **fails** (coefficient -0.38 on log exposure): short policies have much higher annualized frequency. The offset model is kept as a pooled earned premium rate but overstates full year frequency.
* Poisson dispersion of 1.71 is largely produced by very short policies; excluding policies under 0.25 years it is 1.09.
* Severity differences across rating variables do not survive out of sample testing; variables were chosen by cross validated deviance, not by p values.
* The large loss load was 0.28 / 0.17 / 0.08 in the train / validation / test sets, so total loss A/E on the test set (0.90) is driven by the large claim layer.

## Project layout

```
R/00_setup.R                shared settings, banding rules, deviance and Gini functions
R/01_data_prep.R            Stage 1: cleaning, aggregation BEFORE merge, data quality report, split
R/02_eda.Rmd                Stage 2: exploratory notebook with actuarial metrics (training set only)
R/03_frequency.R            Stage 3: Poisson GLM, overdispersion tests, negative binomial, exposure test
R/04_severity.R             Stage 4: Gamma GLM, tail analysis, CV variable selection, large loss load
R/05_pure_premium.R         Stage 5: expected loss cost, group tables, example policyholders
R/06_validation.R           Stage 6: test set performance, calibration, bootstrap intervals
R/07_advanced_models.R      Stage 7: Tweedie GLM and gradient boosting, business implications
R/07b_glm_with_smooths.R    Stage 7 follow up (post hoc): can a better GLM close the GBM gap?
R/08a_export_parameters.R   exports model parameters for the Excel calculator
R/09_report.Rmd             Stage 8: actuarial report (every number is read from output/tables)
excel/build_dashboard.py    Stage 8: builds the Excel dashboard (live formulas, native charts)
sql/01_policy_level_aggregation.sql   the aggregate then merge step in SQL (verified against the R output)
reports/                    data_quality_report.md, 02_eda_notebook.html, actuarial_report.html
output/tables, output/figures        all result tables and charts
data/raw                    the two source datasets (.rda)
data/clean                  policy level dataset and model predictions
run_all.sh                  runs everything in order (about 15 minutes, about 3 GB RAM)
```

## Key design decisions

* **Aggregate claims to policy level before merging**, then verify row count and total exposure are unchanged.
* **Split by policy ID (60/20/20).** Banding rules are fixed in advance; base levels come from training exposure; validation is for model selection and tuning; the test set is scored once.
* **Cap, do not delete, large claims.** Claims are capped at EUR 100,000 for the Gamma GLM; the excess comes back through a single multiplicative large loss load with a bootstrap interval.
* **Honest uncertainty.** Bootstrap intervals on all headline test metrics; credibility flags (fewer than 100 claims) on segment tables; parameter uncertainty intervals on example premiums.

## What the project does not show

Pure premium is not a price (no expenses, profit, reinsurance, trend or development). Relativities are associations in one unidentified portfolio and period. Bonus malus partly reflects past claims. See Sections 8 and 9 of the report for the full list, including French market context and restrictions on rating factors.

## Reproducing

```
bash run_all.sh
```

R packages: dplyr, tidyr, ggplot2, scales, MASS, gbm, statmod, patchwork, knitr, rmarkdown. Python: pandas, openpyxl. Seed 2026.

## Note on data files in this package

To keep the download small, the large regenerable files (`policy_level.csv`, `pred_frequency.csv`, `pred_severity.csv`,
`pred_pure_premium.csv`, about 280 MB) are not included; `bash run_all.sh` recreates them. The per policy expected loss
costs are included as `data/clean/pred_pure_premium.csv.gz`. A clean room run of the full pipeline reproduced all 44
result tables exactly (seed 2026).

#!/usr/bin/env bash
# Runs the whole project from the project root. Needs: R (>= 4.1) with dplyr, tidyr, ggplot2, scales, MASS,
# gbm, statmod, patchwork, knitr, rmarkdown; Python 3 with pandas + openpyxl for the Excel dashboard.
# Takes roughly 15 minutes (the gradient-boosting step dominates). Memory: about 3 GB.
set -euo pipefail
Rscript R/01_data_prep.R
Rscript -e 'rmarkdown::render("R/02_eda.Rmd", output_dir="reports", output_file="02_eda_notebook.html", knit_root_dir=getwd(), quiet=TRUE)'
Rscript R/03_frequency.R
Rscript R/04_severity.R
Rscript R/05_pure_premium.R
Rscript R/06_validation.R
Rscript R/07_advanced_models.R
Rscript R/07b_glm_with_smooths.R
Rscript R/08a_export_parameters.R
python3 excel/build_dashboard.py
Rscript -e 'rmarkdown::render("R/09_report.Rmd", output_dir="reports", output_file="actuarial_report.html", knit_root_dir=getwd(), quiet=TRUE)'
echo "Done. See reports/ and excel/"

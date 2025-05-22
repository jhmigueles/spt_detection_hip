# ==============================================================================
# Script: install_packages.R
# Author: Jairo H. Migueles
# Date: 2025-05-05
#
# Purpose:
#   Install all required R packages for running the SPT detection and optimization
#   workflows, including a specific development branch of GGIR.
#
# This script ensures a reproducible package environment for:
# - SPT detection using GGIR.
# - Bayesian optimization.
# - Cross-validation and tuning.
#
# Usage:
#   source("install_packages.R")
# ==============================================================================




# ---- Check R version ----
if (getRversion() < "4.0.0") {
  stop("This project requires R version 4.0.0 or higher.")
}




# ---- Install GGIR from specific development branch ----
if (!requireNamespace("remotes", quietly = TRUE)) {
  install.packages("remotes")
}

remotes::install_github("wadpac/GGIR@issue1295_more_control_for_haspt_editsJairo")



# ---- Install missing CRAN packages ----

required_packages = c(
  "mlr3",
  "mlr3tuning",
  "paradox",
  "data.table",
  "ParBayesianOptimization",
  "foreign",
  "ggplot2",
  "dplyr",
  "tidyr",
  "openxlsx",
  "stringr"
)

installed = rownames(installed.packages())
for (pkg in required_packages) {
  if (!(pkg %in% installed)) {
    install.packages(pkg)
  }
}

message("✅ All required packages are now installed.")

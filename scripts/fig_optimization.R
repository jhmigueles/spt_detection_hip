# ==============================================================================
# Script: generate_optimization_figures.R
# Author: Jairo H. Migueles
# Date: 2025-05-21
#
# Purpose:
#   Generate and save diagnostic plots showing the optimization results
#   for HDCZA and HorAngle SPT detection algorithms.
#
#   This script loads final optimization results (generated in 
#   "scripts/nested_bayesian_optimization.R") and applies the shared 
#   plotting function `plot_optimization_results()` to generate two figures.
#
# Usage:
#   source("scripts/generate_optimization_figures.R")
# ==============================================================================


# ---- Load Plotting Function and Results ----
plot_optimization_results = NULL
final_opt_HDCZA = final_best_params_HDCZA = final_opt_HorAngle = final_best_params_HorAngle = NULL
source("scripts/functions/plot_optimization_results.R")
load("results/optimization_results.RData")

# ---- Plot for HDCZA Algorithm ----
png("results/figures/fig1_optimizationHDCZA.png", width = 8, height = 10, units = "in", res = 300)
plot_optimization_results(opt_result = final_opt_HDCZA,
                          best_params = final_best_params_HDCZA,
                          algorithm_name = "HDCZA",
                          colors = c("lightblue", "indianred"))
dev.off()


# ---- Plot for HorAngle Algorithm ----
png("results/figures/fig2_optimizationHorAngle.png", width = 8, height = 10, units = "in", res = 300)
plot_optimization_results(opt_result = final_opt_HorAngle,
                          best_params = final_best_params_HorAngle,
                          algorithm_name = "HorAngle",
                          colors = c("lightblue", "indianred"))
dev.off()

# ==============================================================================
# Script: generate_report_values.R
# Author: Jairo H. Migueles
# Date: 2025-05-21
#
# Purpose:
#   Generate summary statistics and best parameter values for HDCZA and HorAngle.
#   These values are mostly used as inline citations in the manuscript.
# ==============================================================================

# ---- Load Data ----
resultsHDCZA = merged = NULL
source("scripts/prepare_evaluation.data.R")
load("results/nested_cv_HDCZA_hyperparameters.RData")

# ---- Aggregate RMSE within each bound set ----
# Uses mean * SD of RMSE to account for both performance and consistency.
aggregated_rmse = aggregate(rmse ~ bound_set, data = resultsHDCZA, 
                            FUN = function(x) mean(x)*sd(x))

# ---- Identify the best-performing bound set ----
# Selects the bound set with the lowest aggregated RMSE.
bounds_HDCZA_best = aggregated_rmse$bound_set[which.min(aggregated_rmse$rmse)]


# ---- Evaluation RMSE ----
start_error_hdcza = abs(merged$sleeponset_hdcza - merged$sleeponset_ref)
end_error_hdcza = abs(merged$wakeup_hdcza - merged$wakeup_ref)
mean_rmse_hdcza = mean(sqrt((start_error_hdcza^2 + end_error_hdcza^2) / 2), na.rm = TRUE)

start_error_horangle = abs(merged$sleeponset_horangle - merged$sleeponset_ref)
end_error_horangle = abs(merged$wakeup_horangle - merged$wakeup_ref)
mean_rmse_horangle = mean(sqrt((start_error_horangle^2 + end_error_horangle^2) / 2), na.rm = TRUE)

# ---- Best-evaluated parameters ----
config_hdcza = read.csv("data/processed/output_evaluationHDCZA/config.csv")
config_horangle = read.csv("data/processed/output_evaluationHorAngle/config.csv")

best_params_hdcza = config_hdcza$value[match(
  c("HDCZA_threshold", "spt_min_block_dur", "spt_max_gap_dur", "spt_max_gap_ratio"), config_hdcza$argument)]

best_params_horangle = config_horangle$value[match(
  c("HorAngle_threshold", "spt_min_block_dur", "spt_max_gap_dur", "spt_max_gap_ratio"), config_horangle$argument)]

# ---- Optional: Create named list for inline citations ----
report_vars = list(
  agg_rmse_hyper_hdcza = aggregated_rmse,
  mean_rmse_hdcza = mean_rmse_hdcza,
  mean_rmse_horangle = mean_rmse_horangle,
  best_params_hdcza = best_params_hdcza,
  best_params_horangle = best_params_horangle
)

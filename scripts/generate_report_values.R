# ==============================================================================
# Script: generate_report_values.R
# Author: Jairo H. Migueles
# Date: 2025-05-21
#
# Purpose:
#   Generate summary statistics and best parameter values for HDCZA and HorAngle.
#   These values are mostly used as inline citations in the manuscript.
# ==============================================================================

# ---- Packages ----
library(foreign)
library(openxlsx)

# ---- Load Data ----

# Files
activebrains_files = dir("data/raw/output_activeBrainsHip/meta/basic/", full.names = TRUE)
actibate_files = dir("data/raw/output_actibateHip/meta/basic/", full.names = TRUE)

# Evaluation data set
resultsHDCZA = merged = NULL
source("scripts/prepare_evaluation.data.R")

# Results 
resultsHDCZA = lmm_confounders_results = NULL
load("results/nested_cv_HDCZA_hyperparameters.RData")
load("results/tables/tabS2_LMM models for confounder effects.RData")



# ---- n participants ----
N = length(c(activebrains_files, actibate_files))
N_abrains = length(activebrains_files)
N_abate = length(actibate_files)
N_train = floor(0.6*N)
N_test = N - N_train


# ---- Descriptive Values -----

# Available IDs
ids = c(basename(activebrains_files), basename(actibate_files))
ids = gsub("meta_", "", gsub(".csv.RData|.gt3x.RData", "", ids))
ids = gsub("_t1$|HIP$|\\+2", "", ids, ignore.case = T)
ids = as.numeric(gsub("_", ".", ids))

# age and sex
abrains_agesex = foreign::read.spss("data/raw/ActiveBrains_baseline.sav",
                                    to.data.frame = T)
abrains_agesex = abrains_agesex[, c("ID", "Sex", "Age_I")]
abrains_agesex$Sex = factor(abrains_agesex$Sex, levels = 0:1,
                            labels = c("male", "female"))
abate_agesex = openxlsx::read.xlsx("data/raw/Datos ACTIBATE.xlsx", sheet = 1)
abate_agesex$GED_Sex = factor(abate_agesex$GED_Sex, levels = 1:2,
                              labels = c("male", "female"))
colnames(abrains_agesex) = colnames(abate_agesex) = c("ID", "Sex", "Age")

agesex = rbind(abrains_agesex, abate_agesex)

# keep only participants with acc files
agesex_all = agesex
agesex = agesex[agesex$ID %in% ids,] # 1 missing participant in descriptives, they do not have such info.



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
best_params_hdcza[4] = format(round(as.numeric(best_params_hdcza[4]), 3), nsmall = 3)

best_params_horangle = config_horangle$value[match(
  c("HorAngle_threshold", "spt_min_block_dur", "spt_max_gap_dur", "spt_max_gap_ratio"), config_horangle$argument)]
best_params_horangle[4] = format(round(as.numeric(best_params_horangle[4]), 3), nsmall = 3)


# ---- LMM results ----


# ------

# ---- Create named list for inline citations ----
vars = list(
  # sample sizes
  N = N,
  N_abrains = N_abrains,
  N_abate = N_abate,
  N_train = N_train,
  N_test = N_test,
  # descriptives
  agesex = agesex,
  # 3-fold nested crossvalidation
  agg_rmse_hyper_hdcza = aggregated_rmse,
  # optimization
  mean_rmse_hdcza = mean_rmse_hdcza,
  mean_rmse_horangle = mean_rmse_horangle,
  best_params_hdcza = best_params_hdcza,
  best_params_horangle = best_params_horangle,
  # linear mixed models
  lmm = lmm_confounders_results,
  # data
  merged = merged 
)

save(vars, file = "results/report_vars.RData")


# remove unlisted vars
rm(activebrains_files, actibate_files, resultsHDCZA,
  ids, abrains_agesex, abate_agesex, agesex_all, agesex,
  aggregated_rmse, bounds_HDCZA_best,
  start_error_hdcza, end_error_hdcza,
  start_error_horangle, end_error_horangle,
  mean_rmse_hdcza, mean_rmse_horangle,
  config_hdcza, config_horangle,
  best_params_hdcza, best_params_horangle,
  N, N_abrains, N_abate, N_train, N_test)

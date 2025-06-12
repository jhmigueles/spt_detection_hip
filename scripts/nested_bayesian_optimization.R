# ==============================================================================
# Script: nested_bayesian_optimization.R
# Author: Jairo H. Migueles
# Date: 2025-05-05
# Purpose: 
#   Performs nested Bayesian optimization (3-fold cross-validation)
#   to tune hyperparameters for the HDCZA and HorAngle algorithms using hip-worn 
#   accelerometer data.
#   Evaluates performance against wrist-based SPT-windows guided by sleep diaries
#   as ground truth.
#
# Overview:
#   - Splits data into training and test sets.
#   - Performs k-fold CV on training data to select best hyperparameters (only for HDCZA).
#   - Runs final optimization on full training set (for both HDCZA and HorAngle).
#   - Evaluates final model on held-out test set (for both HDCZA and HorAngle).
#   - Evaluates default HDCZA settings on held-out test set.
#
# Dependencies:
#   - R packages: mlr3, mlr3tuning, paradox, data.table, ParBayesianOptimization, GGIR
#   - Functions sourced from:
#       - scripts/evaluation_function.R
#       - scripts/prepare_iteration_folder.R
#   - GGIR pre-processed meta data in:
#       - data/raw/output_activeBrainsHip/
#       - data/raw/output_actibateHip/
#
# Inputs:
#   - GGIR output files (meta/basic and milestone .csv files)
#   - Reference SPT-window summary: data/processed/part4_nightsummary_sleep_full_reference.csv
#
# Output:
#   - Console output: RMSE per fold, best parameters
#   - Objects: `resultsHDCZA` and `resultsHorAngle` tables containing best parameters and RMSE per fold
#   - Console summary of final test set performance
#
# Notes:
#   - This script assumes data folder structure is consistent with the GGIR pipeline.
#   - The function evaluate_SPT_detection() assumes the working directory is set properly.
#   - Results from the optimization process are saved as RData files in the results directory.
# ==============================================================================


# ---- Install Required Libraries ----
source("scripts/install_packages.R")

# ---- Load Required Libraries ----
library(mlr3)
library(mlr3tuning)
library(paradox)
library(data.table)
library(ParBayesianOptimization)
library(GGIR)



# ---- Load File Paths ----
activebrains_files = dir("data/raw/output_activeBrainsHip/meta/basic/", full.names = TRUE)
actibate_files = dir("data/raw/output_actibateHip/meta/basic/", full.names = TRUE)

# Create data tables with project labels
df_activebrains = data.table(
  id = gsub("^meta_|\\.(csv|gt3x).*", "", basename(activebrains_files)),
  file_path = activebrains_files,
  project = "activebrains"
)

df_actibate = data.table(
  id = gsub("^meta_|\\.(csv|gt3x).*", "", basename(actibate_files)),
  file_path = actibate_files,
  project = "actibate"
)

# Combine
df = rbind(df_activebrains, df_actibate)



# ---- Train/Test Split ----
set.seed(44)
split_ratio = 0.6

# Split within each project
split_by_project = function(dt, split_ratio) {
  n_total = nrow(dt)
  n_train = round(split_ratio * n_total)
  train_idx = sample(1:n_total, n_train)
  dt[, final_split := ifelse(1:.N %in% train_idx, "train", "test")]
  return(dt)
}

df_activebrains = split_by_project(df_activebrains, split_ratio)
df_actibate = split_by_project(df_actibate, split_ratio)

# Combine split data
df = rbind(df_activebrains, df_actibate)

# Final training/test sets
train_df = df[final_split == "train"]
test_df = df[final_split == "test"]

# Report counts
cat("Training set size:", nrow(train_df),
    "\nTest set size:", nrow(test_df), 
    "\nTraining breakdown:\n",
    paste(c("actibate:", "activebrains:"), table(train_df$project)),
    "\nTest breakdown:\n",
    paste(c("actibate:", "activebrains:"), table(test_df$project)))

# ---- Load Ground Truth ----
ref = read.csv("data/processed/part4_nightsummary_sleep_full_reference.csv")
ref = ref[ref$fraction_night_invalid < 0.33, ]
ref = ref[abs(ref$error_onset) < 1 & abs(ref$error_wake) < 1, ]



# ---- Load Functions For Evaluation ----
evaluate_SPT_detection = prepare_iteration_folder = NULL
source("scripts/functions/evaluation_function.R")
source("scripts/functions/prepare_iteration_folder.R")



# --- Parameter Bounds ---
bounds_HDCZA = list(
  list(
    threshold = c(0.001, 0.5),
    spt_min_block_dur = c(10L, 60L),
    spt_max_gap_dur = c(20L, 90L),
    spt_max_gap_ratio = c(0, 1)
  ),
  list(
    threshold = c(0.13, 0.7),
    spt_min_block_dur = c(10L, 60L),
    spt_max_gap_dur = c(20L, 90L),
    spt_max_gap_ratio = c(0, 1)
  )
)

bounds_HorAngle = list(
  threshold = c(40L, 70L),
  spt_min_block_dur = c(10L, 60L),
  spt_max_gap_dur = c(20L, 90L),
  spt_max_gap_ratio = c(0, 1)
)




# ---- Cross-validation: optimization of hyperparameters for HDCZA ----
k_outer = 3
folds = sample(rep(1:k_outer, length.out = nrow(train_df)))
train_df[, fold := folds]

for (i in seq_len(k_outer)) {
  cat("\n===== Outer Fold", i, "=====\n")
  train_paths = train_df[fold != i, file_path]
  val_paths = train_df[fold == i, file_path]
  prepare_iteration_folder(train_paths)
  
  # optimization of HDCZA
  eval_wrapper = function(threshold, spt_min_block_dur, spt_max_gap_dur, spt_max_gap_ratio) {
    params = list(threshold = threshold, spt_min_block_dur = spt_min_block_dur,
                  spt_max_gap_dur = spt_max_gap_dur, spt_max_gap_ratio = spt_max_gap_ratio)
    out = tryCatch(evaluate_SPT_detection(ground_truth = ref, algorithm = "HDCZA", params = params),
                   error = function(e) list(Score = NA, Pred = NA))
    return(out)
  }
  
  for (b in seq_along(bounds_HDCZA)) {
    cat("⚙️  Optimization with bounds set", b, "\n")
    opt_result = bayesOpt(FUN = eval_wrapper, bounds = bounds_HDCZA[[b]],
                          initPoints = 8, iters.n = 20, acq = "ei", verbose = 2)
    best_params = getBestPars(opt_result)
    prepare_iteration_folder(val_paths)
    val_eval = evaluate_SPT_detection(ground_truth = ref, algorithm = "HDCZA", 
                                      params = best_params)
    rmse_val = -val_eval$Score
    # store results
    thisresult = data.table(fold = i, bound_set = b, rmse = rmse_val,
                            best_threshold = best_params$threshold, 
                            best_spt_min_block_dur = best_params$spt_min_block_dur,
                            best_spt_max_gap_dur = best_params$spt_max_gap_dur, 
                            best_spt_max_gap_ratio = best_params$spt_max_gap_ratio)
    if (i == 1 & b == 1) {
      resultsHDCZA = thisresult
    } else {
      resultsHDCZA = rbind(resultsHDCZA, thisresult)
    }
    
    cat("HDCZA - Fold", i, "- Bound", b, "- RMSE:", rmse_val, "\n")
  }
}

aggregated_rmse = aggregate(rmse ~ bound_set, data = resultsHDCZA, 
                            FUN = function(x) mean(x)*sd(x))
bounds_HDCZA_best = aggregated_rmse$bound_set[which.min(aggregated_rmse$rmse)]
save(resultsHDCZA, file = "results/nested_cv_HDCZA_hyperparameters.RData")




# ---- Final Optimization on Full Training  (HDCZA) ----
prepare_iteration_folder(train_df$file_path)
final_eval_wrapper = function(threshold, spt_min_block_dur, spt_max_gap_dur, spt_max_gap_ratio) {
  params = list(threshold = threshold, spt_min_block_dur = spt_min_block_dur,
                spt_max_gap_dur = spt_max_gap_dur, spt_max_gap_ratio = spt_max_gap_ratio)
  out = tryCatch(evaluate_SPT_detection(ground_truth = ref, algorithm = "HDCZA", params = params),
                 error = function(e) list(Score = NA, Pred = NA))
  return(out)
}

final_opt_HDCZA = bayesOpt(FUN = final_eval_wrapper, bounds = bounds_HDCZA[[bounds_HDCZA_best]],
                           initPoints = 10, iters.n = 50, acq = "ei", verbose = 1)
final_best_params_HDCZA = getBestPars(final_opt_HDCZA)

# Evaluation of the HDCZA
prepare_iteration_folder(test_df$file_path)
final_eval_HDCZA = evaluate_SPT_detection(ground_truth = ref, algorithm = "HDCZA", 
                                          params = final_best_params_HDCZA)
final_rmse_HDCZA = -final_eval_HDCZA$Score

# Rename directory for later use
file.rename("data/processed/output_optimization/",
            "data/processed/output_evaluationHDCZA/")

cat("\n===== FINAL EVALUATION ON TEST SET =====\n")
print(final_best_params_HDCZA)
cat("HDCZA - Final test RMSE:", final_rmse_HDCZA, "\n")


# ---- Final Optimization on Full Training  (HorAngle) ----
prepare_iteration_folder(train_df$file_path)
final_eval_wrapper = function(threshold, spt_min_block_dur, spt_max_gap_dur, spt_max_gap_ratio) {
  params = list(threshold = threshold, spt_min_block_dur = spt_min_block_dur,
                spt_max_gap_dur = spt_max_gap_dur, spt_max_gap_ratio = spt_max_gap_ratio)
  out = tryCatch(evaluate_SPT_detection(ground_truth = ref, algorithm = "HorAngle", params = params),
                 error = function(e) list(Score = NA, Pred = NA))
  return(out)
}

final_opt_HorAngle = bayesOpt(FUN = final_eval_wrapper, bounds = bounds_HorAngle,
                              initPoints = 10, iters.n = 50, acq = "ei", verbose = 1)
final_best_params_HorAngle = getBestPars(final_opt_HorAngle)

# Evaluation of the HorAngle
prepare_iteration_folder(test_df$file_path)
final_eval_HorAngle = evaluate_SPT_detection(ground_truth = ref, algorithm = "HorAngle", 
                                             params = final_best_params_HorAngle)
final_rmse_HorAngle = -final_eval_HorAngle$Score

# Rename directory for later use
file.rename("data/processed/output_optimization/",
            "data/processed/output_evaluationHorAngle/")



# ---- Evaluation of the default settings for HDCZA ----

# define defaults
default_GGIR_params = load_params()
default_sleep_params = default_GGIR_params$params_sleep
default_params_HDCZA = list(threshold = default_sleep_params$HDCZA_threshold,
                            spt_min_block_dur = default_sleep_params$spt_min_block_dur,
                            spt_max_gap_dur = default_sleep_params$spt_max_gap_dur,
                            spt_max_gap_ratio = default_sleep_params$spt_max_gap_ratio)
  

# Evaluation of the HDCZA
prepare_iteration_folder(test_df$file_path)
eval_defaultHDCZA = evaluate_SPT_detection(ground_truth = ref, algorithm = "HDCZA", 
                                           params = default_params_HDCZA)
rmse_defaultHDCZA = -eval_defaultHDCZA$Score

# Rename directory for later use
file.rename("data/processed/output_optimization/",
            "data/processed/output_evaluationDefaultHDCZA/")


cat("\n===== FINAL EVALUATION ON TEST SET =====\n")
print(final_best_params_HorAngle)
cat("HorAngle - Final test RMSE:", final_rmse_HorAngle, "\n")


# ---- Store Output ----
save(final_opt_HDCZA, final_opt_HorAngle,
     final_best_params_HDCZA, final_best_params_HorAngle,
     file = "results/optimization_results.RData")
save(final_eval_HDCZA, final_eval_HorAngle,
     file = "results/evaluation_results.RData")

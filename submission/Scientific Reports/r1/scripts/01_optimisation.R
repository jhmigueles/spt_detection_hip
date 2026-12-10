# ==============================================================================
# 01_optimisation.R
# Optimises the parameters of HDCZA and HorAngle and evaluates them in the test set.
# Reviewer comments: R2.5, R2.6a. Manuscript: Table S1, Figures 1-2 (made by 09).
#
# Steps:
#   0. Re-run GGIR part 2 for all hip files with the night-time non-wear filter,
#      so that still periods during sleep are not treated as non-wear.
#   1. Compare the two search ranges of HDCZA_threshold with 3-fold
#      cross-validation in the training set (corrected: each range is now
#      optimised on the training folds only).
#   2. Optimise HDCZA and HorAngle in the whole training set.
#   3. Evaluate optimised HDCZA, optimised HorAngle and default HDCZA in the test set.
# The test set is only used in step 3. Each optimisation has its own fixed seed,
# so the results do not depend on how many jobs run at the same time.
#
# Run from the project root, outside RStudio (it takes 1-2 days):
#   Rscript "submission/Scientific Reports/r1/scripts/01_optimisation.R"
# or double-click run_01_optimisation.bat. If it stops, run it again: finished
# jobs are skipped. Progress is logged in r1/results/optimisation/logs/.
# Main outputs (r1/results/): optimization_results_r1.RData, tabS1_cv_r1.csv and
# ggir_config/ (GGIR settings of the test-set runs).
# ==============================================================================

SEED = 2026   # base seed; each optimisation uses SEED + job number (see job_seed())

library(data.table)
library(parallel)
R1 = "submission/Scientific Reports/r1"
source(file.path(R1, "scripts/functions_r1.R"))
source(file.path(R1, "scripts/run_helpers_r1.R"))
stopifnot(packageVersion("GGIR") >= "3.3.0")
# 3 optimisations at a time with 5 cores each (does not affect the results)
setup_run(jobs_at_once = 3, cores_per_job = 5)

# ---- Train/test split and CV folds ----
# Same split and folds as in the original analysis
df = get_split()
train_df = df[final_split == "train"]
test_df = df[final_split == "test"]
k_outer = 3
train_df[, fold := sample(rep(1:k_outer, length.out = nrow(train_df)))]
cat("Train:", nrow(train_df), " Test:", nrow(test_df), "\n")

# ---- Stage 0: GGIR part 2 with the night-time non-wear filter (all hip files) ----
# Still periods during sleep can be detected as hip non-wear and then imputed, so
# non-wear shorter than 2 h between 22:00 and 08:00 is ignored. Runs only once;
# other settings as in the original part 2.
NWF_MAX_HOURS = 2; NWF_WINDOW = c(22, 8)
PART2 = "data/processed/output_hipNWF_r1"
if (length(dir(file.path(PART2, "meta/ms2.out"))) != nrow(df)) {
  unlink(PART2, recursive = TRUE)
  dir.create(file.path(PART2, "meta/basic"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(PART2, "results/QC"), recursive = TRUE, showWarnings = FALSE)
  stopifnot(all(file.copy(df$file_path, file.path(PART2, "meta/basic"), overwrite = TRUE)))
  n_cores = max(1, min(15, parallel::detectCores() - 2))  # same 15 GGIR workers as the jobs below
  GGIR::GGIR(mode = 2, datadir = "hipNWF_r1",  # GGIR writes to outputdir/output_<datadir>
             outputdir = dirname(PART2), configfile = "data/raw/config_hip_GGIR parts 1 and 2.csv",
             f0 = 1, f1 = nrow(df), overwrite = TRUE, do.parallel = n_cores > 1, maxNcores = n_cores,
             nonwearFiltermaxHours = NWF_MAX_HOURS, nonwearFilterWindow = NWF_WINDOW,
             do.report = 2, visualreport = FALSE, old_visualreport = FALSE, do.part2.pdf = FALSE,
             verbose = FALSE)
  if (length(dir(file.path(PART2, "meta/ms2.out"))) != nrow(df)) stop("part 2 with the non-wear filter is incomplete")
}
# All jobs read the part 1 (basic) and filtered part 2 (ms2.out) files from PART2
for (d in c("df", "train_df", "test_df")) {
  x = get(d); x[, file_path := file.path(PART2, "meta/basic", basename(file_path))]; assign(d, x)
}

# ---- Search ranges (Table 1) ----
# Two ranges for HDCZA_threshold (compared in the CV) and one for HorAngle.
# R1: spt_max_gap_dur up to 180 min (was 90).
bounds_HDCZA = list(
  list(threshold = c(0.001, 0.5), spt_min_block_dur = c(10L, 60L),
       spt_max_gap_dur = c(20L, 180L), spt_max_gap_ratio = c(0, 1)),
  list(threshold = c(0.13, 0.7), spt_min_block_dur = c(10L, 60L),
       spt_max_gap_dur = c(20L, 180L), spt_max_gap_ratio = c(0, 1)))
bounds_HorAngle = list(threshold = c(40L, 70L), spt_min_block_dur = c(10L, 60L),
                       spt_max_gap_dur = c(20L, 180L), spt_max_gap_ratio = c(0, 1))
# GGIR default HDCZA parameters (secondary analysis)
sp = GGIR::load_params()$params_sleep
default_HDCZA = list(threshold = sp$HDCZA_threshold, spt_min_block_dur = sp$spt_min_block_dur,
                     spt_max_gap_dur = sp$spt_max_gap_dur, spt_max_gap_ratio = sp$spt_max_gap_ratio)

# Final location of the test-set GGIR outputs (read by 02-11)
final_dirs = c(HDCZA = "data/processed/output_evaluationHDCZA_r1",
               HorAngle = "data/processed/output_evaluationHorAngle_r1",
               DefaultHDCZA = "data/processed/output_evaluationDefaultHDCZA_r1")

# ---- First run only: move outputs of earlier runs to data/processed/previous_r1_runs ----
started = file.path(OPT, "run_started.txt")
if (!file.exists(started)) {
  prev = "data/processed/previous_r1_runs"
  dir.create(prev, showWarnings = FALSE)
  for (d in final_dirs) if (dir.exists(d)) file.rename(d, file.path(prev, basename(d)))
  old = dir(file.path(R1, "results"), full.names = TRUE,
            pattern = "^bayesopt_checkpoint_.*\\.rds$|^optimization_results_r1\\.RData$|^nested_cv_HDCZA_hyperparameters_r1\\.RData$|^tabS1_cv")
  if (length(old)) file.rename(old, file.path(prev, basename(old)))
  unlink(dir(WORK_DIR, full.names = TRUE, pattern = "^output_|_bayesopt\\.rds$"), recursive = TRUE)  # local working folder
  writeLines(c(format(Sys.time()), paste("SEED =", SEED)), started)
}

# ---- One job ----
# Optimises the parameters on some files and/or evaluates them on others.
# Objective: mean error of sleep onset and wake-up time per night against the
# reference, in hours. Reference nights: < 1/3 invalid wrist time and within
# 1 h of the sleep diary.
optimisation_job = function(job) {
  ref = read.csv("data/processed/part4_nightsummary_sleep_full_reference.csv")
  ref$calendar_date = fix_calendar_date(ref)
  ref = ref[ref$fraction_night_invalid < 0.33, ]
  ref = ref[abs(ref$error_onset) < 1 & abs(ref$error_wake) < 1, ]
  objective = with_retries(function(params)
    evaluate_SPT_detection_r1(ground_truth = ref, algorithm = job$algorithm, params = params,
                              job = job$id, outputdir = WORK_DIR,
                              parallel = CORES_PER_JOB > 1, maxNcores = CORES_PER_JOB))
  res = list(id = job$id, opt = NULL, params = job$params)
  if (!is.null(job$bounds)) {
    prepare_iteration_folder_r1(job$opt_paths, job$id, WORK_DIR)
    # Bayesian optimisation that can resume after an interruption (run_helpers_r1.R)
    res$opt = bayes_opt_resumable(objective, job)
    res$params = getBestPars(res$opt)
    res$objective_train = -max(res$opt$scoreSummary$Score, na.rm = TRUE)
  }
  if (!is.null(job$eval_paths)) {
    prepare_iteration_folder_r1(job$eval_paths, job$id, WORK_DIR)
    res$eval = objective(res$params)
    res$objective_eval = -res$eval$Score
  }
  res
}

# ---- Stage 1: final optimisations (3 jobs) + CV (6 jobs) + default HDCZA on the test set ----
# Both HDCZA ranges are optimised in the training set at the same time as the CV;
# only the range chosen by the CV is evaluated in the test set. Longest jobs first.
# Final optimisations: 15 initial points + 85 iterations (original: 10 + 50).
job_seed = function(i) SEED + i
jobs1 = list()
for (b in seq_along(bounds_HDCZA))
  jobs1[[length(jobs1) + 1]] = list(
    id = sprintf("final_HDCZA_range%d", b), algorithm = "HDCZA", bounds = bounds_HDCZA[[b]],
    init = 15, iters = 85, seed = job_seed(10 + b), opt_paths = train_df$file_path, eval_paths = NULL)
jobs1[[length(jobs1) + 1]] = list(
  id = "final_HorAngle", algorithm = "HorAngle", bounds = bounds_HorAngle,
  init = 15, iters = 85, seed = job_seed(20), opt_paths = train_df$file_path, eval_paths = NULL)
i = 0
for (f in 1:k_outer) for (b in seq_along(bounds_HDCZA)) {
  i = i + 1
  jobs1[[length(jobs1) + 1]] = list(
    id = sprintf("cv_fold%d_range%d", f, b), algorithm = "HDCZA", bounds = bounds_HDCZA[[b]],
    init = 8, iters = 20, seed = job_seed(i),
    opt_paths = train_df[fold != f, file_path], eval_paths = train_df[fold == f, file_path])
}
jobs1[[length(jobs1) + 1]] = list(
  id = "test_DefaultHDCZA", algorithm = "HDCZA", bounds = NULL, params = default_HDCZA,
  opt_paths = NULL, eval_paths = test_df$file_path)

res1 = run_jobs(jobs1, optimisation_job)

# ---- Cross-validation summary and selection of the HDCZA search range ----
# Chosen range: lowest mean x SD of the validation error across folds
resultsHDCZA_r1 = rbindlist(lapply(res1[grep("^cv_", names(res1))], function(r) {
  fb = as.integer(regmatches(r$id, gregexpr("[0-9]+", r$id))[[1]])
  data.table(fold = fb[1], bound_set = fb[2], rmse_train = r$objective_train, rmse = r$objective_eval,
             best_threshold = r$params$threshold, best_spt_min_block_dur = r$params$spt_min_block_dur,
             best_spt_max_gap_dur = r$params$spt_max_gap_dur, best_spt_max_gap_ratio = r$params$spt_max_gap_ratio)
}))
setorder(resultsHDCZA_r1, fold, bound_set)
summ = resultsHDCZA_r1[, .(mean_rmse = mean(rmse), sd_rmse = sd(rmse),
                           mean_x_sd = mean(rmse) * sd(rmse)), by = bound_set]
best_product = summ$bound_set[which.min(summ$mean_x_sd)]
best_mean = summ$bound_set[which.min(summ$mean_rmse)]
print(resultsHDCZA_r1); print(summ)
cat("\nSelected search range (mean x SD):", best_product, "| by mean only:", best_mean, "\n")
save(resultsHDCZA_r1, summ, best_product, best_mean,
     file = file.path(R1, "results/nested_cv_HDCZA_hyperparameters_r1.RData"))
fwrite(resultsHDCZA_r1, file.path(R1, "results/tabS1_cv_r1.csv"))
fwrite(summ, file.path(R1, "results/tabS1_cv_summary_r1.csv"))

# ---- Stage 2: test-set evaluation of the optimised algorithms ----
final_HDCZA = res1[[sprintf("final_HDCZA_range%d", best_product)]]
jobs2 = list(
  list(id = "test_HDCZA", algorithm = "HDCZA", bounds = NULL, params = final_HDCZA$params,
       opt_paths = NULL, eval_paths = test_df$file_path),
  list(id = "test_HorAngle", algorithm = "HorAngle", bounds = NULL, params = res1$final_HorAngle$params,
       opt_paths = NULL, eval_paths = test_df$file_path))
res2 = run_jobs(jobs2, optimisation_job)

# ---- Final output folders, GGIR configuration files and results object ----
dir.create(file.path(R1, "results/ggir_config"), showWarnings = FALSE)
for (nm in names(final_dirs)) {
  copy_output(paste0("test_", nm), final_dirs[[nm]])
  file.copy(file.path(final_dirs[[nm]], "config.csv"),
            file.path(R1, "results/ggir_config", paste0("config_evaluation", nm, "_r1.csv")), overwrite = TRUE)
}

res_HDCZA_r1 = list(opt = final_HDCZA$opt, params = final_HDCZA$params, eval = res2$test_HDCZA$eval,
                    search_range = best_product)
res_HorAngle_r1 = list(opt = res1$final_HorAngle$opt, params = res1$final_HorAngle$params,
                       eval = res2$test_HorAngle$eval)
res_DefaultHDCZA_r1 = list(opt = NULL, params = default_HDCZA, eval = res1$test_DefaultHDCZA$eval)
save(res_HDCZA_r1, res_HorAngle_r1, res_DefaultHDCZA_r1, resultsHDCZA_r1, summ, best_product, SEED,
     file = file.path(R1, "results/optimization_results_r1.RData"))

# Remove the GGIR working folders of the training-set jobs (their results are saved)
for (j in jobs1) if (!is.null(j$bounds)) unlink(file.path(WORK_DIR, paste0("output_", j$id)), recursive = TRUE)

cat("\n===== R1 optimisation finished", format(Sys.time()), "=====\n")
for (nm in c("HDCZA", "HorAngle")) {
  r = get(paste0("res_", nm, "_r1"))
  cat(nm, "- best parameters:", paste(names(r$params), round(unlist(r$params), 3), sep = " = ", collapse = ", "),
      "| test objective (h):", round(-r$eval$Score, 3), "\n")
}
cat("Default HDCZA | test objective (h):", round(-res_DefaultHDCZA_r1$eval$Score, 3), "\n")
cat("Next: source scripts 02-11 (see README)\n")
say("===== R1 optimisation finished =====")
writeLines(format(Sys.time()), file.path(OPT, "finished.txt"))

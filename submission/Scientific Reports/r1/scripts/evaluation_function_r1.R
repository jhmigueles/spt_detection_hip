# ==============================================================================
# evaluation_function_r1.R
# R1 version of scripts/functions/evaluation_function.R (the objective of the
# optimisation). Changes from the original:
#   - the date of each hip night is corrected before matching it with the reference;
#   - the hip estimates are the SPT window detected by the algorithm;
#   - each job has its own GGIR working folder, so several jobs can run at once;
#   - outputs of a previous GGIR run are removed before each new run.
# ==============================================================================
#' Evaluate SPT Detection Against Ground Truth
#'
#' This function runs GGIR with a specified set of sleep detection parameters
#' and evaluates the accuracy of the detected Sleep Period Time Window (SPT-window)
#' against a ground truth dataset.
#'
#' It assumes that the job's GGIR working folder (`<outputdir>/output_<job>/`)
#' already contains the GGIR part 1 and 2 files (meta/basic and meta/ms2.out),
#' prepared with prepare_iteration_folder_r1().
#'
#' @param ground_truth A data.frame containing reference SPT-window data,
#'   typically derived from wrist-worn accelerometry guided by sleep logs.
#' @param algorithm Character string specifying the sleep detection algorithm.
#'   Accepted values are `"HDCZA"` or `"HorAngle"`.
#' @param params A named list of detection hyperparameters:
#'   \describe{
#'     \item{threshold}{Numeric threshold used in detection (specific to algorithm).}
#'     \item{spt_min_block_dur}{Minimum valid sleep block duration in minutes.}
#'     \item{spt_max_gap_dur}{Maximum duration of gap allowed between sleep blocks (minutes).}
#'     \item{spt_max_gap_ratio}{Maximum gap ratio relative to surrounding sleep blocks.}
#'   }
#'
#' @param job Name of the GGIR working folder (`<outputdir>/output_<job>/`).
#' @param parallel,maxNcores Passed to GGIR (do.parallel, maxNcores).
#' @param outputdir Folder that holds the job's GGIR working folder.
#'
#' @return A list with the following elements:
#'   \describe{
#'     \item{Score}{Negative mean, across nights, of the night-level combined error
#'       of sleep onset and wake-up time, sqrt((onset error^2 + wake-up error^2) / 2), in hours.}
#'     \item{Pred}{Reserved output (not used currently).}
#'   }
#'
#' @details
#' The function is designed to be used within a tuning or optimization loop. It returns
#' the negative error, so that a higher score indicates better agreement with the reference.

evaluate_SPT_detection_r1 = function(ground_truth, algorithm,
                                     params = list(threshold = NULL,
                                                   spt_min_block_dur = NULL,
                                                   spt_max_gap_dur = NULL,
                                                   spt_max_gap_ratio = NULL),
                                     job = "optimization", parallel = TRUE,
                                     maxNcores = c(),
                                     outputdir = "data/processed",
                                     anglethreshold = 180) {
  # Extract parameters
  threshold = params$threshold
  spt_min_block_dur = params$spt_min_block_dur
  spt_max_gap_dur = params$spt_max_gap_dur
  spt_max_gap_ratio = params$spt_max_gap_ratio

  # Sensor location: "hip" only for HorAngle (with "hip", GGIR applies its own hip
  # settings); "wrist" for HDCZA so that all its settings are set here
  sensor_location = ifelse(algorithm == "HorAngle", "hip", "wrist")

  # Start every run from the part 1-2 files only (remove outputs of earlier runs)
  base = file.path(outputdir, paste0("output_", job))
  n_basic = length(dir(file.path(base, "meta/basic")))
  n_ms2 = length(dir(file.path(base, "meta/ms2.out")))
  if (n_basic == 0 || n_basic != n_ms2)
    stop("GGIR working folder not ready: ", n_basic, " basic and ", n_ms2, " ms2 files in ", base)
  for (f in c("meta/ms3.out", "meta/ms4.out", "meta/ms5.out", "results")) {
    unlink(file.path(base, f), recursive = TRUE)
    if (dir.exists(file.path(base, f))) stop("could not remove ", file.path(base, f))
  }
  dir.create(file.path(base, "results/QC"), recursive = TRUE, showWarnings = FALSE)

  # Run GGIR with current configuration
  GGIR(
    # general parameters
    datadir = job,
    outputdir = outputdir,
    mode = 3:4,
    overwrite = TRUE,
    do.parallel = parallel,
    maxNcores = maxNcores,  # cores GGIR may use for this job (empty = all but one)
    # algorithm hard-coded parameters
    sensor.location = sensor_location,
    anglethreshold = anglethreshold,  # 180 for hip data (see use_guider_times() in functions_r1.R)
    timethreshold = 1,
    ignorenonwear = FALSE,
    HASPT.algo = c("NotWorn", algorithm),
    HASPT.ignore.invalid = FALSE,
    longitudinal_axis = 2,
    sib_must_fully_overlap_with_TimeInBed = c(FALSE, FALSE),
    relyonguider = TRUE,
    # algorithm parameters to optimize
    HDCZA_threshold = threshold,
    HorAngle_threshold = threshold,
    spt_min_block_dur = spt_min_block_dur,
    spt_max_gap_dur = spt_max_gap_dur,
    spt_max_gap_ratio = spt_max_gap_ratio,
    # report generation (keep to minimum to save time)
    do.report = 4,
    visualreport = FALSE,
    do.part3.pdf = FALSE,
    do.part2.pdf = FALSE,
    do.sibreport = FALSE,
    do.visual = FALSE,
    old_visualreport = FALSE,
    verbose = FALSE
  )

  # Load SPT estimates
  results_file = file.path(base, "results/part4_nightsummary_sleep_cleaned.csv")
  if (!file.exists(results_file)) {
    stop("SPT results file not found: ", results_file)
  }

  spte = read.csv(results_file)
  spte$ID = gsub("HIP", "", spte$ID, ignore.case = TRUE)
  # R1 FIX: rebuild calendar_date from the night number (GGIR sometimes assigns
  # the same calendar_date to two consecutive nights; see functions_r1.R)
  spte$calendar_date = fix_calendar_date(spte)
  # R1 FIX: use the algorithm's SPT window (see use_guider_times() in functions_r1.R)
  spte = use_guider_times(spte)

  # Merge with ground truth
  merged = merge(spte, ground_truth, by = c("ID", "calendar_date"), suffixes = c("_est", "_ref"))

  # Filter to valid guider combinations
  valid_guider = merged$guider_est %in% c("HDCZA", "HorAngle", "L512") & merged$guider_ref == "sleeplog"
  merged = merged[valid_guider, ]

  # Night-level combined error of onset and wake-up, averaged across nights (hours)
  start_error = abs(merged$sleeponset_est - merged$sleeponset_ref)
  end_error = abs(merged$wakeup_est - merged$wakeup_ref)
  rmse_per_night = sqrt((start_error^2 + end_error^2) / 2)
  mean_rmse = mean(rmse_per_night, na.rm = TRUE)

  # Return score (negative error, because bayesOpt maximises the score)
  return(list(Score = -mean_rmse, Pred = NA))
}


# Prepare the GGIR working folder of a job (R1 version of
# scripts/functions/prepare_iteration_folder.R with a job-specific folder).
# Removes everything in that folder except config files, copies the part 1 (basic)
# and part 2 (ms2.out) files of `paths`, and checks that the folder holds exactly
# those files.
prepare_iteration_folder_r1 = function(paths, job = "optimization", outputdir = "data/processed") {
  base = file.path(outputdir, paste0("output_", job))
  ms2 = gsub("basic/meta_", "ms2.out/", paths)
  if (!all(file.exists(paths)) || !all(file.exists(ms2))) stop("input files missing for ", job)
  for (attempt in 1:3) {
    unlink(file.path(base, c("meta", "results")), recursive = TRUE)
    for (f in c("meta/basic", "meta/ms2.out", "results/QC"))
      dir.create(file.path(base, f), recursive = TRUE, showWarnings = FALSE)
    file.copy(paths, file.path(base, "meta/basic"))
    file.copy(ms2, file.path(base, "meta/ms2.out"))
    ok = setequal(dir(file.path(base, "meta/basic")), basename(paths)) &&
      setequal(dir(file.path(base, "meta/ms2.out")), basename(ms2)) &&
      all(file.size(file.path(base, "meta/basic", basename(paths))) == file.size(paths))
    if (ok) return(invisible(base))
    Sys.sleep(30)
  }
  stop("could not prepare the GGIR working folder ", base)
}

#' Evaluate SPT Detection Against Ground Truth
#'
#' This function runs GGIR with a specified set of sleep detection parameters
#' and evaluates the accuracy of the detected Sleep Period Time Window (SPT-window)
#' against a ground truth dataset.
#'
#' It assumes the directory `data/processed/output_optimization/` already contains
#' the required GGIR input files (i.e., meta and milestone data) for the evaluation.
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
#' @return A list with the following elements:
#'   \describe{
#'     \item{Score}{Negative RMSE between estimated and reference SPT-windows, computed per night and averaged.}
#'     \item{Pred}{Reserved output (not used currently).}
#'   }
#'
#' @details
#' The function is designed to be used within a tuning or optimization loop. It returns
#' a score where lower RMSE indicates better agreement with the reference data.

evaluate_SPT_detection = function(ground_truth, algorithm,
                                  params = list(threshold = NULL, 
                                                spt_min_block_dur = NULL, 
                                                spt_max_gap_dur = NULL,
                                                spt_max_gap_ratio = NULL)) {
  # Extract parameters
  threshold = params$threshold
  spt_min_block_dur = params$spt_min_block_dur
  spt_max_gap_dur = params$spt_max_gap_dur
  spt_max_gap_ratio = params$spt_max_gap_ratio
  
  # Determine sensor location 
  # (hip is only assigned to HorAngle to allow GGIR set the parameters, otherwise
  # HDCZA would be forced for wrist data).
  sensor_location = ifelse(algorithm == "HorAngle", "hip", "wrist")
  
  # Run GGIR with current configuration
  GGIR(
    # general parameters
    datadir = "optimization",
    outputdir = "data/processed/",
    mode = 3:4,
    overwrite = TRUE,
    do.parallel = TRUE,
    # algorithm hard-coded parameters
    sensor.location = sensor_location,
    anglethreshold = 100,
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
  results_file = "data/processed/output_optimization/results/part4_nightsummary_sleep_cleaned.csv"
  if (!file.exists(results_file)) {
    stop("SPT results file not found: ", results_file)
  }
  
  spte = read.csv(results_file)
  spte$ID = gsub("HIP", "", spte$ID, ignore.case = TRUE)
  
  # Merge with ground truth
  merged = merge(spte, ground_truth, by = c("ID", "calendar_date"), suffixes = c("_est", "_ref"))
  
  # Filter to valid guider combinations
  valid_guider = merged$guider_est %in% c("HDCZA", "HorAngle", "L512") & merged$guider_ref == "sleeplog"
  merged = merged[valid_guider, ]
  
  # Calculate RMSE
  start_error = abs(merged$sleeponset_est - merged$sleeponset_ref)
  end_error = abs(merged$wakeup_est - merged$wakeup_ref)
  rmse_per_night = sqrt((start_error^2 + end_error^2) / 2)
  mean_rmse = mean(rmse_per_night, na.rm = TRUE)
  
  # Return score (negative RMSE for maximization frameworks)
  return(list(Score = -mean_rmse, Pred = NA))
}

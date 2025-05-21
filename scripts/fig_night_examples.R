# ==============================================================================
# Script: generate_visual_examples.R
# Author: Jairo H. Migueles
# Date: 2025-05-21
#
# Purpose:
#   Generate illustrative plots of nights based on agreement or disagreement 
#   between sleep onset and wake-up times detected by the HDCZA and HorAngle algorithms.
#
# This script performs the following:
# - Loads the evaluation dataset and visualization function.
# - Runs GGIR in mode 5 to extract ms5.outraw data (if not already extracted).
# - Selects example nights:
#     - One with high agreement between algorithms.
#     - Two with poor agreement (one for each algorithm).
# - Generates and saves a visualization for each example night.
#
# Usage:
#   source("scripts/generate_visual_examples.R")
# ==============================================================================

# ---- Packages ----

library(GGIR)


# ---- Data and Function ----
merged = plotnight = NULL
source("scripts/prepare_evaluation.data.R")
source("scripts/functions/visualization_nights.R")


# ---- Extract ms5.outraw data for both algorithm directories ----
# By default part 5 is not run in the optimization/evaluation script 
# This is to save as GGIR has to run many times (see scripts/functions/evaluation_function.R)

# HDCZA
GGIR(
  datadir = "evaluationHDCZA",
  outputdir = "data/processed/",
  mode = 5, overwrite = FALSE,
  save_ms5rawlevels = TRUE,
  save_ms5raw_format = "RData",
  save_ms5raw_without_invalid = FALSE,
  sib_must_fully_overlap_with_TimeInBed = c(F,F),
  visualreport = T,
  do.report = c()
)

# HorAngle
GGIR(
  datadir = "evaluationHorAngle",
  outputdir = "data/processed/",
  mode = 5, overwrite = FALSE,
  save_ms5rawlevels = TRUE,
  save_ms5raw_format = "RData",
  save_ms5raw_without_invalid = FALSE,
  visualreport = T,
  sib_must_fully_overlap_with_TimeInBed = c(F,F),
  do.report = c()
)


# set seed as I will be plotting random nights
set.seed(4444)

# ---- Here is a well-classified night (low error for both algorithms) ----
good = which(abs(merged$diff_sleeponset_hdcza) < 1 &
               abs(merged$diff_wakeup_hdcza) < 1 &
               abs(merged$diff_sleeponset_horangle) < 1 &
               abs(merged$diff_wakeup_horangle) < 1)

good = sample(good, size = 1)

ID = as.numeric(gsub("_t1", "", merged$ID[good]))
if (is.na(ID)) ID = as.numeric(gsub("_1_t1", ".1", merged$ID[good]))
t0 = merged$calendar_date[good]
time0 = as.POSIXct(paste(t0, "12:00:00"), tz = "Europe/Madrid")
time1 = as.POSIXct(time0 + (24 + 6)*3600, tz = "Europe/Madrid")
png("results/figures/figS3_example1.png", width = 8, height = 8, units = "in", res = 300)
plotnight(as.numeric(ID), time0, time1)
dev.off()




# ---- Here is a poorly classified night by HDCZA (large error) ----
badHDCZA = which(abs(merged$diff_sleeponset_hdcza) > 2 &
                   abs(merged$diff_wakeup_hdcza) > 2)
badHDCZA = sample(badHDCZA, size = 1)
ID = as.numeric(gsub("_t1", "", merged$ID[badHDCZA]))
t0 = merged$calendar_date[badHDCZA]
time0 = as.POSIXct(paste(t0, "12:00:00"), tz = "Europe/Madrid")
time1 = as.POSIXct(time0 + (24 + 6)*3600, tz = "Europe/Madrid")
png("results/figures/figS4_example2.png", width = 8, height = 8, units = "in", res = 300)
plotnight(as.numeric(ID), time0, time1)
dev.off()





# ---- Here is a poorly classified night by HorAngle (large error) ----
badHorAngle = which(abs(merged$diff_sleeponset_horangle) > 2 &
                      abs(merged$diff_wakeup_horangle) > 2)

badHorAngle = sample(badHorAngle, size = 1)

ID = as.numeric(gsub("_t1", "", merged$ID[badHorAngle]))
t0 = merged$calendar_date[badHorAngle]
time0 = as.POSIXct(paste(t0, "12:00:00"), tz = "Europe/Madrid")
time1 = as.POSIXct(time0 + (24 + 6)*3600, tz = "Europe/Madrid")
png("results/figures/figS5_example3.png", width = 8, height = 8, units = "in", res = 300)
plotnight(as.numeric(ID), time0, time1)
dev.off()

# ==============================================================================
# Script: generate_reference_spt_window.R
# Author: Jairo H. Migueles
# Date: 2025-05-05
#
# Purpose:
#   Generate a cleaned reference file containing Sleep Period Time Window (SPT-window)
#   estimates from wrist-worn accelerometer data (processed with GGIR Part 4),
#   guided by participant-reported sleep logs.
#
# Inputs:
#   - GGIR output (Part 4) for two studies:
#       - data/raw/output_activebrainsLOGwrist/results/QC/part4_nightsummary_sleep_full.csv
#       - data/raw/output_actibateLOGwrist/results/QC/part4_nightsummary_sleep_full.csv
#
# Process:
#   - Combines both datasets
#   - Cleans participant IDs by removing device-related labels (e.g., "wri", "hip")
#
# Output:
#   - data/processed/part4_nightsummary_sleep_full_reference.csv
#     This file is used as the ground truth in all evaluation and optimization routines.
#
# Notes:
#   - This file should be regenerated only if source GGIR outputs are updated.
#   - It is a required input for all model evaluation functions.
# ==============================================================================

# Load GGIR output (Part 4 night summary) from both studies
ground_truth_activebrains = read.csv("data/raw/output_activebrainsLOGwrist/results/QC/part4_nightsummary_sleep_full.csv")
ground_truth_actibate = read.csv("data/raw/output_actibateLOGwrist/results/QC/part4_nightsummary_sleep_full.csv")

# Combine data from both datasets
ground_truth = rbind(ground_truth_activebrains, ground_truth_actibate)

# Clean up participant IDs (remove device position labels)
ground_truth$ID = gsub("wri|wr|hip", "", ground_truth$ID, ignore.case = TRUE)

# Remove temporary dataframes
rm(ground_truth_actibate, ground_truth_activebrains)

# Save the combined summary as reference file
write.csv(
  ground_truth,
  file = "data/processed/part4_nightsummary_sleep_full_reference.csv",
  row.names = FALSE,
  na = ""
)

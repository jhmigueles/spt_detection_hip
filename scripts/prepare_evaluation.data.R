# ==============================================================================
# Script: prepare_evaluation_data.R
# Author: Jairo H. Migueles
# Date: 2025-05-21
#
# Purpose:
#   Load, clean, and merge the HDCZA, HorAngle, and reference SPT data.
#   Applies filters and prepares a unified data frame (`merged`) for analysis.
# ==============================================================================

# ---- Packages ----
library(dplyr)
library(tidyr)

# ---- Load data ----
hdcza = read.csv("data/processed/output_evaluationHDCZA/results/part4_nightsummary_sleep_cleaned.csv")
horangle = read.csv("data/processed/output_evaluationHorAngle/results/part4_nightsummary_sleep_cleaned.csv")
hdcza_default = read.csv("data/processed/output_evaluationDefaultHDCZA/results/part4_nightsummary_sleep_cleaned.csv")
ref = read.csv("data/processed/part4_nightsummary_sleep_full_reference.csv")

# ---- Clean reference data ----
ref = ref[ref$fraction_night_invalid < 0.33, ]
ref = ref[abs(ref$error_onset) < 1 & abs(ref$error_wake) < 1, ]
id_date = grep("^ID|calendar_date", colnames(ref))
colnames(ref)[-id_date] = paste0(colnames(ref)[-id_date], "_ref")

# ---- Standardize IDs ----
hdcza$ID = gsub("HIP", "", hdcza$ID, ignore.case = TRUE)
horangle$ID = gsub("HIP", "", horangle$ID, ignore.case = TRUE)
hdcza_default$ID = gsub("HIP", "", hdcza_default$ID, ignore.case = TRUE)

# ---- Merge data frames ----
spte = merge(hdcza, horangle, by = c("ID", "calendar_date"), suffixes = c("_hdcza", "_horangle"))
columns2rename = which(!colnames(hdcza_default) %in% c("ID", "calendar_date"))
colnames(hdcza_default)[columns2rename] = paste0(colnames(hdcza_default)[columns2rename], "_hdcza_default") 
spte = merge(spte, hdcza_default, by = c("ID", "calendar_date"))
merged = merge(spte, ref, by = c("ID", "calendar_date"))

# ---- Filter valid guider combinations ----
valid_guider = merged$guider_hdcza %in% c("HDCZA", "L512") & 
  merged$guider_horangle %in% c("HorAngle", "L512") & 
  merged$guider_ref == "sleeplog"
merged = merged[valid_guider, ]

# Compute errors for HDCZA and HorAngle
merged = merged %>%
  mutate(
    diff_sleeponset_hdcza = sleeponset_hdcza - sleeponset_ref,
    diff_wakeup_hdcza = wakeup_hdcza - wakeup_ref,
    diff_SptDuration_hdcza = SptDuration_hdcza - SptDuration_ref,

    diff_sleeponset_horangle = sleeponset_horangle - sleeponset_ref,
    diff_wakeup_horangle = wakeup_horangle - wakeup_ref,
    diff_SptDuration_horangle = SptDuration_horangle - SptDuration_ref,
    
    diff_sleeponset_hdcza_default = sleeponset_hdcza_default - sleeponset_ref,
    diff_wakeup_hdcza_default = wakeup_hdcza_default - wakeup_ref,
    diff_SptDuration_hdcza_default = SptDuration_hdcza_default - SptDuration_ref,

    mean_sleeponset_hdcza = (sleeponset_hdcza + sleeponset_ref) / 2,
    mean_wakeup_hdcza = (wakeup_hdcza + wakeup_ref) / 2,
    mean_SptDuration_hdcza = (SptDuration_hdcza + SptDuration_ref) / 2,

    mean_sleeponset_horangle = (sleeponset_horangle + sleeponset_ref) / 2,
    mean_wakeup_horangle = (wakeup_horangle + wakeup_ref) / 2,
    mean_SptDuration_horangle = (SptDuration_horangle + SptDuration_ref) / 2,
    
    mean_sleeponset_hdcza_default = (sleeponset_hdcza_default + sleeponset_ref) / 2,
    mean_wakeup_hdcza_default = (wakeup_hdcza_default + wakeup_ref) / 2,
    mean_SptDuration_hdcza_default = (SptDuration_hdcza_default + SptDuration_ref) / 2
  )

# ---- Remove unneeded environment objects ----
rm(hdcza, hdcza_default, horangle, ref, id_date, spte, valid_guider, columns2rename)


# save merged
save(merged, file = "results/merged_for_evaluation.RData")

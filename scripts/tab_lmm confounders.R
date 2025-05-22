# ========================================================================
# Script: lmm_confounds_analysis.R
# Author: Jairo H. Migueles
# Date: 2025-05-20
# Purpose:
#   - Fit linear mixed models to examine the effect of potential confounders
#     (e.g., age, sex, non-wear) on the error in SPT-window estimation from
#     two sleep detection algorithms (HDCZA and HorAngle).
#   - Prepare a clean, formatted summary table for reporting.
# ========================================================================



# ---- Packages ----
library(dplyr)
library(tidyr)
library(stringr)
library(officer)

# ---- Load Data ----
merged = agesex = NULL
source("scripts/generate_report_values.R")
source("scripts/prepare_evaluation.data.R")
agesex = vars$agesex

# ---- Combine agesex with merged ----
merged$ID = gsub("_t1", "",merged$ID)
merged$ID = gsub("_", ".",merged$ID)
merged$ID = as.numeric(merged$ID)

merged = merge(agesex, merged, by = "ID")

# age group
merged$AgeGroup = ifelse(merged$Age < 18, "Child", "Adult")
merged$AgeGroup = factor(merged$AgeGroup, levels = c("Adult", "Child"))

# Add daytype indicator
merged$wkday = weekdays(as.Date(merged$calendar_date), abbreviate = T)
merged$daytype = ifelse(merged$wkday %in% c("Fri","Sat"),
                          "Weekend", "Weekday")
merged$daytype = factor(merged$daytype)

# Categorize fraction night invalid from wrist and hip data
merged$nonwear_wrist_cat = cut(merged$fraction_night_invalid_ref,
  breaks = c(0, 0.001, 0.05, 0.10, 0.33),
  labels = c("none", "low", "moderate", "high"), right = F
)
merged$nonwear_hip_cat = cut(merged$fraction_night_invalid_hdcza,
  breaks = c(0, 0.001, 0.05, 0.10, 0.33),
  labels = c("none", "low", "moderate", "high"), right = F
)

# Flag when only one of the 2 devices are removed
merged$nonwear_mismatch_flag = as.numeric(
  (merged$fraction_night_invalid_ref > 0 &
     merged$fraction_night_invalid_hdcza == 0) |
  (merged$fraction_night_invalid_ref == 0 &
     merged$fraction_night_invalid_hdcza > 0)
)

# Mixed models to assess impact of potential confounders on the performance of the algorithms

lm_onsetHDCZA = lmerTest::lmer(diff_sleeponset_hdcza ~ AgeGroup + Sex +
                                    daytype + nonwear_wrist_cat +
                                    nonwear_hip_cat +
                                    nonwear_mismatch_flag + (1 | ID),
                                  data = merged)
lm_onsetHorAngle = lmerTest::lmer(diff_sleeponset_horangle ~ AgeGroup + Sex +
                                    daytype + nonwear_wrist_cat +
                                    nonwear_hip_cat +
                                    nonwear_mismatch_flag + (1 | ID),
                                  data = merged)
lm_wakeHDCZA = lmerTest::lmer(diff_wakeup_hdcza ~ AgeGroup + Sex +
                                    daytype + nonwear_wrist_cat +
                                    nonwear_hip_cat +
                                    nonwear_mismatch_flag + (1 | ID),
                                  data = merged)
lm_wakeHorAngle = lmerTest::lmer(diff_wakeup_horangle ~ AgeGroup + Sex +
                                    daytype + nonwear_wrist_cat +
                                    nonwear_hip_cat +
                                    nonwear_mismatch_flag + (1 | ID),
                                  data = merged)

# Function to extract regression summary
extract_model_summary = function(model, model_name) {
  broom.mixed::tidy(model, effects = "fixed") %>%
    select(term, estimate, std.error, statistic, p.value) %>%
    mutate(Model = model_name)  # Add model identifier
}

# Extract and combine results for all models
model_results = bind_rows(
  extract_model_summary(lm_onsetHDCZA, "Sleep Onset - HDCZA"),
  extract_model_summary(lm_onsetHorAngle, "Sleep Onset - HorAngle"),
  extract_model_summary(lm_wakeHDCZA, "Wake Time - HDCZA"),
  extract_model_summary(lm_wakeHorAngle, "Wake Time - HorAngle")
)

# Format p-values with significance levels
model_results = model_results %>%
  mutate(PVAL = case_when(
    p.value < 0.001 ~ "<0.001 ***",
    p.value < 0.01  ~ sprintf("%.3f **", p.value),
    p.value < 0.05  ~ sprintf("%.3f *", p.value),
    TRUE ~ sprintf("%.3f", p.value)
  ))

# Reshape to wide to facilitate visualization:

model_results_wide = model_results %>%
  mutate(
    outcome = case_when(
      str_detect(Model, "Onset") ~ "Sleep Onset",
      str_detect(Model, "Wake") ~ "Wake-up"
    ),
    method = case_when(
      str_detect(Model, "HDCZA") ~ "HDCZA",
      str_detect(Model, "HorAngle") ~ "HorAngle"
    )
  ) %>%
  select(outcome, term, method, estimate, std.error, statistic, PVAL) %>%
  pivot_wider(
    names_from = method,
    values_from = c(estimate, std.error, statistic, PVAL),
    names_glue = "{.value}_{method}"
  ) %>%
  relocate(contains("HDCZA"), .before = contains("HorAngle"))


# Create a lookup table for replacements
term_labels = c(
  "(Intercept)" = "Intercept",
  "AgeGroupChild" = "Age group (children)",
  "Sexfemale" = "Sex (female)",
  "daytypeWeekend" = "Weekend day",
  "nonwear_wrist_catlow" = "Wrist non-wear (low)",
  "nonwear_wrist_catmoderate" = "Wrist non-wear (moderate)",
  "nonwear_wrist_cathigh" = "Wrist non-wear (high)",
  "nonwear_hip_catlow" = "Hip non-wear (low)",
  "nonwear_hip_catmoderate" = "Hip non-wear (moderate)",
  "nonwear_hip_cathigh" = "Hip non-wear (high)",
  "nonwear_mismatch_flag" = "Non-wear mismatch"
)


# Apply replacements
model_results_wide$term = term_labels[model_results_wide$term]



# Define two-level header: Algorithm + Metric
header_map <- data.frame(
  col_keys = names(model_results_wide),
  algorithm = c(NA, NA, rep("HDCZA", 4), rep("HorAngle", 4)),
  metric = c(
    "Outcome", "Term",
    "Estimate", "Std. Error", "t Value", "P Value",
    "Estimate", "Std. Error", "t Value", "P Value"
  ),
  stringsAsFactors = FALSE
)

# Build flextable with only TWO header rows
model_results_wide$outcome[duplicated(model_results_wide$outcome)] = NA

ft <- flextable(model_results_wide) %>%
  set_header_df(mapping = header_map, key = "col_keys") %>%
  merge_h(part = "header") %>%
  
  # Align headers
  align(j = 3:6, align = "center", part = "header") %>%
  align(j = 7:10, align = "center", part = "header") %>%
  align(j = 1:2, align = "left", part = "header") %>%
  
  # Format numbers and autofit
  colformat_double(j = 3:10, digits = 3) %>%
  autofit() %>%
  
  # Apply custom borders (correct usage)
  hline_top(part = "header", border = fp_border(color = "black", width = 2)) %>%
  hline_bottom(part = "header", border = fp_border(color = "black", width = 2)) %>%
  hline(i = grep("Wake", model_results_wide$outcome) - 1, 
        border = fp_border(color = "black", width = 1)) %>%
  
  # Bold significant p-values
  bold(j = 3:6, i = which(model_results_wide$PVAL_HDCZA < 0.05), part = "body") %>%
  bold(j = 7:10, i = which(model_results_wide$PVAL_HorAngle < 0.05), part = "body")


# Display the flextable
lmm_confounders_results = model_results
save(ft, lmm_confounders_results,
     file = "results/tables/tabS2_LMM models for confounder effects.RData")


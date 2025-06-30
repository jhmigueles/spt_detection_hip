# ==============================================================================
# Script: generate_error_distribution_table.R
# Author: Jairo H. Migueles
# Date: 2025-05-21
#
# Purpose:
#   Generate a summary table showing the distribution of nights by absolute 
#   error ranges in sleep onset and wake-up time estimation, for three algorithms:
#   HDCZA default, HDCZA optimised and HorAngle optimised.
#
# This script performs the following:
# - Loads preprocessed evaluation data from an external script.
# - Computes the number and percentage of nights within defined error bins.
# - Creates a formatted table summarizing algorithm performance.
# - Saves the table object as an RData file for reporting.
#
# Usage:
#   source("generate_error_distribution_table.R")
# ==============================================================================

# ---- Packages ----
library(flextable)
library(officer)

# ---- Load data ----
merged = NULL
load("results/merged_for_evaluation.RData")

# Total data points
n_total = nrow(merged)

# ---- Helper function to compute n and % for thresholds ----
get_stats = function(vec, threshold1, threshold2) {
  n = sum(abs(vec) >= threshold1 & abs(vec) < threshold2, na.rm = TRUE)
  pct = round(100 * n / n_total, 1)
  paste0(n, ", ", pct, "%")
}

# ---- Build summary table data ----
table_data = tibble::tibble(
  Outcome = c("Sleep onset", rep("", 4), "Wake-up", rep("", 4)),
  `Error criteria` = rep(c("[0, 0.5) h",
                           "[0.5, 1) h",
                           "[1, 2) h",
                           "[2, 5) h",
                           "[5, Inf) h"), 2),
  # `HDCZA, default (n, %)` = c(
  #   get_stats(merged$diff_sleeponset_hdcza_default, 0, 0.5),
  #   get_stats(merged$diff_sleeponset_hdcza_default, 0.5, 1),
  #   get_stats(merged$diff_sleeponset_hdcza_default, 1, 2),
  #   get_stats(merged$diff_sleeponset_hdcza_default, 2, 5),
  #   get_stats(merged$diff_sleeponset_hdcza_default, 5, Inf),
  #   get_stats(merged$diff_wakeup_hdcza_default, 0, 0.5),
  #   get_stats(merged$diff_wakeup_hdcza_default, 0.5, 1),
  #   get_stats(merged$diff_wakeup_hdcza_default, 1, 2),
  #   get_stats(merged$diff_wakeup_hdcza_default, 2, 5),
  #   get_stats(merged$diff_wakeup_hdcza_default, 5, Inf)
  # ),
  `HDCZA, optimised (n, %)` = c(
    get_stats(merged$diff_sleeponset_hdcza, 0, 0.5),
    get_stats(merged$diff_sleeponset_hdcza, 0.5, 1),
    get_stats(merged$diff_sleeponset_hdcza, 1, 2),
    get_stats(merged$diff_sleeponset_hdcza, 2, 5),
    get_stats(merged$diff_sleeponset_hdcza, 5, Inf),
    get_stats(merged$diff_wakeup_hdcza, 0, 0.5),
    get_stats(merged$diff_wakeup_hdcza, 0.5, 1),
    get_stats(merged$diff_wakeup_hdcza, 1, 2),
    get_stats(merged$diff_wakeup_hdcza, 2, 5),
    get_stats(merged$diff_wakeup_hdcza, 5, Inf)
  ),
  `HorAngle (n, %)` = c(
    get_stats(merged$diff_sleeponset_horangle, 0, 0.5),
    get_stats(merged$diff_sleeponset_horangle, 0.5, 1),
    get_stats(merged$diff_sleeponset_horangle, 1, 2),
    get_stats(merged$diff_sleeponset_horangle, 2, 5),
    get_stats(merged$diff_sleeponset_horangle, 5, Inf),
    get_stats(merged$diff_wakeup_horangle, 0, 0.5),
    get_stats(merged$diff_wakeup_horangle, 0.5, 1),
    get_stats(merged$diff_wakeup_horangle, 1, 2),
    get_stats(merged$diff_wakeup_horangle, 2, 5),
    get_stats(merged$diff_wakeup_horangle, 5, Inf)
  )
)

# ---- Create flextable ----
ft = flextable(table_data) %>%
  set_caption("Distribution of nights classified by the error committed by each algorithm in the detection of sleep onset and wake-up times.") %>%
  autofit() %>%
  # Apply custom borders (correct usage)
  hline_top(part = "header", border = fp_border(color = "black", width = 2)) %>%
  hline_bottom(part = "header", border = fp_border(color = "black", width = 2)) %>%
  hline(i = grep("Wake-up", table_data$Outcome) - 1, 
        border = fp_border(color = "black", width = 1)) 
  


# save
save(ft, table_data, file = "results/tables/tab2_nights_by_error.RData")

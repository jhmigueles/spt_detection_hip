# ==============================================================================
# Script: tab_quintile_confusion.R
# Author: Jairo H. Migueles
# Date: 2025-09-01
#
# Purpose:
#   Create supplement tables showing confusion matrices for quintile
#   classification of SPT duration for HDCZA and HorAngle (vs. reference).
#   - Quintiles are defined from the reference SPT distribution.
#   - Cells show n and row % to highlight "near-miss" misclassifications.
#   - Captions include weighted Cohen's kappa (squared weights).
#
# Usage:
#   source("generate_quintile_confusion_tables.R")
# ==============================================================================

# ---- Packages ----
library(dplyr)
library(tidyr)
library(flextable)
library(officer)
library(irr)

# ---- Load data ----
merged <- NULL
load("results/merged_for_evaluation.RData")   # must contain merged with SptDuration_ref and estimates

# ---- Helpers ----
make_breaks_strict <- function(ref, k = 5) {
  br <- as.numeric(quantile(ref, probs = seq(0, 1, length.out = k + 1), na.rm = TRUE, type = 7))
  # ensure strictly increasing (handles ties)
  eps <- .Machine$double.eps
  for (i in 2:length(br)) if (br[i] <= br[i - 1]) br[i] <- br[i - 1] + eps
  br
}

quintile_factor <- function(x, breaks, labels = paste0("Q", 1:5)) {
  cut(x, breaks = breaks, include.lowest = TRUE, right = TRUE, labels = labels)
}

weighted_kappa_sqd <- function(ref_q, est_q) {
  keep <- !is.na(ref_q) & !is.na(est_q)
  irr::kappa2(cbind(ref_q[keep], est_q[keep]), weight = "squared")
}

confusion_table_df <- function(ref_q, est_q, labels = paste0("Q", 1:5)) {
  keep <- !is.na(ref_q) & !is.na(est_q)
  ref_q <- ref_q[keep]; est_q <- est_q[keep]
  cm <- as.data.frame.matrix(table(Reference = ref_q, Estimated = est_q))
  cm <- cm[labels, labels, drop = FALSE]  # enforce order
  # add row % formatting "n, xx.x%"
  row_tot <- rowSums(cm)
  cm_fmt <- cm
  for (i in seq_len(nrow(cm_fmt))) {
    for (j in seq_len(ncol(cm_fmt))) {
      pct <- if (row_tot[i] > 0) 100 * cm[i, j] / row_tot[i] else NA_real_
      cm_fmt[i, j] <- sprintf("%d, %.1f%%", cm[i, j], pct)
    }
  }
  cm_fmt <- tibble::tibble(`Reference quintile` = rownames(cm_fmt), cm_fmt)
  rownames(cm_fmt) <- NULL
  list(df_fmt = cm_fmt, n = sum(keep))
}

build_confusion_flextable <- function(cm_fmt,
                                      caption_text,
                                      add_totals_hline = NULL) {
  ft <- flextable(cm_fmt) %>%
    set_caption(caption_text) %>%
    autofit() %>%
    hline_top(part = "header", border = fp_border(color = "black", width = 2)) %>%
    hline_bottom(part = "header", border = fp_border(color = "black", width = 2))
  
  if (!is.null(add_totals_hline)) {
    ft <- hline(i = add_totals_hline, border = fp_border(color = "black", width = 1))
  }
  ft
}

# ---- Build common quintile breaks from the reference only ----
q_breaks <- make_breaks_strict(merged$SptDuration_ref, k = 5)
q_labels  <- paste0("Q", 1:5)

ref_q <- quintile_factor(merged$SptDuration_ref, q_breaks, q_labels)

# ---- HDCZA ----
est_q_hdcza <- quintile_factor(merged$SptDuration_hdcza, q_breaks, q_labels)
kap_hdcza <- weighted_kappa_sqd(ref_q, est_q_hdcza)
kap_val_hdcza <- round(kap_hdcza$value, 3)
kap_p_hdcza <- ifelse(kap_hdcza$p.value < .001, "<0.001", sprintf("%.3f", kap_hdcza$p.value))
cm_hdcza <- confusion_table_df(ref_q, est_q_hdcza, q_labels)

cap_hdcza <- paste0(
  "Confusion matrix for quintile classification of SPT duration (HDCZA vs. reference). ",
  "Cells show n, row %. Weighted Cohen's kappa (squared) = ", kap_val_hdcza,
  ", p ", kap_p_hdcza, ". N = ", cm_hdcza$n, "."
)

ft_hdcza <- build_confusion_flextable(
  cm_fmt = cm_hdcza$df_fmt,
  caption_text = "",
  add_totals_hline = NULL
)

# ---- HorAngle ----
est_q_hor <- quintile_factor(merged$SptDuration_horangle, q_breaks, q_labels)
kap_hor <- weighted_kappa_sqd(ref_q, est_q_hor)
kap_val_hor <- round(kap_hor$value, 3)
kap_p_hor <- ifelse(kap_hor$p.value < .001, "<0.001", sprintf("%.3f", kap_hor$p.value))
cm_hor <- confusion_table_df(ref_q, est_q_hor, q_labels)

cap_horangle <- paste0(
  "Confusion matrix for quintile classification of SPT duration (HorAngle vs. reference). ",
  "Cells show n, row %. Weighted Cohen's kappa (squared) = ", kap_val_hor,
  ", p ", kap_p_hor, ". N = ", cm_hor$n, "."
)

ft_horangle <- build_confusion_flextable(
  cm_fmt = cm_hor$df_fmt,
  caption_text = "",
  add_totals_hline = NULL
)

# ---- Save tables ----
dir.create("results/tables", showWarnings = FALSE, recursive = TRUE)
save(ft_hdcza, cap_hdcza, file = "results/tables/tabS_quintile_confusion_HDCZA.RData")
save(ft_horangle, cap_horangle, file = "results/tables/tabS_quintile_confusion_HorAngle.RData")

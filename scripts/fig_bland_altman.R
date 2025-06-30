# ==============================================================================
# Script: plot_bland_altman.R
# Author: Jairo H. Migueles
# Date: 2025-05-21
#
# Purpose:
#   Generate Bland-Altman plots for SPT agreement analysis and save combined figure.
# ==============================================================================

# ---- Packages ----
library(ggplot2)
library(patchwork)

# ---- Load Data ----
merged = bland_altman_plot = NULL
source("scripts/prepare_evaluation.data.R")
source("scripts/functions/bland_altman_plot.R")


# ---- Plot comparisons ----

# Top row
ba_sleeponset_hdcza_default = bland_altman_plot(merged$sleeponset_ref, merged$sleeponset_hdcza_default,
                                                title = "HDCZA (default)", ylim = c(-12, 16),
                                                outcome = "Sleep Onset Time", draw_xlab = FALSE, draw_ylab = TRUE)

ba_sleeponset_hdcza = bland_altman_plot(merged$sleeponset_ref, merged$sleeponset_hdcza,
                                        title = "HDCZA (optimised)", ylim = c(-12, 16),
                                        outcome = "Sleep Onset Time", draw_xlab = FALSE, draw_ylab = TRUE)

ba_sleeponset_horangle = bland_altman_plot(merged$sleeponset_ref, merged$sleeponset_horangle,
                                           title = "HorAngle", ylim = c(-12, 16),
                                           outcome = "Sleep Onset Time", draw_xlab = FALSE, draw_ylab = FALSE)

# Middle row
ba_wakeup_hdcza_default = bland_altman_plot(merged$wakeup_ref, merged$wakeup_hdcza_default,
                                            title = "", ylim = c(-12, 16),
                                            outcome = "Wake-up Time", draw_xlab = FALSE, draw_ylab = TRUE)
ba_wakeup_hdcza = bland_altman_plot(merged$wakeup_ref, merged$wakeup_hdcza,
                                    title = "", ylim = c(-12, 16),
                                    outcome = "Wake-up Time", draw_xlab = FALSE, draw_ylab = TRUE)

ba_wakeup_horangle = bland_altman_plot(merged$wakeup_ref, merged$wakeup_horangle,
                                       title = "", ylim = c(-12, 16),
                                       outcome = "Wake-up Time", draw_xlab = FALSE, draw_ylab = FALSE)


# Bottom row
ba_spt_hdcza_default = bland_altman_plot(merged$SptDuration_ref, merged$SptDuration_hdcza_default,
                                         title = "", ylim = c(-10, 10),
                                         outcome = "Sleep Period Time", draw_xlab = TRUE, draw_ylab = TRUE)

ba_spt_hdcza = bland_altman_plot(merged$SptDuration_ref, merged$SptDuration_hdcza,
                                 title = "", ylim = c(-10, 10),
                                 outcome = "Sleep Period Time", draw_xlab = TRUE, draw_ylab = TRUE)

ba_spt_horangle = bland_altman_plot(merged$SptDuration_ref, merged$SptDuration_horangle,
                                    title = "", ylim = c(-10, 10),
                                    outcome = "Sleep Period Time", draw_xlab = TRUE, draw_ylab = FALSE)


# ---- Save combined plot ----
png("results/figures/fig3_BlandAltman.png", res = 300, width = 8, height = 8, units = "in")
(ba_sleeponset_hdcza + ba_sleeponset_horangle) /
  (ba_wakeup_hdcza + ba_wakeup_horangle) /
  (ba_spt_hdcza + ba_spt_horangle)
dev.off()


png("results/figures/figS6_BlandAltmanDefaultHDCZA.png", res = 300, width = 6, height = 8, units = "in")
ba_sleeponset_hdcza_default /
  ba_wakeup_hdcza_default /
  ba_spt_hdcza_default
dev.off()

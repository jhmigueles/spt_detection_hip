# ==============================================================================
# Script: plot_bland_altman.R
# Author: Jairo H. Migueles
# Date: 2025-05-21
#
# Purpose:
#   Generate Bland-Altman plots for SPT agreement analysis and save combined figure.
# ==============================================================================

# ---- Load Data ----
merged = bland_altman_plot = NULL
source("scripts/prepare_evaluation.data.R")
source("scripts/functions/bland_altman_plot.R")


# ---- Plot comparisons ----
ba_sleeponset_hdcza = bland_altman_plot(merged$sleeponset_ref, merged$sleeponset_hdcza,
                                        "HDCZA: Sleep Onset", alg = "HDCZA", ylim = c(-12, 16))

ba_sleeponset_horangle = bland_altman_plot(merged$sleeponset_ref, merged$sleeponset_horangle,
                                           "HorAngle: Sleep Onset", alg = "HorAngle", ylim = c(-12, 16))

ba_wakeup_hdcza = bland_altman_plot(merged$wakeup_ref, merged$wakeup_hdcza,
                                    "HDCZA: Wake-up Time", alg = "HDCZA", ylim = c(-12, 16))

ba_wakeup_horangle = bland_altman_plot(merged$wakeup_ref, merged$wakeup_horangle,
                                       "HorAngle: Wake-up Time", alg = "HorAngle", ylim = c(-12, 16))

ba_spt_hdcza = bland_altman_plot(merged$SptDuration_ref, merged$SptDuration_hdcza,
                                 "HDCZA: Sleep Period Time", alg = "HDCZA", ylim = c(-10, 10))

ba_spt_horangle = bland_altman_plot(merged$SptDuration_ref, merged$SptDuration_horangle,
                                    "HorAngle: Sleep Period Time", alg = "HorAngle", ylim = c(-10, 10))

# ---- Save combined plot ----
png("results/figures/fig3_BlandAltman.png", res = 300, width = 8, height = 10, units = "in")
(ba_sleeponset_hdcza + ba_sleeponset_horangle) /
  (ba_wakeup_hdcza + ba_wakeup_horangle) /
  (ba_spt_hdcza + ba_spt_horangle)
dev.off()

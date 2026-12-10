# ==============================================================================
# 04_agreement.R
# Agreement between each algorithm and the reference, taking into account that
# participants contributed several nights: mean bias (mixed model), limits of
# agreement for repeated measurements, RMSE, Q-Q plots and Bland-Altman figures.
# Reviewer comments: R2.2, R2.3, R2.8e, R3.5.
# Manuscript: Figure 3, Table 2, Table S8, Figures S6-S7.
# Run from the project root after 01_optimisation.R.
# Outputs (r1/results/): agreement_r1.csv and figures/
# ==============================================================================

B_BOOT = 2000   # bootstrap replicates for LoA CIs (set to 0 for a quick run)

library(data.table)
library(ggplot2)
source("submission/Scientific Reports/r1/scripts/functions_r1.R")

merged = build_merged()
algos = c(hdcza = "HDCZA (optimised)", horangle = "HorAngle", hdcza_default = "HDCZA (default)")
outs = c(sleeponset = "Sleep onset", wakeup = "Wake-up time", SptDuration = "SPT duration")

res = list()
for (a in names(algos)) for (v in names(outs)) {
  d = merged[[paste0("diff_", v, "_", a)]] * 60   # minutes
  r = agreement_rm(d, merged$ID, B = B_BOOT)
  r$p_unpaired_original = t.test(merged[[paste0(v, "_", a)]], merged[[paste0(v, "_ref")]])$p.value
  r$shapiro_p = shapiro.test(d)$p.value
  res[[length(res) + 1]] = cbind(algorithm = algos[[a]], outcome = outs[[v]], r)
}
res = rbindlist(res, fill = TRUE)
num = names(res)[sapply(res, is.numeric)]
res[, (num) := lapply(.SD, function(x) round(x, 3)), .SDcols = num]
print(res[, .(algorithm, outcome, n_nights, n_participants, bias, bias_lo, bias_hi, bias_p,
              loa_lo, loa_hi, loa_naive_lo, loa_naive_hi, rmse_pooled, p_unpaired_original)])
fwrite(res, "submission/Scientific Reports/r1/results/agreement_r1.csv")

# ---- Text helper: copy-paste sentences for the Results ----
for (i in seq_len(nrow(res))) with(res[i], cat(sprintf(
  "%s - %s: bias %.0f min (95%% CI %.0f to %.0f; P = %.3f); LoA %.0f to %.0f min; RMSE %.1f min\n",
  algorithm, outcome, bias, bias_lo, bias_hi, bias_p, loa_lo, loa_hi, rmse_pooled)))

# ---- Q-Q plots ----
long = rbindlist(lapply(names(algos), function(a) rbindlist(lapply(names(outs), function(v)
  data.table(algorithm = algos[[a]], outcome = outs[[v]], d = merged[[paste0("diff_", v, "_", a)]] * 60)))))
g = ggplot(long, aes(sample = d)) + stat_qq(alpha = .4, size = .8) + stat_qq_line(colour = "red") +
  facet_grid(algorithm ~ outcome) + labs(x = "Theoretical quantiles", y = "Difference (min)") + theme_minimal()
ggsave("submission/Scientific Reports/r1/results/figures/qq_differences.png", g, width = 9, height = 7, dpi = 300)

# ---- Revised Bland-Altman figures (Figure 3 and Figure S6) ----
ba = function(a, v, show_x = TRUE, show_y = TRUE, wrap_x = FALSE) {
  r = res[algorithm == algos[[a]] & outcome == outs[[v]]]
  df = data.frame(m = (merged[[paste0(v, "_", a)]] + merged[[paste0(v, "_ref")]]) / 2,
                  d = merged[[paste0("diff_", v, "_", a)]] * 60)
  xl = if (v == "SptDuration") "Mean of reference and algorithm (h)" else
    paste0("Mean of reference and algorithm", if (wrap_x) "\n" else " ",
           "(clock time, h since preceding midnight)")
  ggplot(df, aes(m, d)) + geom_point(alpha = .5, size = 1) +
    geom_hline(yintercept = r$bias, colour = "blue") +
    geom_hline(yintercept = c(r$loa_lo, r$loa_hi), colour = "red", linetype = "dashed") +
    annotate("label", x = Inf, y = c(r$loa_hi, r$bias, r$loa_lo), hjust = 1.05,
             label = sprintf(c("Upper LoA: %.0f min", "Bias: %.0f min", "Lower LoA: %.0f min"),
                             c(r$loa_hi, r$bias, r$loa_lo)), size = 3, label.size = 0, alpha = .7) +
    labs(title = paste(algos[[a]], "-", outs[[v]]), x = if (show_x) xl else NULL,
         y = if (show_y) "Algorithm - reference (min)" else NULL) +
    theme_minimal(base_size = 10)
}
if (requireNamespace("patchwork", quietly = TRUE)) {
  library(patchwork)
  p = (ba("hdcza", "sleeponset") | ba("horangle", "sleeponset", show_y = FALSE)) /
      (ba("hdcza", "wakeup") | ba("horangle", "wakeup", show_y = FALSE)) /
      (ba("hdcza", "SptDuration") | ba("horangle", "SptDuration", show_y = FALSE))
  ggsave("submission/Scientific Reports/r1/results/figures/fig3_BlandAltman_r1.png", p, width = 10, height = 11, dpi = 300)
  # Figure S6: panels side by side, so the long x-axis titles go on two lines
  p6 = ba("hdcza_default", "sleeponset", wrap_x = TRUE) |
       ba("hdcza_default", "wakeup", show_y = FALSE, wrap_x = TRUE) |
       ba("hdcza_default", "SptDuration", show_y = FALSE)
  ggsave("submission/Scientific Reports/r1/results/figures/figS6_BlandAltmanDefaultHDCZA_r1.png", p6, width = 13, height = 4.5, dpi = 300)
}

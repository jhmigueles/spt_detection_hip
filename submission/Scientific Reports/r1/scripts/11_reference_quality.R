# ==============================================================================
# 11_reference_quality.R
# Exploratory: do the large errors come from the hip or from the reference?
#   A) Accuracy according to the quality of the reference night (how close the
#      reference is to the diary, and wrist non-wear).
#   B) In nights with errors > 2 h, how far the hip and the reference are from the diary.
#   C) Agreement of the hip algorithms with the diary as a second reference.
# Reviewer comments: R2.8d, R3. Manuscript: Results, Tables S11-S13.
# Run from the project root after 01_optimisation.R.
# Outputs (r1/results/): reference_quality_r1.csv, reference_quality_lmm_r1.csv,
# large_error_triangulation_r1.csv, agreement_vs_diary_r1.csv
# ==============================================================================
library(data.table)
library(lmerTest)
source("submission/Scientific Reports/r1/scripts/functions_r1.R")
OUT = "submission/Scientific Reports/r1/results"

m = as.data.table(build_merged(ref_error_filter = FALSE))
m[, ref_diary_diff_min := 60 * pmax(abs(error_onset_ref), abs(error_wake_ref))]
m[, tier_diary := cut(ref_diary_diff_min, c(-Inf, 15, 30, 60, Inf), right = FALSE,
                      labels = c("<15 min", "15-30 min", "30-60 min", ">=60 min (excluded in main)"))]
m[, tier_nonwear := factor(fifelse(is.na(nonwear_perc_spt_ref), "not available (first night)",
                                   fifelse(nonwear_perc_spt_ref > 0, "wrist non-wear in SPT > 0", "no wrist non-wear in SPT")),
                           levels = c("no wrist non-wear in SPT", "wrist non-wear in SPT > 0", "not available (first night)"))]
# Main-analysis nights (same rule as the main analysis: reference within 1 h of the diary)
mm = m[ref_diary_diff_min < 60]
algos = c(hdcza = "HDCZA (optimised)", horangle = "HorAngle (optimised)", hdcza_default = "HDCZA (default)")
outs = c(sleeponset = "Sleep onset", wakeup = "Wake-up time", SptDuration = "SPT duration")

err_summ = function(d) {
  d = 60 * d
  data.table(n_nights = sum(!is.na(d)), bias = mean(d, na.rm = TRUE), mae = mean(abs(d), na.rm = TRUE),
             median_ae = median(abs(d), na.rm = TRUE), pct_gt_120 = 100 * mean(abs(d) > 120, na.rm = TRUE),
             loa_naive_lo = mean(d, na.rm = TRUE) - 1.96 * sd(d, na.rm = TRUE),
             loa_naive_hi = mean(d, na.rm = TRUE) + 1.96 * sd(d, na.rm = TRUE))
}

# ---- A) Accuracy by reference-quality tier ----
res = list(); lmm = list()
for (tv in c("tier_diary", "tier_nonwear")) for (a in names(algos)) for (v in names(outs)) {
  dcol = paste0("diff_", v, "_", a)
  d0 = if (tv == "tier_diary") m else mm   # diary tiers shown for all nights, non-wear tiers for main nights
  r = d0[, err_summ(get(dcol)), by = .(tier = get(tv))][order(tier)]
  res[[length(res) + 1]] = cbind(tier_variable = tv, algorithm = algos[[a]], outcome = outs[[v]], r)
  dd = droplevels(data.frame(abs_err = 60 * abs(mm[[dcol]]), tier = mm[[tv]], ID = mm$ID))   # main-analysis nights only
  fit = tryCatch(lmer(abs_err ~ tier + (1 | ID), data = dd), error = function(e) NULL)
  if (!is.null(fit)) {
    an = anova(fit)
    cf = summary(fit)$coefficients
    lmm[[length(lmm) + 1]] = data.table(tier_variable = tv, algorithm = algos[[a]], outcome = outs[[v]],
                                        term = rownames(cf), estimate_min = cf[, 1], p = cf[, 5],
                                        overall_p = an[["Pr(>F)"]][1])
  }
}
res = rbindlist(res); lmm = rbindlist(lmm)
num = names(res)[sapply(res, is.numeric)]; res[, (num) := lapply(.SD, round, 1), .SDcols = num]
print(res[outcome == "SPT duration"])
print(lmm[term != "(Intercept)" & outcome == "SPT duration"])
fwrite(res, file.path(OUT, "reference_quality_r1.csv"))
fwrite(lmm, file.path(OUT, "reference_quality_lmm_r1.csv"))

# ---- B) Triangulation of large errors ----
tri = list()
for (a in c("hdcza", "horangle")) for (v in c("sleeponset", "wakeup")) {
  diary = if (v == "sleeponset") mm$guider_onset_ref else mm$guider_wakeup_ref
  big = abs(mm[[paste0("diff_", v, "_", a)]]) > 2
  hip_vs_diary = 60 * abs(mm[[paste0(v, "_", a)]] - diary)
  ref_vs_diary = 60 * abs(mm[[paste0(v, "_ref")]] - diary)
  tri[[length(tri) + 1]] = data.table(
    algorithm = algos[[a]], outcome = outs[[v]], n_large_error_nights = sum(big, na.rm = TRUE),
    median_hip_vs_diary_min = median(hip_vs_diary[big], na.rm = TRUE),
    median_ref_vs_diary_min = median(ref_vs_diary[big], na.rm = TRUE),
    pct_hip_more_than_1h_from_diary = 100 * mean(hip_vs_diary[big] > 60, na.rm = TRUE),
    pct_hip_closer_to_diary_than_ref = 100 * mean(hip_vs_diary[big] < ref_vs_diary[big], na.rm = TRUE))
}
tri = rbindlist(tri)
num = names(tri)[sapply(tri, is.numeric)]; tri[, (num) := lapply(.SD, round, 1), .SDcols = num]
print(tri)
fwrite(tri, file.path(OUT, "large_error_triangulation_r1.csv"))

# ---- C) Agreement with the diary as secondary reference ----
dia = list()
for (a in names(algos)) {
  d_on = mm[[paste0("sleeponset_", a)]] - mm$guider_onset_ref
  d_wk = mm[[paste0("wakeup_", a)]] - mm$guider_wakeup_ref
  d_spt = mm[[paste0("SptDuration_", a)]] - (mm$guider_wakeup_ref - mm$guider_onset_ref)
  for (v in names(outs)) {
    d = switch(v, sleeponset = d_on, wakeup = d_wk, SptDuration = d_spt)
    dia[[length(dia) + 1]] = cbind(algorithm = algos[[a]], outcome = outs[[v]], err_summ(d))
  }
}
dia = rbindlist(dia)
num = names(dia)[sapply(dia, is.numeric)]; dia[, (num) := lapply(.SD, round, 1), .SDcols = num]
print(dia)
fwrite(dia, file.path(OUT, "agreement_vs_diary_r1.csv"))

# ==============================================================================
# 07_sensitivity_ref_filter.R
# Sensitivity analysis: agreement with and without excluding the nights in which
# the reference differed by 1 h or more from the sleep diary.
# Reviewer comment: R2.6b. Manuscript: Results, Table S7.
# Run from the project root after 01_optimisation.R.
# Output (r1/results/): sensitivity_ref_filter.csv
# ==============================================================================

library(data.table)
source("submission/Scientific Reports/r1/scripts/functions_r1.R")

m1 = build_merged(ref_error_filter = TRUE)
m0 = build_merged(ref_error_filter = FALSE)
cat("Nights with filter:", nrow(m1), "(", length(unique(m1$ID)), "participants )\n")
cat("Nights without filter:", nrow(m0), "(", length(unique(m0$ID)), "participants )\n")
cat("Nights removed by the filter:", nrow(m0) - nrow(m1), "\n")

# Distribution of the reference-vs-diary discrepancy in the unfiltered sample
cat("\n|error_onset| (h) quantiles:\n"); print(quantile(abs(m0$error_onset_ref), c(.5, .9, .95, .99, 1), na.rm = TRUE))
cat("|error_wake| (h) quantiles:\n"); print(quantile(abs(m0$error_wake_ref), c(.5, .9, .95, .99, 1), na.rm = TRUE))

res = list()
for (lab in c("with filter", "without filter")) {
  m = if (lab == "with filter") m1 else m0
  for (a in c("hdcza", "horangle")) for (v in c("sleeponset", "wakeup", "SptDuration")) {
    r = agreement_rm(m[[paste0("diff_", v, "_", a)]] * 60, m$ID, B = 0)
    res[[length(res) + 1]] = cbind(sample = lab, algorithm = a, outcome = v,
                                   r[, c("n_nights", "n_participants", "bias", "bias_lo", "bias_hi",
                                         "bias_p", "loa_lo", "loa_hi", "rmse_pooled")])
  }
}
res = rbindlist(res); num = names(res)[sapply(res, is.numeric)]
res[, (num) := lapply(.SD, round, 2), .SDcols = num]
print(res)
fwrite(res, "submission/Scientific Reports/r1/results/sensitivity_ref_filter.csv")

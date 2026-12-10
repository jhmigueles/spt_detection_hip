# ==============================================================================
# 06_lmm_confounders.R
# Are the errors related to age group, sex, day of the week or non-wear?
# Mixed models of the signed and the absolute errors (minutes).
# Non-wear per device: none (< 0.1% of the night), low (< 5%), moderate (< 10%)
# or high (< 33%); mismatch = non-wear in one device but not in the other.
# Reviewer comments: R2.1d, R2.8c, R3.4, R3.6. Manuscript: Results, Table S4.
# Run from the project root after 01_optimisation.R.
# Outputs (r1/results/): tabS4_lmm_r1.csv, tabS4_category_freq.csv, tabS4_model_n.csv
# ==============================================================================

library(data.table)
source("submission/Scientific Reports/r1/scripts/functions_r1.R")

load("results/report_vars.RData")
agesex = as.data.table(vars$agesex)
merged = as.data.table(build_merged())
merged[, IDnum := as.numeric(gsub("_", ".", gsub("_t1", "", ID)))]
merged = merge(merged, agesex, by.x = "IDnum", by.y = "ID", all.x = TRUE)
cat("Nights without age/sex:", sum(is.na(merged$Sex)), "\n")

merged[, AgeGroup := factor(ifelse(Age < 18, "Child", "Adult"), levels = c("Adult", "Child"))]
merged[, Sex := factor(Sex, levels = c("male", "female"))]
invisible(Sys.setlocale("LC_TIME", "C"))   # English weekday names for weekdays() below
merged[, daytype := factor(ifelse(weekdays(as.Date(calendar_date), abbreviate = TRUE) %in% c("Fri", "Sat"),
                                  "Weekend", "Weekday"), levels = c("Weekday", "Weekend"))]
# Weekend = Friday and Saturday nights
brks = c(0, 0.001, 0.05, 0.10, 0.33); labs = c("none", "low", "moderate", "high")
merged[, nonwear_wrist_cat := cut(fraction_night_invalid_ref, brks, labs, right = FALSE)]
merged[, nonwear_hip_cat := cut(fraction_night_invalid_hdcza, brks, labs, right = FALSE)]
merged[, nonwear_mismatch_flag := as.numeric((fraction_night_invalid_ref > 0 & fraction_night_invalid_hdcza == 0) |
                                             (fraction_night_invalid_ref == 0 & fraction_night_invalid_hdcza > 0))]

# ---- Category frequencies ----
freq = rbind(
  merged[, .(variable = "Age group", level = as.character(AgeGroup)), ][, .N, by = .(variable, level)],
  merged[, .(variable = "Sex", level = as.character(Sex))][, .N, by = .(variable, level)],
  merged[, .(variable = "Day type", level = as.character(daytype))][, .N, by = .(variable, level)],
  merged[, .(variable = "Wrist non-wear", level = as.character(nonwear_wrist_cat))][, .N, by = .(variable, level)],
  merged[, .(variable = "Hip non-wear", level = as.character(nonwear_hip_cat))][, .N, by = .(variable, level)],
  merged[, .(variable = "Non-wear mismatch", level = as.character(nonwear_mismatch_flag))][, .N, by = .(variable, level)])
print(freq)
fwrite(freq, "submission/Scientific Reports/r1/results/tabS4_category_freq.csv")
cat("Check daytype: if only one level appears, check the locale (LC_TIME).\n")

# ---- Models: signed and absolute error (minutes), random intercept per participant ----
fml = ~ AgeGroup + Sex + daytype + nonwear_wrist_cat + nonwear_hip_cat + nonwear_mismatch_flag + (1 | ID)
fit = function(y) lmerTest::lmer(update(fml, paste(y, "~ .")), data = merged)
tidy = function(m, name) {
  co = as.data.frame(summary(m)$coefficients)
  data.table(model = name, term = rownames(co), estimate_min = co$Estimate, se = co$`Std. Error`,
             df = co$df, t = co$`t value`, p = co$`Pr(>|t|)`)
}
mods = list(); nn = list(); out = list()
for (a in c("hdcza", "horangle")) for (v in c("sleeponset", "wakeup")) {
  merged[, y_signed := get(paste0("diff_", v, "_", a)) * 60]
  merged[, y_abs := abs(y_signed)]
  for (type in c("signed", "absolute")) {
    nm = paste(a, v, type, sep = "_")
    m = fit(if (type == "signed") "y_signed" else "y_abs")
    out[[nm]] = tidy(m, nm)
    nn[[nm]] = data.table(model = nm, n_nights = nobs(m), n_participants = lme4::ngrps(m)[["ID"]])
  }
}
tab = rbindlist(out); tab[, (3:7) := lapply(.SD, round, 3), .SDcols = 3:7]
print(tab)
print(rbindlist(nn))
fwrite(tab, "submission/Scientific Reports/r1/results/tabS4_lmm_r1.csv")
fwrite(rbindlist(nn), "submission/Scientific Reports/r1/results/tabS4_model_n.csv")
cat("Reference categories: Adult, male, weekday, no wrist non-wear, no hip non-wear, no mismatch.\n")

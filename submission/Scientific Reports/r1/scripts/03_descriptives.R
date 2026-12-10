# ==============================================================================
# 03_descriptives.R
# Sex and age of the participants, and descriptive statistics of sleep onset,
# wake-up time and SPT duration for the reference and both algorithms.
# Reviewer comments: R2.1c, R2.2. Manuscript: Methods, Results, Table S5.
# Run from the project root after 01_optimisation.R.
# Outputs (r1/results/): descriptives_sex_age.csv, descriptives_spt.csv
# ==============================================================================

library(data.table)
source("submission/Scientific Reports/r1/scripts/functions_r1.R")

load("results/report_vars.RData")   # vars$agesex (numeric ID, Sex, Age), from the original analysis
agesex = as.data.table(vars$agesex)
merged = as.data.table(build_merged())
merged[, IDnum := as.numeric(gsub("_", ".", gsub("_t1", "", ID)))]

# ---- (1) Sex and age ----
sexage = function(dt, label) {
  dt[, .(set = label, n = .N, n_missing_sex = sum(is.na(Sex)),
         n_female = sum(Sex == "female", na.rm = TRUE),
         pct_female = round(100 * mean(Sex == "female", na.rm = TRUE), 1),
         age_mean = round(mean(Age, na.rm = TRUE), 1), age_sd = round(sd(Age, na.rm = TRUE), 1)),
     by = .(cohort = ifelse(ID < 1000, "ActiveBrains (children)", "ACTIBATE (adults)"))]
}
d1 = rbind(sexage(agesex, "all participants with hip data"),
           sexage(agesex[ID %in% merged$IDnum], "test set, >=1 valid night"))
print(d1)
cat("NOTE: the submitted Methods said 41% girls / 65% women; the R1 manuscript uses 44/109 (40%) and 124/193 adults with sex data (64%).\n")
fwrite(d1, "submission/Scientific Reports/r1/results/descriptives_sex_age.csv")

# ---- (2) Sleep onset, wake-up time and SPT duration ----
# Clock times are hours since the midnight preceding the night (e.g. 25.5 = 01:30)
desc = function(x, clock) {
  q = quantile(x, c(.25, .5, .75), na.rm = TRUE)
  f = if (clock) h2clock else function(h) sprintf("%.2f h", h)
  c(median = f(q[2]), IQR = paste0(f(q[1]), " to ", f(q[3])),
    mean = f(mean(x, na.rm = TRUE)), SD_h = sprintf("%.2f", sd(x, na.rm = TRUE)),
    min = f(min(x, na.rm = TRUE)), max = f(max(x, na.rm = TRUE)))
}
pp = merged[, lapply(.SD, mean, na.rm = TRUE), by = ID,
            .SDcols = patterns("^(sleeponset|wakeup|SptDuration)_(ref|hdcza|horangle)$")]
rows = list()
for (lvl in c("night", "participant")) {
  dt = if (lvl == "night") merged else pp
  for (v in c("sleeponset", "wakeup", "SptDuration")) for (s in c("ref", "hdcza", "horangle")) {
    rows[[length(rows) + 1]] = data.table(level = lvl, n = nrow(dt), outcome = v, method = s,
                                          t(desc(dt[[paste0(v, "_", s)]], clock = v != "SptDuration")))
  }
}
d2 = rbindlist(rows)
print(d2)
fwrite(d2, "submission/Scientific Reports/r1/results/descriptives_spt.csv")

# ==============================================================================
# 12_pre_post_sleep_rest.R
# Exploratory: how often does the hip SPT window include rest before falling asleep
# or after waking up? A night is counted when the hip estimate is >= 2 h earlier
# (sleep onset) or later (wake-up) than the reference and the hip was lying during
# >= 80% of that interval. For these intervals, wrist activity is compared with
# wrist activity during the reference SPT window.
# Manuscript: Results, Discussion (limitations).
# Run from the project root after 01_optimisation.R.
# Output (r1/results/): pre_post_sleep_rest_r1.csv (summary only)
# ==============================================================================
library(data.table)
library(lmerTest)
source("submission/Scientific Reports/r1/scripts/functions_r1.R")
OUT = "submission/Scientific Reports/r1/results"
MIN_LYING = 0.8; MIN_ERR_H = 2
# Lying = |angle of the longitudinal axis| below the optimised HorAngle threshold
e_opt = new.env(); load(file.path(OUT, "optimization_results_r1.RData"), envir = e_opt)
LYING_DEG = e_opt$res_HorAngle_r1$params$threshold
cat("Lying threshold (optimised HorAngle_threshold):", LYING_DEG, "degrees\n")

m = as.data.table(build_merged())
hipf = c(dir("data/raw/output_activeBrainsHip/meta/basic", full.names = TRUE),
         dir("data/raw/output_actibateHip/meta/basic", full.names = TRUE))
wrf = c(dir("data/raw/output_activebrainsLOGwrist/meta/basic", full.names = TRUE),
        dir("data/raw/output_actibateLOGwrist/meta/basic", full.names = TRUE))
load_ms = function(f) {  # 5-s metrics with clock time (hours since the night's midnight added later)
  M = NULL; load(f)
  ms = as.data.table(M$metashort)
  ms[, t := as.POSIXct(substr(timestamp, 1, 19), format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")]
  ms
}
find_file = function(files, id, tag) files[grepl(paste0("^meta_", id, tag), basename(files))][1]

ev = list()
for (id in unique(m$ID)) {
  hip = load_ms(find_file(hipf, id, "(hip|HIP|\\.csv)")); wr = NULL
  for (r in which(m$ID == id)) {
    x = m[r]; d0 = as.POSIXct(paste(x$calendar_date, "00:00:00"), tz = "UTC")
    for (a in c("hdcza", "horangle")) for (v in c("sleeponset", "wakeup")) {
      est = x[[paste0(v, "_", a)]]; ref = x[[paste0(v, "_ref")]]; err = est - ref
      type = if (v == "sleeponset" && err <= -MIN_ERR_H) "pre-sleep" else if (v == "wakeup" && err >= MIN_ERR_H) "post-wake" else NA
      if (is.na(type)) next
      h = as.numeric(hip$t - d0, units = "hours"); s = h >= min(est, ref) & h < max(est, ref)
      lying = mean(abs(hip$angley[s]) < LYING_DEG)
      if (lying < MIN_LYING) next
      if (is.null(wr)) wr = load_ms(find_file(wrf, id, "(wr|WRI|\\.csv)"))
      hw = as.numeric(wr$t - d0, units = "hours")
      w_int = 1000 * mean(wr$ENMO[hw >= min(est, ref) & hw < max(est, ref)])
      w_spt = 1000 * mean(wr$ENMO[hw >= x$sleeponset_ref & hw < x$wakeup_ref])
      ev[[length(ev) + 1]] = data.table(ID = id, night = x$night_ref, algorithm = a, type, error_h = err,
                                        cohort = ifelse(grepl("_t1$", id), "children", "young adults"),
                                        hip_lying = lying, wrist_enmo_interval = w_int, wrist_enmo_ref_spt = w_spt)
    }
  }
}
ev = rbindlist(ev)
m[, cohort := ifelse(grepl("_t1$", ID), "children", "young adults")]
nn = m[, .(nights_total = .N, participants_total = uniqueN(ID)), by = cohort]
# Limits of agreement for SPT duration (min; repeated-measures, as in the main analysis)
# with all nights and without the nights counted here
spt_loa = function(a, drop) {
  d = 60 * m[[paste0("diff_SptDuration_", a)]]; k = m[, paste(ID, night_ref)]
  r1 = agreement_rm(d, m$ID); r2 = agreement_rm(d[!k %in% drop], m$ID[!k %in% drop])
  c(loa_lo_all = r1$loa_lo, loa_hi_all = r1$loa_hi, loa_lo_without = r2$loa_lo, loa_hi_without = r2$loa_hi)
}
summ = function(e, label) data.table(
  algorithm = label, nights = uniqueN(e[, paste(ID, night)]), nights_pct = 100 * uniqueN(e[, paste(ID, night)]) / nrow(m),
  participants = uniqueN(e$ID),
  pre_sleep_nights = uniqueN(e[type == "pre-sleep", paste(ID, night)]), post_wake_nights = uniqueN(e[type == "post-wake", paste(ID, night)]),
  nights_children = uniqueN(e[cohort == "children", paste(ID, night)]),
  nights_young_adults = uniqueN(e[cohort == "young adults", paste(ID, night)]),
  pct_nights_children = 100 * uniqueN(e[cohort == "children", paste(ID, night)]) / nn[cohort == "children", nights_total],
  pct_nights_young_adults = 100 * uniqueN(e[cohort == "young adults", paste(ID, night)]) / nn[cohort == "young adults", nights_total],
  median_error_h = median(abs(e$error_h)),
  median_hip_lying_pct = 100 * median(e$hip_lying),
  median_wrist_enmo_interval_mg = median(e$wrist_enmo_interval, na.rm = TRUE),
  median_wrist_enmo_ref_spt_mg = median(e$wrist_enmo_ref_spt, na.rm = TRUE),
  pct_wrist_more_active_than_spt = 100 * mean(e$wrist_enmo_interval > e$wrist_enmo_ref_spt, na.rm = TRUE))
res = rbind(cbind(summ(ev[algorithm == "hdcza"], "HDCZA (optimised)"), t(spt_loa("hdcza", ev[algorithm == "hdcza", paste(ID, night)]))),
            cbind(summ(ev[algorithm == "horangle"], "HorAngle (optimised)"), t(spt_loa("horangle", ev[algorithm == "horangle", paste(ID, night)]))),
            summ(ev, "Either algorithm"), fill = TRUE)
res[, `:=`(n_nights_analysed = nrow(m), n_children_nights = nn[cohort == "children", nights_total],
           n_young_adult_nights = nn[cohort == "young adults", nights_total])]
num = names(res)[sapply(res, is.double)]; res[, (num) := lapply(.SD, round, 1), .SDcols = num]
print(t(res))
fwrite(res, file.path(OUT, "pre_post_sleep_rest_r1.csv"))

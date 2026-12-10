# ==============================================================================
# functions_r1.R
# Functions shared by the R1 scripts (run from the project root):
#   get_split()          train/test split of the original analysis
#   fix_calendar_date()  corrects the date of each night in the GGIR output
#   use_guider_times()   uses the SPT window detected by the algorithm
#   build_merged()       matches hip and reference nights
#   h2clock()            hours since midnight -> "HH:MM"
#   agreement_rm()       bias and limits of agreement with repeated nights
# ==============================================================================

dir.create("submission/Scientific Reports/r1/results", showWarnings = FALSE, recursive = TRUE)
dir.create("submission/Scientific Reports/r1/results/figures", showWarnings = FALSE, recursive = TRUE)

# ---- Hip estimates: SPT window detected by the algorithm (GGIR "guider") ----
# In the original analysis (anglethreshold = 100), GGIR part 4 could cut the sleep
# onset or wake-up time of some hip nights, and did not report others. In R1 all
# GGIR runs use anglethreshold = 180 (recommended for hip data), so part 4 follows
# the algorithm's SPT window on every night. As a safeguard, the estimates are also
# taken directly from the algorithm's window (guider_onset, guider_wakeup).
use_guider_times = function(x) {
  x$SptDuration = x$SptDuration + (x$guider_wakeup - x$wakeup) - (x$guider_onset - x$sleeponset)
  x$sleeponset = x$guider_onset
  x$wakeup = x$guider_wakeup
  x
}

# ---- Train/test split exactly as in scripts/nested_bayesian_optimization.R ----
get_split = function() {
  activebrains_files = dir("data/raw/output_activeBrainsHip/meta/basic/", full.names = TRUE)
  actibate_files = dir("data/raw/output_actibateHip/meta/basic/", full.names = TRUE)
  df_activebrains = data.table::data.table(
    id = gsub("^meta_|\\.(csv|gt3x).*", "", basename(activebrains_files)),
    file_path = activebrains_files, project = "activebrains")
  df_actibate = data.table::data.table(
    id = gsub("^meta_|\\.(csv|gt3x).*", "", basename(actibate_files)),
    file_path = actibate_files, project = "actibate")
  set.seed(44)
  split_by_project = function(dt, split_ratio) {
    n_total = nrow(dt)
    n_train = round(split_ratio * n_total)
    train_idx = sample(1:n_total, n_train)
    dt[, final_split := ifelse(1:.N %in% train_idx, "train", "test")]
    dt
  }
  df_activebrains = split_by_project(df_activebrains, 0.6)
  df_actibate = split_by_project(df_actibate, 0.6)
  df = rbind(df_activebrains, df_actibate)
  # ID as it appears in the GGIR part4 output after removing "HIP"
  df[, ID := gsub("HIP", "", id, ignore.case = TRUE)]
  df
}

# ---- Correct the date of each night in the GGIR part 4 output ----
# GGIR sometimes gave two consecutive nights the same date, so some hip nights were
# matched with the wrong reference night. The date is rebuilt from the night number.
fix_calendar_date = function(x) {
  d = as.numeric(as.Date(x$calendar_date))
  off = ave(d - x$night, x$ID, FUN = function(o) as.numeric(names(which.max(table(o)))))
  fixed = as.character(as.Date(x$night + off, origin = "1970-01-01"))
  attr(fixed, "n_changed") = sum(fixed != x$calendar_date, na.rm = TRUE)
  fixed
}

# ---- Evaluation data set: one row per night ----
# Estimates of HDCZA, HorAngle, default HDCZA and the reference, and the
# differences diff_<outcome>_<algorithm> (algorithm - reference, hours).
# Reference nights: < 1/3 invalid wrist time and, with ref_error_filter = TRUE,
# within 1 h of the sleep diary.
build_merged = function(ref_error_filter = TRUE,
                        dirs = get0("EVAL_DIRS", envir = globalenv(), ifnotfound = c(
                          hdcza = "data/processed/output_evaluationHDCZA_r1",
                          horangle = "data/processed/output_evaluationHorAngle_r1",
                          hdcza_default = "data/processed/output_evaluationDefaultHDCZA_r1"))) {
  rd = function(d) {
    x = read.csv(file.path(d, "results/part4_nightsummary_sleep_cleaned.csv"))
    x$ID = gsub("HIP", "", x$ID, ignore.case = TRUE)
    if (get0("FIX_DATES", envir = globalenv(), ifnotfound = TRUE)) x$calendar_date = fix_calendar_date(x)
    use_guider_times(x)
  }
  hdcza = rd(dirs["hdcza"]); horangle = rd(dirs["horangle"]); hdcza_default = rd(dirs["hdcza_default"])
  ref = read.csv("data/processed/part4_nightsummary_sleep_full_reference.csv")
  if (get0("FIX_DATES", envir = globalenv(), ifnotfound = TRUE)) ref$calendar_date = fix_calendar_date(ref)
  ref = ref[ref$fraction_night_invalid < 0.33, ]
  if (ref_error_filter) ref = ref[abs(ref$error_onset) < 1 & abs(ref$error_wake) < 1, ]
  id_date = grep("^ID|calendar_date", colnames(ref))
  colnames(ref)[-id_date] = paste0(colnames(ref)[-id_date], "_ref")
  spte = merge(hdcza, horangle, by = c("ID", "calendar_date"), suffixes = c("_hdcza", "_horangle"))
  cr = which(!colnames(hdcza_default) %in% c("ID", "calendar_date"))
  colnames(hdcza_default)[cr] = paste0(colnames(hdcza_default)[cr], "_hdcza_default")
  spte = merge(spte, hdcza_default, by = c("ID", "calendar_date"))
  merged = merge(spte, ref, by = c("ID", "calendar_date"))
  valid = merged$guider_hdcza %in% c("HDCZA", "L512") &
    merged$guider_horangle %in% c("HorAngle", "L512") &
    merged$guider_ref == "sleeplog"
  merged = merged[valid, ]
  for (a in c("hdcza", "horangle", "hdcza_default")) {
    for (v in c("sleeponset", "wakeup", "SptDuration")) {
      merged[[paste0("diff_", v, "_", a)]] = merged[[paste0(v, "_", a)]] - merged[[paste0(v, "_ref")]]
    }
  }
  merged
}

# ---- Clock time helper: hours since preceding midnight -> "HH:MM" ----
h2clock = function(h) {
  h = h %% 24
  sprintf("%02d:%02d", floor(h), round((h - floor(h)) * 60) %% 60)
}

# ---- Agreement with repeated nights ----
# d: differences (algorithm - reference); id: participant.
# Mean bias from a mixed model, limits of agreement for repeated measurements
# (Bland & Altman 2007), percentiles, RMSE and, if B > 0, bootstrap CIs.
agreement_rm = function(d, id, B = 0, seed = 1) {
  dat = data.frame(d = d, ID = factor(id))
  dat = dat[!is.na(dat$d), ]
  fit_one = function(dd) {
    m = suppressMessages(lmerTest::lmer(d ~ 1 + (1 | ID), data = dd, REML = TRUE))
    vc = as.data.frame(lme4::VarCorr(m))
    vb = vc$vcov[vc$grp == "ID"]; vw = vc$vcov[vc$grp == "Residual"]
    b = lme4::fixef(m)[1]
    c(bias = unname(b), sd_total = sqrt(vb + vw), sd_between = sqrt(vb), sd_within = sqrt(vw))
  }
  m = suppressMessages(lmerTest::lmer(d ~ 1 + (1 | ID), data = dat, REML = TRUE))
  co = summary(m)$coefficients
  est = co[1, "Estimate"]; se = co[1, "Std. Error"]; df = co[1, "df"]; p = co[1, "Pr(>|t|)"]
  f = fit_one(dat)
  out = data.frame(
    n_nights = nrow(dat), n_participants = nlevels(droplevels(dat$ID)),
    bias = est, bias_lo = est - qt(0.975, df) * se, bias_hi = est + qt(0.975, df) * se,
    bias_df = df, bias_p = p,
    sd_between = f["sd_between"], sd_within = f["sd_within"], sd_total = f["sd_total"],
    loa_lo = est - 1.96 * f["sd_total"], loa_hi = est + 1.96 * f["sd_total"],
    loa_naive_lo = mean(dat$d) - 1.96 * sd(dat$d), loa_naive_hi = mean(dat$d) + 1.96 * sd(dat$d),
    pct_2.5 = unname(quantile(dat$d, 0.025)), pct_97.5 = unname(quantile(dat$d, 0.975)),
    rmse_pooled = sqrt(mean(dat$d^2)),
    p_paired_naive = t.test(dat$d)$p.value,
    row.names = NULL)
  if (B > 0) {
    set.seed(seed)
    ids = levels(droplevels(dat$ID)); sp = split(dat, droplevels(dat$ID))
    bs = t(replicate(B, {
      s = sample(ids, replace = TRUE)
      bd = do.call(rbind, lapply(seq_along(s), function(i) { x = sp[[s[i]]]; x$ID = paste0("b", i); x }))
      r = tryCatch(fit_one(bd), error = function(e) rep(NA, 4))
      c(r[1] - 1.96 * r[2], r[1] + 1.96 * r[2])
    }))
    out$loa_lo_ci_lo = quantile(bs[, 1], 0.025, na.rm = TRUE)
    out$loa_lo_ci_hi = quantile(bs[, 1], 0.975, na.rm = TRUE)
    out$loa_hi_ci_lo = quantile(bs[, 2], 0.025, na.rm = TRUE)
    out$loa_hi_ci_hi = quantile(bs[, 2], 0.975, na.rm = TRUE)
  }
  out
}

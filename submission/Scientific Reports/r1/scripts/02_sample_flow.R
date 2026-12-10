# ==============================================================================
# 02_sample_flow.R
# Number of participants and nights kept at each step, and nights per participant.
# Reviewer comments: R2.1a-b, R2.6b, R3.3. Manuscript: Results, Table S6.
# Run from the project root after 01_optimisation.R.
# Outputs (r1/results/): sample_flow.csv, nights_per_participant.csv,
# participants_many_nights.csv
# ==============================================================================

library(data.table)
source("submission/Scientific Reports/r1/scripts/functions_r1.R")

split = get_split()
ref_all = fread("data/processed/part4_nightsummary_sleep_full_reference.csv")
ref_all[, ID := as.character(ID)]
FIXD = get0("FIX_DATES", ifnotfound = TRUE)
if (FIXD) ref_all[, calendar_date := fix_calendar_date(ref_all)]

# Hip nights from the test-set GGIR outputs of 01_optimisation.R
dirs = get0("EVAL_DIRS", ifnotfound = c(hdcza = "data/processed/output_evaluationHDCZA_r1",
                                         horangle = "data/processed/output_evaluationHorAngle_r1"))
rd = function(d) {
  x = fread(file.path(d, "results/part4_nightsummary_sleep_cleaned.csv"))
  x[, ID := gsub("HIP", "", ID, ignore.case = TRUE)]
  orig = x$calendar_date
  x[, calendar_date_fixed := fix_calendar_date(x)]
  cat(d, ": nights with inconsistent calendar_date =", sum(orig != x$calendar_date_fixed),
      "in", uniqueN(x[orig != calendar_date_fixed, ID]), "participants;",
      "duplicated ID-date keys =", sum(duplicated(x[, .(ID, calendar_date)])), "\n")
  if (FIXD) x[, calendar_date := calendar_date_fixed]
  x
}
hd = rd(dirs["hdcza"]); ha = rd(dirs["horangle"])
hipfull = file.path(dirs["hdcza"], "results/QC/part4_nightsummary_sleep_full.csv")

# Check that IDs match between the split, the reference and the hip outputs
cat("IDs in split not found in reference:", sum(!split$ID %in% ref_all$ID), "\n")
cat("IDs in split not found in HDCZA output:", sum(!split$ID %in% hd$ID), "\n")

flow_for = function(ids, label) {
  r = ref_all[ID %in% ids]
  s0 = r
  s1 = s0[guider == "sleeplog"]                                  # diary available
  s2 = s1[fraction_night_invalid < 0.33]                          # wrist invalid < 1/3
  s3 = s2[abs(error_onset) < 1 & abs(error_wake) < 1]             # ref vs diary < 1 h
  key = function(x) paste(x$ID, x$calendar_date)
  s4 = s3[key(s3) %in% key(hd) & key(s3) %in% key(ha)]            # hip night retained by GGIR
  hd4 = hd[key(hd) %in% key(s4)]; ha4 = ha[key(ha) %in% key(s4)]
  ok = key(s4) %in% key(hd4[guider %in% c("HDCZA", "L512")]) &
       key(s4) %in% key(ha4[guider %in% c("HorAngle", "L512")])
  s5 = s4[ok]                                                     # algorithm-guided estimate
  steps = list(s0, s1, s2, s3, s4, s5)
  data.table(
    set = label,
    step = c("Wrist reference nights (GGIR part4 full)",
             "Sleep diary available",
             "Wrist invalid time < 1/3 of night",
             "Reference within 1 h of diary (onset and wake-up)",
             "Hip night retained in GGIR cleaned output (both algorithms)",
             "HDCZA and HorAngle guider available (final)"),
    participants = sapply(steps, function(x) uniqueN(x$ID)),
    nights = sapply(steps, nrow),
    nights_excluded = c(NA, -diff(sapply(steps, nrow))),
    participants_in_set = length(ids))
}

# The evaluation outputs contain only the test set; for the training set only the
# wrist-based steps are shown
flow = rbind(flow_for(split[final_split == "test", ID], "test"),
             flow_for(split[final_split == "train", ID], "train (wrist steps only)")[1:4])
print(flow)
fwrite(flow, "submission/Scientific Reports/r1/results/sample_flow.csv")

# Hip invalid time in the final test nights (Methods: < 1/3 in either device)
merged = build_merged()
cat("\nFinal evaluation nights:", nrow(merged), " participants:", uniqueN(merged$ID), "\n")
cat("Final nights with hip fraction_night_invalid >= 0.33:",
    sum(merged$fraction_night_invalid_hdcza >= 0.33, na.rm = TRUE), "\n")
cat("Test participants with no valid night:",
    setdiff(split[final_split == "test", ID], merged$ID), "\n")

# Nights per participant
npp = as.data.table(merged)[, .N, by = .(ID)]
cat("\nNights per participant: mean", round(mean(npp$N), 1), "SD", round(sd(npp$N), 1),
    "median", median(npp$N), "IQR", quantile(npp$N, .25), "-", quantile(npp$N, .75),
    "range", min(npp$N), "-", max(npp$N), "\n")
fwrite(npp, "submission/Scientific Reports/r1/results/nights_per_participant.csv")

# Participants with more nights than the protocol (none after the date correction)
many = as.data.table(merged)[ID %in% npp[N > 7, ID], .(ID, calendar_date)][order(ID, calendar_date)]
print(many[, .(n = .N, first = min(as.Date(calendar_date)), last = max(as.Date(calendar_date))), by = ID])
fwrite(many, "submission/Scientific Reports/r1/results/participants_many_nights.csv")

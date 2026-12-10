# ==============================================================================
# 10_night_flags_and_nights_needed.R
# Exploratory analyses to help users (test set):
#   A) Simple flags, based only on the hip data, to identify nights with a high
#      risk of large errors (much non-wear, implausible SPT duration, or HDCZA and
#      HorAngle disagreeing), and the agreement in the nights that are not flagged.
#   B) Number of nights needed: error of the participant means when averaging
#      1 to 7 nights per participant.
# Reviewer comment: R2.8b. Manuscript: Results, Tables S9-S10, Figure S8.
# Run from the project root after 01_optimisation.R.
# Outputs (r1/results/): night_flags_r1.csv, nights_needed_r1.csv,
# figures/nights_needed_r1.png
# ==============================================================================
library(data.table)
library(ggplot2)
source("submission/Scientific Reports/r1/scripts/functions_r1.R")

m = as.data.table(build_merged())
algos = c(hdcza = "HDCZA (optimised)", horangle = "HorAngle (optimised)")
outs = c(sleeponset = "Sleep onset", wakeup = "Wake-up time", SptDuration = "SPT duration")

summ_err = function(d, id) {
  d = d * 60
  data.table(n_nights = sum(!is.na(d)), n_participants = uniqueN(id[!is.na(d)]),
             bias = mean(d, na.rm = TRUE), mae = mean(abs(d), na.rm = TRUE),
             median_ae = median(abs(d), na.rm = TRUE),
             pct_within_30 = 100 * mean(abs(d) <= 30, na.rm = TRUE),
             pct_within_60 = 100 * mean(abs(d) <= 60, na.rm = TRUE),
             pct_gt_120 = 100 * mean(abs(d) > 120, na.rm = TRUE),
             loa_naive_lo = mean(d, na.rm = TRUE) - 1.96 * sd(d, na.rm = TRUE),
             loa_naive_hi = mean(d, na.rm = TRUE) + 1.96 * sd(d, na.rm = TRUE))
}

# ---- A) Night-level flags (hip-only information) ----
disagree = function(v) abs(m[[paste0(v, "_hdcza")]] - m[[paste0(v, "_horangle")]])
flag_defs = list(
  "none" = function(a) rep(FALSE, nrow(m)),
  "invalid fraction > 0.05" = function(a) m[[paste0("fraction_night_invalid_", a)]] > 0.05,
  "invalid fraction > 0.10" = function(a) m[[paste0("fraction_night_invalid_", a)]] > 0.10,
  "invalid fraction > 0.20" = function(a) m[[paste0("fraction_night_invalid_", a)]] > 0.20,
  "SPT < 4 h or > 13 h" = function(a) m[[paste0("SptDuration_", a)]] < 4 | m[[paste0("SptDuration_", a)]] > 13,
  "HDCZA vs HorAngle onset or wake differ > 1 h" = function(a) disagree("sleeponset") > 1 | disagree("wakeup") > 1,
  "HDCZA vs HorAngle onset or wake differ > 2 h" = function(a) disagree("sleeponset") > 2 | disagree("wakeup") > 2,
  "any: invalid > 0.10, SPT < 4/> 13 h, disagreement > 1 h" = function(a)
    m[[paste0("fraction_night_invalid_", a)]] > 0.10 |
    m[[paste0("SptDuration_", a)]] < 4 | m[[paste0("SptDuration_", a)]] > 13 |
    disagree("sleeponset") > 1 | disagree("wakeup") > 1)
res = list()
for (a in names(algos)) for (f in names(flag_defs)) {
  fl = flag_defs[[f]](a); fl[is.na(fl)] = FALSE
  for (v in names(outs)) {
    keep = !fl
    r = summ_err(m[[paste0("diff_", v, "_", a)]][keep], m$ID[keep])
    res[[length(res) + 1]] = cbind(algorithm = algos[[a]], flag = f, outcome = outs[[v]],
                                   pct_nights_flagged = 100 * mean(fl), r)
  }
}
res = rbindlist(res)
num = names(res)[sapply(res, is.numeric)]
res[, (num) := lapply(.SD, function(x) round(x, 1)), .SDcols = num]
print(res[outcome == "SPT duration", .(algorithm, flag, pct_nights_flagged, n_nights, mae, pct_within_60, pct_gt_120, loa_naive_lo, loa_naive_hi)])
fwrite(res, "submission/Scientific Reports/r1/results/night_flags_r1.csv")

# ---- B) Number of nights needed for participant-level estimates ----
set.seed(2026)
N_DRAWS = 200
nn = list()
for (k in 1:7) {
  ids = m[, .N, by = ID][N >= k, ID]
  for (a in names(algos)) for (v in names(outs)) {
    est = paste0(v, "_", a); ref = paste0(v, "_ref")
    err = unlist(lapply(ids, function(i) {
      x = m[ID == i]
      replicate(min(N_DRAWS, choose(nrow(x), k)), {
        s = sample(nrow(x), k)
        mean(x[[est]][s]) - mean(x[[ref]][s])
      })
    })) * 60
    nn[[length(nn) + 1]] = data.table(k = k, n_participants = length(ids), algorithm = algos[[a]],
                                      outcome = outs[[v]], mae = mean(abs(err)), median_ae = median(abs(err)),
                                      pct_within_30 = 100 * mean(abs(err) <= 30),
                                      pct_within_60 = 100 * mean(abs(err) <= 60))
  }
}
nn = rbindlist(nn)
num = names(nn)[sapply(nn, is.numeric)]
nn[, (num) := lapply(.SD, function(x) round(x, 1)), .SDcols = num]
print(nn[outcome == "SPT duration"])
fwrite(nn, "submission/Scientific Reports/r1/results/nights_needed_r1.csv")

g = ggplot(nn, aes(k, mae, colour = algorithm)) + geom_line() + geom_point() +
  facet_wrap(~outcome) + scale_x_continuous(breaks = 1:7) +
  labs(x = "Nights averaged per participant", y = "Mean absolute error of participant mean (min)",
       colour = NULL) + theme_minimal() + theme(legend.position = "bottom")
ggsave("submission/Scientific Reports/r1/results/figures/nights_needed_r1.png", g, width = 9, height = 4, dpi = 300)

# ==============================================================================
# 05_quintiles.R
# Do the algorithms rank participants like the reference? SPT duration is averaged
# per participant, participants are grouped in quintiles of the reference, and
# agreement is measured with weighted kappa.
# Reviewer comment: R2.4. Manuscript: Results, Tables S2-S3.
# Run from the project root after 01_optimisation.R.
# Outputs (r1/results/): quintile_kappa_r1.csv, quintile_confusion_participant_*.csv
# ==============================================================================

B_BOOT = 2000   # bootstrap replicates for the kappa CIs

library(data.table)
if (!exists("kappa2")) library(irr)
source("submission/Scientific Reports/r1/scripts/functions_r1.R")

merged = as.data.table(build_merged())
merged = merged[!is.na(SptDuration_ref) & !is.na(SptDuration_hdcza) & !is.na(SptDuration_horangle)]

# ---- Why the original tables had fewer nights (N = 519): estimates outside the reference range ----
rng = range(merged$SptDuration_ref)
for (a in c("hdcza", "horangle")) {
  x = merged[[paste0("SptDuration_", a)]]
  cat(a, ": nights above reference max =", sum(x > rng[2]), "; below reference min =", sum(x < rng[1]), "\n")
}

# Quintile cut-points of the reference, with open-ended lowest and highest categories
open_breaks = function(ref) {
  br = as.numeric(quantile(ref, probs = seq(0, 1, 0.2), type = 7))
  br[1] = -Inf; br[6] = Inf
  br
}
q = function(x, br) cut(x, br, labels = paste0("Q", 1:5), right = TRUE, include.lowest = TRUE)
wk = function(r, e) kappa2(cbind(as.integer(r), as.integer(e)), weight = "squared")$value

# Weighted kappa per algorithm with bootstrap CI, and the cross-classification tables
kappa_set = function(dt, level, id_col = "ID", B = B_BOOT, algos = c("hdcza", "horangle"),
                     write_conf = TRUE) {
  br = open_breaks(dt$SptDuration_ref)
  rq = q(dt$SptDuration_ref, br)
  out = list()
  for (a in algos) {
    eq = q(dt[[paste0("SptDuration_", a)]], br)
    k = wk(rq, eq)
    # bootstrap by participant (quintile cut-points re-estimated in each sample)
    set.seed(123)
    ids = unique(dt[[id_col]]); sp = split(dt, dt[[id_col]])
    kb = replicate(B, {
      bd = rbindlist(sp[sample(as.character(ids), replace = TRUE)])
      b2 = open_breaks(bd$SptDuration_ref)
      wk(q(bd$SptDuration_ref, b2), q(bd[[paste0("SptDuration_", a)]], b2))
    })
    if (write_conf) {
      cm = as.data.frame.matrix(table(Reference = rq, Estimated = eq))
      fwrite(cbind(Reference = rownames(cm), cm), sprintf("submission/Scientific Reports/r1/results/quintile_confusion_%s_%s.csv", level, a))
    }
    out[[a]] = data.table(level = level, algorithm = a, n = nrow(dt), n_participants = length(ids),
                          kappa = round(k, 3), ci_lo = round(quantile(kb, .025), 3),
                          ci_hi = round(quantile(kb, .975), 3),
                          exact_agreement_pct = round(100 * mean(rq == eq), 1),
                          within_one_pct = round(100 * mean(abs(as.integer(rq) - as.integer(eq)) <= 1), 1))
  }
  rbindlist(out)
}

# Participant level (mean SPT per participant)
pp = merged[, .(SptDuration_ref = mean(SptDuration_ref), SptDuration_hdcza = mean(SptDuration_hdcza),
                SptDuration_horangle = mean(SptDuration_horangle), n_nights = .N), by = ID]
res = kappa_set(pp, "participant")

print(res)
fwrite(res, "submission/Scientific Reports/r1/results/quintile_kappa_r1.csv")

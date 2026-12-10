# ==============================================================================
# 08_software_versions.R
# Lists the GGIR version used in each processing stage and the R package versions.
# Reviewer comment: R2.6a. Manuscript: Methods.
# Run from the project root.
# Output (r1/results/): software_versions.txt
# ==============================================================================

out = "submission/Scientific Reports/r1/results/software_versions.txt"
dir.create("submission/Scientific Reports/r1/results", showWarnings = FALSE, recursive = TRUE)
sink(out)

stages = c(
  "Hip pre-processing, ActiveBrains (parts 1-2)" = "data/raw/output_activeBrainsHip",
  "Hip pre-processing, ACTIBATE (parts 1-2)"     = "data/raw/output_actibateHip",
  "Wrist + diary reference, ActiveBrains"        = "data/raw/output_activebrainsLOGwrist",
  "Wrist + diary reference, ACTIBATE"            = "data/raw/output_actibateLOGwrist",
  "Evaluation HDCZA optimised (parts 3-4)"       = "data/processed/output_evaluationHDCZA",
  "Evaluation HorAngle (parts 3-4)"              = "data/processed/output_evaluationHorAngle",
  "Evaluation HDCZA default (parts 3-4)"         = "data/processed/output_evaluationDefaultHDCZA",
  "R1 evaluation HDCZA optimised (parts 3-4)"    = "data/processed/output_evaluationHDCZA_r1",
  "R1 evaluation HorAngle (parts 3-4)"           = "data/processed/output_evaluationHorAngle_r1",
  "R1 evaluation HDCZA default (parts 3-4)"      = "data/processed/output_evaluationDefaultHDCZA_r1",
  "R1 hip part 2 with night non-wear filter"     = "data/processed/output_hipNWF_r1")

for (s in names(stages)) {
  cat("\n====", s, "====\n", stages[[s]], "\n")
  cfg = file.path(stages[[s]], "config.csv")
  if (file.exists(cfg)) {
    x = read.csv(cfg)
    hit = x[grepl("version", x[[1]], ignore.case = TRUE) | grepl("version", x[[2]], ignore.case = TRUE), ]
    print(if (nrow(hit)) hit else "no 'version' row in config.csv")
  } else cat("config.csv not found\n")
  # GGIR also stores its version in the part2/part4 summary outputs
  for (f in c("results/part2_summary.csv", "results/part4_summary_sleep_cleaned.csv")) {
    p = file.path(stages[[s]], f)
    if (file.exists(p)) {
      h = read.csv(p, nrows = 1)
      v = grep("GGIR|version", names(h), value = TRUE, ignore.case = TRUE)
      if (length(v)) cat(f, ":", paste(v, h[1, v], sep = " = ", collapse = "; "), "\n")
    }
  }
}

cat("\n==== Current session ====\n")
for (p in c("GGIR", "ParBayesianOptimization", "lme4", "lmerTest", "irr", "data.table", "ggplot2"))
  cat(p, ":", tryCatch(as.character(packageVersion(p)), error = function(e) "not installed"), "\n")
print(sessionInfo())
sink()
cat(readLines(out), sep = "\n")

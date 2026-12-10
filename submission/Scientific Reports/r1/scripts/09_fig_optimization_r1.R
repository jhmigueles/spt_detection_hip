# ==============================================================================
# 09_fig_optimization_r1.R
# Figures 1 (HDCZA) and 2 (HorAngle): progress of the final optimisations in the
# training set. The y-axis is the optimisation objective (mean error per night, hours).
# Reviewer comment: R2.5.
# Run from the project root after 01_optimisation.R.
# Outputs (r1/results/figures/): fig1_optimizationHDCZA_r1.png, fig2_optimizationHorAngle_r1.png
# ==============================================================================
library(ParBayesianOptimization)
library(ggplot2)
plot_optimization_results = NULL   # defined by the original plotting function below
source("scripts/functions/plot_optimization_results.R")

R1 = "submission/Scientific Reports/r1"
figdir = file.path(R1, "results/figures")
dir.create(figdir, showWarnings = FALSE, recursive = TRUE)

load(file.path(R1, "results/optimization_results_r1.RData"))

plot_trace = function(opt, algorithm, file) {
  cat(algorithm, ":", nrow(opt$scoreSummary), "evaluations; best:\n"); print(unlist(getBestPars(opt)))
  png(file.path(figdir, file), width = 8, height = 10, units = "in", res = 300)
  p = plot_optimization_results(opt_result = opt, best_params = getBestPars(opt),
                                algorithm_name = algorithm, colors = c("lightblue", "indianred"))
  # relabel the top panel: the objective is a mean of night-level errors, not a pooled RMSE
  p[[1]] = p[[1]] + labs(title = paste0(algorithm, " optimisation: objective over iterations"),
                         y = "Mean night-level error (hours)")
  print(p)
  dev.off()
}

plot_trace(res_HDCZA_r1$opt, "HDCZA", "fig1_optimizationHDCZA_r1.png")
plot_trace(res_HorAngle_r1$opt, "HorAngle", "fig2_optimizationHorAngle_r1.png")

#' Plot Optimization Results
#'
#' Generates and saves plots summarizing the optimization process, including RMSE over iterations and the evolution of parameter values. Highlights the best parameter set found.
#'
#' @param opt_result A list containing the optimization results, including a `scoreSummary` data frame. The `scoreSummary` must contain columns such as `Iteration`, `Epoch`, `Score`, `threshold`, and the parameter values.
#' @param best_params A named list of the best-found parameter values, typically corresponding to the minimum RMSE. The list should not include `RMSE` itself.
#' @param algorithm_name A string specifying the name of the optimization algorithm. Used for labeling plots and renaming columns.
#' @param colors A character vector of color codes. The first color is used for lines in the plots. Additional colors may be used for point groupings.
#'
#' @return This function returns a multipanel figure with the RMSE and parameter plots.
#'
#' @details
#' The function performs the following:
#' \itemize{
#'   \item Processes the optimization score summary, adjusting column names and formatting.
#'   \item Identifies and highlights the point with the minimum RMSE.
#'   \item Generates a plot showing RMSE over iterations.
#'   \item Generates separate plots for each parameter's trajectory over iterations.
#'   \item Combines all plots and returns a multipanel figure.
#' }
#'
#' @import ggplot2
#' @import dplyr
#' @import patchwork
#' @export
plot_optimization_results = function(opt_result, best_params, algorithm_name, colors) {
  
  library(ggplot2)
  library(dplyr)
  library(patchwork)
  
  # Process score summary
  df = as.data.frame(opt_result$scoreSummary)
  prefix = algorithm_name
  
  # Rename columns
  colnames(df) = gsub("^threshold$", paste0(prefix, "_threshold"), colnames(df))
  colnames(df) = gsub("^Score$", "RMSE", colnames(df))
  df$RMSE = -df$RMSE
  
  # Round all except threshold and RMSE
  keep_cols = c(paste0(prefix, "_threshold"), "RMSE", "spt_max_gap_ratio")
  df[, !(names(df) %in% keep_cols)] = round(df[, !(names(df) %in% keep_cols)])
  
  # Add sample type
  df$`Sample Type` = factor(df$Epoch > 0, levels = c(FALSE, TRUE),
                             labels = c("Initial Sample", "Optimization Sample"))
  
  # Identify best RMSE point
  min_rmse_point = df %>% filter(RMSE == min(RMSE))
  
  # Get parameter names
  param_names = gsub("^threshold$", paste0(prefix, "_threshold"), names(best_params))
  names(best_params) = param_names
  
  # Round parameters
  best_params = lapply(best_params, function(x) if (x %% 1 == 0) x else round(x, 3))
  
  # RMSE plot
  rmse_plot = ggplot(df, aes(x = Iteration, y = RMSE)) +
    geom_line() +
    geom_point(aes(colour = `Sample Type`)) +
    geom_point(data = min_rmse_point, aes(x = Iteration, y = RMSE), 
               color = "black", size = 3, shape = 8) +
    annotate("text", x = min_rmse_point$Iteration, y = min_rmse_point$RMSE - 0.04,
             label = paste0("Min RMSE: ", round(min_rmse_point$RMSE, 3)),
             size = 3, hjust = 0.5) +
    theme_minimal() +
    labs(title = paste0(algorithm_name, " Optimization: RMSE over Iterations"),
         x = "Iteration", y = "Root Mean Square Error (hours)")
  
  # Parameter plots
  param_plots = list()
  y_axis_name = c("Threshold", "Minutes", "Minutes", "Ratio")
  for (param in param_names) {
    param_plots[[param]] = ggplot(df, aes_string(x = "Iteration", y = param)) +
      geom_line() +
      geom_point(aes(colour = `Sample Type`)) +
      geom_point(data = min_rmse_point, aes_string(x = "Iteration", y = param),
                 color = "black", size = 3, shape = 8) +
      theme_minimal() +
      theme(legend.position = "none") +
      labs(title = paste0(param, " (best = ", best_params[[param]], ")"),
           x = "Iteration", y = y_axis_name[which(param_names == param)])
  }
  
  # Return figure
  print(rmse_plot / wrap_plots(param_plots, ncol = 2))
}

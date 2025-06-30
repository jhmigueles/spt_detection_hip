#' Bland-Altman Plot for Agreement Analysis
#'
#' Generates a Bland-Altman plot to visually assess the agreement between 
#' reference measurements and estimates from an algorithm. The plot includes 
#' mean difference and 95% limits of agreement (±1.96 SD).
#'
#' @param ref A numeric vector of reference (ground truth) values, typically in hours.
#' @param est A numeric vector of estimated values from the algorithm being evaluated.
#' @param title A string specifying the plot title.
#' @param ylim A numeric vector of length 2 indicating the y-axis limits. Default is \code{c(-11, 16)}.
#'
#' @return A \code{ggplot} object representing the Bland-Altman plot.
#'
#' @details
#' The plot shows:
#' \itemize{
#'   \item Points representing the average vs. difference for each observation.
#'   \item A solid line for the mean difference.
#'   \item Dashed lines for the 95\% limits of agreement (mean ± 1.96 * SD).
#'   \item Annotations indicating the mean difference and limits.
#' }
#'
#' Axis labels are automatically adapted to the specified \code{alg} value.
#'
#' @examples
#' ref <- c(7.5, 8.0, 6.5, 7.2)
#' est <- c(7.0, 8.3, 6.8, 7.0)
#' bland_altman_plot(ref, est, title = "Agreement for HDCZA", alg = "HDCZA")
#'
#' @import ggplot2
#' @export
bland_altman_plot = function(ref, est, title, ylim = c(-11, 16), 
                             outcome = c("Sleep onset", "Wake-up time", "SPT"),
                             draw_xlab = TRUE, draw_ylab = TRUE) {
  df = data.frame(
    mean = (ref + est) / 2,
    diff = ref - est
  )
  
  mean_diff = mean(df$diff, na.rm = TRUE)
  sd_diff = sd(df$diff, na.rm = TRUE)
  loa_upper = mean_diff + 1.96 * sd_diff
  loa_lower = mean_diff - 1.96 * sd_diff
  
  label_data = data.frame(
    x = rep(max(df$mean, na.rm = TRUE), 3),
    y = c(loa_upper, mean_diff, loa_lower),
    label = c(
      sprintf("+1.96 SD: %.0f min", loa_upper*60),
      sprintf("Mean diff: %.0f min", mean_diff*60),
      sprintf("-1.96 SD: %.0f min", loa_lower*60)
    ),
    color = c("red", "blue", "red")
  )
  
  ggplot(df, aes(x = mean, y = diff)) +
    geom_point(alpha = 0.6) +
    geom_hline(yintercept = mean_diff, color = "blue", linetype = "solid") +
    geom_hline(yintercept = loa_upper, color = "red", linetype = "dashed") +
    geom_hline(yintercept = loa_lower, color = "red", linetype = "dashed") +
    ylim(ylim) +
    geom_label(
      data = label_data,
      aes(x = x, y = y, label = label, color = color),
      hjust = 1.05, vjust = c(-0.5, -0.5, 1.5),
      fill = "white", alpha = 0.7, label.size = 0, size = 3.5,
    ) +
    scale_color_identity() +
    labs(title = if (title == "") NULL else title,
         x = if (draw_xlab) "Mean of\nref and algorithm (h)" else NULL,
         y = if (draw_ylab) paste0(outcome, "\nDifference (ref - algorithm h)") else NULL
    ) +
    theme_minimal()
}

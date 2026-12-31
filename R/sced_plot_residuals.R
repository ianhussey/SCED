#' Check the assumptions of the multilevel model
#'
#' Plots the residuals of a [sced_multilevel()] model, i.e., the differences between the scores and what the model expects
#' for that participant and timepoint. Reporting guidelines ask authors to check whether the data are consistent with
#' the model (Kratochwill et al., 2026).
#'
#' @section How to read the plot:
#' Residuals are in standard deviations, after taking out the estimated autocorrelation. Blue lines are means or, in the
#' last panel, where points would be if residuals were normally distributed.
#' \describe{
#'   \item{Time since the start of phase B}{The blue line should stay close to zero. If it falls below zero just after the start and then rises above it (or the reverse), the effect may have built up gradually. With `time = "calendar"` or `"linear"`, much of this pattern can be absorbed by time, so a flat line does not rule it out.}
#'   \item{Expected score}{Points should be spread equally from left to right. If they fan out, e.g., because the scores are counts, scores vary more where they are higher.}
#'   \item{Normal distribution}{Points should be close to the line. Points far above or below zero are unusual scores, which are worth checking for errors.}
#' }
#' Small samples often look irregular by chance, so look for clear patterns only. Do not use this plot to choose the model
#' with the best result: report the model that you planned, and describe any problems and other models next to it.
#'
#' @param model A result of [sced_multilevel()].
#' @return A ggplot object, which can be modified with ggplot2's functions.
#' @references
#' Kratochwill, T. R., Ferron, J. M., & Levin, J. R. (2026). *Journal of School Psychology, 115*, 101528.
#' \doi{10.1016/j.jsp.2025.101528}
#' @export
#' @examples
#' multilevel <- sced_multilevel(simulated_data, time = "calendar")
#' sced_plot_residuals(multilevel)
sced_plot_residuals <- function(model) {

  check_multilevel_result(model)
  fit <- model$model_fit
  data <- fit$data
  residual <- as.numeric(stats::residuals(fit, type = "normalized"))
  start <- tapply(data$Timepoint[data$Condition == "B"], data$Participant[data$Condition == "B"], min)
  since <- data$Timepoint - as.numeric(start[as.character(data$Participant)])
  normal <- stats::qqnorm(residual, plot.it = FALSE)$x

  panels <- c("Time since the start of phase B", "Expected score", "Normal distribution")
  points <- data.frame(panel = factor(rep(panels, each = length(residual)), levels = panels),
                       x = c(since, as.numeric(stats::fitted(fit)), normal), residual = residual)
  means <- stats::aggregate(residual ~ x, points[points$panel == panels[1], ], mean)
  # a line through the origin, because the residuals should have a mean of 0 and an SD of 1
  expected <- data.frame(x = range(normal), residual = range(normal))
  lines <- rbind(data.frame(panel = panels[1], means),
                 data.frame(panel = panels[2], x = range(stats::fitted(fit)), residual = 0),
                 data.frame(panel = panels[3], expected))
  lines$panel <- factor(lines$panel, levels = panels)

  ggplot2::ggplot(points, ggplot2::aes(x, residual)) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey70") +
    ggplot2::geom_vline(data = data.frame(panel = factor(panels[1], levels = panels), x = -0.5),
                        ggplot2::aes(xintercept = x), linetype = "dotted") +
    ggplot2::geom_point(alpha = 0.4) +
    ggplot2::geom_line(data = lines, colour = "#2a78d6", linewidth = 0.9) +
    ggplot2::facet_wrap(~ panel, scales = "free_x", ncol = 1, strip.position = "bottom") +
    ggplot2::labs(x = NULL, y = "Residual, in standard deviations") +
    ggplot2::theme_classic() +
    ggplot2::theme(strip.background = ggplot2::element_blank(), strip.placement = "outside")
}


# Stop if this is not a result of sced_multilevel()
check_multilevel_result <- function(model) {
  if (!is.list(model) || !inherits(model[["model_fit"]], "lme") || is.null(model[["variation"]])) {
    stop("`model` must be a result of sced_multilevel().", call. = FALSE)
  }
}

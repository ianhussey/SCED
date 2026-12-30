#' Plot each participant's data
#'
#' Each panel is a participant. Participants are ordered by the timepoint at which phase B starts. Points and solid lines are scores, dashed lines are the median of each phase, straight solid lines are the linear trend within each phase, and vertical dotted lines mark the change of phase.
#'
#' @inheritParams sced_analysis
#' @param show_MAD_interval If `TRUE`, shade the interval of one median absolute deviation either side of each phase's median.
#' @return A ggplot object, which can be modified with ggplot2's functions.
#' @export
#' @examples
#' sced_plot(data = simulated_data)
#'
#' sced_plot(data = simulated_data, show_MAD_interval = TRUE) +
#'   ggplot2::ylab("Symptom severity")
sced_plot <- function(data, show_MAD_interval = FALSE) {

  plot_data <- check_sced_data(data) |>
    dplyr::group_by(Participant) |>
    dplyr::mutate(intervention_point = min(Timepoint[Condition == "B"]),
                  condition_change = (max(Timepoint[Condition == "A"]) + intervention_point) / 2) |>
    dplyr::group_by(Participant, Condition) |>
    dplyr::mutate(median_score = stats::median(Score),
                  phase_mad = stats::mad(Score)) |>
    dplyr::ungroup() |>
    dplyr::mutate(Participant = stats::reorder(factor(Participant), intervention_point))

  phase_changes <- dplyr::distinct(plot_data, Participant, condition_change)

  plot <- ggplot2::ggplot(plot_data, ggplot2::aes(x = Timepoint, y = Score, group = Condition))

  if (show_MAD_interval) {
    plot <- plot +
      ggplot2::geom_ribbon(ggplot2::aes(ymin = median_score - phase_mad, ymax = median_score + phase_mad),
                           fill = "lightgrey")
  }

  plot +
    ggplot2::geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = "black", linewidth = 0.5) +
    ggplot2::geom_line(ggplot2::aes(y = median_score), linetype = "dashed") +
    ggplot2::geom_point() +
    ggplot2::geom_line() +
    ggplot2::geom_vline(data = phase_changes, ggplot2::aes(xintercept = condition_change),
                        linetype = "dotted") +
    ggplot2::scale_x_continuous(breaks = scales::pretty_breaks(n = 10)) +
    ggplot2::facet_wrap(~ Participant, ncol = 1) +
    ggplot2::theme_classic()
}

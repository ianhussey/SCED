#' Plot each participant's data
#'
#' Each panel is a participant. Participants are ordered by the timepoint at which phase B first starts. Points and solid lines are scores, dashed lines are the median of each phase, straight solid lines are the linear trend within each phase, and vertical dotted lines mark the changes of phase. If any participant has more than two phases, as in an ABAB design, each phase is labelled with its condition.
#'
#' @inheritParams sced_analysis
#' @param show_MAD_interval If `TRUE`, shade the interval of one median absolute deviation either side of each phase's median.
#' @param stepped_phase_change If `TRUE`, join the vertical lines of neighbouring panels, so that one stepped line runs down the plot. This is a common way to show the staggered starts of a multiple baseline design. It changes only the plot: no analysis in this package makes use of the staggered start. Participant labels move to the right of the panels, to leave room for the line. If you add your own facets to the plot, the panels are no longer joined.
#' @return A ggplot object, which can be modified with ggplot2's functions.
#' @seealso [sced_plot_brinley()] to compare all participants' changes in one plot.
#' @export
#' @examples
#' sced_plot(data = simulated_data)
#'
#' sced_plot(data = simulated_data, show_MAD_interval = TRUE) +
#'   ggplot2::ylab("Symptom severity")
#'
#' # one line through all panels, for multiple baseline designs
#' sced_plot(data = simulated_data, stepped_phase_change = TRUE)
sced_plot <- function(data, show_MAD_interval = FALSE, stepped_phase_change = FALSE) {

  plot_data <- check_sced_data(data) |>
    dplyr::group_by(Participant) |>
    dplyr::mutate(intervention_point = min(Timepoint[Condition == "B"])) |>
    dplyr::group_by(Participant, Phase) |>
    dplyr::mutate(median_score = stats::median(Score),
                  phase_mad = stats::mad(Score)) |>
    dplyr::ungroup() |>
    dplyr::mutate(Participant = stats::reorder(factor(Participant), intervention_point))

  # halfway between the last timepoint of each phase and the first of the next
  phase_changes <- plot_data |>
    dplyr::group_by(Participant) |>
    dplyr::mutate(condition_change = (Timepoint + dplyr::lag(Timepoint)) / 2) |>
    dplyr::filter(Phase != dplyr::lag(Phase)) |>
    dplyr::mutate(change = dplyr::row_number()) |>
    dplyr::ungroup() |>
    dplyr::select(Participant, change, condition_change)

  plot <- ggplot2::ggplot(plot_data, ggplot2::aes(x = Timepoint, y = Score, group = Phase))

  if (show_MAD_interval) {
    plot <- plot +
      ggplot2::geom_ribbon(ggplot2::aes(ymin = median_score - phase_mad, ymax = median_score + phase_mad),
                           fill = "lightgrey")
  }

  facets <- if (stepped_phase_change) {
    facet_stepped(phase_changes)
  } else {
    ggplot2::facet_wrap(~ Participant, ncol = 1)
  }

  if (max(phase_changes$change) > 1) {
    labels <- plot_data |>
      dplyr::group_by(Participant, Phase, Condition) |>
      dplyr::summarize(Timepoint = mean(range(Timepoint)), .groups = "drop")
    plot <- plot +
      ggplot2::geom_text(data = labels, ggplot2::aes(y = Inf, label = Condition), vjust = 1.3) +
      # room for the labels
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.05, 0.25)))
  }

  plot +
    ggplot2::geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = "black", linewidth = 0.5) +
    ggplot2::geom_line(ggplot2::aes(y = median_score), linetype = "dashed") +
    ggplot2::geom_point() +
    ggplot2::geom_line() +
    ggplot2::geom_vline(data = phase_changes, ggplot2::aes(xintercept = condition_change),
                        linetype = "dotted") +
    ggplot2::scale_x_continuous(breaks = scales::pretty_breaks(n = 10)) +
    facets +
    ggplot2::theme_classic()
}

# One column of panels, with the phase change lines of neighbouring panels joined across the gap between them.
# The joins are drawn by the facet because only it knows the size of the gap, which depends on the theme.
facet_stepped <- function(phase_changes) {
  facet <- ggplot2::facet_wrap(~ Participant, ncol = 1, strip.position = "right")

  ggplot2::ggproto(
    "FacetStepped", facet,
    draw_panels = function(self, panels, layout, x_scales, y_scales, ranges, coord, ...) {
      table <- ggplot2::ggproto_parent(facet, self)$draw_panels(panels, layout, x_scales, y_scales, ranges, coord, ...)

      # positions of each panel's lines, as a proportion of the panel's width
      layout <- layout[order(layout$ROW), ]
      positions <- lapply(seq_len(nrow(layout)), function(i) {
        change <- phase_changes$condition_change[phase_changes$Participant == layout$Participant[i]]
        scale <- x_scales[[layout$SCALE_X[i]]]
        coord$transform(data.frame(x = scale$transform(change)), ranges[[as.integer(layout$PANEL[i])]])$x
      })

      cells <- table$layout[grepl("^panel", table$layout$name), ]
      cells <- cells[order(cells$t), ]

      for (i in seq_len(nrow(cells) - 1)) {
        # the first change of one panel is joined to the first of the next, and so on
        for (j in seq_len(min(lengths(positions[c(i, i + 1)])))) {
          join <- grid::linesGrob(x = c(positions[[i]][c(j, j)], positions[[i + 1]][c(j, j)]),
                                  y = c(1, 0.5, 0.5, 0),
                                  gp = grid::gpar(lty = "dotted", lwd = 0.5 * ggplot2::.pt))
          table <- gtable::gtable_add_grob(table, join, t = cells$b[i] + 1, b = cells$t[i + 1] - 1, l = cells$l[i],
                                           clip = "on", name = paste0("phase-change-", i, if (j > 1) paste0("-", j)))
        }
      }

      table
    }
  )
}

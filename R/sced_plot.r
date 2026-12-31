#' Plot each participant's data
#'
#' Each panel is a participant, labelled on the right. Participants are ordered by the timepoint at which phase B first
#' starts. Points and the line through them are scores, and vertical dotted lines mark the changes of phase. If any
#' participant has more than two phases, as in an ABAB design, or a follow-up (`"FU"`), each phase is labelled with its
#' condition. The multilevel model does not include the follow-up. See [sced_followup()].
#'
#' The blue lines are the participant's means in each phase. By default, they come from the same multilevel model as in
#' [sced_multilevel()] and [sced_plot_brinley()], so all three show the same results. The caption says which method is
#' drawn, and how it accounts for time.
#'
#' @section How to read the means of the multilevel model:
#' The line in phase A is the mean of the participant's scores. The line in phase B is that mean plus the participant's
#' own change, which is `adjusted` in the `participants` of [sced_multilevel()]. The shaded area is the 95% confidence
#' interval of the change. The phase A mean continues through phase B as a thin line: if the shaded area includes it, the
#' interval includes no change.
#'
#' If the model includes time, the line in phase B is not in the middle of that phase's scores when scores change over
#' time for everyone. The gap
#' between the line and the scores is what the model attributes to time. To draw the means of the scores as they were,
#' without the model, use `level = "mean"`.
#'
#' Do not count how many participants' intervals exclude zero change to judge whether there was a change overall. Use
#' `effect` from [sced_multilevel()].
#'
#' @section What to look for in the scores:
#' The model summarizes the scores, so also look at the scores themselves:
#'
#' - **Level:** are the scores in phase B mostly higher or lower than in phase A?
#' - **Trend:** were scores already changing in phase A, in the same direction as afterwards? Then the change may be a
#' continuation. `show_trend = TRUE` draws the trend of each phase.
#' - **How soon scores change:** if they drift during phase B instead of jumping when it starts, the effect may have built
#' up gradually. If time is in the model, the default then underestimates it. See `effect` in [sced_multilevel()].
#' - **When scores change:** with staggered starts, do scores change when each participant's own phase B starts, or at the
#' same time for everyone? The latter suggests a shared cause other than the intervention.
#' - **Variability and overlap:** how much do the scores of the two phases overlap, and does the spread differ between them?
#' - **Unusual scores:** check single extreme scores for errors in the data. Do not remove a score only because it is
#' extreme.
#'
#' Short phases often show patterns by chance. Use the plot to notice problems and to describe the data, and not to choose
#' a model or to replace the estimate and its interval. If the plot suggests another model than the one you planned, report both.
#' [Read the plots](https://ianhussey.github.io/sced/articles/sced.html#read-the-plots) has an example.
#'
#' @inheritParams sced_analysis
#' @param show_MAD_interval If `TRUE`, shade the interval of one median absolute deviation either side of each phase's median. This draws medians instead of the multilevel model.
#' @param stepped_phase_change If `TRUE`, join the vertical lines of neighbouring panels, so that one stepped line runs down the plot. This is a common way to show the staggered starts of a multiple baseline design. It changes only the lines. If you add your own facets to the plot, the panels are no longer joined.
#' @param level What to draw as the level of each phase. `"multilevel"` is the multilevel model, which needs at least
#' three participants. If it cannot be fitted, `"mean"` is used instead, with a warning. `"mean"` and `"median"` describe
#' the scores of each phase, and are not adjusted for time. `"none"` draws only the scores.
#' @param time How the multilevel model accounts for time: `"none"`, `"linear"`, or `"calendar"`. See
#' [sced_multilevel()] for how to choose. If you leave it out, the change is not adjusted for time, and there is a
#' warning. Set `time = "none"` yourself if that is what you want.
#' @param show_trend If `TRUE`, draw the linear trend within each phase as a straight line. It describes the scores, and is
#' not part of the multilevel model. Shown by default only with `level = "median"`.
#' @param model An optional result of [sced_multilevel()] for the same `data`. The plot then draws this model instead of
#' fitting its own, so that it always matches the results that you report. This is also how to draw a
#' model with `effect = "gradual"`. Its `time` is used, so leave out the `time`
#' argument.
#' @return A ggplot object, which can be modified with ggplot2's functions.
#' @seealso [sced_plot_brinley()] to compare all participants' changes in one plot.
#' @export
#' @examples
#' sced_plot(simulated_data, time = "calendar")
#'
#' # draw a model that you have already fitted
#' multilevel <- sced_multilevel(simulated_data, time = "calendar")
#' sced_plot(simulated_data, model = multilevel) +
#'   ggplot2::ylab("Symptom severity")
#'
#' # one line through all panels, for multiple baseline designs
#' sced_plot(simulated_data, model = multilevel, stepped_phase_change = TRUE)
#'
#' # describe the scores of each phase, without a model
#' sced_plot(simulated_data, level = "median")
sced_plot <- function(data, show_MAD_interval = FALSE, stepped_phase_change = FALSE,
                      level = c("multilevel", "mean", "median", "none"), time = c("none", "linear", "calendar"),
                      show_trend = level == "median", model = NULL) {

  level <- if (missing(level) && show_MAD_interval) "median" else match.arg(level)
  time_missing <- missing(time)
  time <- match.arg(time)
  if (show_MAD_interval && level != "median") {
    stop("`show_MAD_interval` is an interval around the median, so it needs `level = \"median\"`.", call. = FALSE)
  }
  if (level != "multilevel" && (!is.null(model) || time != "none")) {
    stop("`time` and `model` can only be used with `level = \"multilevel\"`.", call. = FALSE)
  }

  all_data <- check_sced_data(data, followup = TRUE)
  # the follow-up is drawn, but is not part of the model
  data <- all_data[all_data$Condition != "FU", ]
  if (!is.null(model)) {
    given <- given_model(model, if (!time_missing) time)
    model <- given$model
    time <- given$time
    check_model_data(model, data)
  } else if (level == "multilevel") {
    model <- fit_for_plot(data, time)
    if (!is.list(model)) {
      warning(model, " The plot shows the mean of each phase instead.", call. = FALSE)
      level <- "mean"
    } else if (time_missing) {
      in_b <- data$Condition == "B"
      warn_time_not_set(tapply(data$Timepoint[in_b], data$Participant[in_b], min))
    }
  }

  plot_data <- all_data |>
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
    ggplot2::facet_wrap(~ Participant, ncol = 1, strip.position = "right")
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

  levels <- switch(level,
                   multilevel = model_levels(plot_data[plot_data$Condition != "FU", ], model, time),
                   mean = mean_levels(plot_data))
  if (level == "multilevel") {
    in_b <- levels[levels$Condition == "B" & !is.na(levels$reference), ]
    plot <- plot +
      ggplot2::geom_rect(data = in_b[!is.na(in_b$lwr), ], inherit.aes = FALSE,
                         ggplot2::aes(xmin = start, xmax = end, ymin = lwr, ymax = upr), fill = "#2a78d6", alpha = 0.2) +
      ggplot2::geom_segment(data = in_b, ggplot2::aes(x = start, xend = end, y = reference, yend = reference),
                            colour = "#2a78d6", linewidth = 0.3)
  }

  if (show_trend) {
    plot <- plot +
      ggplot2::geom_smooth(data = plot_data[plot_data$Condition != "FU", ], method = "lm", formula = y ~ x, se = FALSE, colour = "black", linewidth = 0.5)
  }
  if (level == "median") {
    plot <- plot + ggplot2::geom_line(ggplot2::aes(y = median_score), linetype = "dashed")
  }
  plot <- plot +
    ggplot2::geom_point() +
    ggplot2::geom_line()
  if (!is.null(levels)) {
    plot <- plot +
      ggplot2::geom_segment(data = levels[!is.na(levels$estimate), ],
                            ggplot2::aes(x = start, xend = end, y = estimate, yend = estimate),
                            colour = "#2a78d6", linewidth = 0.9)
  }

  caption <- switch(
    level,
    multilevel = paste0("Blue lines: phase A mean, and phase B mean from a multilevel model, ", describe_time(time), describe_gradual(model),
                        "\nShaded: 95% CI of each participant's change"),
    mean = "Blue lines: phase means, not adjusted for time",
    median = paste0("Dashed lines: phase medians, not adjusted for time",
                    if (show_MAD_interval) "\nShaded: one median absolute deviation either side"))
  if (show_trend) {
    caption <- paste(c(caption, "Straight solid lines: linear trend within each phase"), collapse = "\n")
  }

  if (level == "multilevel") caption <- paste0(caption, describe_left_out(model))
  if (level == "multilevel" && any(plot_data$Condition == "FU")) {
    caption <- paste0(caption, "\nFU: follow-up, which is not part of the model")
  }

  plot +
    ggplot2::geom_vline(data = phase_changes, ggplot2::aes(xintercept = condition_change),
                        linetype = "dotted") +
    ggplot2::scale_x_continuous(breaks = scales::pretty_breaks(n = 10)) +
    facets +
    ggplot2::labs(x = "Timepoint", y = "Score", caption = caption) +
    ggplot2::theme_classic()
}


# The mean of each phase, and where its line starts and ends: halfway to the neighbouring phases, or at the first or
# last timepoint. `plot_data` is sorted by timepoint within participants.
mean_levels <- function(plot_data) {
  plot_data |>
    dplyr::group_by(Participant, Phase, Condition) |>
    dplyr::summarize(first = min(Timepoint), last = max(Timepoint), estimate = mean(Score), .groups = "drop") |>
    dplyr::arrange(Participant, first) |>
    dplyr::group_by(Participant) |>
    dplyr::mutate(start = dplyr::coalesce((first + dplyr::lag(last)) / 2, first),
                  end = dplyr::coalesce((last + dplyr::lead(first)) / 2, last)) |>
    dplyr::ungroup()
}


# The same, with the means of a result of sced_multilevel(). It has one mean for each condition, also if there are
# several phases of each. The interval is that of the change, drawn from the mean of condition A.
model_levels <- function(plot_data, model, time) {
  levels <- mean_levels(plot_data)
  own <- model$participants[match(levels$Participant, model$participants$Participant), ]
  unknown <- is.na(own$adjusted) & !as.character(levels$Participant) %in% left_out(model)
  if (any(unknown)) {
    warning("Some changes cannot be told apart from time or have no variation, so they are drawn without a blue line or ",
            "interval in phase B, for participant(s): ",
            paste(unique(own$Participant[unknown]), collapse = ", "), ".", call. = FALSE)
  }
  in_b <- levels$Condition == "B"
  levels$reference <- own$mean_A
  levels$estimate <- ifelse(in_b, own$adjusted_mean_B, own$mean_A)
  levels$lwr <- ifelse(in_b, own$mean_A + own$adjusted_ci_lwr, NA)
  levels$upr <- ifelse(in_b, own$mean_A + own$adjusted_ci_upr, NA)
  levels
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

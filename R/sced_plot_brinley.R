#' Plot all participants' changes in one modified Brinley plot
#'
#' Plots every participant's phase B score against their phase A score, one point per participant. Points on the solid
#' diagonal did not change. Points above it had higher scores in phase B, and points below it had lower scores.
#'
#' The diamond is the mean change across participants, and the vertical line through it is its 95% confidence interval.
#' By default, the change is estimated with a multilevel model, [sced_multilevel()]. It is in the units of `Score`, so it is not the standardized estimate of
#' [sced_meta_analysis()]. The dashed line is its 95% prediction interval: where the true change of a new, similar
#' participant would be expected to be. It is usually wider than the confidence interval, because people differ. See
#' [sced_multilevel()] for its limits. The grey lines are the 95% confidence intervals of each participant's own change,
#' adjusted for time in the same way as the diamond. All of these lines are read in the same way: they include zero change if they cross the diagonal.
#'
#' The diamond is placed above or below the mean of the participants' phase A scores. The caption says what is drawn.
#'
#' **If participants started the intervention at different times, set `time`.** Without it, anything that changes
#' everyone's scores over time, such as natural recovery, is counted as part of the change. With it, the
#' diamond and the participants' points are both adjusted for time. Each point is drawn at the participant's phase A mean
#' plus their adjusted change, which is `adjusted` in the `participants` of [sced_multilevel()]. To draw the
#' means of phase B as they were, use `time = "none"`.
#'
#' Do not count how many participants' intervals exclude zero change to judge whether there was a change overall, as this
#' is vote counting. Use the diamond and its interval. See the section on *p* values in [sced_analysis()].
#'
#' @section What to use the plot for:
#' **Answer questions about the data with estimates, and not by eye.** The plot shows what the numbers describe:
#'
#' - **Mean change** (the diamond and its interval): `effect` in [sced_multilevel()]. If the interval crosses the diagonal,
#' no change on average is compatible with the data. This does not show that there was no change.
#' - **How much people differ in their change** (the spread of the points around a line parallel to the diagonal):
#' `sd_change` in [sced_variation()], and the prediction interval. Some of the spread is always chance.
#' - **Each person's change** (the points and grey lines): `participants` in [sced_multilevel()].
#'
#' Points at the extremes of phase A are often further from the diagonal. Regression to the mean alone can cause this, so it does
#' not show that the intervention works better for some people. Use the plot to find errors in the data and unusual participants.
#'
#' @section Why "improvement" and not "benefit":
#' The sides of the diagonal are labelled "Improvement" and "Deterioration", and not "Benefit" and "Harm", on purpose.
#' Improvement and deterioration describe what happened to the scores. Benefit and harm say that the intervention caused
#' it, which a single baseline A-B design cannot show. Scores can also change because of natural recovery, regression to
#' the mean, or something else that happened at the same time. A participant in the improvement area may have improved
#' without the intervention, and one in the deterioration area may have got worse despite it.
#'
#' Use the same wording when you describe the plot: "7 of 10 participants improved", not "7 of 10 participants
#' benefited". See [Uses and misuses of SCED](https://ianhussey.github.io/sced/articles/uses-and-misuses.html), or
#' `vignette("uses-and-misuses")`, for the reasons and for designs that can support causal claims.
#'
#' @section Checking the baseline:
#' The plot does not show time, so a trend that began in the baseline can look like a change between phases. Inspect
#' [sced_plot()] too.
#' `compare = "baseline"` plots the second half of phase A against the first half, to check whether scores were already
#' changing before the intervention. Points should be scattered around the diagonal. If most are on one side of it, the
#' change between phases may be a continuation of that trend. With an odd number of timepoints, the middle one is in the
#' second half. Participants with only one timepoint in phase A are left out, with a warning.
#'
#' Points near the diagonal do not prove that there was no trend, especially when baselines are short. The two halves are
#' also closer together in time than phases A and B are, so a steady trend looks smaller in this plot than in the plot of
#' the phases.
#'
#' @inheritParams sced_analysis
#' @param compare Plot phase B against phase A (`"phases"`), or the second half of phase A against the first half
#' (`"baseline"`). See the section on checking the baseline.
#' @param summary Use the `"mean"` or `"median"` of each phase, or of each half of phase A. This affects the participants'
#' points. The multilevel model always estimates a difference in means, so with `"median"` the points are not adjusted for
#' time.
#' @param pooled How to estimate the mean change that is drawn as a diamond. `"multilevel"` uses [sced_multilevel()],
#' which is recommended. It needs at least three participants. If the model cannot be fitted, `"mean"` is used instead,
#' with a warning. `"mean"` is the mean of the participants' changes, with a *t* interval, and `"none"` draws no diamond.
#' @param time How the multilevel model accounts for time: `"none"`, `"linear"`, or `"calendar"`. See
#' [sced_multilevel()] for how to choose. Decide before you look at the results. If you leave it out, the change is not
#' adjusted for time, and there is a warning. Set `time = "none"` yourself if that is what you want.
#' @param improvement Whether `"higher"` or `"lower"` scores are an improvement. If given, the sides of the diagonal are
#' labelled as improvement and deterioration. If `NULL`, they are labelled only as higher and lower.
#' @param important_change An optional number: the smallest change, in the units of `Score`, that would matter in
#' practice. Dashed lines are drawn this far either side of the diagonal. If `improvement` is also given, the areas
#' beyond them are shaded. Choose it before seeing the results, from previous research or clinical judgement.
#' @param cutoff An optional score to mark on both axes, such as a clinical cutoff.
#' @param show_data If `TRUE`, draw every score in a lighter colour. Each participant's scores form a cross through their
#' point: phase A scores are spread horizontally, and phase B scores vertically. Best with few participants.
#' @param show_MAD_interval If `TRUE`, draw a cross on each point that extends one median absolute deviation either side,
#' to show how much that participant's scores varied within each phase or half. It does not show whether they changed. The
#' points are then not adjusted for time.
#' @param show_prediction_interval If `TRUE`, draw the 95% prediction interval of the change as a dashed line. It needs
#' `pooled = "multilevel"`, and is shown by default whenever that is used.
#' @param show_change_interval If `TRUE`, draw the 95% confidence interval of each participant's change as a vertical line
#' through their point, which is read in the same way as the diamond's: it includes zero change if it crosses the
#' diagonal. Shown by default, unless `summary = "median"` or `show_MAD_interval = TRUE`. It needs `summary = "mean"`.
#' With `pooled = "multilevel"`, these are the intervals of [sced_multilevel()], which are adjusted for time and
#' autocorrelation. See there for how accurate they are. With other values of `pooled`, or `compare = "baseline"`, they
#' are Welch *t* intervals of the difference in means, which are not adjusted for either. Do not count the intervals that
#' exclude zero to judge whether there was a change overall. Use the diamond and its interval.
#' @param label If `TRUE`, label points with the participant.
#' @param limits An optional pair of numbers for the ends of both axes, such as the lowest and highest possible scores.
#' @param model An optional result of [sced_multilevel()] for the same `data`. The plot then draws this model instead of
#' fitting its own, so that it always matches the results that you report. This is also how to draw a
#' model with `effect = "gradual"`. Its `time` is used, so leave out the `time`
#' argument, and so is its `improvement`, if it has one. If `NULL`, the model is fitted for the plot, with autocorrelation. It is the same as that of
#' `sced_multilevel()` with the same `time`.
#' @return A ggplot object, which can be modified with ggplot2's functions.
#' @seealso [sced_plot()] to plot each participant's scores over time, and `vignette("sced")` for a worked example.
#' @references
#' Blampied, N. M. (2017). Analyzing therapeutic change using modified Brinley plots: History, construction, and
#' interpretation. *Behavior Therapy, 48*(1), 115-127. \doi{10.1016/j.beth.2016.09.002}
#'
#' Manolov, R., & Tanious, R. (2022). Assessing consistency in single-case data features using modified Brinley plots.
#' *Behavior Modification, 46*(3), 581-627. \doi{10.1177/0145445520982969}
#' @export
#' @examples
#' sced_plot_brinley(simulated_data, time = "calendar")
#'
#' sced_plot_brinley(simulated_data, time = "calendar", improvement = "higher", important_change = 1)
#'
#' # draw a model that you have already fitted
#' multilevel <- sced_multilevel(simulated_data, time = "calendar")
#' sced_plot_brinley(simulated_data, model = multilevel)
#'
#' # were scores already changing during the baseline?
#' sced_plot_brinley(simulated_data, compare = "baseline")
sced_plot_brinley <- function(data, compare = c("phases", "baseline"), summary = c("mean", "median"),
                              pooled = c("multilevel", "mean", "none"), time = c("none", "linear", "calendar"),
                              improvement = NULL, important_change = NULL, cutoff = NULL,
                              show_data = FALSE, show_MAD_interval = FALSE,
                              show_change_interval = summary == "mean" && !show_MAD_interval,
                              show_prediction_interval = pooled == "multilevel",
                              label = TRUE, limits = NULL, model = NULL) {

  compare <- match.arg(compare)
  summary <- match.arg(summary)
  pooled <- match.arg(pooled)
  time_missing <- missing(time)
  time <- match.arg(time)
  if (!is.null(improvement)) {
    improvement <- match.arg(improvement, c("higher", "lower"))
  }
  if (!is.null(model)) {
    if (pooled != "multilevel" || compare == "baseline") {
      stop("`model` can only be used with `pooled = \"multilevel\"` and `compare = \"phases\"`.", call. = FALSE)
    }
    given <- given_model(model, if (!time_missing) time, improvement)
    model <- given$model
    time <- given$time
    improvement <- given$improvement
    # sced_multilevel() has already warned if time was not chosen
    time_missing <- FALSE
  }
  if (time != "none" && (pooled != "multilevel" || compare == "baseline")) {
    stop("`time` can only be used with `pooled = \"multilevel\"` and `compare = \"phases\"`.", call. = FALSE)
  }
  centre <- switch(summary, median = stats::median, mean = mean)
  if (!is.null(important_change) &&
      !(is.numeric(important_change) && length(important_change) == 1 && isTRUE(important_change > 0))) {
    stop("`important_change` must be a single number above zero, or NULL.", call. = FALSE)
  }
  if (!is.null(limits) && !(is.numeric(limits) && length(limits) == 2 && isTRUE(limits[1] < limits[2]))) {
    stop("`limits` must be two increasing numbers, or NULL.", call. = FALSE)
  }

  if (show_change_interval && summary != "mean") {
    stop("`show_change_interval` is the interval of a difference in means, so it needs `summary = \"mean\"`.",
         call. = FALSE)
  }
  if (show_change_interval && show_MAD_interval) {
    stop("Use only one of `show_change_interval` and `show_MAD_interval`, as their lines would be confused.",
         call. = FALSE)
  }

  if (show_prediction_interval && pooled != "multilevel") {
    stop("`show_prediction_interval` needs `pooled = \"multilevel\"`.", call. = FALSE)
  }

  data <- check_sced_data(data)
  all_data <- data
  if (!is.null(model)) data <- data[!as.character(data$Participant) %in% left_out(model), ]
  if (compare == "baseline") {
    data <- split_baseline(data)
  }

  plot_data <- data |>
    dplyr::group_by(Participant) |>
    dplyr::summarize(score_A = centre(Score[Condition == "A"]),
                     score_B = centre(Score[Condition == "B"]),
                     mad_A = stats::mad(Score[Condition == "A"]),
                     mad_B = stats::mad(Score[Condition == "B"]),
                     change_margin = change_margin(Score[Condition == "A"], Score[Condition == "B"]),
                     .groups = "drop") |>
    dplyr::mutate(change_lwr = score_B - change_margin,
                  change_upr = score_B + change_margin)

  if (!is.null(model)) {
    check_model_data(model, all_data)
  } else if (pooled == "multilevel") {
    model <- fit_for_plot(data, time)
  }
  mean_change <- switch(pooled,
                        multilevel = pool_multilevel(model, data, plot_data, time,
                                                     warn = time_missing && compare == "phases"),
                        mean = pool_changes(plot_data$score_A, plot_data$score_B),
                        none = NULL)

  if (compare == "baseline" && pooled != "none") {
    # `time` does not apply here
    mean_change$caption <- sub(", not adjusted for time", "", mean_change$caption)
  }

  # the model estimates a difference in means, and time does not apply to the halves of a baseline
  use_model <- is.list(model) && compare == "phases" && summary == "mean" && !show_MAD_interval
  if (use_model) {
    changes <- model$participants[match(plot_data$Participant, model$participants$Participant), ]
    if (anyNA(changes$adjusted)) {
      warning("Some changes cannot be told apart from time or have no variation, so they are drawn without a ",
              "point or interval, for participant(s): ",
              paste(plot_data$Participant[is.na(changes$adjusted)], collapse = ", "), ".", call. = FALSE)
    }
    plot_data$score_B <- plot_data$score_A + changes$adjusted
    plot_data$change_lwr <- plot_data$score_A + changes$adjusted_ci_lwr
    plot_data$change_upr <- plot_data$score_A + changes$adjusted_ci_upr
  }

  # there is none if the mean was used instead of the model
  show_prediction_interval <- show_prediction_interval && !is.na(mean_change$pi_lwr)

  # each score, placed level with its participant's point
  scores <- if (show_data) {
    data |>
      dplyr::left_join(plot_data, by = "Participant") |>
      dplyr::mutate(score_A = ifelse(Condition == "A", Score, score_A),
                    score_B = ifelse(Condition == "B", Score, score_B))
  }

  if (is.null(limits)) {
    # the same limits on both axes, so that the diagonal is at 45 degrees
    margin_A <- if (show_MAD_interval) plot_data$mad_A else 0
    margin_B <- if (show_MAD_interval) plot_data$mad_B else 0
    limits <- range(plot_data$score_A - margin_A, plot_data$score_A + margin_A,
                    plot_data$score_B - margin_B, plot_data$score_B + margin_B,
                    if (show_change_interval) c(plot_data$change_lwr, plot_data$change_upr),
                    mean_change$y, mean_change$lwr, mean_change$upr,
                    if (show_prediction_interval) c(mean_change$pi_lwr, mean_change$pi_upr), cutoff, scores$Score, na.rm = TRUE)
    limits <- limits + c(-1, 1) * 0.08 * max(diff(limits), 1e-8)
  }

  plot <- ggplot2::ggplot(plot_data, ggplot2::aes(x = score_A, y = score_B))

  if (!is.null(important_change)) {
    if (!is.null(improvement)) {
      colours <- c(higher = "#2a78d6", lower = "#eb6834")
      if (improvement == "lower") colours <- c(higher = "#eb6834", lower = "#2a78d6")
      # polygons that reach beyond the plot, which are clipped at its edges
      far <- limits + c(-2, 2) * diff(limits)
      plot <- plot +
        ggplot2::annotate("polygon", x = far[c(1, 2, 1)], y = c(far + important_change, far[2] + important_change),
                          fill = colours[["higher"]], alpha = 0.12) +
        ggplot2::annotate("polygon", x = far[c(1, 2, 2)], y = c(far - important_change, far[1] - important_change),
                          fill = colours[["lower"]], alpha = 0.12)
    }
    plot <- plot +
      ggplot2::geom_abline(slope = 1, intercept = c(-1, 1) * important_change, linetype = "dashed", colour = "grey40")
  }

  plot <- plot + ggplot2::geom_abline(slope = 1, intercept = 0)

  if (!is.null(cutoff)) {
    plot <- plot +
      ggplot2::geom_hline(yintercept = cutoff, linetype = "dotted") +
      ggplot2::geom_vline(xintercept = cutoff, linetype = "dotted")
  }
  if (show_MAD_interval) {
    plot <- plot +
      ggplot2::geom_segment(ggplot2::aes(x = score_A - mad_A, xend = score_A + mad_A, yend = score_B),
                            colour = "grey60") +
      ggplot2::geom_segment(ggplot2::aes(y = score_B - mad_B, yend = score_B + mad_B, xend = score_A),
                            colour = "grey60")
  }

  if (show_data) {
    plot <- plot + ggplot2::geom_point(data = scores, colour = "grey30", alpha = 0.3, size = 1.1)
  }

  if (show_change_interval) {
    plot <- plot +
      ggplot2::geom_segment(data = plot_data[!is.na(plot_data$change_lwr), ],
                            ggplot2::aes(y = change_lwr, yend = change_upr, xend = score_A),
                            colour = "grey50")
  }

  plot <- plot +
    ggplot2::geom_point(shape = 21, size = 2.2, fill = "black", na.rm = TRUE)

  if (!is.null(mean_change)) {
    if (show_prediction_interval) {
      plot <- plot + ggplot2::annotate("segment", x = mean_change$x, xend = mean_change$x, y = mean_change$pi_lwr,
                                       yend = mean_change$pi_upr, linewidth = 0.7, linetype = "22", colour = "#b06f00")
    }
    if (!is.na(mean_change$lwr)) {
      plot <- plot + ggplot2::annotate("segment", x = mean_change$x, xend = mean_change$x,
                                       y = mean_change$lwr, yend = mean_change$upr, linewidth = 0.8)
    }
    plot <- plot + ggplot2::annotate("point", x = mean_change$x, y = mean_change$y, shape = 23, size = 4.5,
                                     fill = "#eda100")
  }
  if (label) {
    plot <- plot +
      ggplot2::geom_text(ggplot2::aes(label = Participant), hjust = -0.6, vjust = -0.5, size = 3, na.rm = TRUE)
  }

  sides <- if (is.null(improvement)) {
    if (compare == "phases") c("Higher in phase B", "Lower in phase B") else c("Rising baseline", "Falling baseline")
  } else if (improvement == "higher") {
    c("Improvement", "Deterioration")
  } else {
    c("Deterioration", "Improvement")
  }

  caption <- mean_change$caption
  if (show_prediction_interval) {
    caption <- paste0(caption, "\nDashed line: 95% prediction interval for a new participant's change")
  }
  if (show_change_interval) {
    caption <- paste(c(caption, paste0("Grey lines: 95% CI of each participant's change",
                                       if (use_model && time != "none") {
                                         ", adjusted in the same way"
                                       } else if (compare == "phases") {
                                         ", not adjusted for time"
                                       })), collapse = "\n")
  }
  if (use_model && time != "none") {
    caption <- paste0(caption, "\nPoints: phase means, with phase B adjusted for time")
  } else if (time != "none") {
    caption <- paste0(caption, "\nPoints: phase ", summary, "s, not adjusted for time")
  }

  if (!is.null(model)) caption <- paste0(caption, describe_left_out(model))

  axes <- if (compare == "phases") c("Phase A", "Phase B") else c("First half of phase A,", "Second half of phase A,")

  plot +
    ggplot2::annotate("text", x = c(-Inf, Inf), y = c(Inf, -Inf), label = sides, hjust = c(-0.1, 1.1),
                      vjust = c(1.6, -0.9), size = 3.3, fontface = "italic", colour = "grey30") +
    ggplot2::coord_equal(xlim = limits, ylim = limits, expand = FALSE) +
    ggplot2::labs(x = paste(axes[1], summary), y = paste0(axes[2], " ", summary, if (use_model && time != "none") ", adjusted for time"),
                  caption = caption) +
    ggplot2::theme_classic()
}


# Half the width of the Welch 95% confidence interval of the difference in means.
# NA if it cannot be estimated.
change_margin <- function(a, b) {
  if (length(a) < 2 || length(b) < 2) return(NA_real_)
  v <- c(stats::var(a) / length(a), stats::var(b) / length(b))
  if (sum(v) == 0) return(NA_real_)
  df <- sum(v)^2 / sum(v^2 / (c(length(a), length(b)) - 1))
  stats::qt(0.975, df) * sqrt(sum(v))
}


# The mean of the participants' changes with a t interval, as a position on the
# plot. The interval is NA with one participant.
pool_changes <- function(score_A, score_B) {
  change <- score_B - score_A
  k <- length(change)
  half_width <- if (k > 1) stats::qt(0.975, k - 1) * stats::sd(change) / sqrt(k) else NA_real_
  x <- mean(score_A)
  data.frame(x = x, y = x + mean(change), change = mean(change),
             lwr = x + mean(change) - half_width, upr = x + mean(change) + half_width,
             pi_lwr = NA_real_, pi_upr = NA_real_,
             caption = "Diamond: mean of the participants' changes, 95% CI, not adjusted for time")
}


# How a result of sced_multilevel() accounts for time, or an error if it is something else
time_of_model <- function(model) {
  if (!is.list(model) || !inherits(model$model_fit, "lme") || !is.data.frame(model$effect) ||
      !"adjusted" %in% names(model$participants) || !is.character(model$improvement)) {
    stop("`model` must be the output of sced_multilevel().", call. = FALSE)
  }
  terms <- attr(stats::terms(model$model_fit), "term.labels")
  if ("factor(Timepoint)" %in% terms) "calendar" else if ("Timepoint" %in% terms) "linear" else "none"
}


# Prepare a result of sced_multilevel() that the user gave to a plot. `time` and `improvement` are the plot's arguments,
# or NULL if they were not set. Plots have raw scores on their axes, so changes are returned in their direction.
given_model <- function(model, time = NULL, improvement = NULL) {
  model_time <- time_of_model(model)
  if (!is.null(time) && time != model_time) {
    stop("`time` is \"", time, "\", but `model` was fitted with `time = \"", model_time, "\"`. Leave out `time` to use ",
         "that of the model.", call. = FALSE)
  }
  if (!is.na(model$improvement)) {
    if (!is.null(improvement) && !identical(improvement, model$improvement)) {
      stop("`improvement` is \"", improvement, "\", but `model` was fitted with `improvement = \"", model$improvement,
           "\"`.", call. = FALSE)
    }
    improvement <- model$improvement
    if (improvement == "lower") model <- invert_multilevel(model)
  }
  list(model = model, time = model_time, improvement = improvement)
}


# How a model accounts for time, as text for a caption
describe_time <- function(time) {
  switch(time, none = "not adjusted for time", linear = "adjusted for a linear trend",
         calendar = "adjusted for timepoint")
}


# Whether a result of sced_multilevel() lets the change grow during phase B, as text for a caption
describe_gradual <- function(model) {
  if (!is.null(model$slope)) "\nThe change could grow during phase B. This is its mean over phase B"
}


# Stop if a result of sced_multilevel() is not for this data, which is the output of check_sced_data()
check_model_data <- function(model, data) {
  data <- data[!as.character(data$Participant) %in% left_out(model), ]
  comparable <- function(x) {
    x <- data.frame(Participant = as.character(x$Participant), Timepoint = as.numeric(x$Timepoint),
                    Condition = as.character(x$Condition), Score = as.numeric(x$Score))
    x <- x[order(x$Participant, x$Timepoint, x$Condition, x$Score), ]
    rownames(x) <- NULL
    x
  }
  if (!isTRUE(all.equal(comparable(model$model_fit$data), comparable(data)))) {
    stop("`model` was fitted to different data. Use the same `data` for sced_multilevel() and the plot.", call. = FALSE)
  }
}


# The multilevel model, or the reason why there is none, as text
fit_for_plot <- function(data, time) {
  model <- tryCatch(sced_multilevel(data, time = time), error = function(e) conditionMessage(e))
  if (is.list(model) && !all(is.finite(unlist(model$effect[c("estimate", "ci_lwr", "ci_upr")])))) {
    model <- "The multilevel model gave no confidence interval."
  }
  # nothing else is adjusted for time, so it cannot stand in for a model that is
  if (!is.list(model) && time != "none") stop(model, call. = FALSE)
  model
}


# The multilevel model's mean change, as a position on the plot. A model that
# includes time has no single baseline level, so the change is always drawn from
# the participants' mean score in phase A. `model` is from fit_for_plot().
pool_multilevel <- function(model, data, plot_data, time, warn = FALSE) {

  if (!is.list(model)) {
    warning(model, " The diamond is the mean of the participants' changes instead.", call. = FALSE)
    return(pool_changes(plot_data$score_A, plot_data$score_B))
  }
  effect <- model$effect

  if (warn) {
    in_b <- data$Condition == "B"
    warn_time_not_set(tapply(data$Timepoint[in_b], data$Participant[in_b], min))
  }

  x <- mean(plot_data$score_A)
  data.frame(x = x, y = x + effect$estimate, change = effect$estimate,
             lwr = x + effect$ci_lwr, upr = x + effect$ci_upr,
             pi_lwr = x + effect$pi_lwr, pi_upr = x + effect$pi_upr,
             caption = paste0("Diamond: mean change from a multilevel model, 95% CI, ",
                              describe_time(time), describe_gradual(model)))
}


# Keep only phase A, and recode its first half as condition A and its second half
# as condition B. An odd timepoint goes to the second half. `data` is the output
# of check_sced_data(), so it is sorted by timepoint.
split_baseline <- function(data) {
  baseline <- data |>
    dplyr::filter(Phase == "A1") |>
    dplyr::group_by(Participant) |>
    dplyr::mutate(n_A = dplyr::n(),
                  Condition = ifelse(dplyr::row_number() <= n_A / 2, "A", "B"),
                  Phase = paste0(Condition, 1)) |>
    dplyr::ungroup()

  too_short <- unique(baseline$Participant[baseline$n_A < 2])
  baseline <- dplyr::filter(baseline, n_A >= 2)
  if (nrow(baseline) == 0) {
    stop("No participant has two or more timepoints in phase A, so their baselines cannot be split.", call. = FALSE)
  }
  if (length(too_short) > 0) {
    warning("Participant(s) with only one timepoint in phase A were left out: ",
            paste(too_short, collapse = ", "), ".", call. = FALSE)
  }
  dplyr::select(baseline, -n_A)
}

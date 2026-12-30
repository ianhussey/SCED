three_cases <- rbind(make_case(1:3, 4:6, "x"), make_case(c(2, 2, 5), c(1, 1, 1), "y"),
                     make_case(c(4, 5, 6), c(8, 9, 10), "z"))

# the layers of a built plot that use the given geom
layers_with <- function(plot, geom) {
  Filter(function(layer) inherits(layer$geom, geom), plot$layers)
}

test_that("each participant is one point, at their phase means", {
  plot <- sced_plot_brinley(three_cases, summary = "median", pooled = "none")
  expect_equal(plot$data$score_A, c(2, 2, 5))
  expect_equal(plot$data$score_B, c(5, 1, 9))
  expect_equal(sced_plot_brinley(three_cases, pooled = "none")$data$score_A, c(2, 3, 5))
})

test_that("the pooled change and its interval match a t test", {
  a <- c(2, 2, 5)
  b <- c(5, 1, 9)
  pooled <- pool_changes(a, b)
  expect_equal(pooled$change, mean(b - a))
  expect_equal(c(pooled$x, pooled$y), c(mean(a), mean(b)))
  expect_equal(c(pooled$lwr, pooled$upr) - pooled$x, as.numeric(t.test(b - a)$conf.int))
})

test_that("one participant has a pooled point but no interval", {
  expect_true(is.na(pool_changes(1, 2)$lwr))
  expect_silent(ggplot2::ggplot_build(sced_plot_brinley(make_case(1:3, 4:6), pooled = "mean")))
})

test_that("participants without any variation can be plotted", {
  expect_silent(ggplot2::ggplot_build(sced_plot_brinley(make_case(c(1, 1, 1), c(1, 1, 1)), pooled = "mean")))
})

test_that("sides are named as improvement only when the direction is given", {
  sides <- function(...) {
    layers <- layers_with(sced_plot_brinley(three_cases, label = FALSE, pooled = "none", ...), "GeomText")
    as.character(layers[[1]]$aes_params$label)
  }
  expect_equal(sides(), c("Higher in phase B", "Lower in phase B"))
  expect_equal(sides(improvement = "higher"), c("Improvement", "Deterioration"))
  expect_equal(sides(improvement = "lower"), c("Deterioration", "Improvement"))
  expect_error(sides(improvement = "up"))
})

test_that("important change is drawn either side of the diagonal, and shaded if the direction is given", {
  plot <- sced_plot_brinley(three_cases, pooled = "none", important_change = 2)
  expect_equal(layers_with(plot, "GeomAbline")[[1]]$data$intercept, c(-2, 2))
  expect_length(layers_with(plot, "GeomPolygon"), 0)
  shaded <- sced_plot_brinley(three_cases, pooled = "none", important_change = 2, improvement = "lower")
  expect_length(layers_with(shaded, "GeomPolygon"), 2)
  # blue, for improvement, is below the diagonal
  expect_equal(layers_with(shaded, "GeomPolygon")[[2]]$aes_params$fill, "#2a78d6")
  expect_error(sced_plot_brinley(three_cases, pooled = "none", important_change = -1), "above zero")
  expect_error(sced_plot_brinley(three_cases, pooled = "none", important_change = c(1, 2)), "single number")
})

test_that("both axes have the same limits, which can be set", {
  ranges <- function(plot) ggplot2::ggplot_build(plot)$layout$panel_params[[1]]
  automatic <- ranges(sced_plot_brinley(three_cases, pooled = "none", cutoff = 30))
  expect_equal(automatic$x.range, automatic$y.range)
  expect_gt(automatic$x.range[2], 30)
  expect_equal(ranges(sced_plot_brinley(three_cases, pooled = "none", limits = c(0, 20)))$x.range, c(0, 20))
  expect_error(sced_plot_brinley(three_cases, pooled = "none", limits = c(5, 1)), "increasing")
})

test_that("it builds silently with every option", {
  expect_silent(ggplot2::ggplot_build(
    sced_plot_brinley(simulated_data, show_MAD_interval = TRUE, show_data = TRUE, cutoff = 1, improvement = "higher",
                      important_change = 1, summary = "mean", time = "none")))
  expect_silent(ggplot2::ggplot_build(sced_plot_brinley(simulated_data, pooled = "none", label = FALSE)))
})

test_that("the baseline check compares the halves of phase A, with an odd timepoint in the second", {
  data <- rbind(make_case(c(1, 3, 10, 20), c(99, 99), "even"), make_case(c(1, 3, 5, 7, 30), c(99, 99), "odd"))
  # row order should not matter, only Timepoint
  plot <- sced_plot_brinley(data[nrow(data):1, ], compare = "baseline", summary = "median", pooled = "mean")
  expect_equal(plot$data$Participant, c("even", "odd"))
  expect_equal(plot$data$score_A, c(2, 2))
  expect_equal(plot$data$score_B, c(15, 7))
  expect_equal(plot$labels$x, "First half of phase A, median")
  expect_silent(ggplot2::ggplot_build(plot))
})

test_that("baselines that cannot be split are reported", {
  short <- make_case(1, c(2, 3), "short")
  expect_warning(plot <- sced_plot_brinley(rbind(short, three_cases), compare = "baseline", pooled = "mean"), "left out: short")
  expect_equal(plot$data$Participant, c("x", "y", "z"))
  expect_error(sced_plot_brinley(short, compare = "baseline"), "cannot be split")
})

test_that("the sides of the baseline check describe the trend", {
  plot <- sced_plot_brinley(three_cases, compare = "baseline", pooled = "none", label = FALSE)
  expect_equal(as.character(layers_with(plot, "GeomText")[[1]]$aes_params$label),
               c("Rising baseline", "Falling baseline"))
})

test_that("the diamond is the multilevel estimate by default, with the time that was asked for", {
  # the diamond is the only point layer with that shape, and its two intervals the only annotated segments
  diamond <- function(plot) Filter(function(l) identical(l$aes_params$shape, 23), plot$layers)[[1]]$data
  baseline <- mean(sced_plot_brinley(simulated_data, pooled = "none")$data$score_A)
  for (time in c("none", "linear", "calendar")) {
    plot <- sced_plot_brinley(simulated_data, time = time)
    effect <- sced_multilevel(simulated_data, time = time)$effect
    lines <- Filter(function(l) "yend" %in% names(l$data), layers_with(plot, "GeomSegment"))
    prediction <- lines[[1]]$data
    interval <- lines[[2]]$data
    expect_equal(c(prediction$y, prediction$yend) - baseline, c(effect$pi_lwr, effect$pi_upr))
    expect_equal(diamond(plot)$y - baseline, effect$estimate)
    expect_equal(c(interval$y, interval$yend) - baseline, c(effect$ci_lwr, effect$ci_upr))
  }
  expect_match(plot$labels$caption, "adjusted for timepoint")
})

test_that("the mean replaces a multilevel model that cannot be fitted, but not one with time", {
  two <- rbind(make_case(1:3, 4:6, "x"), make_case(c(2, 2, 5), c(1, 1, 1), "y"))
  expect_warning(plot <- sced_plot_brinley(two), "three participants.*instead")
  expect_match(plot$labels$caption, "mean of the participants' changes")
  expect_error(sced_plot_brinley(two, time = "linear"), "three participants")
  expect_error(sced_plot_brinley(two, pooled = "mean", time = "linear"), "only be used")
  expect_error(sced_plot_brinley(simulated_data, compare = "baseline", time = "linear"), "only be used")
})

test_that("every score is drawn level with its participant's point", {
  plot <- sced_plot_brinley(three_cases, pooled = "none", show_data = TRUE)
  scores <- layers_with(plot, "GeomPoint")[[1]]$data
  z <- scores[scores$Participant == "z", ]
  expect_equal(z$score_A, c(4, 5, 6, 5, 5, 5))
  expect_equal(z$score_B, c(9, 9, 9, 8, 9, 10))
  expect_equal(nrow(scores), nrow(three_cases))
})

test_that("there is one warning if time was not chosen, and only if it matters", {
  expect_length(testthat::capture_warnings(sced_plot_brinley(simulated_data)), 1)
  expect_warning(sced_plot_brinley(simulated_data), "`time` was not set")
  expect_silent(sced_plot_brinley(simulated_data, time = "none"))
  expect_silent(sced_plot_brinley(simulated_data, pooled = "mean"))
  expect_silent(sced_plot_brinley(simulated_data, compare = "baseline"))
})

test_that("the interval of each participant's change matches a Welch t test without the model", {
  plot <- sced_plot_brinley(simulated_data, pooled = "mean")
  one <- simulated_data[simulated_data$Participant == 1, ]
  interval <- t.test(one$Score[one$Condition == "B"], one$Score[one$Condition == "A"])$conf.int
  point <- plot$data[plot$data$Participant == 1, ]
  expect_equal(c(point$change_lwr, point$change_upr) - point$score_A, as.numeric(interval))
  expect_match(plot$labels$caption, "Grey lines")
  expect_silent(ggplot2::ggplot_build(plot))
})

test_that("change intervals are left out if they cannot be estimated, and refused if they would mislead", {
  data <- rbind(three_cases, make_case(1, 4:6, "short"), make_case(c(1, 1), c(2, 2), "constant"))
  plot <- sced_plot_brinley(data, show_change_interval = TRUE, pooled = "none")
  expect_equal(sort(plot$data$Participant[is.na(plot$data$change_lwr)]), c("constant", "short"))
  expect_silent(ggplot2::ggplot_build(plot))
  expect_error(sced_plot_brinley(data, show_change_interval = TRUE, summary = "median"), "difference in means")
  expect_error(sced_plot_brinley(data, show_change_interval = TRUE, show_MAD_interval = TRUE), "only one")
})

test_that("all intervals are drawn by default, and left out where they do not apply", {
  segments <- function(...) length(layers_with(sced_plot_brinley(simulated_data, time = "none", ...), "GeomSegment"))
  expect_equal(segments(), 3)
  expect_equal(segments(summary = "median"), 2)
  expect_equal(segments(show_change_interval = FALSE, show_prediction_interval = FALSE), 1)
  expect_no_match(sced_plot_brinley(simulated_data, pooled = "mean")$labels$caption, "prediction")
  expect_error(segments(pooled = "mean", show_prediction_interval = TRUE), "multilevel")
})

test_that("with the multilevel model, participants are drawn at their adjusted changes", {
  plot <- sced_plot_brinley(simulated_data, time = "calendar")
  changes <- sced_multilevel(simulated_data, time = "calendar")$participants
  expect_equal(plot$data$score_B - plot$data$score_A, changes$adjusted)
  expect_equal(plot$data$change_lwr - plot$data$score_A, changes$adjusted_ci_lwr)
  expect_equal(plot$data$change_upr - plot$data$score_A, changes$adjusted_ci_upr)
  expect_equal(plot$data$unadjusted_B - plot$data$score_A, changes$difference)
  expect_match(plot$labels$caption, "Hollow points")
  expect_match(plot$labels$y, "adjusted for time")
  # there is nothing to compare if time is left out
  expect_true(all(is.na(sced_plot_brinley(simulated_data, time = "none")$data$unadjusted_B)))
})

test_that("points are the phases as they were where the model's changes do not apply", {
  for (plot in list(sced_plot_brinley(simulated_data, time = "calendar", summary = "median"),
                    sced_plot_brinley(simulated_data, time = "calendar", show_MAD_interval = TRUE))) {
    expect_true(all(is.na(plot$data$unadjusted_B)))
    expect_match(plot$labels$caption, "Points: phase me.*not adjusted for time")
  }
  expect_equal(plot$data$score_B - plot$data$score_A,
               sced_multilevel(simulated_data, time = "none")$participants$difference)
})

test_that("a model that was already fitted is drawn, and not fitted again", {
  for (time in c("none", "linear", "calendar")) {
    model <- sced_multilevel(simulated_data, time = time)
    expect_silent(plot <- sced_plot_brinley(simulated_data, model = model))
    fitted_by_plot <- sced_plot_brinley(simulated_data, time = time)
    expect_equal(plot$data, fitted_by_plot$data)
    expect_equal(plot$labels, fitted_by_plot$labels)
  }
  # a model that the plot would not have fitted itself
  model <- sced_multilevel(simulated_data, time = "calendar", autocorrelation = FALSE)
  # row order does not matter
  plot <- sced_plot_brinley(simulated_data[nrow(simulated_data):1, ], model = model)
  expect_equal(plot$data$score_B - plot$data$score_A, model$participants$adjusted)
})

test_that("a model that does not belong to the plot is refused", {
  model <- sced_multilevel(simulated_data, time = "calendar")
  changed <- simulated_data
  changed$Score[1] <- changed$Score[1] + 1
  expect_error(sced_plot_brinley(changed, model = model), "different data")
  expect_error(sced_plot_brinley(simulated_data[-1, ], model = model), "different data")
  expect_error(sced_plot_brinley(simulated_data, model = model, time = "linear"), "was fitted with")
  expect_silent(sced_plot_brinley(simulated_data, model = model, time = "calendar"))
  expect_error(sced_plot_brinley(simulated_data, model = model$model_fit), "output of sced_multilevel")
  expect_error(sced_plot_brinley(simulated_data, model = model, pooled = "mean"), "only be used")
  expect_error(sced_plot_brinley(simulated_data, model = model, compare = "baseline"), "only be used")
})

test_that("a model fitted with a direction of improvement is drawn on the axes of the scores", {
  model <- sced_multilevel(simulated_data, time = "calendar", improvement = "lower")
  plot <- sced_plot_brinley(simulated_data, model = model)
  expected <- sced_plot_brinley(simulated_data, time = "calendar", improvement = "lower")
  expect_equal(plot$data, expected$data)
  expect_equal(as.character(layers_with(plot, "GeomText")[[2]]$aes_params$label), c("Deterioration", "Improvement"))
  positions <- function(plot) lapply(layers_with(plot, "GeomSegment"), function(layer) layer$data)
  expect_equal(positions(plot), positions(expected))
  expect_error(sced_plot_brinley(simulated_data, model = model, improvement = "higher"), "was fitted with")
})

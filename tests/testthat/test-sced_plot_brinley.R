three_cases <- rbind(make_case(1:3, 4:6, "x"), make_case(c(2, 2, 5), c(1, 1, 1), "y"),
                     make_case(c(4, 5, 6), c(8, 9, 10), "z"))

# the layers of a built plot that use the given geom
layers_with <- function(plot, geom) {
  Filter(function(layer) inherits(layer$geom, geom), plot$layers)
}

test_that("each participant is one point, at their phase medians", {
  plot <- sced_plot_brinley(three_cases)
  expect_equal(plot$data$score_A, c(2, 2, 5))
  expect_equal(plot$data$score_B, c(5, 1, 9))
  expect_equal(sced_plot_brinley(three_cases, summary = "mean")$data$score_A, c(2, 3, 5))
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
  expect_silent(ggplot2::ggplot_build(sced_plot_brinley(make_case(1:3, 4:6))))
})

test_that("participants without any variation can be plotted", {
  expect_silent(ggplot2::ggplot_build(sced_plot_brinley(make_case(c(1, 1, 1), c(1, 1, 1)))))
})

test_that("sides are named as improvement only when the direction is given", {
  sides <- function(...) {
    layers <- layers_with(sced_plot_brinley(three_cases, label = FALSE, ...), "GeomText")
    as.character(layers[[1]]$aes_params$label)
  }
  expect_equal(sides(), c("Higher in phase B", "Lower in phase B"))
  expect_equal(sides(improvement = "higher"), c("Improvement", "Deterioration"))
  expect_equal(sides(improvement = "lower"), c("Deterioration", "Improvement"))
  expect_error(sides(improvement = "up"))
})

test_that("important change is drawn either side of the diagonal, and shaded if the direction is given", {
  plot <- sced_plot_brinley(three_cases, important_change = 2)
  expect_equal(layers_with(plot, "GeomAbline")[[1]]$data$intercept, c(-2, 2))
  expect_length(layers_with(plot, "GeomPolygon"), 0)
  shaded <- sced_plot_brinley(three_cases, important_change = 2, improvement = "lower")
  expect_length(layers_with(shaded, "GeomPolygon"), 2)
  # blue, for improvement, is below the diagonal
  expect_equal(layers_with(shaded, "GeomPolygon")[[2]]$aes_params$fill, "#2a78d6")
  expect_error(sced_plot_brinley(three_cases, important_change = -1), "above zero")
  expect_error(sced_plot_brinley(three_cases, important_change = c(1, 2)), "single number")
})

test_that("significance is matched by participant, and NA counts as not significant", {
  results <- data.frame(Participant = c("z", "y", "x"), p = c(.01, NA, .2))
  expect_equal(sced_plot_brinley(three_cases, significance = results)$data$significant, c(FALSE, FALSE, TRUE))
  expect_error(sced_plot_brinley(three_cases, significance = results[1:2, ]), "same participants")
  expect_error(sced_plot_brinley(three_cases, significance = TRUE), "sced_analysis")
})

test_that("both axes have the same limits, which can be set", {
  ranges <- function(plot) ggplot2::ggplot_build(plot)$layout$panel_params[[1]]
  automatic <- ranges(sced_plot_brinley(three_cases, cutoff = 30))
  expect_equal(automatic$x.range, automatic$y.range)
  expect_gt(automatic$x.range[2], 30)
  expect_equal(ranges(sced_plot_brinley(three_cases, limits = c(0, 20)))$x.range, c(0, 20))
  expect_error(sced_plot_brinley(three_cases, limits = c(5, 1)), "increasing")
})

test_that("it builds silently with every option", {
  results <- data.frame(Participant = unique(simulated_data$Participant), p = .01)
  expect_silent(ggplot2::ggplot_build(
    sced_plot_brinley(simulated_data, show_MAD_interval = TRUE, cutoff = 1, improvement = "higher",
                      important_change = 1, significance = results, summary = "mean")))
  expect_silent(ggplot2::ggplot_build(sced_plot_brinley(simulated_data, pooled = FALSE, label = FALSE)))
})

test_that("the baseline check compares the halves of phase A, with an odd timepoint in the second", {
  data <- rbind(make_case(c(1, 3, 10, 20), c(99, 99), "even"), make_case(c(1, 3, 5, 7, 30), c(99, 99), "odd"))
  # row order should not matter, only Timepoint
  plot <- sced_plot_brinley(data[nrow(data):1, ], compare = "baseline")
  expect_equal(plot$data$Participant, c("even", "odd"))
  expect_equal(plot$data$score_A, c(2, 2))
  expect_equal(plot$data$score_B, c(15, 7))
  expect_equal(plot$labels$x, "First half of phase A, median")
  expect_silent(ggplot2::ggplot_build(plot))
})

test_that("baselines that cannot be split are reported", {
  short <- make_case(1, c(2, 3), "short")
  expect_warning(plot <- sced_plot_brinley(rbind(short, three_cases), compare = "baseline"), "left out: short")
  expect_equal(plot$data$Participant, c("x", "y", "z"))
  expect_error(sced_plot_brinley(short, compare = "baseline"), "cannot be split")
  expect_error(sced_plot_brinley(three_cases, compare = "baseline", significance = data.frame()), "between phases")
})

test_that("the sides of the baseline check describe the trend", {
  plot <- sced_plot_brinley(three_cases, compare = "baseline", label = FALSE)
  expect_equal(as.character(layers_with(plot, "GeomText")[[1]]$aes_params$label),
               c("Rising baseline", "Falling baseline"))
})

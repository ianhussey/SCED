# two participants with the phases A1, B1, A2, B2, whose A2 is higher than their A1
abab <- rbind(make_case(c(1, 2, 3, 11, 12, 13, 5, 6, 7, 15, 16, 17), numeric(0), "1"),
              make_case(c(2, 1, 3, 9, 12, 10, 4, 6, 5, 14, 13, 15), numeric(0), "2"))
abab$Condition <- rep(rep(c("A", "B", "A", "B"), each = 3), 2)

test_that("phases are numbered in order of time", {
  expect_equal(number_phases(c("A", "A", "B", "A", "B", "B")), c("A1", "A1", "B1", "A2", "B2", "B2"))
  shuffled <- abab[c(12:1, 24:13), ]
  expect_equal(unique(check_sced_data(shuffled)$Phase), c("A1", "B1", "A2", "B2"))
})

test_that("each phase is compared with the one before it", {
  changes <- sced_changes(abab)
  expect_equal(changes$change, rep(c("A1 to B1", "B1 to A2", "A2 to B2"), 2))
  expect_equal(changes$median_difference[1:3], c(10, -6, 10))
  expect_equal(changes$ruscios_A[1:3], c(1, 0, 1))

  # the same as an analysis of those two phases alone
  alone <- quick_analysis(subset(abab, Participant == "1" & Timepoint > 6))
  expect_equal(changes$hedges_g[3], alone$hedges_g)
  expect_equal(changes$hedges_g_ci_lwr[3], alone$hedges_g_ci_lwr)

  inverted <- sced_changes(abab, improvement = "lower")
  expect_equal(inverted$hedges_g, -changes$hedges_g)
  expect_equal(inverted$ruscios_A, 1 - changes$ruscios_A)
  expect_equal(inverted$ruscios_A_ci_lwr, 1 - changes$ruscios_A_ci_upr)

  # an A-B design has one change
  expect_equal(nrow(sced_changes(simulated_data)), 6)
})

test_that("sced_analysis() compares conditions, but takes trends from the first phases", {
  result <- expect_no_warning(quick_analysis(abab))
  expect_equal(result$n_A, c(6, 6))
  expect_equal(result$median_difference[1], median(c(11:13, 15:17)) - median(c(1:3, 5:7)))
  expect_equal(result$trend_A[1], 1)
  expect_equal(result$trend_A[2], 0.5)
})

test_that("differences between phases of the same condition are not autocorrelation", {
  shifted <- abab
  shifted$Score[shifted$Timepoint %in% 7:9] <- shifted$Score[shifted$Timepoint %in% 7:9] + 100
  expect_equal(sced_autocorrelation(shifted), sced_autocorrelation(abab))
})

test_that("the multilevel model recovers the effect in ABAB data", {
  data <- with_local_seed(1, simulate_data(6, 10, 10, cohens_d = 2, design = "ABAB"))
  effect <- sced_multilevel(data, time = "linear")$effect
  expect_lt(abs(effect$estimate - 2), 0.4)
  # everyone changes phase at the same timepoints
  expect_error(sced_multilevel(data, time = "calendar"), "different timepoints")
})

test_that("unusual orders of phases are reported", {
  case <- make_case(1:4, 5:8)
  expect_warning(check_sced_data(transform(case, Condition = rev(Condition))), "should be in phase A")
  # one mistyped condition
  case$Condition[2] <- "B"
  expect_warning(check_sced_data(case), "only one timepoint")
  expect_error(check_sced_data(transform(case, Condition = "B2")), "still use only")
})

test_that("ABAB plots have one line per change and a label per phase", {
  plot <- sced_plot(abab, level = "median", stepped_phase_change = TRUE)
  layers <- ggplot2::ggplot_build(plot)$data
  expect_true(any(vapply(layers, function(x) identical(x$xintercept[1:3], c(3.5, 6.5, 9.5)), logical(1))))
  expect_true(any(vapply(layers, function(x) identical(as.character(x$label), rep(c("A", "A", "B", "B"), 2)), logical(1))))
  joins <- grep("^phase-change", ggplot2::ggplotGrob(plot)$layout$name)
  expect_length(joins, 3)
})

test_that("baselines are compared within the first phase A", {
  baseline <- split_baseline(check_sced_data(abab))
  expect_equal(max(baseline$Timepoint), 3)
})

test_that("simulate_data() can simulate other designs", {
  data <- simulate_data(1, 3, 4, design = "ABA")
  expect_equal(data$Condition, rep(c("A", "B", "A"), c(3, 4, 3)))
  expect_error(simulate_data(design = "ABC"), "alternate")
})

test_that("ABAB plots look as intended", {
  skip_if_not_installed("vdiffr")
  skip_if_not_installed("ggplot2", "4.0.0")
  vdiffr::expect_doppelganger("ABAB", sced_plot(abab, level = "median"))
  vdiffr::expect_doppelganger("ABAB with stepped phase changes", sced_plot(abab, level = "median", stepped_phase_change = TRUE))
})

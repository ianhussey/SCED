test_that("the expected autocorrelation of deviations matches simulation", {
  skip_on_cran() # slow
  set.seed(1)
  condition <- rep(c("A", "B"), c(4, 6))
  data <- simulate_data(4000, 4, 6, cohens_d = 0, autocorrelation = 0.4)
  r <- vapply(split(data$Score, data$Participant), function(score) {
    products <- lagged_products(score, condition)
    products[["lagged"]] / products[["squares"]]
  }, numeric(1))
  expect_lt(abs(expected_autocorrelation(condition)(0.4) - mean(r)), 4 * sd(r) / sqrt(4000))
})

test_that("interpolation is accurate", {
  condition <- rep(c("A", "B"), c(5, 12))
  values <- c(-0.93, -0.31, 0.12, 0.57, 0.94)
  exact <- vapply(values, expected_autocorrelation(condition), numeric(1))
  expect_equal(expected_autocorrelation_curve(condition, 0.95)(values), exact, tolerance = 0.002)
})

test_that("an effect of the intervention does not change the estimate", {
  data <- simulated_data
  shifted <- transform(data, Score = Score + 10 * (Condition == "B"))
  expect_equal(sced_autocorrelation(shifted), sced_autocorrelation(data))
})

test_that("autocorrelation is recovered from long and from short series", {
  set.seed(1)
  long <- simulate_data(20, 110, 110, autocorrelation = 0.5)
  expect_equal(sced_autocorrelation(long)$autocorrelation, 0.5, tolerance = 0.1)
  short <- simulate_data(1000, 5, 5, autocorrelation = 0.4)
  short$Phase <- paste0(short$Condition, 1)
  cases <- split(short, short$Participant)
  expect_equal(estimate_autocorrelation(unname(cases)), 0.4, tolerance = 0.1)
})

test_that("sced_autocorrelation returns an interval if there are enough participants", {
  result <- sced_autocorrelation(simulated_data)
  expect_equal(result$participants, 6)
  expect_lt(result$autocorrelation_ci_lwr, result$autocorrelation)
  expect_gt(result$autocorrelation_ci_upr, result$autocorrelation)
  expect_true(is.na(sced_autocorrelation(subset(simulated_data, Participant <= 2))$autocorrelation_ci_lwr))
})

test_that("participants without variation do not contribute", {
  data <- simulated_data
  data$Score[data$Participant == 1] <- 0
  expect_equal(sced_autocorrelation(data), sced_autocorrelation(subset(simulated_data, Participant > 1)))
  none <- sced_autocorrelation(make_case(rep(1, 5), rep(1, 5)))
  expect_equal(none$participants, 0)
  expect_true(is.na(none$autocorrelation))
})

test_that("sced_analysis returns the estimate for each participant", {
  data <- subset(simulated_data, Participant <= 3)
  one <- subset(simulated_data, Participant == 2)
  expect_equal(quick_analysis(data)$autocorrelation[2], sced_autocorrelation(one)$autocorrelation)
})

test_that("estimates stay within the limits when scores alternate perfectly", {
  alternating <- make_case(rep(c(1, 2), 5), rep(c(1, 2), 5))
  alternating$Phase <- paste0(alternating$Condition, 1)
  expect_equal(estimate_autocorrelation(list(alternating)), -0.95)
})

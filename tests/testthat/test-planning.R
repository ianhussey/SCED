test_that("simulate_data() can simulate staggered starts, trends, and variation between participants", {
  set.seed(1)
  data <- simulate_data(3, timepoints_a = c(2, 3, 4), timepoints_b = c(5, 4, 3))
  expect_equal(as.numeric(tapply(data$Condition == "A", data$Participant, sum)), c(2, 3, 4))
  expect_error(simulate_data(3, timepoints_a = c(2, 3)), "one per participant")
  expect_error(simulate_data(3, sd_effect = -1), "cannot be negative")

  # the same seed gives the same scores, apart from the trend
  with_seed <- function(...) with_local_seed(2, simulate_data(2, 5, 5, ...)$Score)
  expect_equal(with_seed(trend = 0.1) - with_seed(), rep(1:10, 2) / 10)

  data <- simulate_data(2000, 4, 4, cohens_d = 1, sd_baseline = 3, sd_effect = 2)
  a <- tapply(data$Score[data$Condition == "A"], data$Participant[data$Condition == "A"], mean)
  b <- tapply(data$Score[data$Condition == "B"], data$Participant[data$Condition == "B"], mean)
  expect_equal(sd(a), sqrt(9 + 1 / 4), tolerance = 0.05)
  expect_equal(sd(b - a), sqrt(4 + 1 / 2), tolerance = 0.05)
})

test_that("participants are assigned to starts at random", {
  names <- c("a", "b", "c", "d", "e")
  result <- sced_assign_starts(names, c(6, 8, 10, 12, 14), seed = 1)
  expect_equal(result$Participant, names)
  expect_setequal(result$start, c(6, 8, 10, 12, 14))
  expect_equal(sced_assign_starts(names, c(6, 8, 10, 12, 14), seed = 1), result)
  # a random seed is returned, and gives the same result
  random <- sced_assign_starts(5, c(6, 8, 10, 12, 14))
  expect_equal(sced_assign_starts(5, c(6, 8, 10, 12, 14), seed = random$seed[1]), random)

  # every order is about equally likely
  orders <- vapply(1:3000, function(seed) {
    paste(suppressWarnings(sced_assign_starts(3, c(5, 7, 9), seed = seed))$start, collapse = " ")
  }, character(1))
  expect_length(table(orders), 6)
  expect_gt(chisq.test(table(orders))$p.value, 0.001)

  # starts are used as equally as possible
  expect_setequal(as.numeric(table(sced_assign_starts(8, c(5, 7, 9), seed = 1)$start)), c(2, 3))
})

test_that("problems with the assignment are reported", {
  expect_warning(sced_assign_starts(3, c(5, 7, 9)), "only 6 ways")
  expect_warning(sced_assign_starts(5, c(1, 7, 9, 11, 13)), "no baseline")
  expect_error(sced_assign_starts(3, 5:9), "more starts than participants")
  expect_error(sced_assign_starts(c("a", "a"), 5:6), "different participants")
  expect_error(sced_assign_starts(4, 5), "at least two different timepoints")
})

test_that("sced_power() counts significant studies", {
  baseline <- c(5, 8, 11, 14)
  run <- function(...) sced_power(4, baseline, 18 - baseline, n_studies = 6, sd_effect = 0, autocorrelation = 0, ...)
  result <- run(cohens_d = 6, analysis = c("multilevel", "randomization"))
  expect_equal(result$power, c(1, 1))
  expect_true(all(result$false_positives < 0.7))
  expect_equal(is.na(result$ci_width), c(FALSE, TRUE))
  expect_equal(result$failed, c(0, 0))
  expect_equal(run(cohens_d = 6, analysis = c("multilevel", "randomization")), result)

  # a strong trend is mistaken for an effect if time is left out
  ignored <- sced_power(4, baseline, 18 - baseline, cohens_d = 0, trend = 0.2, time = "none", sd_effect = 0,
                        autocorrelation = 0, n_studies = 15)
  expect_gt(ignored$false_positives, 0.6)
})

test_that("designs that cannot be analysed are reported", {
  expect_error(sced_power(4, 5, 5, cohens_d = 1, analysis = "randomization", n_studies = 2), "different timepoints")
  expect_error(sced_power(4, 5, 5, cohens_d = 1, n_studies = 0), "positive number")
  expect_error(sced_power(4, 5, 5, cohens_d = 1, alpha = 2), "between 0 and 1")
})

test_that("effects can build up in simulated data", {
  with_seed <- function(...) with_local_seed(3, simulate_data(1, 3, 6, ..., design = "ABA")$Score)
  gained <- with_seed(cohens_d = 4, buildup = 4) - with_seed(cohens_d = 0)
  expect_equal(gained, c(0, 0, 0, 1, 2, 3, 4, 4, 4, 0, 0, 0))
  expect_error(simulate_data(2, buildup = 0), "at least 1")

  baseline <- c(5, 8, 11, 14)
  result <- sced_power(4, baseline, 18 - baseline, cohens_d = 6, buildup = 3, effect = "gradual", n_studies = 3)
  expect_match(result$analysis, "gradual")
  expect_equal(result$failed, 0)
})

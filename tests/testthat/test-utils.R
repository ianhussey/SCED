test_that("unusable data gives an informative error or warning", {
  case <- make_case(1:4, 3:6)
  expect_error(check_sced_data(as.list(case)), "must be a data frame")
  expect_error(check_sced_data(transform(case, Timepoint = as.character(Timepoint))), "`Timepoint` must be numeric")
  expect_error(suppressMessages(check_sced_data(transform(case, Score = NA_real_))), "no complete rows")
  expect_warning(check_sced_data(transform(case, Timepoint = c(1, 2, 3, 3, 5:8))), "duplicated within participant\\(s\\): 1")
})

test_that("with_local_seed uses the session's generator when there is no seed", {
  set.seed(5)
  expected <- runif(2)
  set.seed(5)
  expect_identical(c(with_local_seed(NULL, runif(1)), runif(1)), expected)
})

test_that("with_local_seed leaves no seed behind in a new session", {
  set.seed(5)
  old_seed <- .Random.seed
  on.exit(assign(".Random.seed", old_seed, envir = globalenv()))
  rm(".Random.seed", envir = globalenv())
  with_local_seed(1, runif(1))
  expect_false(exists(".Random.seed", envir = globalenv(), inherits = FALSE))
})

test_that("trends that cannot be calculated are NA", {
  expect_true(all(is.na(rank_trend(3, 1))))
  expect_true(all(is.na(rank_trend(1:3, c(2, 2, 2)))))
})

test_that("Hedges' g has no interval when too few resamples vary", {
  score <- c(1, 1, 1, 2, 3, 3, 3, 3)
  condition <- rep(c("A", "B"), each = 4)
  expect_warning(result <- with_local_seed(1, hedges_g_boot(score, condition, 200)), "could not be bootstrapped")
  expect_false(is.na(result$hedges_g))
  expect_true(all(is.na(result[c("hedges_g_se", "hedges_g_ci_lwr", "hedges_g_ci_upr")])))
})

test_that("deviation outliers are not assessed with fewer than three usable baselines", {
  expect_warning(flagged <- flag_deviation_outliers(c(1, 2, 0, NA), rep(10, 4)), "fewer than three")
  expect_identical(flagged, rep(NA, 4))
})

test_that("the direction of improvement is set in the same way everywhere", {
  expect_false(lower_is_improvement(NULL))
  expect_false(lower_is_improvement("higher"))
  expect_true(lower_is_improvement("lower"))
  expect_error(lower_is_improvement("up"))
  expect_error(lower_is_improvement("higher", invert = TRUE), "contradicts")
  expect_error(lower_is_improvement(NULL, invert = NA), "TRUE or FALSE")

  # the old argument still works
  case <- make_case(c(1, 2, 3, 2), c(4, 5, 4, 6))
  for (f in list(sced_analysis, sced_changes, sced_sensitivity)) {
    expect_warning(old <- f(case, invert_effect_sizes = TRUE), "deprecated")
    expect_equal(old, f(case, improvement = "lower"))
    expect_equal(f(case, improvement = "higher"), f(case))
  }
})

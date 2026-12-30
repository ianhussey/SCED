case <- subset(simulated_data, Participant == 1)

test_that("without autocorrelation, results are those of a t test", {
  result <- sced_sensitivity(case, autocorrelation = 0)$results
  expect_equal(result$p, t.test(Score ~ Condition, case, var.equal = TRUE)$p.value)
  expect_equal(result$hedges_g, quick_analysis(case)$hedges_g)
})

test_that("with autocorrelation, results are those of generalized least squares", {
  skip_if_not_installed("nlme")
  fit <- nlme::gls(Score ~ Condition, case, correlation = nlme::corAR1(0.4, fixed = TRUE))
  result <- sced_sensitivity(case, autocorrelation = 0.4)$results
  expect_equal(result$p, summary(fit)$tTable[2, "p-value"], tolerance = 1e-5)
  expect_equal(result$hedges_g, hedges_correction(28) * unname(coef(fit)[2]) / fit$sigma, tolerance = 1e-5)
})

test_that("the interval agrees with the test", {
  # the p value is .05 exactly where the interval ends at zero
  limits <- noncentral_t_limits(qt(0.975, 18), 18)
  expect_equal(limits[1], 0, tolerance = 1e-5)
  expect_equal(noncentral_t_limits(-2, 18), -rev(noncentral_t_limits(2, 18)), tolerance = 1e-5)
})

test_that("the tipping point is where significance is lost", {
  tipping_point <- sced_sensitivity(case)$tipping_points$tipping_point
  p <- sced_sensitivity(case, autocorrelation = tipping_point - c(0.01, 0))$results$p
  expect_lte(p[1], 0.05)
  expect_gt(p[2], 0.05)
  expect_lt(sced_sensitivity(case, alpha = 0.02)$tipping_points$tipping_point, tipping_point)
})

test_that("tipping points mark effects that are never or always significant", {
  expect_equal(sced_sensitivity(make_case(c(1, 2, 3, 2), c(2, 1, 3, 2)))$tipping_points$tipping_point, 0)
  extreme <- make_case(c(1, 2, 1, 2, 1, 2), 1e4 + c(1, 2, 1, 2, 1, 2))
  expect_equal(sced_sensitivity(extreme)$tipping_points$tipping_point, Inf)
})

test_that("inverting flips the effect size and its interval only", {
  plain <- sced_sensitivity(case)$results
  inverted <- sced_sensitivity(case, invert_effect_sizes = TRUE)$results
  expect_named(inverted, names(plain))
  expect_equal(inverted$p, plain$p)
  expect_equal(inverted$hedges_g, -plain$hedges_g)
  expect_equal(inverted$hedges_g_ci_lwr, -plain$hedges_g_ci_upr)
})

test_that("cases without variation and invalid arguments are handled", {
  constant <- sced_sensitivity(make_case(rep(3, 5), rep(5, 5)))
  expect_true(all(is.na(constant$results$p)))
  expect_true(is.na(constant$tipping_points$tipping_point))
  expect_error(sced_sensitivity(case, autocorrelation = 1), "between -1 and 1")
  expect_error(sced_sensitivity(case, alpha = 0), "between 0 and 1")
})

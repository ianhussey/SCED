case <- subset(simulated_data, Participant == 1)

test_that("without autocorrelation, results are those of sced_analysis()", {
  result <- sced_sensitivity(case, autocorrelation = 0)$results
  expect_equal(result$hedges_g, quick_analysis(case)$hedges_g)
})

test_that("with autocorrelation, results are those of generalized least squares", {
  skip_if_not_installed("nlme")
  fit <- nlme::gls(Score ~ Condition, case, correlation = nlme::corAR1(0.4, fixed = TRUE))
  result <- sced_sensitivity(case, autocorrelation = 0.4)$results
  # internal, and used by the simulations
  expect_equal(gls_effect(case$Score, case$Condition, 0.4)$p, summary(fit)$tTable[2, "p-value"], tolerance = 1e-5)
  expect_equal(result$hedges_g, hedges_correction(28) * unname(coef(fit)[2]) / fit$sigma, tolerance = 1e-5)
})

test_that("the interval agrees with the test", {
  # the p value is .05 exactly where the interval ends at zero
  limits <- noncentral_t_limits(qt(0.975, 18), 18)
  expect_equal(limits[1], 0, tolerance = 1e-5)
  expect_equal(noncentral_t_limits(-2, 18), -rev(noncentral_t_limits(2, 18)), tolerance = 1e-5)
})

test_that("participants have no p values", {
  expect_named(sced_sensitivity(case), "results")
  expect_named(sced_sensitivity(case)$results,
               c("Participant", "autocorrelation", "hedges_g", "hedges_g_ci_lwr", "hedges_g_ci_upr"))
})

test_that("inverting flips the effect size and its interval only", {
  plain <- sced_sensitivity(case)$results
  inverted <- sced_sensitivity(case, invert_effect_sizes = TRUE)$results
  expect_named(inverted, names(plain))
  expect_equal(inverted$hedges_g, -plain$hedges_g)
  expect_equal(inverted$hedges_g_ci_lwr, -plain$hedges_g_ci_upr)
})

test_that("cases without variation and invalid arguments are handled", {
  constant <- sced_sensitivity(make_case(rep(3, 5), rep(5, 5)))
  expect_true(all(is.na(constant$results$hedges_g)))
  expect_error(sced_sensitivity(case, autocorrelation = 1), "between -1 and 1")
})

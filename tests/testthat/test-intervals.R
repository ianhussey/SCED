test_that("estimates, and the interval of Ruscio's A, agree with SingleCaseES", {
  skip_if_not_installed("SingleCaseES")
  for (participant in 1:3) {
    case <- subset(simulated_data, Participant == participant)
    a <- case$Score[case$Condition == "A"]
    b <- case$Score[case$Condition == "B"]

    nap <- SingleCaseES::NAP(A_data = a, B_data = b)
    result <- ruscios_A_analytic(case$Score, case$Condition)
    expect_equal(unlist(result, use.names = FALSE), c(nap$Est, nap$SE, nap$CI_lower, nap$CI_upper), tolerance = 1e-3)

    # SingleCaseES approximates the small sample correction
    smd <- SingleCaseES::SMD(A_data = a, B_data = b, std_dev = "pool")
    result <- hedges_g_analytic(case$Score, case$Condition)
    expect_equal(c(result$hedges_g, result$hedges_g_se), c(smd$Est, smd$SE), tolerance = 1e-3)
  }
})

test_that("phases that do not overlap have an interval with a width", {
  result <- ruscios_A_analytic(1:10, rep(c("A", "B"), each = 5))
  expect_equal(result$ruscios_A, 1)
  expect_equal(result$ruscios_A_ci_upr, 1)
  # solves Newcombe's equation
  limit <- result$ruscios_A_ci_lwr
  expect_equal((1 - limit)^2, qnorm(0.975)^2 * ruscios_A_variance(limit, 5, 5))
  expect_equal(limit, 0.643, tolerance = 1e-3)
  expect_gt(result$ruscios_A_se, 0)

  # and the reverse is its mirror image
  reversed <- ruscios_A_analytic(10:1, rep(c("A", "B"), each = 5))
  expect_equal(unlist(reversed, use.names = FALSE),
               c(0, result$ruscios_A_se, 0, 1 - limit))
})

test_that("a phase with one score has an interval but no standard error for A", {
  result <- ruscios_A_analytic(c(1, 2:5), c("A", rep("B", 4)))
  expect_true(is.na(result$ruscios_A_se))
  expect_lt(result$ruscios_A_ci_lwr, 1)
})

test_that("the interval of Hedges' g is that of sced_sensitivity() without autocorrelation", {
  case <- subset(simulated_data, Participant == 1)
  columns <- c("hedges_g", "hedges_g_ci_lwr", "hedges_g_ci_upr")
  expect_equal(quick_analysis(case)[columns], sced_sensitivity(case, autocorrelation = 0)$results[columns])
})

test_that("noncentral t limits are continuous where pt() stops being accurate", {
  expect_equal(noncentral_t_limits(28.001, 18), noncentral_t_limits(27.999, 18), tolerance = 1e-3)
  # the interval of a very large effect has finite limits around it
  extreme <- hedges_g_analytic(c(1, 2, 1, 2, 1, 2, 101, 102, 101, 102), rep(c("A", "B"), c(6, 4)))
  expect_lt(extreme$hedges_g_ci_lwr, extreme$hedges_g)
  expect_gt(extreme$hedges_g_ci_upr, extreme$hedges_g)
})

test_that("the meta-analysis needs bootstrapped results for bootstrapped variances", {
  data <- subset(simulated_data, Participant <= 3)
  expect_error(sced_meta_analysis(quick_analysis(data), variance = "bootstrap"), "interval = \"bootstrap\"")
})

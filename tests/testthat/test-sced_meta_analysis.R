results <- quick_analysis(simulated_data, assess_deviation_outliers = TRUE)

test_that("the default model uses analytic variances at the mean effect", {
  meta <- sced_meta_analysis(results)
  df <- results$n_A + results$n_B - 2
  J <- exp(lgamma(df / 2) - log(sqrt(df / 2)) - lgamma((df - 1) / 2))
  vi <- J^2 * (1 / results$n_A + 1 / results$n_B + mean(results$hedges_g)^2 / (2 * df))
  expected <- metafor::rma(results$hedges_g, vi, test = "knha")
  expect_equal(as.numeric(meta$model_fit$beta), as.numeric(expected$beta), tolerance = 1e-5)
  expect_equal(meta$model_fit$pval, expected$pval, tolerance = 1e-4)
  expect_equal(meta$model_fit$k, 6)
})

test_that("the method of version 0.2 is still available", {
  skip_if_not_installed("bootES")
  results <- quick_analysis(simulated_data, interval = "bootstrap")
  meta <- sced_meta_analysis(results, variance = "bootstrap", test = "z")
  expected <- metafor::rma(results$hedges_g, results$hedges_g_se^2)
  expect_equal(as.numeric(meta$model_fit$beta), as.numeric(expected$beta))
  expect_equal(meta$model_fit$ci.lb, expected$ci.lb)
})

test_that("exclusions are applied", {
  flagged <- results
  flagged$deviation_A_likely_outlier <- c(TRUE, rep(FALSE, 5))
  meta <- sced_meta_analysis(flagged, baseline_variance_exclude_outliers = TRUE)
  expect_equal(meta$model_fit$k, 5)
  expect_equal(meta$data$Participant, 2:6)

  flagged$trend_A <- c(0, 0.5, -0.5, 0.1, 0.3, 0)
  meta <- sced_meta_analysis(flagged, baseline_trend_exclusion_criterion = 0.3)
  expect_equal(meta$data$Participant, c(1, 4, 5, 6))
})

test_that("excluding outliers requires that they were assessed", {
  results$deviation_A_likely_outlier <- NA
  expect_error(sced_meta_analysis(results, baseline_variance_exclude_outliers = TRUE), "not assessed")
})

test_that("participants without any change are included", {
  data <- simulated_data
  data$Score[data$Participant == 1] <- 0
  meta <- sced_meta_analysis(quick_analysis(data))
  expect_equal(meta$model_fit$k, 6)
  expect_true(all(is.finite(meta$model_fit$vi)))
})

test_that("the summary statistics and text agree with the model", {
  meta <- sced_meta_analysis(results)
  expect_equal(meta$median_median_difference_unstandardized_effect_size, median(results$median_difference))
  expect_equal(meta$median_ruscios_A, median(results$ruscios_A))
  expect_match(meta$meta_effect_size, sprintf("Hedges' g = %.2f", meta$meta_analysed_standardized_effect_size$pred))
  expect_match(meta$meta_heterogeneity, "Q(df = 5)", fixed = TRUE)
})

test_that("unusable input is reported", {
  expect_error(sced_meta_analysis(simulated_data), "output of sced_analysis")
  expect_error(sced_meta_analysis(results[1, ]), "At least two")
  expect_error(sced_meta_analysis(results, baseline_trend_exclusion_criterion = TRUE), "single number")
})

test_that("the mean Ruscio's A has a t interval on the logit scale", {
  meta <- sced_meta_analysis(results)
  pooled <- meta$meta_analysed_ruscios_A
  A <- results$ruscios_A
  m <- mean(A)
  se <- sd(A) / sqrt(6) / (m * (1 - m))
  expect_equal(pooled$pred, m)
  expect_equal(pooled$df, 5)
  expect_equal(c(pooled$ci.lb, pooled$ci.ub), plogis(qlogis(m) + c(-1, 1) * qt(.975, 5) * se))
  expect_equal(pooled$pval, 2 * pt(-abs(qlogis(m) / se), 5))
  expect_match(meta$meta_ruscios_A, paste0("mean Ruscio's A = ", format_number(m)), fixed = TRUE)
})

test_that("random effects weights ignore numbers of data points only if they are equal", {
  A <- c(.95, 1, .7, .85)
  equal <- pool_ruscios_A(A, rep(10, 4), rep(10, 4))
  expect_equal(pool_ruscios_A(A, rep(10, 4), rep(10, 4), "random_effects"), equal)

  # participants with more data points count for more
  weighted <- pool_ruscios_A(A, c(40, 40, 5, 5), c(40, 40, 5, 5), "random_effects")
  expect_gt(weighted$pred, equal$pred)
  expect_lt(weighted$df, 3)
})

test_that("the robust standard error matches its definition", {
  # CR2 for a weighted mean, from the general matrix formula
  A <- c(.95, 1, .7, .85)
  n <- c(40, 30, 5, 8)
  v <- ruscios_A_variance(mean(A), n, n)
  v <- v + metafor::rma(A, v, control = list(stepadj = 0.5, maxiter = 1000))$tau2
  W <- diag(1 / v)
  X <- matrix(1, 4)
  M <- solve(t(X) %*% W %*% X)
  R <- diag(4) - X %*% M %*% t(X) %*% W
  adjust <- vapply(1:4, function(i) sqrt(v[i] / (R %*% diag(v) %*% t(R))[i, i]), numeric(1))
  se <- sqrt(sum((c(M) / v * adjust * c(R %*% A))^2))
  pooled <- pool_ruscios_A(A, n, n, "random_effects")
  expect_equal(diff(qlogis(c(pooled$pred, pooled$ci.ub))),
               qt(.975, pooled$df) * se / (pooled$pred * (1 - pooled$pred)))
})

test_that("the pooled Ruscio's A stays within bounds and is symmetric", {
  A <- c(1, 1, 1, 1, .6)
  n <- c(5, 10, 20, 5, 10)
  for (weights in c("equal", "random_effects")) {
    pooled <- pool_ruscios_A(A, n, n, weights)
    inverted <- pool_ruscios_A(1 - A, n, n, weights)
    expect_lt(pooled$ci.ub, 1)
    expect_equal(c(inverted$ci.lb, inverted$ci.ub), 1 - c(pooled$ci.ub, pooled$ci.lb), tolerance = 1e-6)
    expect_equal(inverted$pval, pooled$pval, tolerance = 1e-6)
  }
})

test_that("there is no interval if all participants have the same Ruscio's A", {
  no_overlap <- results
  no_overlap$ruscios_A <- 1
  expect_warning(meta <- sced_meta_analysis(no_overlap), "same value")
  expect_equal(meta$meta_analysed_ruscios_A$pred, 1)
  expect_true(is.na(meta$meta_analysed_ruscios_A$ci.lb))
  expect_match(meta$meta_ruscios_A, "could not be calculated")
})

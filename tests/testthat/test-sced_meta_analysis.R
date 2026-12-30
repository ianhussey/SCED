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

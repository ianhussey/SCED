test_that("the output has the same columns whatever the options", {
  data <- subset(simulated_data, Participant <= 3)
  plain <- quick_analysis(data)
  all_options <- quick_analysis(data, invert_effect_sizes = TRUE, assess_deviation_outliers = TRUE)
  expect_equal(names(plain), names(all_options))
  expect_equal(nrow(plain), 3)
  expect_false(dplyr::is_grouped_df(plain))
  expect_type(plain$p, "double")
  expect_true(all(is.na(plain$deviation_A_likely_outlier)))
  expect_type(all_options$deviation_A_likely_outlier, "logical")
})

test_that("descriptives match hand calculations", {
  result <- quick_analysis(make_case(a = c(1, 3, 2, 5, 4), b = c(6, 9, 8, 7, 12, 3)))
  expect_equal(result$n_A, 5)
  expect_equal(result$n_B, 6)
  expect_equal(result$median_difference, 7.5 - 3)
  expect_equal(result$deviation_A, 1.4826)
  # rank-rank slope and its t interval agree with lm()
  fit <- lm(rank(c(1, 3, 2, 5, 4)) ~ seq_len(5))
  expect_equal(result$trend_A, unname(coef(fit)[2]))
  expect_equal(c(result$trend_A_ci_lwr, result$trend_A_ci_upr), unname(confint(fit)[2, ]))
  expect_equal(result$trend_A, cor(c(1, 3, 2, 5, 4), 1:5, method = "spearman"))
})

test_that("Hedges' g agrees with bootES and with its formula", {
  a <- c(1, 3, 2, 5, 4)
  b <- c(6, 9, 8, 7, 12, 3)
  case <- make_case(a, b)
  result <- quick_analysis(case)
  sp <- sqrt((4 * var(a) + 5 * var(b)) / 9)
  J <- gamma(4.5) / (sqrt(4.5) * gamma(4))
  expect_equal(result$hedges_g, J * (mean(b) - mean(a)) / sp)
  fit <- suppressWarnings(bootES::bootES(case, R = 200, data.col = "Score", group.col = "Condition",
                                         contrast = c(A = -1, B = 1), effect.type = "hedges.g"))
  expect_equal(result$hedges_g, unname(fit$t0))
})

test_that("Ruscio's A is the probability that B is higher than A", {
  a <- c(1, 3, 2, 5, 4)
  b <- c(6, 9, 8, 7, 12, 3)
  expected <- mean(outer(b, a, ">") + outer(b, a, "==") / 2)
  expect_equal(quick_analysis(make_case(a, b))$ruscios_A, expected)
  expect_equal(quick_analysis(make_case(a, b), invert_effect_sizes = TRUE)$ruscios_A, 1 - expected)
})

test_that("the permutation p value agrees with the exact test", {
  a <- c(1, 3, 2, 5, 4)
  b <- c(6, 9, 8, 3.5, 2.5)
  scores <- c(a, b)
  mean_differences <- combn(10, 5, function(i) mean(scores[i]) - mean(scores[-i]))
  exact <- mean(abs(mean_differences) >= abs(mean(a) - mean(b)) - 1e-9)
  expect_equal(sced_analysis(make_case(a, b), n_boots = 2000)$p, exact, tolerance = 0.1)
})

test_that("p is never zero", {
  result <- quick_analysis(make_case(1:15, 101:115))
  expect_equal(result$p, 1 / 2001)
})

test_that("inverting flips every effect size and orders the intervals", {
  data <- subset(simulated_data, Participant <= 2)
  plain <- quick_analysis(data)
  inverted <- quick_analysis(data, invert_effect_sizes = TRUE)
  expect_equal(inverted$median_difference, -plain$median_difference)
  expect_equal(inverted$ruscios_A, 1 - plain$ruscios_A)
  expect_equal(inverted$ruscios_A_ci_lwr, 1 - plain$ruscios_A_ci_upr)
  expect_equal(inverted$hedges_g, -plain$hedges_g)
  expect_equal(inverted$hedges_g_ci_upr, -plain$hedges_g_ci_lwr)
  expect_equal(inverted$hedges_g_se, plain$hedges_g_se)
  expect_equal(inverted$trend_A, plain$trend_A)
  expect_true(all(inverted$hedges_g_ci_lwr < inverted$hedges_g & inverted$hedges_g < inverted$hedges_g_ci_upr))
})

test_that("results are reproducible and leave the session's generator alone", {
  data <- subset(simulated_data, Participant == 1)
  set.seed(99)
  before <- .Random.seed
  first <- quick_analysis(data)
  expect_identical(.Random.seed, before)
  expect_equal(first, quick_analysis(data))
  bootstrapped <- quick_analysis(data, interval = "bootstrap")
  expect_equal(bootstrapped, quick_analysis(data, interval = "bootstrap"))
  expect_false(isTRUE(all.equal(bootstrapped$hedges_g_se,
                                quick_analysis(data, interval = "bootstrap", seed = 2)$hedges_g_se)))
})

test_that("row order does not matter", {
  data <- subset(simulated_data, Participant <= 2)
  expect_equal(quick_analysis(data[rev(seq_len(nrow(data))), ]), quick_analysis(data))
})

test_that("cases without variation are handled", {
  constant <- quick_analysis(make_case(rep(3, 5), rep(3, 5)))
  expect_equal(constant$hedges_g, 0)
  expect_true(is.na(constant$hedges_g_se))
  expect_true(is.na(constant$p))
  expect_equal(constant$ruscios_A, 0.5)

  expect_warning(step <- quick_analysis(make_case(rep(3, 5), rep(5, 5))), "cannot be calculated")
  expect_true(is.na(step$hedges_g))
  expect_equal(step$median_difference, 2)
})

test_that("unusually variable baselines are flagged, and unusually stable ones are not", {
  set.seed(1)
  variable <- simulate_data(8, 20, 10)
  in_first_baseline <- variable$Participant == 1 & variable$Condition == "A"
  stable <- variable
  variable$Score[in_first_baseline] <- variable$Score[in_first_baseline] * 20
  stable$Score[in_first_baseline] <- stable$Score[in_first_baseline] / 20
  expect_equal(which(quick_analysis(variable, assess_deviation_outliers = TRUE)$deviation_A_likely_outlier), 1)
  expect_false(quick_analysis(stable, assess_deviation_outliers = TRUE)$deviation_A_likely_outlier[1])
})

test_that("a baseline without variation does not break the outlier assessment", {
  data <- subset(simulated_data, Participant <= 4)
  data$Score[data$Participant == 1 & data$Condition == "A"] <- 0
  result <- quick_analysis(data, assess_deviation_outliers = TRUE)
  expect_equal(is.na(result$deviation_A_likely_outlier), c(TRUE, FALSE, FALSE, FALSE))
})

test_that("problems with the data are reported", {
  case <- make_case(1:5, 3:7)
  expect_error(quick_analysis(case[, -3]), "missing the required column\\(s\\): Score")
  expect_error(quick_analysis(transform(case, Score = as.character(Score))), "numeric")
  expect_error(quick_analysis(transform(case, Condition = "C")), "only \"A\" and \"B\"")
  expect_error(quick_analysis(subset(case, Condition == "A")), "both phase A and phase B")
  expect_warning(quick_analysis(transform(case, Timepoint = rev(Timepoint))), "should be in phase A")
  expect_warning(quick_analysis(case, adjust_probability_ceiling = TRUE), "deprecated")
  case$Score[1] <- NA
  expect_message(result <- quick_analysis(case), "1 row")
  expect_equal(result$n_A, 4)
})

test_that("the bootstrap changes only the standard errors and intervals", {
  data <- subset(simulated_data, Participant == 1)
  analytic <- quick_analysis(data)
  bootstrapped <- quick_analysis(data, interval = "bootstrap")
  expect_equal(analytic$interval_method, "analytic")
  expect_equal(bootstrapped$interval_method, "bootstrap")
  estimates <- c("p", "median_difference", "ruscios_A", "hedges_g")
  expect_equal(analytic[estimates], bootstrapped[estimates])
  expect_equal(bootstrapped$ruscios_A_ci_lwr, ruscios_A_boot(data, B = 200)$ruscios_A_ci_lwr)
  expect_false(isTRUE(all.equal(analytic$hedges_g_ci_lwr, bootstrapped$hedges_g_ci_lwr)))
})

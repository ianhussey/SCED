test_that("sced_design() counts scores, gaps and lags", {
  data <- rbind(make_case(1:5, 1:4, "a"), make_case(1:7, 1:2, "b"), make_case(1:7, 1:3, "c"))
  data$Score[data$Participant == "a" & data$Timepoint %in% c(2, 5)] <- NA
  design <- sced_design(data)
  expect_equal(design$phases$scores, c(3, 4, 7, 2, 7, 3))
  # timepoint 5 is the end of phase A, so it is known only from the start of phase B
  expect_equal(design$phases$without_score, c(2, 0, 0, 0, 0, 0))
  expect_equal(design$starts$start, c(6, 8, 8))
  expect_equal(design$starts$lag, c(NA, 2, 2))
  expect_equal(design$summary$different_starts, 2)
  expect_equal(design$summary$shortest_baseline, 3)
  expect_equal(design$summary$shortest_later_phase, 2)
  # the same after the rows with missing scores are gone
  expect_equal(sced_design(data[!is.na(data$Score), ]), design)
})

test_that("sced_design() handles ABAB designs and timepoints that are not whole numbers", {
  data <- make_case(1:3, 1:4)
  data$Condition <- c("A", "A", "B", "B", "A", "B", "B")
  data <- data[c(1:5, 5, 6:7), ]
  data$Timepoint <- 1:8
  expect_equal(sced_design(data)$phases$Phase, c("A1", "B1", "A2", "B2"))
  data$Timepoint <- data$Timepoint / 2
  expect_true(all(is.na(sced_design(data)$phases$without_score)))
})

test_that("the report matches the estimates and the options", {
  model <- sced_multilevel(simulated_data, time = "calendar")
  expect_named(model$report, c("method", "results"))
  expect_match(model$report[["results"]], "was 1.26 points, 95% CI [0.59, 1.93]", fixed = TRUE)
  expect_match(model$report[["results"]], "Positive changes mean higher scores in phase B.", fixed = TRUE)
  expect_match(model$report[["method"]], "separate level for each timepoint", fixed = TRUE)
  expect_match(model$report[["method"]], "start at once", fixed = TRUE)

  lower <- sced_multilevel(simulated_data, time = "linear", effect = "gradual", autocorrelation = FALSE,
                           improvement = "lower")
  expect_match(lower$report[["results"]], paste("was", format_number(lower$effect$estimate), "points"), fixed = TRUE)
  expect_match(lower$report[["results"]], "lower scores in phase B, which are an improvement", fixed = TRUE)
  expect_match(lower$report[["results"]], "slope of the change during phase B", fixed = TRUE)
  expect_no_match(lower$report[["results"]], "autocorrelation")
  expect_match(lower$report[["method"]], "Errors were assumed to be independent", fixed = TRUE)
})

test_that("the report has enough decimals for scores on a small scale", {
  small <- transform(as.data.frame(simulated_data), Score = Score / 1000)
  expect_match(sced_multilevel(small, time = "calendar")$report[["results"]], "was 0.0012[56] points")
})

test_that("the restricted likelihood is that of nlme", {
  models <- lapply(c("none", "linear"), function(time) sced_multilevel(simulated_data, time = time))
  # nlme leaves out a constant that depends on the fixed effects only, so compare two sets of parameters of one model
  for (model in models) {
    fit <- model$model_fit
    fixed <- nlme::lme(stats::formula(fit), random = list(Participant = nlme::pdDiag(~ Condition)), data = fit$data,
                       correlation = nlme::corAR1(0.5, form = ~ Timepoint | Participant, fixed = TRUE),
                       control = nlme::lmeControl(opt = "optim"))
    sds <- suppressWarnings(as.numeric(nlme::VarCorr(fixed)[, "StdDev"]))
    deviance <- restricted_deviance(fit)
    expect_equal(deviance(c(sds, 0.5)) - deviance(unlist(model$variation)),
                 2 * as.numeric(stats::logLik(fit) - stats::logLik(fixed)), tolerance = 1e-4)
  }
})

test_that("sced_variation() returns intervals around the estimates", {
  model <- sced_multilevel(simulated_data, time = "none", autocorrelation = FALSE)
  result <- sced_variation(model)
  expect_equal(result$parameter, c("sd_baseline", "sd_change", "sd_error"))
  expect_equal(result$estimate, unname(unlist(model$variation[1:3])))
  expect_true(all(result$ci_lwr <= result$estimate & result$estimate <= result$ci_upr))
  expect_equal(result$ci_lwr[1:2], c(0, 0))
  expect_error(sced_variation(list()), "result of sced_multilevel")
})

test_that("sced_plot_residuals() plots every residual three times", {
  model <- sced_multilevel(simulated_data, time = "linear")
  plot <- sced_plot_residuals(model)
  expect_equal(nrow(plot$data), 3 * nrow(simulated_data))
  expect_equal(range(plot$data$x[plot$data$panel == "Time since the start of phase B"]), c(-20, 19))
  expect_no_error(ggplot2::ggplot_build(plot))
  expect_error(sced_plot_residuals(simulated_data), "result of sced_multilevel")
})

test_that("the mean change is recovered, in the units of Score", {
  set.seed(1)
  data <- simulate_data(participants = 20, timepoints_a = 15, timepoints_b = 15, cohens_d = 2)
  data$Score <- 50 + 10 * data$Score
  result <- sced_multilevel(data, time = "none")
  expect_equal(result$effect$estimate, 20, tolerance = 0.1)
  expect_named(result$participants, c("Participant", "mean_A", "mean_B", "adjusted_mean_B", "difference", "adjusted",
                                      "adjusted_ci_lwr", "adjusted_ci_upr", "standardized", "standardized_ci_lwr",
                                      "standardized_ci_upr", "multilevel"))
})

test_that("without autocorrelation and with balanced data, the estimate is the mean difference", {
  set.seed(2)
  data <- simulate_data(participants = 5, timepoints_a = 10, timepoints_b = 10)
  result <- sced_multilevel(data, time = "none", autocorrelation = FALSE)
  expect_equal(result$effect$estimate, mean(result$participants$difference), tolerance = 1e-4)
  expect_true(is.na(result$variation$autocorrelation))
})

test_that("modelling time removes a shared trend in a multiple baseline design", {
  set.seed(3)
  data <- do.call(rbind, lapply(1:8, function(i) {
    make_case(rnorm(4 + i), rnorm(16 - i), participant = i)
  }))
  data$Score <- data$Score + 0.5 * data$Timepoint
  # without time in the model, the trend is mistaken for a change
  expect_gt(sced_multilevel(data, time = "none", autocorrelation = FALSE)$effect$estimate, 2)
  expect_lt(abs(sced_multilevel(data, time = "linear")$effect$estimate), 1)
  expect_lt(abs(sced_multilevel(data, time = "calendar")$effect$estimate), 1)
})

test_that("the returned code reproduces the model", {
  result <- sced_multilevel(simulated_data, time = "none")
  data <- as.data.frame(simulated_data)
  refit <- eval(parse(text = result$code))
  expect_equal(nlme::fixef(refit)[["ConditionB"]], result$effect$estimate, tolerance = 1e-3)
})

test_that("unsuitable data are refused", {
  set.seed(4)
  same_start <- simulate_data(participants = 4, timepoints_a = 5, timepoints_b = 5)
  expect_error(sced_multilevel(same_start, time = "calendar"), "different timepoints")
  expect_error(sced_multilevel(simulate_data(participants = 2)), "three participants")
})

test_that("the small sample results match pbkrtest and lmerTest", {
  # from lmerTest::lmer(Score ~ Condition + factor(Timepoint) + (1 + Condition || Participant)) with
  # Condition coded 0 and 1, and contest1D(ddf = "Kenward-Roger")
  set.seed(5)
  data <- as.data.frame(simulated_data)
  data$Score <- data$Score + rep(rnorm(6), each = 30) + rep(rnorm(6), each = 30) * (data$Condition == "B")
  data <- data[-c(3, 50, 51, 170), ]
  effect <- sced_multilevel(data, time = "calendar", autocorrelation = FALSE)$effect
  expect_equal(effect$estimate, 1.26571, tolerance = 1e-3)
  expect_equal(effect$se, 0.5254097, tolerance = 1e-3)
  expect_equal(effect$df, 9.157774, tolerance = 1e-3)
})

test_that("small sample results are finite at an autocorrelation of 0 and with gaps in time", {
  data <- as.data.frame(simulated_data)[-c(4, 5, 60), ]
  effect <- sced_multilevel(data, time = "none")$effect
  expect_true(all(is.finite(unlist(effect))))
  expect_gt(effect$df, 1)
})

test_that("leaving time out gives a warning, but choosing to leave it out does not", {
  expect_warning(result <- sced_multilevel(simulated_data), "calendar.*linear")
  expect_silent(chosen <- sced_multilevel(simulated_data, time = "none"))
  expect_equal(result$effect, chosen$effect)
  set.seed(5)
  same_start <- simulate_data(participants = 4, timepoints_a = 8, timepoints_b = 8)
  expect_warning(sced_multilevel(same_start), "same timepoint")
})

test_that("the prediction interval uses the variation between participants", {
  result <- sced_multilevel(simulated_data, time = "none")
  margin <- qt(.975, result$effect$k - 1) * sqrt(result$effect$se^2 + result$variation$sd_change^2)
  expect_equal(c(result$effect$pi_lwr, result$effect$pi_upr), result$effect$estimate + c(-1, 1) * margin)
})

test_that("the standardized change matches lmeInfo", {
  # from lmeInfo::g_mlm(fit, p_const = c(0, 1, 0, ...), r_const = c(1, 0, 0, 1)) and r_const = c(0, 0, 0, 1), version 0.3.5
  set.seed(1)
  data <- simulate_data(6, c(5, 7, 9, 11, 13, 15), 20 - c(5, 7, 9, 11, 13, 15), 1, sd_baseline = 1, sd_effect = 0.4,
                        autocorrelation = 0.3)
  standardized <- sced_multilevel(data, time = "calendar")$standardized
  expect_equal(standardized$denominator, c("total", "within"))
  expect_equal(standardized$estimate, c(1.58874, 1.94446), tolerance = 1e-3)
  # a new participant can differ from the mean, so the prediction interval is wider
  expect_true(all(standardized$pi_lwr < standardized$ci_lwr & standardized$pi_upr > standardized$ci_upr))
  expect_equal(standardized$sd_df, c(27.4063, 67.4777), tolerance = 1e-3)
})

test_that("the standardized change does not depend on the units, and its sign follows the change", {
  set.seed(6)
  data <- simulate_data(5, 8:12, 12:8, 1, sd_baseline = 1, sd_effect = 0.5)
  original <- sced_multilevel(data, time = "none")$standardized
  data$Score <- 20 - 5 * data$Score
  rescaled <- sced_multilevel(data, time = "none")$standardized
  expect_equal(-rescaled$estimate, original$estimate, tolerance = 1e-2)
  expect_equal(-rescaled$ci_upr, original$ci_lwr, tolerance = 1e-2)
  expect_equal(-rescaled$ci_lwr, original$ci_upr, tolerance = 1e-2)
})

test_that("the interval of the standardized change agrees with that of the change about zero", {
  lower <- function(lwr) standardize_effect(1, c(lwr, 2 - lwr), variance = 4, variance_se = 2)$ci_lwr
  expect_gt(lower(0.01), 0)
  expect_equal(lower(0), 0)
  expect_lt(lower(-0.01), 0)
  # with an SD that is estimated very poorly, limits are still finite and around the estimate
  poor <- standardize_effect(1, c(0.2, 1.8), variance = 4, variance_se = 5)
  expect_true(poor$ci_lwr > 0 && poor$ci_lwr < poor$estimate && poor$ci_upr > poor$estimate && is.finite(poor$ci_upr))
  # with an SD that is known, only the change is uncertain
  known <- standardize_effect(1, c(0.2, 1.8), variance = 4, variance_se = 1e-4)
  expect_equal(unlist(known[1:3], use.names = FALSE), c(0.5, 0.1, 0.9), tolerance = 1e-3)
})

test_that("participants' adjusted changes are those of one regression if there is no autocorrelation", {
  data <- as.data.frame(simulated_data)[-c(3, 50, 51), ]
  result <- sced_multilevel(data, time = "linear", autocorrelation = FALSE)$participants
  fit <- lm(Score ~ 0 + factor(Participant) + factor(Participant):I(1 * (Condition == "B")) + Timepoint, data)
  expected <- cbind(coef(fit), confint(fit))[8:13, ]
  expect_equal(as.matrix(result[c("adjusted", "adjusted_ci_lwr", "adjusted_ci_upr")]), expected, ignore_attr = TRUE)
})

test_that("participants' adjusted changes agree with nlme::gls() if there is autocorrelation and gaps in time", {
  set.seed(6)
  data <- as.data.frame(simulated_data)
  data$Score <- data$Score + as.numeric(arima.sim(list(ar = 0.5), nrow(data)))
  data <- data[-c(3, 50, 51), ]
  data$Participant <- factor(data$Participant)
  data$in_b <- 1 * (data$Condition == "B")
  result <- sced_multilevel(data, time = "calendar")$participants
  fit <- nlme::gls(Score ~ 0 + Participant + Participant:in_b + factor(Timepoint), data,
                   correlation = nlme::corAR1(form = ~ Timepoint | Participant))
  table <- summary(fit)$tTable
  table <- table[grepl("in_b", rownames(table)), ]
  expect_equal(result$adjusted, unname(table[, "Value"]), tolerance = 1e-4)
  # the standard errors are a little larger than those of gls(), and the degrees of freedom fewer
  margin <- (result$adjusted_ci_upr - result$adjusted_ci_lwr) / 2
  ratio <- margin / (qt(.975, 180 - 3 - 31) * table[, "Std.Error"])
  expect_true(all(ratio > 1 & ratio < 1.1))
})

test_that("a change that cannot be told apart from time is NA", {
  data <- as.data.frame(simulated_data)
  # nobody else was measured at the same time as participant 6
  data$Timepoint[data$Participant == 6] <- data$Timepoint[data$Participant == 6] + 100
  result <- sced_multilevel(data, time = "calendar")$participants
  expect_equal(is.na(result$adjusted), 1:6 == 6)
  expect_equal(is.na(result$standardized), 1:6 == 6)
  expect_warning(plot <- sced_plot_brinley(data, time = "calendar"), "participant\\(s\\): 6")
  expect_silent(ggplot2::ggplot_build(plot))
})

test_that("positive changes are improvements if lower scores are better", {
  data <- simulated_data
  plain <- sced_multilevel(data, time = "calendar")
  lower <- sced_multilevel(data, time = "calendar", improvement = "lower")
  data$Score <- -data$Score
  negated <- sced_multilevel(data, time = "calendar")
  expect_equal(lower$effect, negated$effect, tolerance = 1e-4)
  expect_equal(lower$standardized, negated$standardized, tolerance = 1e-4)
  means <- c("mean_A", "mean_B", "adjusted_mean_B")
  others <- setdiff(names(plain$participants), means)
  expect_equal(lower$participants[others], negated$participants[others], tolerance = 1e-4)
  expect_equal(lower$participants[means], plain$participants[means]) # these stay in the units of the scores
  expect_equal(lower$variation, plain$variation)
  expect_equal(invert_multilevel(lower)$effect, plain$effect)
  expect_equal(c(plain$improvement, lower$improvement), c(NA, "lower"))
  expect_equal(sced_multilevel(simulated_data, time = "calendar", improvement = "higher")$effect, plain$effect)
})

test_that("participants' standardized changes use the same SD as the mean change", {
  result <- sced_multilevel(simulated_data, time = "calendar")
  own <- result$participants
  within <- result$standardized[result$standardized$denominator == "within", ]
  expect_equal(own$standardized / own$adjusted, rep(within$estimate / result$effect$estimate, 6))
  # intervals agree with those of the unstandardized change about zero
  expect_equal(own$standardized_ci_lwr > 0, own$adjusted_ci_lwr > 0)
  expect_true(all(own$standardized_ci_lwr < own$standardized & own$standardized < own$standardized_ci_upr))
})

test_that("a gradual effect is estimated as its mean over phase B", {
  # without noise between participants, so that the truth is known
  baseline <- c(5, 7, 9, 11, 13, 15)
  data <- do.call(rbind, lapply(1:6, function(i) {
    since <- pmax(1:20 - baseline[i], 0)
    data.frame(Participant = i, Timepoint = 1:20, Condition = ifelse(since > 0, "B", "A"),
               Score = 0.1 * 1:20 + 0.3 * since)
  }))
  set.seed(1)
  data$Score <- data$Score + rnorm(120, sd = 0.01)
  own <- 0.3 * (20 - baseline + 1) / 2
  for (time in c("linear", "calendar")) {
    result <- sced_multilevel(data, time = time, effect = "gradual")
    expect_equal(result$effect$estimate, mean(own), tolerance = 0.01)
    expect_equal(result$slope$estimate, 0.3, tolerance = 0.01)
    expect_equal(result$participants$adjusted, own, tolerance = 0.02)
    expect_equal(result$participants$multilevel, own, tolerance = 0.02)
  }
  # the default mistakes much of it for a change over time
  expect_lt(sced_multilevel(data, time = "linear")$effect$estimate, 0.8 * mean(own))
  expect_null(sced_multilevel(data, time = "linear")$slope)

  lower <- sced_multilevel(data, time = "linear", effect = "gradual", improvement = "lower")
  expect_equal(lower$slope$estimate, -0.3, tolerance = 0.01)
  expect_lt(lower$slope$ci_lwr, lower$slope$ci_upr)
})

test_that("the returned code reproduces a model with a gradual effect, also with several phases", {
  set.seed(2)
  data <- simulate_data(4, 6, 8, design = "ABAB", buildup = 4, sd_baseline = 1)
  result <- sced_multilevel(data, time = "linear", effect = "gradual")
  data <- as.data.frame(data)[sample(nrow(data)), ]
  refit <- eval(parse(text = result$code))
  expect_equal(nlme::fixef(refit)[["ConditionB"]], result$effect$estimate, tolerance = 1e-3)
  expect_equal(nlme::fixef(refit)[["Time_in_B"]], result$slope$estimate, tolerance = 1e-3)
})

test_that("a gradual effect that the design cannot show is refused", {
  set.seed(3)
  expect_error(sced_multilevel(simulate_data(4, 5, 1), time = "none", effect = "gradual"), "more than one timepoint")
  # with one timepoint in phase A, there is no trend to compare with
  expect_error(sced_multilevel(simulate_data(4, 1, 8), time = "linear", effect = "gradual"), "told apart")
})

test_that("plots can draw a model with a gradual effect", {
  model <- sced_multilevel(simulated_data, time = "calendar", effect = "gradual")
  plot <- sced_plot(simulated_data, model = model)
  expect_match(plot$labels$caption, "grow during phase B")
  expect_match(sced_plot_brinley(simulated_data, model = model)$labels$caption, "grow during phase B")
  expect_no_match(sced_plot(simulated_data, time = "calendar")$labels$caption, "grow")
})

# `data` with `n` scores at follow-up for each participant in `who`
add_followup <- function(data, n = 2, who = unique(data$Participant), label = "FU") {
  set.seed(3)
  rbind(data[c("Participant", "Timepoint", "Score", "Condition")],
        data.frame(Participant = rep(who, each = n), Timepoint = max(data$Timepoint) + 9 + seq_len(n),
                   Score = rnorm(n * length(who), 1), Condition = label))
}
example <- as.data.frame(simulated_data)

test_that("a follow-up does not change the results of the main analyses", {
  data <- add_followup(example, label = "Follow-up")
  expect_message(model <- sced_multilevel(data, time = "calendar"), "12 follow-up score\\(s\\) are not part")
  original <- sced_multilevel(example, time = "calendar")
  expect_equal(model$effect, original$effect)
  expect_equal(suppressMessages(sced_analysis(data)), sced_analysis(example))
  expect_equal(suppressMessages(sced_randomization_test(data, max_assignments = 50)),
               sced_randomization_test(example, max_assignments = 50))
})

test_that("sced_followup() estimates the change from baseline", {
  data <- add_followup(example)
  result <- sced_followup(data)
  # everyone has the same number of scores at follow-up, and the model is not adjusted for time
  difference <- with(result$participants, mean(mean_FU - mean_A))
  expect_equal(result$effect$estimate, difference, tolerance = 0.05)
  expect_match(result$report[["method"]], "not adjusted for changes over time")
  expect_match(result$report[["method"]], "do not say how to analyse it (Kratochwill et al., 2026)", fixed = TRUE)

  lower <- sced_followup(data, improvement = "lower")
  expect_equal(lower$effect$estimate, -result$effect$estimate)
  expect_equal(lower$effect$ci_lwr, -result$effect$ci_upr)
  expect_match(lower$report[["results"]], "lower scores at follow-up, which are an improvement")
  expect_equal(result$participants$n_FU, rep(2, 6))
  expect_equal(result$participants$mean_FU[1], mean(data$Score[data$Participant == 1 & data$Condition == "FU"]))
})

test_that("sced_followup() can adjust for a linear trend", {
  set.seed(5)
  scores <- data.frame(Participant = rep(1:6, each = 3), Timepoint = max(example$Timepoint) + 10:12, Score = rnorm(18, 1),
                       Condition = "FU")
  data <- rbind(example[names(scores)], scores)
  trend <- transform(data, Score = Score + 0.1 * Timepoint)
  # adding a trend changes only the unadjusted result
  expect_equal(sced_followup(trend, time = "linear")$effect$estimate, sced_followup(data, time = "linear")$effect$estimate,
               tolerance = 1e-3)
  expect_gt(sced_followup(trend)$effect$estimate, sced_followup(data)$effect$estimate + 1)
  expect_match(sced_followup(data, time = "linear")$report[["method"]], "assumed to continue until the follow-up")
})

test_that("standard errors and degrees of freedom are those of lmerTest", {
  # from lmerTest::lmer(Score ~ B + FU + Timepoint + (1 + B + FU || Participant)) with ddf = "Kenward-Roger"
  set.seed(1)
  scores <- data.frame(Participant = rep(1:6, each = 3), Timepoint = max(example$Timepoint) + 10:12, Score = rnorm(18, 1),
                       Condition = "FU")
  data <- rbind(example[names(scores)], scores)
  effect <- sced_followup(data, time = "linear", autocorrelation = FALSE)$effect
  expect_equal(c(effect$estimate, effect$se, effect$df), c(0.20436561, 0.57585945, 87.53861), tolerance = 2e-3)
})

test_that("one score per participant is enough, also after an ABAB design", {
  set.seed(1)
  abab <- as.data.frame(simulate_data(participants = 3, timepoints_a = 5, timepoints_b = 5, design = "ABAB"))
  result <- sced_followup(add_followup(abab, n = 1))
  expect_true(all(is.finite(unlist(result$effect))))
})

test_that("participants without a follow-up are left out with a message", {
  data <- add_followup(example, who = c(1, 3, 5, 6))
  expect_message(result <- sced_followup(data), "without a follow-up were left out: 2, 4")
  expect_equal(result$effect$k, 4)
  expect_match(result$report[["results"]], "4 of 6 participants had a follow-up, with 8 scores")
  expect_error(sced_followup(add_followup(example, who = 1:2)), "At least three")
  expect_error(sced_followup(example), "no follow-up")
})

test_that("a follow-up must come last", {
  data <- add_followup(example)
  data$Timepoint[data$Participant == 2 & data$Condition == "FU"] <- c(-2, -1)
  expect_error(sced_followup(data), "must come after.*participant\\(s\\): 2")
  expect_error(sced_multilevel(data, time = "none"), "must come after")
})

test_that("the design and the plot include the follow-up", {
  data <- add_followup(example)
  design <- sced_design(data)
  expect_equal(design$phases$Phase[1:3], c("A1", "B1", "FU"))
  # the time until the follow-up is not missing
  expect_equal(design$phases$without_score[1:3], c(0, 0, NA))
  expect_equal(design$summary$participants_with_followup, 6)
  expect_equal(design$summary$shortest_later_phase, sced_design(example)$summary$shortest_later_phase)

  plot <- sced_plot(data, time = "calendar")
  expect_equal(nrow(plot$data), nrow(data))
  expect_match(plot$labels$caption, "FU: follow-up, which is not part of the model")
  expect_no_warning(ggplot2::ggplot_build(sced_plot(add_followup(example, n = 1), level = "median")))
  expect_no_error(ggplot2::ggplot_build(sced_plot(data, level = "mean")))
})

test_that("sced_read() reads a follow-up", {
  file <- withr::local_tempfile(fileext = ".csv")
  write.csv(add_followup(example, label = "follow up"), file, row.names = FALSE)
  expect_equal(sum(suppressMessages(sced_read(file))$Condition == "FU"), 12)
})

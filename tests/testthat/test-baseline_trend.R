one <- function(a, b = c(5, 6, 5, 6), name = "P1") {
  data.frame(Participant = name, Timepoint = seq_along(c(a, b)), Score = c(a, b),
             Condition = rep(c("A", "B"), c(length(a), length(b))))
}
trend_of <- function(...) sced_baseline_trend(one(...))

test_that("the last three baseline scores are compared with all earlier ones", {
  result <- trend_of(c(1, 2, 3, 4, 5, 6))
  expect_equal(result$scores, 6)
  expect_equal(result$nap, 1)
  expect_equal(result$trend, "increasing")
  expect_equal(trend_of(6:1)$trend, "decreasing")
  # 8 of 9 pairs, and 7 of 9
  expect_equal(trend_of(c(1, 2, 4, 3, 5, 6))$nap, 8 / 9)
  expect_equal(trend_of(c(1, 4, 5, 3, 6, 7))$nap, 7 / 9)
  expect_equal(trend_of(c(1, 4, 5, 3, 6, 7))$trend, "none")
  # ties count as half
  expect_equal(trend_of(c(1, 2, 2, 2))$nap, 1)
  expect_equal(trend_of(c(2, 2, 2, 3))$nap, 4 / 6)
  expect_equal(trend_of(rep(2, 6))$trend, "none")
})

test_that("exactly .85 is not a trend", {
  expect_equal(sced:::classify_trend(c(.85, 25.5 / 30, .15, 4.5 / 30, .86, .14)),
               c("none", "none", "none", "none", "increasing", "decreasing"))
})

test_that("short baselines are not checked, unless scores are identical", {
  expect_true(is.na(trend_of(c(1, 2, 3))$trend))
  expect_equal(trend_of(c(2, 2, 2))$trend, "none")
})

test_that("only the first phase A counts, in order of time", {
  data <- one(c(3, 1, 2, 3, 2, 1, 2))
  second <- transform(one(1:6), Timepoint = Timepoint + 20)
  both <- rbind(data, second)
  expect_equal(sced_baseline_trend(both[rev(seq_len(nrow(both))), ]), sced_baseline_trend(data))
})

study <- function(k = 5) {
  data <- withr::with_seed(2, simulate_data(k, 6 + seq_len(k), 14 - seq_len(k), sd_baseline = 1, sd_effect = 0.4))
  # no trend for anyone but the first
  data <- as.data.frame(data)
  for (p in unique(data$Participant)) {
    a <- data$Participant == p & data$Condition == "A"
    x <- sort(data$Score[a])
    data$Score[a] <- if (p == 1) x else x[order(seq_along(x) %% 2 * 2 - 1, seq_along(x) * 7 %% 5)]
  }
  data
}

test_that("sced_multilevel() keeps everyone by default, and says who had a trend", {
  data <- study()
  model <- sced_multilevel(data, time = "linear")
  expect_equal(model$effect$k, 5)
  expect_equal(model$baseline_trend$trend[1], "increasing")
  expect_false(any(model$baseline_trend$excluded))
  expect_match(model$report[["results"]], "increasing in the first phase A of [1-9] of 5 participants.*Nobody was left out")
})

test_that("participants with a baseline trend can be left out", {
  data <- study()
  trend <- sced_baseline_trend(data)
  out <- trend$Participant[trend$trend == "increasing"]
  model <- sced_multilevel(data, time = "linear", exclude_baseline_trend = "increasing")
  expected <- sced_multilevel(data[!data$Participant %in% out, ], time = "linear")
  expect_equal(model$effect, expected$effect)
  expect_equal(model$participants, expected$participants)
  expect_equal(model$baseline_trend$Participant[model$baseline_trend$excluded], out)
  expect_match(model$report[["method"]], "already increasing in their first phase A were left out")
  expect_match(model$report[["results"]], "of 5 participants were left out because of a baseline trend \\(1")

  # both plots use the model for the same data, including those left out
  plot <- expect_no_warning(sced_plot(data, model = model))
  expect_match(plot$labels$caption, "Not in the model, because of a baseline trend: 1")
  expect_no_warning(ggplot2::ggplot_build(plot))
  brinley <- sced_plot_brinley(data, model = model)
  expect_match(brinley$labels$caption, "Not in the model")
  expect_equal(nrow(brinley$data), 5 - length(out))
  expect_error(sced_plot(data[data$Participant != 3, ], model = model), "different data")

  expect_warning(sced_multilevel(data, time = "linear", improvement = "lower", exclude_baseline_trend = "increasing"),
                 "getting worse")
  expect_no_warning(sced_multilevel(data, time = "linear", improvement = "higher", exclude_baseline_trend = "increasing"))
})

test_that("too few participants or scores are explained", {
  rising <- do.call(rbind, lapply(1:3, function(i) one(c(1, 2, 3, 4, 5) + i, name = i)))
  expect_error(sced_multilevel(rising, time = "none", exclude_baseline_trend = "increasing"), "Only 0 participant")
  short <- do.call(rbind, lapply(1:3, function(i) one(c(1, 3, 2) + i, c(5, 4, 6, 5) + i / 2 * c(1, -1, 1, 0), name = i)))
  expect_message(sced_multilevel(short, time = "none", exclude_baseline_trend = "increasing"), "too few baseline scores")
})

test_that("sced_meta_analysis() can leave out the same participants", {
  results <- sced_analysis(study())
  trend <- sced_baseline_trend(study())
  expect_equal(results$baseline_nap, trend$nap)
  expect_warning(meta <- sced_meta_analysis(results, exclude_baseline_trend = "increasing"), "not adjusted for time")
  expect_equal(meta$data$Participant, trend$Participant[trend$trend != "increasing"])
  expect_match(meta$meta_effect_size, "leaving out [1-9] with an increasing baseline")
  expect_error(sced_meta_analysis(results[names(results) != "baseline_nap"], exclude_baseline_trend = "increasing"),
               "baseline_nap")
})

test_that("sced_followup() can leave out the same participants", {
  data <- study()
  followup <- data.frame(Timepoint = 30, Score = 3 + 1:5 / 5, Participant = 1:5, Condition = "FU")
  data <- rbind(data, followup)
  trend <- sced_baseline_trend(data)
  out <- trend$Participant[trend$trend == "increasing"]
  result <- sced_followup(data, exclude_baseline_trend = "increasing")
  expect_equal(result$effect, sced_followup(data[!data$Participant %in% out, ])$effect)
  expect_match(result$report[["results"]], "participants without a baseline trend had a follow-up")
})

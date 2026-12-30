test_that("simulate_data has the requested structure", {
  data <- simulate_data(participants = 3, timepoints_a = 4, timepoints_b = 6)
  expect_named(data, c("Timepoint", "Score", "Participant", "Condition"))
  expect_equal(nrow(data), 30)
  expect_equal(data$Timepoint, rep(1:10, 3))
  expect_equal(data$Condition, rep(rep(c("A", "B"), c(4, 6)), 3))
})

test_that("simulate_data recovers its parameters", {
  set.seed(1)
  data <- simulate_data(1, 20000, 20000, cohens_d = 1, autocorrelation = 0.5)
  a <- data$Score[data$Condition == "A"]
  b <- data$Score[data$Condition == "B"]
  expect_equal(mean(b) - mean(a), 1, tolerance = 0.06)
  expect_equal(sd(a), 1, tolerance = 0.05)
  expect_equal(cor(a[-1], a[-length(a)]), 0.5, tolerance = 0.05)
  expect_error(simulate_data(autocorrelation = 1), "between -1 and 1")
})

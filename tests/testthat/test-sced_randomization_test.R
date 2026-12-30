# three participants whose scores are 0 before `start` and 1 from then on
staggered <- function(starts, n = 8) {
  do.call(rbind, lapply(seq_along(starts), function(i) {
    make_case(rep(0, starts[i] - 1), rep(1, n - starts[i] + 1), participant = i)
  }))
}

test_that("p is the proportion of assignments that are as extreme", {
  result <- sced_randomization_test(staggered(c(3, 5, 7)), alternative = "greater")
  expect_equal(result$assignments, 6)
  expect_true(result$exact)
  expect_equal(result$mean_difference, 1)
  # a perfect effect can only be reached by the actual assignment
  expect_equal(result$p, 1 / 6)
  expect_equal(result$smallest_p, 1 / 6)
  expect_equal(sced_randomization_test(staggered(c(3, 5, 7)), alternative = "less")$p, 1)
})

test_that("participants who share a start are exchangeable", {
  # 4! assignments, of which 2! * 2! are the same as the actual one
  result <- sced_randomization_test(staggered(c(3, 3, 6, 6)), alternative = "greater")
  expect_equal(result$starts, 2)
  expect_equal(result$p, 4 / 24)
})

test_that("a change shared by everyone is not mistaken for an effect", {
  data <- staggered(c(3, 5, 7))
  data$Score <- data$Timepoint
  result <- sced_randomization_test(data)
  expect_equal(result$mean_difference, result$expected_difference)
  expect_equal(result$p, 1)
})

test_that("a sample of assignments is reproducible and leaves the session's seed alone", {
  data <- as.data.frame(simulated_data)
  set.seed(1)
  before <- .Random.seed
  first <- sced_randomization_test(data, max_assignments = 300)
  expect_identical(.Random.seed, before)
  expect_identical(first, sced_randomization_test(data, max_assignments = 300))
  expect_false(first$exact)
  expect_equal(first$assignments, 300)
  expect_gte(first$p, 1 / 300)
})

test_that("all assignments are listed once", {
  orders <- permutations(4)
  expect_equal(dim(orders), c(24, 4))
  expect_equal(nrow(unique(orders)), 24)
  expect_true(all(apply(orders, 1, sort) == 1:4))
})

test_that("unsuitable data are refused", {
  expect_error(sced_randomization_test(staggered(c(4, 4, 4))), "different timepoints")
  expect_error(sced_randomization_test(staggered(c(3, 5)), max_assignments = 0), "positive")

  # the first participant has no data after the second one's start
  short <- rbind(make_case(0:1, 1:2, "1"), make_case(1:6, 1:3, "2"))
  expect_error(sced_randomization_test(short), "both before and after")

  reversal <- make_case(1:4, 1:4)
  reversal$Condition <- rep(c("A", "B", "A", "B"), each = 2)
  expect_error(suppressWarnings(sced_randomization_test(reversal)), "one change")
})

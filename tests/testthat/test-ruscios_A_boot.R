# scores from a bug report
reported <- data.frame(
  Participant = "W",
  Condition = rep(c("A", "B"), c(6, 12)),
  Score = c(40, 40, 40, 40, 30, 30,
            40, 50, 50, 60, 60, 70, 80, 70, 80, 90, 90, 90),
  Timepoint = 1:18
)

test_that("A is the probability that B is larger than A", {
  res <- ruscios_A_boot(reported)
  # one B score ties with four A scores, all other pairs favour B
  expect_equal(res$ruscios_A, (72 - 4 * 0.5) / 72)

  swapped <- ruscios_A_boot(reported, value1 = "A", value2 = "B")
  expect_equal(swapped$ruscios_A, 1 - res$ruscios_A)
})

test_that("results match RProbSup for the same group order", {
  skip_if_not_installed("RProbSup")
  res <- ruscios_A_boot(reported, B = 2000)
  ref <- RProbSup::A(cbind(reported$Score, ifelse(reported$Condition == "B", 1, 2)),
                     n.bootstrap = 2000)
  expect_equal(unlist(res, use.names = FALSE),
               c(ref$A, ref$SE, ref$ci.lower, ref$ci.upper))
})

test_that("interval limits always stay between 0 and 1", {
  # RProbSup 3.0 returns pi as the upper limit for some of these seeds
  for (seed in 1:40) {
    res <- ruscios_A_boot(reported, B = 500, seed = seed)
    expect_gte(res$ruscios_A_ci_lwr, 0)
    expect_lte(res$ruscios_A_ci_upr, 1)
    expect_lte(res$ruscios_A_ci_lwr, res$ruscios_A_ci_upr)
  }
})

test_that("custom column names and data without variation work", {
  renamed <- data.frame(dv = reported$Score, phase = reported$Condition)
  expect_equal(ruscios_A_boot(renamed, variable = "dv", group = "phase"),
               ruscios_A_boot(reported))

  flat <- ruscios_A_boot(transform(reported, Score = 5))
  expect_equal(unlist(flat, use.names = FALSE), c(0.5, 0, 0.5, 0.5))
})

test_that("sced_analysis reports the same direction for A and Hedges' g", {
  skip_if_not_installed("bootES")
  res <- suppressWarnings(sced_analysis(reported, n_boots = 2000, interval = "bootstrap"))
  expect_equal(res$ruscios_A, ruscios_A_boot(reported)$ruscios_A)
  expect_gt(res$hedges_g, 0)
  expect_equal(round(c(res$ruscios_A_ci_lwr, res$ruscios_A_ci_upr), 3), c(0.826, 1))

  inverted <- suppressWarnings(sced_analysis(reported, n_boots = 2000, interval = "bootstrap", invert_effect_sizes = TRUE))
  expect_equal(inverted$ruscios_A, 1 - res$ruscios_A)
  expect_equal(inverted$ruscios_A_ci_lwr, 1 - res$ruscios_A_ci_upr)
  expect_equal(inverted$ruscios_A_ci_upr, 1 - res$ruscios_A_ci_lwr)
})

test_that("unusable input is reported", {
  expect_error(ruscios_A_boot(reported, variable = "dv"), "must contain the columns")
  expect_error(ruscios_A_boot(reported, value1 = "C"), "both `value1` and `value2`")
})

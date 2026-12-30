test_that("format_pval_better formats across the range", {
  expect_equal(format_pval_better(c(0, 0.00001, 0.0001, 0.001, 0.012, 0.05, 0.1, 0.5, 0.12345, 1)),
               c("< .0001", "< .0001", "= .0001", "= .001", "= .012", "= .05", "= .10", "= .50", "= .1235", "> .9999"))
})

test_that("format_pval_better handles missing values and wrong input", {
  expect_equal(format_pval_better(c(NA, 0.02)), c(NA, "= .02"))
  expect_equal(format_pval_better(NA), NA_character_)
  expect_error(format_pval_better("0.05"), "numeric")
})

test_that("round_df rounds halves up and only numeric columns", {
  df <- data.frame(id = "a", x = 0.125, y = 2.5)
  expect_equal(round_df(df, 2), data.frame(id = "a", x = 0.13, y = 2.5))
  expect_equal(round_df(df, 0)$y, 3)
})

test_that("negative halves are rounded away from zero, and missing values are kept", {
  expect_equal(round_df(data.frame(x = c(-0.125, -2.5, NA)), 2)$x, c(-0.13, -2.5, NA))
  expect_equal(round_df(data.frame(x = -2.5), 0)$x, -3)
  expect_equal(format_number(c(-0.125, -0.001)), c("-0.13", "0.00"))
})

test_that("the ratio and z test reproduce version 0.2", {
  # formula used before 0.3.0, where tau2 was a multiple of the sampling variance
  old <- function(yi, ni, k, tau2) {
    v <- (ni + ni) / (ni * ni) + yi^2 / (2 * (ni + ni))
    1 - pnorm(1.96 - yi / sqrt((tau2 * v + v) / k))
  }
  expect_equal(power_meta(0.5, 25, 6, heterogeneity_ratio = 1, test = "z"), old(0.5, 25, 6, 1), tolerance = 1e-3)
})

test_that("tau2 is on the scale of the effect size", {
  v <- 2 / 20 + 0.8^2 / 80
  expect_equal(power_meta(0.8, 20, 6, tau2 = v), power_meta(0.8, 20, 6, heterogeneity_ratio = 1))
})

test_that("power behaves sensibly", {
  expect_equal(power_meta(0, 20, 6, tau2 = 0.1), 0.05)
  expect_equal(power_meta(0, 20, 6, tau2 = 0.1, alpha = 0.01, test = "z"), 0.01)
  expect_equal(power_meta(-0.5, 20, 6, tau2 = 0.1), power_meta(0.5, 20, 6, tau2 = 0.1))
  expect_true(all(diff(power_meta(0.5, 20, 3:10, tau2 = 0.1)) > 0))
  expect_lt(power_meta(0.5, 20, 6, tau2 = 0.1), power_meta(0.5, 20, 6, tau2 = 0.1, test = "z"))
})

test_that("arguments are checked", {
  expect_error(power_meta(0.5, 20, 6), "exactly one")
  expect_error(power_meta(0.5, 20, 6, tau2 = 1, heterogeneity_ratio = 1), "exactly one")
  expect_error(power_meta(0.5, 20, 1, tau2 = 1), "at least 2")
  expect_error(power_meta(0.5, 20, 6, tau2 = -1), "negative")
})

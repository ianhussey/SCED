#' Power analysis for the meta-analysis
#'
#' Approximate power of the random effects meta-analysis that [sced_meta_analysis()] runs, based on Valentine, Pigott, and Rothstein (2010).
#'
#' Power is calculated from the sampling variance of Hedges' g with `ni` independent data points in each phase. If
#' data points within a phase are positively autocorrelated, power will be lower than this function reports.
#'
#' Give either `tau2` or `heterogeneity_ratio`, and not both. Versions before 0.3.0 treated `tau2` as the ratio, even
#' though it was documented as being on the scale of the meta-analysis's output. To reproduce the results of those versions, use
#' `heterogeneity_ratio` and `test = "z"`.
#'
#' @param yi The true mean Hedges' g to detect. Effects standardized within one person are often much larger than those of group designs.
#' @param ni The number of data points per phase, i.e., in each of A and B. If this differs between phases, half the total number of data points is a rough, and optimistic, approximation.
#' @param k The number of participants.
#' @param tau2 The variance of the true effect sizes between participants, on the scale of the tau^2 that `sced_meta_analysis()` reports.
#' @param heterogeneity_ratio Alternatively, the variance between participants as a multiple of the sampling variance. When previous data is not available, 0.33, 1, and 3 are conventions for small, moderate, and large heterogeneity. These correspond to I^2 of 25%, 50%, and 75%.
#' @param alpha Two-sided significance level.
#' @param test `"knha"` for the Knapp-Hartung test, or `"z"`. This should match the `test` used in `sced_meta_analysis()`.
#' @return Statistical power (1 - beta): the probability of a significant result given the parameters.
#' @seealso [sced_power()] for the power of the multilevel model and the randomization test, which account for changes over time.
#' @references Valentine, J. C., Pigott, T. D., & Rothstein, H. R. (2010). How many studies do you need? A primer on statistical power for meta-analysis. *Journal of Educational and Behavioral Statistics, 35*(2), 215-247. \doi{10.3102/1076998609346961}
#' @export
#' @examples
#' power_meta(yi = 1, ni = 15, k = 6, tau2 = 0.25)
#'
#' # moderate heterogeneity, when there is no estimate of tau^2 available
#' power_meta(yi = 1, ni = 15, k = 6, heterogeneity_ratio = 1)
power_meta <- function(yi, ni, k, tau2 = NULL, heterogeneity_ratio = NULL, alpha = 0.05,
                       test = c("knha", "z")) {

  test <- match.arg(test)

  if (is.null(tau2) == is.null(heterogeneity_ratio)) {
    stop("Specify exactly one of `tau2` and `heterogeneity_ratio`.", call. = FALSE)
  }
  if (any(k < 2) || any(ni < 2)) {
    stop("`k` and `ni` must both be at least 2.", call. = FALSE)
  }
  if (any(c(tau2, heterogeneity_ratio) < 0)) {
    stop("Heterogeneity cannot be negative.", call. = FALSE)
  }

  sampling_variance <- 2 / ni + yi^2 / (4 * ni)
  if (is.null(tau2)) {
    tau2 <- heterogeneity_ratio * sampling_variance
  }
  noncentrality <- abs(yi) / sqrt((sampling_variance + tau2) / k)

  if (test == "z") {
    critical <- stats::qnorm(1 - alpha / 2)
    stats::pnorm(noncentrality - critical) + stats::pnorm(-noncentrality - critical)
  } else {
    critical <- stats::qt(1 - alpha / 2, df = k - 1)
    stats::pt(critical, df = k - 1, ncp = noncentrality, lower.tail = FALSE) +
      stats::pt(-critical, df = k - 1, ncp = noncentrality)
  }
}

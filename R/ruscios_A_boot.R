#' Bootstrapped Ruscio's A for one participant
#'
#' Calculates Ruscio's (2008) A, its bootstrapped standard error, and a bias corrected and accelerated (BCa) bootstrapped confidence interval. [sced_analysis()] uses this only if `interval = "bootstrap"`. Its default interval is more accurate when phases are short; see the article [Intervals for effect sizes](https://ianhussey.github.io/sced/articles/effect-size-intervals.html). The code is adapted from John Ruscio's implementation in the RProbSup package.
#'
#' The estimate is the probability that a randomly chosen score from `value1` is larger than a randomly chosen score from `value2`, with ties counted as half. The default is therefore P(B > A).
#'
#' Given the same group order, seed, and number of resamples, results match `RProbSup::A()`. The exception is where `RProbSup::A()` (version 3.0) fails to set the upper interval limit and returns pi. The BCa interval is not symmetric with respect to group order when resampled values tie with the observed estimate, so swapping `value1` and `value2` does not necessarily give exactly 1 minus the original interval.
#'
#' When the phases do not overlap at all, every resample also has an A of exactly 0 or 1, so the standard error is 0 and the interval has no width. This reflects a limitation of the bootstrap and not certainty about the effect. More generally, the interval is too narrow for values of A near 0 or 1 when phases are short.
#'
#' @param data A data frame containing one participant's data.
#' @param variable Name of the column containing the scores.
#' @param group Name of the column containing the condition.
#' @param value1 Value of `group` that is expected to have higher scores. Usually "B", after the intervention.
#' @param value2 Value of `group` that is expected to have lower scores. Usually "A", before the intervention.
#' @param B Number of bootstrapped resamples.
#' @param Conf.Level Confidence level of the interval.
#' @param seed Seed for the bootstrap, so that results are reproducible. Your session's random number generator is left as it was.
#' @return A tibble with one row and the columns `ruscios_A`, `ruscios_A_se`, `ruscios_A_ci_lwr`, and `ruscios_A_ci_upr`.
#' @seealso [sced_meta_analysis()] to combine participants, and the article
#' [Pooling Ruscio's A](https://ianhussey.github.io/sced/articles/pooling-ruscios-a.html) for how Ruscio's A is combined.
#' @references
#' Ruscio, J. (2008). A probability-based measure of effect size: Robustness to base rates and other factors. *Psychological Methods, 13*(1), 19-30. \doi{10.1037/1082-989X.13.1.19}
#'
#' Ruscio, J., & Mullen, T. (2012). Confidence intervals for the probability of superiority effect size measure and the area under a receiver operating characteristic curve. *Multivariate Behavioral Research, 47*(2), 201-223. \doi{10.1080/00273171.2012.658329}
#' @export
#' @examples
#' ruscios_A_boot(data = subset(simulated_data, Participant == 1))
ruscios_A_boot <- function(data,
                           variable = "Score", 
                           group = "Condition", 
                           value1 = "B", 
                           value2 = "A",
                           B = 1999, 
                           Conf.Level = .95, 
                           seed = 1){ 
  
  if (!all(c(variable, group) %in% names(data))) {
    stop("`data` must contain the columns named in `variable` and `group`.", call. = FALSE)
  }

  scores <- data[[variable]]
  groups <- data[[group]]
  x <- scores[!is.na(scores) & groups %in% value1]
  y <- scores[!is.na(scores) & groups %in% value2]
  n_x <- length(x)
  n_y <- length(y)
  if (n_x == 0 || n_y == 0) {
    stop("There must be scores for both `value1` and `value2`.", call. = FALSE)
  }
  
  # probability that x > y, counting ties as half
  calculate_A <- function(x, y) {
    (sum(rank(c(x, y))[seq_along(x)]) / length(x) - (length(x) + 1) / 2) / length(y)
  }
  
  A_obs <- calculate_A(x, y)
  
  # resample indices rather than scores: sample(x) misbehaves when x has length 1
  A_boot <- with_local_seed(seed, {
    resamples <- numeric(B)
    for (i in seq_len(B)) {
      x_i <- x[sample.int(n_x, n_x, replace = TRUE)]
      y_i <- y[sample.int(n_y, n_y, replace = TRUE)]
      resamples[i] <- calculate_A(x_i, y_i)
    }
    sort(resamples)
  })
  
  # BCa bias correction (z0) and acceleration (a)
  z0 <- stats::qnorm(mean(A_boot < A_obs))
  jackknife <- c(vapply(seq_len(n_x), function(i) calculate_A(x[-i], y), numeric(1)),
                 vapply(seq_len(n_y), function(i) calculate_A(x, y[-i]), numeric(1)))
  deviation <- mean(jackknife) - jackknife
  a <- sum(deviation^3) / (6 * sum(deviation^2)^1.5)
  
  probs <- c((1 - Conf.Level) / 2, 1 - (1 - Conf.Level) / 2)
  z <- z0 + stats::qnorm(probs)
  probs_bca <- stats::pnorm(z0 + z / (1 - a * z))
  # use the percentile limit where the BCa limit is undefined, e.g., when there is no variation
  probs_bca <- ifelse(is.na(probs_bca), probs, probs_bca)
  
  # keep both positions within the resamples, so that both limits always exist
  positions <- pmin(pmax(round(probs_bca * B), 1), B)
  
  tibble::tibble(ruscios_A = A_obs,
         ruscios_A_se = stats::sd(A_boot),
         ruscios_A_ci_lwr = A_boot[positions[1]],
         ruscios_A_ci_upr = A_boot[positions[2]])
}

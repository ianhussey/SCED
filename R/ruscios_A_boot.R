#' Bootstrapped Ruscio's A with 95 percent CIs and standard error
#'
#' This function bootstraps confidence intervals for Ruscio's A effect size (2008). 
#' Code adapted from John Ruscio's original implementation of his metric: https://ruscio.pages.tcnj.edu/quantitative-methods-program-code/
#'
#' The estimate is the probability that a randomly chosen score from `value1` is larger than a randomly chosen score from `value2` (ties count as half). The default is therefore P(B > A).
#'
#' Given the same group order, seed, and number of resamples, results match `RProbSup::A()`. The exception is where `RProbSup::A()` (version 3.0) fails to set the upper interval limit and returns pi. The BCa interval is not symmetric with respect to group order when resampled values tie with the observed estimate, so swapping `value1` and `value2` does not necessarily give exactly 1 minus the original interval.
#' @importFrom tibble tibble
#' @importFrom stats pnorm qnorm sd
#' @param data data
#' @param variable name of the column containing the continuous variable
#' @param group name of the column containing the dichotomous group
#' @param value1 assignment of group 1 (usually B, after intervention)
#' @param value2 assignment of group 2 (usually A, before intervention)
#' @param Conf.Level 1 - alpha value (e.g., .95).
#' @param seed seed value for reproducability
#' @param B Number of boostrapped resamples
#' @return ruscios_A Ruscio's A.
#' @return ruscios_A_se Standard error of bootstrapped Ruscio's A values.
#' @return ruscios_A_ci_lwr Lower 95% bootstrapped confidence interval via the BCA method
#' @return ruscios_A_ci_upr Upper 95% bootstrapped confidence interval via the BCA method
#' @export
#' @examples
#' \dontrun{
#' ruscios_A_boot(data = simulated_data)
#' }
ruscios_A_boot <- function(data,
                           variable = "Score", 
                           group = "Condition", 
                           value1 = "B", 
                           value2 = "A",
                           B = 1999, 
                           Conf.Level = .95, 
                           seed = 1){ 
  
  scores <- data[[variable]]
  groups <- data[[group]]
  x <- scores[!is.na(scores) & groups %in% value1]
  y <- scores[!is.na(scores) & groups %in% value2]
  n_x <- length(x)
  n_y <- length(y)
  
  # probability that x > y, counting ties as half
  calculate_A <- function(x, y) {
    (sum(rank(c(x, y))[seq_along(x)]) / length(x) - (length(x) + 1) / 2) / length(y)
  }
  
  A_obs <- calculate_A(x, y)
  
  # resample indices rather than scores: sample(x) misbehaves when x has length 1
  set.seed(seed)
  A_boot <- numeric(B)
  for (i in seq_len(B)) {
    x_i <- x[sample.int(n_x, n_x, replace = TRUE)]
    y_i <- y[sample.int(n_y, n_y, replace = TRUE)]
    A_boot[i] <- calculate_A(x_i, y_i)
  }
  A_boot <- sort(A_boot)
  
  # BCa bias correction (z0) and acceleration (a)
  z0 <- qnorm(mean(A_boot < A_obs))
  jackknife <- c(vapply(seq_len(n_x), function(i) calculate_A(x[-i], y), numeric(1)),
                 vapply(seq_len(n_y), function(i) calculate_A(x, y[-i]), numeric(1)))
  deviation <- mean(jackknife) - jackknife
  a <- sum(deviation^3) / (6 * sum(deviation^2)^1.5)
  
  probs <- c((1 - Conf.Level) / 2, 1 - (1 - Conf.Level) / 2)
  z <- z0 + qnorm(probs)
  probs_bca <- pnorm(z0 + z / (1 - a * z))
  # use the percentile limit where the BCa limit is undefined, e.g., when there is no variation
  probs_bca <- ifelse(is.na(probs_bca), probs, probs_bca)
  
  # keep both positions within the resamples, so that both limits always exist
  positions <- pmin(pmax(round(probs_bca * B), 1), B)
  
  tibble(ruscios_A = A_obs,
         ruscios_A_se = sd(A_boot),
         ruscios_A_ci_lwr = A_boot[positions[1]],
         ruscios_A_ci_upr = A_boot[positions[2]])
}

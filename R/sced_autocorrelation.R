#' Estimate autocorrelation, pooled across participants
#'
#' Estimates the correlation between the errors of adjacent measurements (lag 1), assuming that it is the same for all participants.
#'
#' An estimate from one participant is very imprecise with the number of timepoints that is typical of Single Case Experimental Designs. This function therefore combines participants. [sced_analysis()] returns the estimate for each participant.
#'
#' The autocorrelation is calculated from the deviations of scores from their phase's mean, so an effect of the intervention does not count as autocorrelation. Such deviations underestimate autocorrelation in short phases, and the estimate is corrected for this. A trend within a phase does count as autocorrelation. Measurements are treated as evenly spaced.
#'
#' @inheritParams sced_analysis
#' @return A tibble with one row and the following columns.
#' \describe{
#'   \item{participants}{Number of participants that contributed to the estimate. Those whose scores do not vary within phases, or who have fewer than three timepoints in both phases, cannot contribute.}
#'   \item{autocorrelation}{The estimate, which is limited to the range from -.95 to .95.}
#'   \item{autocorrelation_ci_lwr, autocorrelation_ci_upr}{95% confidence interval, from a jackknife over participants. `NA` if there are fewer than three participants.}
#' }
#' @seealso [sced_sensitivity()] for how results depend on autocorrelation.
#' @export
#' @examples
#' sced_autocorrelation(simulated_data)
sced_autocorrelation <- function(data) {

  data <- check_sced_data(data)
  cases <- unname(split(data, data$Participant, drop = TRUE))
  individual <- vapply(cases, function(x) estimate_autocorrelation(list(x)), numeric(1))
  cases <- cases[!is.na(individual)]
  k <- length(cases)

  result <- tibble::tibble(participants = k,
                           autocorrelation = if (k > 0) estimate_autocorrelation(cases) else NA_real_,
                           autocorrelation_ci_lwr = NA_real_,
                           autocorrelation_ci_upr = NA_real_)

  if (k >= 3) {
    left_out <- vapply(seq_len(k), function(i) estimate_autocorrelation(cases[-i]), numeric(1))
    se <- sqrt((k - 1) / k * sum((left_out - mean(left_out))^2))
    margin <- stats::qt(0.975, k - 1) * se
    result$autocorrelation_ci_lwr <- max(result$autocorrelation - margin, -1)
    result$autocorrelation_ci_upr <- min(result$autocorrelation + margin, 1)
  }

  result
}

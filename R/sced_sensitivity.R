#' Check how each participant's results depend on autocorrelation
#'
#' Recalculates each participant's Hedges' g and its interval under a range of assumed autocorrelations.
#'
#' [sced_analysis()] assumes that measurements are independent. If they are positively autocorrelated, its intervals are too narrow. One participant's autocorrelation can rarely be estimated well enough to correct for it, so this function shows the results for several values instead. Compare these values with the estimate of [sced_autocorrelation()], and with what is plausible for your measure and the time between measurements.
#'
#' The phases are compared by generalized least squares, for a first order autoregressive process with the assumed autocorrelation. The intervals are exact if scores are normally distributed and the assumed value is correct. At an autocorrelation of 0, they are those of `sced_analysis()`. Measurements are treated as evenly spaced, and trends are not modelled.
#'
#' Do not count how many participants' intervals exclude zero to judge whether scores changed overall. This is vote counting, and it is invalid. See the section on *p* values in [sced_analysis()].
#'
#' For a model that estimates autocorrelation along with trends and the variation between participants, see [sced_multilevel()].
#'
#' @inheritParams sced_analysis
#' @param autocorrelation Numeric vector of autocorrelations to assume, each between -1 and 1.
#' @param invert_effect_sizes Deprecated. Use `improvement = "lower"` instead of `TRUE`.
#' @param improvement Whether `"higher"` or `"lower"` scores are an improvement. With `"lower"`, positive effects mean that scores were lower in phase B. With `"higher"` or `NULL`, they mean that scores were higher.
#' @return A list with the following element.
#' \describe{
#'   \item{results}{A tibble with one row per participant per assumed autocorrelation, and the columns `Participant`, `autocorrelation`, `hedges_g`, and its 95% confidence interval `hedges_g_ci_lwr` and `hedges_g_ci_upr`. Values are `NA` if scores do not vary within phases.}
#' }
#' @seealso `vignette("analytic-choices")` for the effect of autocorrelation on intervals.
#' @export
#' @examples
#' sensitivity <- sced_sensitivity(simulated_data)
#' sensitivity$results
sced_sensitivity <- function(data,
                             autocorrelation = c(0, 0.2, 0.4, 0.6),
                             invert_effect_sizes = FALSE,
                             improvement = NULL) {

  invert <- lower_is_improvement(improvement, invert_effect_sizes)
  if (!is.numeric(autocorrelation) || length(autocorrelation) == 0 ||
      anyNA(autocorrelation) || any(abs(autocorrelation) >= 1)) {
    stop("`autocorrelation` must contain numbers between -1 and 1.", call. = FALSE)
  }

  data <- dplyr::group_by(check_sced_data(data), Participant)

  results <- data |>
    dplyr::group_modify(~ dplyr::bind_rows(lapply(autocorrelation, function(value) {
      cbind(autocorrelation = value, gls_effect(.x$Score, .x$Condition, value))
    }))) |>
    dplyr::ungroup() |>
    # this package gives no p values for individual participants, on purpose
    dplyr::select(-p)

  if (invert) {
    results <- dplyr::mutate(results,
                             hedges_g = -hedges_g,
                             hedges_g_ci = -hedges_g_ci_lwr,
                             hedges_g_ci_lwr = -hedges_g_ci_upr,
                             hedges_g_ci_upr = hedges_g_ci,
                             hedges_g_ci = NULL)
  }

  list(results = results)
}

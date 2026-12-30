#' Check how each participant's results depend on autocorrelation
#'
#' Recalculates each participant's *p* value and Hedges' g under a range of assumed autocorrelations, and finds how strong autocorrelation would have to be for the difference between phases to no longer be significant.
#'
#' [sced_analysis()] assumes that measurements are independent. If they are positively autocorrelated, its intervals are too narrow. One participant's autocorrelation can rarely be estimated well enough to correct for it, so this function shows the results for several values instead. Compare the tipping points with [sced_autocorrelation()], and with what is plausible for your measure and the time between measurements.
#'
#' The phases are compared by generalized least squares, for a first order autoregressive process with the assumed autocorrelation. The *p* values and intervals are exact if scores are normally distributed and the assumed value is correct. At an autocorrelation of 0, the intervals are those of `sced_analysis()`, and the *p* values are those of a t test. Measurements are treated as evenly spaced, and trends are not modelled.
#'
#' **Use the *p* values and tipping points only to judge how robust each participant's result is.** Do not count how many participants are significant to judge whether scores changed overall. This is vote counting, and it is invalid. See the section on *p* values in [sced_analysis()].
#'
#' For a model that estimates autocorrelation along with trends and the variation between participants, see [sced_multilevel()].
#'
#' @inheritParams sced_analysis
#' @param autocorrelation Numeric vector of autocorrelations to assume, each between -1 and 1.
#' @param invert_effect_sizes If `TRUE`, positive effects mean that scores are lower in phase B.
#' @param alpha Two-sided significance level used for the tipping points.
#' @return A list with the following elements.
#' \describe{
#'   \item{results}{A tibble with one row per participant per assumed autocorrelation, and the columns `Participant`, `autocorrelation`, `p`, `hedges_g`, and its 95% confidence interval `hedges_g_ci_lwr` and `hedges_g_ci_upr`. Values are `NA` if scores do not vary within phases.}
#'   \item{tipping_points}{A tibble with one row per participant. `tipping_point` is the lowest autocorrelation from 0 to .95, in steps of .01, at which the difference is not significant. It is 0 if the difference is not significant even without autocorrelation, and `Inf` if it is significant at all of these values.}
#' }
#' @seealso `vignette("analytic-choices")` for the effect of autocorrelation on false positives.
#' @export
#' @examples
#' sensitivity <- sced_sensitivity(simulated_data)
#' sensitivity$tipping_points
#' sensitivity$results
sced_sensitivity <- function(data,
                             autocorrelation = c(0, 0.2, 0.4, 0.6),
                             invert_effect_sizes = FALSE,
                             alpha = 0.05) {

  if (!is.numeric(autocorrelation) || length(autocorrelation) == 0 ||
      anyNA(autocorrelation) || any(abs(autocorrelation) >= 1)) {
    stop("`autocorrelation` must contain numbers between -1 and 1.", call. = FALSE)
  }
  if (!is.numeric(alpha) || length(alpha) != 1 || is.na(alpha) || alpha <= 0 || alpha >= 1) {
    stop("`alpha` must be a single number between 0 and 1.", call. = FALSE)
  }

  data <- dplyr::group_by(check_sced_data(data), Participant)

  results <- data |>
    dplyr::group_modify(~ dplyr::bind_rows(lapply(autocorrelation, function(value) {
      cbind(autocorrelation = value, gls_effect(.x$Score, .x$Condition, value))
    }))) |>
    dplyr::ungroup()

  if (invert_effect_sizes) {
    results <- dplyr::mutate(results,
                             hedges_g = -hedges_g,
                             hedges_g_ci = -hedges_g_ci_lwr,
                             hedges_g_ci_lwr = -hedges_g_ci_upr,
                             hedges_g_ci_upr = hedges_g_ci,
                             hedges_g_ci = NULL)
  }

  tipping_points <- data |>
    dplyr::group_modify(~ data.frame(
      tipping_point = find_tipping_point(.x$Score, .x$Condition, alpha)
    )) |>
    dplyr::ungroup()

  list(results = results, tipping_points = tipping_points)
}


# Lowest autocorrelation at which the phases do not differ significantly
find_tipping_point <- function(score, condition, alpha) {
  for (value in seq(0, 0.95, by = 0.01)) {
    p <- gls_effect(score, condition, value)$p
    if (is.na(p)) {
      return(NA_real_)
    }
    if (p > alpha) {
      return(value)
    }
  }
  Inf
}

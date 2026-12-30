#' Compare consecutive phases in ABAB and similar designs
#'
#' Estimates how much each participant's scores changed at every change of phase. In an ABAB design, these are the changes
#' from A1 to B1, from B1 to A2, and from A2 to B2.
#'
#' Each phase is compared with the one before it, and positive values mean that scores went up, unless `improvement = "lower"`. If scores follow the
#' intervention, the signs should alternate: e.g., up when it starts, down when it is withdrawn, and up when it starts
#' again. If they do, it is less plausible that something else that happened at the same time caused the changes. If
#' scores do not return towards the baseline when the intervention is withdrawn, then either it did not cause the first
#' change, or its effect lasts. The data cannot tell you which.
#'
#' There are no *p* values, because the pattern across all changes is what matters, and not whether each is significant.
#' The intervals assume that measurements are independent, and are imprecise when phases are short. Look at them
#' together with [sced_plot()]. For the overall difference between conditions, use [sced_analysis()] for each
#' participant and [sced_multilevel()] across participants.
#'
#' @inheritParams sced_analysis
#' @param invert_effect_sizes Deprecated. Use `improvement = "lower"` instead of `TRUE`.
#' @param improvement Whether `"higher"` or `"lower"` scores are an improvement. With `"lower"`, positive values mean that
#' scores went down from one phase to the next. With `"higher"` or `NULL`, they mean that scores went up.
#' @return A tibble with one row per participant and change, and the following columns. The effect sizes are described in
#' [sced_analysis()].
#' \describe{
#'   \item{Participant}{Participant identifier.}
#'   \item{change}{The phases that are compared, e.g., "A1 to B1".}
#'   \item{n_before, n_after}{Number of data points in the two phases.}
#'   \item{median_difference}{Median score in the later phase minus median score in the earlier phase.}
#'   \item{ruscios_A}{Ruscio's A: the probability that a randomly selected data point in the later phase is higher than one in the earlier phase, with its 95% confidence interval.}
#'   \item{hedges_g}{Hedges' g for the difference between the two phases, with its 95% confidence interval. It is standardized by the variation within these two phases, so it can differ between changes of the same size.}
#' }
#' @seealso [sced_plot()] to plot the phases.
#' @export
#' @examples
#' set.seed(42)
#' abab <- simulate_data(participants = 3, timepoints_a = 8, timepoints_b = 8, design = "ABAB")
#' sced_plot(abab, time = "linear")
#'
#' round_df(sced_changes(abab), 2)
sced_changes <- function(data, invert_effect_sizes = FALSE, improvement = NULL) {

  invert <- lower_is_improvement(improvement, invert_effect_sizes)
  data <- check_sced_data(data)

  compare_phases <- function(x, participant) {
    phases <- unique(x$Phase)
    dplyr::bind_rows(lapply(seq_len(length(phases) - 1), function(i) {
      before <- x$Score[x$Phase == phases[i]]
      after <- x$Score[x$Phase == phases[i + 1]]
      if (invert) {
        before <- -before
        after <- -after
      }
      score <- c(before, after)
      # the helpers compare "B" with "A"
      condition <- rep(c("A", "B"), c(length(before), length(after)))

      dplyr::bind_cols(
        tibble::tibble(change = paste(phases[i], "to", phases[i + 1]),
                       n_before = length(before),
                       n_after = length(after),
                       median_difference = stats::median(after) - stats::median(before)),
        ruscios_A_analytic(score, condition),
        hedges_g_analytic(score, condition, participant = participant))
    }))
  }

  data |>
    dplyr::group_by(Participant) |>
    dplyr::group_modify(~ compare_phases(.x, .y$Participant)) |>
    dplyr::ungroup() |>
    dplyr::select(Participant, change, n_before, n_after, median_difference,
                  ruscios_A, ruscios_A_ci_lwr, ruscios_A_ci_upr,
                  hedges_g, hedges_g_ci_lwr, hedges_g_ci_upr)
}

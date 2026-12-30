#' Simulate SCED data
#'
#' Simulates normally distributed scores with a standard deviation of 1 within each phase, and a mean that is `cohens_d` higher in condition B than in condition A.
#'
#' All effects are in units of the standard deviation of one participant's scores within a phase. To use the simulated data to plan a study, see [sced_power()].
#'
#' @param participants Number of participants.
#' @param timepoints_a Number of timepoints in each phase A. Either one number, or one per participant, e.g., for the staggered starts of a multiple baseline design.
#' @param timepoints_b Number of timepoints in each phase B. Either one number, or one per participant.
#' @param cohens_d The true effect size, i.e., the mean across participants if `sd_effect` is not 0. The default of 1.5 corresponds to a Ruscio's A of about .86.
#' @param autocorrelation Correlation between the errors of adjacent timepoints (first order autoregressive), between -1 and 1. The default of 0 means that timepoints are independent.
#' @param design The order of the phases, starting with A and alternating, e.g., `"AB"`, `"ABA"`, or `"ABAB"`. The effect is the same in every phase B, and wears off at once.
#' @param trend Change per timepoint that happens regardless of the intervention, such as natural recovery. The same for all participants.
#' @param sd_baseline Standard deviation of the baseline level between participants. The default of 0 means that all have the same level.
#' @param sd_effect Standard deviation of the true effect between participants. The default of 0 means that all have the same effect.
#' @param buildup Number of timepoints until the effect reaches its full size, `cohens_d`, growing in equal steps from the start of each phase B. The default of 1 means that it does so at once.
#' @return A tibble with the columns `Timepoint`, `Score`, `Participant`, and `Condition`, in the format required by [sced_analysis()] and [sced_plot()].
#' @export
#' @examples
#' set.seed(42)
#' simulate_data(participants = 2, timepoints_a = 5, timepoints_b = 5, cohens_d = 1.5)
#'
#' # the intervention is withdrawn and reintroduced
#' sced_plot(simulate_data(participants = 2, timepoints_a = 5, timepoints_b = 5, design = "ABAB"))
#'
#' # a multiple baseline study, in which everyone also slowly recovers
#' sced_plot(simulate_data(participants = 3, timepoints_a = c(5, 8, 11), timepoints_b = c(15, 12, 9),
#'                         trend = 0.05, sd_baseline = 1, sd_effect = 0.5))
simulate_data <- function(participants = 10, timepoints_a = 15, timepoints_b = 15, cohens_d = 1.5,
                          autocorrelation = 0, design = "AB", trend = 0, sd_baseline = 0, sd_effect = 0,
                          buildup = 1) {

  if (abs(autocorrelation) >= 1) {
    stop("`autocorrelation` must be between -1 and 1.", call. = FALSE)
  }

  if (!is.character(design) || length(design) != 1 || !grepl("^(AB)+A?$", design)) {
    stop("`design` must start with A and alternate between A and B, e.g., \"ABAB\".", call. = FALSE)
  }

  if (!all(c(length(timepoints_a), length(timepoints_b)) %in% c(1, participants))) {
    stop("`timepoints_a` and `timepoints_b` must each be one number, or one per participant.", call. = FALSE)
  }
  if (sd_baseline < 0 || sd_effect < 0) {
    stop("`sd_baseline` and `sd_effect` cannot be negative.", call. = FALSE)
  }

  if (!is.numeric(buildup) || length(buildup) != 1 || is.na(buildup) || buildup < 1) {
    stop("`buildup` must be a single number of timepoints, and at least 1.", call. = FALSE)
  }

  phases <- strsplit(design, "")[[1]]
  timepoints_a <- rep_len(timepoints_a, participants)
  timepoints_b <- rep_len(timepoints_b, participants)

  simulate_one <- function(participant) {
    condition <- rep(phases, times = ifelse(phases == "A", timepoints_a[participant], timepoints_b[participant]))
    timepoints <- length(condition)
    errors <- stats::rnorm(timepoints)
    # scale the innovations so that the variance is 1 whatever the autocorrelation is
    innovations <- errors * c(1, rep(sqrt(1 - autocorrelation^2), timepoints - 1))
    errors <- as.numeric(stats::filter(innovations, autocorrelation, method = "recursive"))

    # drawn only if needed, so that the same seed gives the same data as in earlier versions
    level <- if (sd_baseline > 0) stats::rnorm(1, 0, sd_baseline) else 0
    effect <- if (sd_effect > 0) stats::rnorm(1, cohens_d, sd_effect) else cohens_d

    # proportion of the full effect at each timepoint
    in_b <- condition == "B"
    size <- in_b * pmin(sequence(rle(condition)$lengths) / buildup, 1)

    tibble::tibble(Timepoint = seq_len(timepoints),
                   Score = round(errors + level + trend * Timepoint + effect * size, 2),
                   Participant = participant,
                   Condition = condition)
  }

  dplyr::bind_rows(lapply(seq_len(participants), simulate_one))
}

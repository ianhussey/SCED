#' Simulate SCED data
#'
#' Simulates normally distributed scores with a standard deviation of 1 within each phase, and a mean that is `cohens_d` higher in condition B than in condition A.
#'
#' @param participants Number of participants.
#' @param timepoints_a Number of timepoints in each phase A.
#' @param timepoints_b Number of timepoints in each phase B.
#' @param cohens_d The true effect size, which is the same for all participants. The default of 1.5 corresponds to a Ruscio's A of about .86.
#' @param autocorrelation Correlation between the errors of adjacent timepoints (first order autoregressive), between -1 and 1. The default of 0 means that timepoints are independent.
#' @param design The order of the phases, starting with A and alternating, e.g., `"AB"`, `"ABA"`, or `"ABAB"`. The effect is the same in every phase B, and wears off at once.
#' @return A tibble with the columns `Timepoint`, `Score`, `Participant`, and `Condition`, in the format required by [sced_analysis()] and [sced_plot()].
#' @export
#' @examples
#' set.seed(42)
#' simulate_data(participants = 2, timepoints_a = 5, timepoints_b = 5, cohens_d = 1.5)
#'
#' # the intervention is withdrawn and reintroduced
#' sced_plot(simulate_data(participants = 2, timepoints_a = 5, timepoints_b = 5, design = "ABAB"))
simulate_data <- function(participants = 10, timepoints_a = 15, timepoints_b = 15, cohens_d = 1.5,
                          autocorrelation = 0, design = "AB") {

  if (abs(autocorrelation) >= 1) {
    stop("`autocorrelation` must be between -1 and 1.", call. = FALSE)
  }

  if (!is.character(design) || length(design) != 1 || !grepl("^(AB)+A?$", design)) {
    stop("`design` must start with A and alternate between A and B, e.g., \"ABAB\".", call. = FALSE)
  }

  phases <- strsplit(design, "")[[1]]
  condition <- rep(phases, times = ifelse(phases == "A", timepoints_a, timepoints_b))
  timepoints <- length(condition)

  simulate_one <- function(participant) {
    errors <- stats::rnorm(timepoints)
    # scale the innovations so that the variance is 1 whatever the autocorrelation is
    innovations <- errors * c(1, rep(sqrt(1 - autocorrelation^2), timepoints - 1))
    errors <- as.numeric(stats::filter(innovations, autocorrelation, method = "recursive"))

    tibble::tibble(Timepoint = seq_len(timepoints),
                   Score = round(errors + cohens_d * (condition == "B"), 2),
                   Participant = participant,
                   Condition = condition)
  }

  dplyr::bind_rows(lapply(seq_len(participants), simulate_one))
}

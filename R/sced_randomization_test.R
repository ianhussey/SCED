#' Randomization test for multiple baseline designs
#'
#' Tests for an effect of the intervention in a multiple baseline study in which **participants were randomly assigned
#' to the timepoints at which phase B started**. It compares the observed change between phases with the changes that
#' would have been found if participants had been assigned to those starts differently (Wampold & Worsham, 1986).
#'
#' If the intervention does nothing, each participant's scores would have been the same whenever they had started. The
#' test can therefore move the start of phase B within each participant's data to every start that was used in the study,
#' and see whether the actual assignment produces an unusually large change. Trends, natural recovery, and
#' autocorrelation affect every assignment, so they do not produce false positives. No model of them is needed.
#'
#' **The test is only valid if participants were randomly assigned to starts.** It is not valid if, e.g., each participant
#' started once their baseline looked stable, or once a therapist became available. It cannot be used if all participants
#' started at the same timepoint. It does not rule out other reactions to starting an intervention, such as expectations.
#'
#' It compares phase means, so it has little power if the effect builds up gradually. See
#' [From SCED to multilevel modeling](https://ianhussey.github.io/sced/articles/multilevel-models.html#effects-that-build-up).
#'
#' It is only for designs in which each participant changes once from phase A to phase B, and not for, e.g., ABAB.
#'
#' With few participants there are few possible assignments, which limits how small *p* can be. With different starts for
#' everyone, there are 6 for 3 participants, 24 for 4, and 120 for 5.
#'
#' @inheritParams sced_analysis
#' @param alternative The direction of the effect that is tested: `"two.sided"`, `"greater"` if scores should be higher
#' in phase B, or `"less"` if they should be lower. Choose this before looking at the data.
#' @param max_assignments If there are more possible assignments than this, a random sample of this many is used instead.
#' @param seed Seed for that sample. Your session's random number generator is left as it was. Use `NULL` to use the
#' session's generator.
#'
#' @return A data frame with one row and the following columns.
#' \describe{
#'   \item{k}{Number of participants.}
#'   \item{starts}{Number of different timepoints at which phase B started.}
#'   \item{mean_difference}{Mean across participants of the difference in mean scores between phases, in the units of `Score`.}
#'   \item{expected_difference}{Mean of the same quantity across all assignments. A value far from 0 shows that scores changed over time whenever phase B started. Part of it can be due to the intervention, so the difference between the two columns is not an estimate of the effect. Use [sced_multilevel()] for that.}
#'   \item{assignments}{Number of assignments that the *p* value is based on.}
#'   \item{exact}{`TRUE` if these were all the possible assignments.}
#'   \item{p}{The *p* value: the proportion of assignments that are at least as extreme as the actual one. For the two-sided test, this is judged by distance from `expected_difference`.}
#'   \item{smallest_p}{The smallest *p* value that these data could have produced under any assignment.}
#' }
#' @seealso [sced_assign_starts()] to randomly assign participants to starts, [sced_power()] to plan the study, and
#' [sced_multilevel()] to estimate the size of the effect.
#' @references
#' Wampold, B. E., & Worsham, N. L. (1986). Randomization tests for multiple-baseline designs. *Behavioral Assessment, 8*(2), 135-143.
#' @export
#' @examples
#' # if the participants had been randomly assigned to their starts
#' sced_randomization_test(simulated_data)
sced_randomization_test <- function(data, alternative = c("two.sided", "greater", "less"), max_assignments = 10000,
                                    seed = 1) {

  alternative <- match.arg(alternative)
  if (!is.numeric(max_assignments) || length(max_assignments) != 1 || is.na(max_assignments) || max_assignments < 1) {
    stop("`max_assignments` must be a single positive number.", call. = FALSE)
  }

  data <- check_sced_data(data)
  cases <- unname(split(data, data$Participant, drop = TRUE))
  k <- length(cases)
  starts <- vapply(cases, function(x) min(x$Timepoint[x$Condition == "B"]), numeric(1))

  if (any(vapply(cases, function(x) max(x$Timepoint[x$Condition == "A"]) >= min(x$Timepoint[x$Condition == "B"]),
                 logical(1)))) {
    stop("The randomization test is only for designs with one change from phase A to phase B, and not, e.g., for ABAB.", call. = FALSE)
  }
  unique_starts <- sort(unique(starts))
  if (length(unique_starts) < 2) {
    stop("The randomization test needs participants to start phase B at different timepoints.", call. = FALSE)
  }

  # each participant's difference (rows) if they had started at each participant's start (columns)
  differences <- t(vapply(cases, function(x) {
    vapply(starts, function(start) {
      mean(x$Score[x$Timepoint >= start]) - mean(x$Score[x$Timepoint < start])
    }, numeric(1))
  }, numeric(k)))
  if (anyNA(differences)) {
    stop("Every participant needs data both before and after every timepoint at which someone started phase B.",
         call. = FALSE)
  }

  exact <- factorial(k) <= max_assignments
  assignments <- if (exact) {
    permutations(k)
  } else {
    # the actual assignment counts as one of the sample, so p is never 0
    with_local_seed(seed, rbind(seq_len(k), t(replicate(max_assignments - 1, sample.int(k)))))
  }
  statistics <- rowMeans(matrix(differences[cbind(rep(seq_len(k), each = nrow(assignments)), c(assignments))],
                                ncol = k))

  observed <- mean(diag(differences))
  expected <- mean(statistics)
  extremity <- switch(alternative,
                      two.sided = function(x) abs(x - expected),
                      greater = identity,
                      less = function(x) -x)
  tolerance <- 1e-9 * max(1, abs(statistics))

  data.frame(k = k,
             starts = length(unique_starts),
             mean_difference = observed,
             expected_difference = expected,
             assignments = nrow(assignments),
             exact = exact,
             p = mean(extremity(statistics) >= extremity(observed) - tolerance),
             smallest_p = mean(extremity(statistics) >= max(extremity(statistics)) - tolerance))
}


# All orders of 1 to n, one per row
permutations <- function(n) {
  if (n == 1) {
    return(matrix(1L))
  }
  shorter <- permutations(n - 1)
  do.call(rbind, lapply(seq_len(n), function(first) {
    cbind(first, shorter + (shorter >= first), deparse.level = 0)
  }))
}

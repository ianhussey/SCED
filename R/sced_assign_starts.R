#' Randomly assign participants to starts of the intervention
#'
#' For multiple baseline studies. Decides at random which participant starts phase B at which timepoint. Do this before
#' the study begins, and keep to it. Random assignment is what makes [sced_randomization_test()] valid, and a stronger
#' design than starting each participant when their baseline looks stable.
#'
#' If there are fewer starts than participants, several participants share a start, and each start is used equally often,
#' or as close to that as possible. The more different starts there are, the more ways there are to assign participants,
#' and the smaller the *p* values that the randomization test can produce. There is a warning if it could not reach .05.
#'
#' @param participants Names or numbers of the participants, or how many there are.
#' @param starts The timepoints at which phase B can start, i.e., the first timepoint of phase B. Choose them so that there are
#' enough timepoints before the first start and after the last.
#' @param seed Seed for the random assignment, so that you can show later how it was made. If `NULL`, one is chosen at
#' random. Either way it is returned, so report it. Do not try several seeds until you like the result.
#' @return A data frame with one row per participant, and the columns `Participant`, `start` (the first timepoint of
#' phase B), and `seed`.
#' @seealso [sced_randomization_test()] to analyse the data, and [sced_power()] to check whether the design has enough
#' participants and timepoints.
#' @export
#' @examples
#' sced_assign_starts(participants = c("P01", "P02", "P03", "P04", "P05"),
#'                    starts = c(6, 8, 10, 12, 14), seed = 20)
sced_assign_starts <- function(participants, starts, seed = NULL) {

  if (is.numeric(participants) && length(participants) == 1) {
    participants <- seq_len(participants)
  }
  k <- length(participants)
  if (k < 2 || anyNA(participants) || anyDuplicated(participants)) {
    stop("`participants` must be the names of at least two different participants, or how many there are.", call. = FALSE)
  }
  if (!is.numeric(starts) || anyNA(starts) || anyDuplicated(starts) || length(starts) < 2) {
    stop("`starts` must contain at least two different timepoints.", call. = FALSE)
  }
  if (length(starts) > k) {
    stop("There are more starts than participants. Choose at most ", k, " starts.", call. = FALSE)
  }
  if (any(starts <= 1)) {
    warning("A participant who starts phase B at the first timepoint has no baseline.", call. = FALSE)
  }

  if (is.null(seed)) {
    seed <- sample.int(1e6, 1)
  }
  assigned <- with_local_seed(seed, {
    # if starts cannot be used equally often, which are used more often is also random
    places <- c(rep(starts, k %/% length(starts)), starts[sample.int(length(starts), k %% length(starts))])
    places[sample.int(k)]
  })

  # number of different ways to assign these starts
  assignments <- exp(lfactorial(k) - sum(lfactorial(table(assigned))))
  if (assignments < 20) {
    warning("There are only ", round(assignments), " ways to assign these participants to these starts, so the ",
            "randomization test cannot give a p value below ", format_number(1 / assignments), ". ",
            "Use more participants, or more different starts.", call. = FALSE)
  }

  data.frame(Participant = participants, start = assigned, seed = seed)
}

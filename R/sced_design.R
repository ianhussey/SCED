#' Describe the design as it was carried out
#'
#' Counts the scores in each participant's phases, and lists when each participant started the intervention. Reporting
#' guidelines ask for the sequence that each participant completed, and for the number of measurements in each phase.
#'
#' @section What reviewers look for:
#' The What Works Clearinghouse (2022) gives its highest rating to a multiple baseline study only if at least three
#' participants (or other units) started the intervention at different times, with at least 6 scores in each first
#' baseline and at least 5 in each later phase. Such numbers are conventions, and Kratochwill et al. (2026) ask authors to
#' give their reasons for the length of each phase instead. `summary` has the numbers to compare. The Clearinghouse has
#' further criteria that cannot be checked from these data, and this function does not rate the study. Do not leave
#' participants out because their phases are short after you have seen the results.
#' [Guidelines and best practice](https://ianhussey.github.io/sced/articles/guidelines.html) lists what else to
#' report.
#'
#' `Timepoint` counts measurements, so report the calendar time between them, and between participants' starts, yourself.
#'
#' @param data A data frame with the columns `Participant`, `Timepoint`, `Score`, and `Condition`, as in
#' [simulated_data]. Rows with a missing `Score` count as timepoints without a score.
#' @return A list with the following elements.
#' \describe{
#'   \item{phases}{Data frame with one row per phase of each participant: `Phase` (e.g., A1), its `first` and `last` timepoint with a score, the number of `scores`, and the number of timepoints `without_score`. The latter are whole numbers of `Timepoint` that have no score between the start of the phase and the start of the next phase. If you numbered timepoints in another way, e.g., by day, they are not necessarily missing. `NA` if timepoints are not whole numbers, and for a follow-up (`"FU"`). The time between phase B and a follow-up does not count.}
#'   \item{starts}{Data frame with one row per participant, in the order of their starts: the timepoint at which phase B first `start`s, the number of `baseline_scores` before it, and the `lag` in timepoints since the previous different start.}
#'   \item{summary}{Data frame with one row: the number of `participants` and `scores`, the number of `different_starts`, the fewest scores in any first baseline (`shortest_baseline`) and in any later phase (`shortest_later_phase`), `without_score`, in total, and the number of `participants_with_followup`. `scores` includes the follow-up, and `shortest_later_phase` does not.}
#' }
#' @references
#' Kratochwill, T. R., Ferron, J. M., & Levin, J. R. (2026). *Journal of School Psychology, 115*, 101528.
#' \doi{10.1016/j.jsp.2025.101528}
#'
#' What Works Clearinghouse. (2022). *What Works Clearinghouse procedures and standards handbook, version 5.0*. U.S.
#' Department of Education, Institute of Education Sciences.
#' @seealso [sced_plot()] to plot the design and the scores.
#' @export
#' @examples
#' design <- sced_design(simulated_data)
#' design$phases
#' design$starts
#' design$summary
sced_design <- function(data) {

  data <- suppressMessages(check_sced_data(data, followup = TRUE))
  whole <- all(data$Timepoint == round(data$Timepoint))

  phases <- data |>
    dplyr::group_by(Participant, Phase, Condition) |>
    dplyr::summarize(first = min(Timepoint), last = max(Timepoint), scores = dplyr::n(),
                     measured = dplyr::n_distinct(Timepoint), .groups = "drop") |>
    dplyr::arrange(Participant, first) |>
    dplyr::group_by(Participant) |>
    dplyr::mutate(next_phase = ifelse(dplyr::lead(Condition, default = "FU") == "FU", last + 1, dplyr::lead(first)),
                  without_score = as.integer(if (whole) next_phase - first - measured else NA),
                  # a follow-up starts when it was planned to, so the time until then and within it is not missing
                  without_score = ifelse(Condition == "FU", NA, without_score)) |>
    dplyr::ungroup() |>
    dplyr::select(-measured, -next_phase) |>
    as.data.frame()

  first_b <- phases[phases$Phase == "B1", ]
  first_a <- phases[phases$Phase == "A1", ]
  starts <- data.frame(Participant = first_b$Participant, start = first_b$first,
                       baseline_scores = first_a$scores[match(first_b$Participant, first_a$Participant)])
  starts <- starts[order(starts$start), ]
  different <- unique(starts$start)
  starts$lag <- c(NA, diff(different))[match(starts$start, different)]
  rownames(starts) <- NULL

  list(phases = phases, starts = starts,
       summary = data.frame(participants = nrow(starts), scores = sum(phases$scores),
                            different_starts = length(different),
                            shortest_baseline = min(first_a$scores),
                            shortest_later_phase = min(phases$scores[!phases$Phase %in% c("A1", "FU")]),
                            without_score = sum(phases$without_score[phases$Phase != "FU"]),
                            participants_with_followup = sum(phases$Phase == "FU")))
}

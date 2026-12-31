#' Check each participant's baseline for a trend
#'
#' If scores were already improving before the intervention started, a difference between the phases is hard to interpret.
#' This checks each participant's first phase A with the method of the What Works Clearinghouse (2022).
#'
#' The last three scores of the first phase A are compared with all the earlier ones. `nap` is the nonoverlap of all pairs
#' (Parker & Vannest, 2009): the proportion of these pairs in which the later score is higher, with ties counting as half.
#' There is a trend if it is above .85 (`"increasing"`) or below .15 (`"decreasing"`). The Clearinghouse looks only for a
#' trend in the direction of improvement, so ignore those in the other direction.
#'
#' **The Clearinghouse does not leave out participants because of this.** If any baseline in a multiple baseline study has a
#' trend towards improvement, the study cannot get the highest rating, unless enough other participants remain that meet
#' all of its criteria. [sced_multilevel()] therefore keeps everyone unless you ask for something else.
#'
#' @section How good is this check?:
#' **It is a rough guide.** In simulations of baselines without any trend, it wrongly found one in the direction of
#' improvement in 27% of baselines with 4 scores, 10% of those with 6, and 6% of those with 10. When scores improved by 1
#' standard deviation over 10 timepoints, it found that in only 17% of baselines with 10 scores. Autocorrelation makes
#' false alarms more common. No other check was much better: baselines this short contain little information about trends.
#' So no flag does not mean that there was no trend, and a flag does not mean that there was one. See
#' `vignette("analytic-choices")`.
#'
#' @section Leaving participants out:
#' If you want to leave out participants with a baseline trend, use the argument `exclude_baseline_trend` of
#' [sced_multilevel()]. **Decide this before you see the data, and preregister it.** Choosing after you have seen the results
#' makes false positives more likely. Report the results with everyone too.
#'
#' @param data A data frame with the columns `Participant`, `Timepoint`, `Score`, and `Condition`, as in
#' [simulated_data].
#' @return A data frame with one row per participant: the number of `scores` in their first phase A, the `nap`, and the
#' `trend`, which is `"increasing"`, `"decreasing"`, or `"none"`. The last two are `NA` if there are fewer than four scores,
#' as nothing can then be compared. The exception is three identical scores, which the Clearinghouse accepts as having no
#' trend.
#' @references
#' Parker, R. I., & Vannest, K. (2009). An improved effect size for single-case research: Nonoverlap of all pairs.
#' *Behavior Therapy, 40*(4), 357-367. \doi{10.1016/j.beth.2008.10.006}
#'
#' What Works Clearinghouse. (2022). *What Works Clearinghouse procedures and standards handbook, version 5.0*. U.S.
#' Department of Education, Institute of Education Sciences.
#' @seealso [sced_analysis()] for the slope of each baseline, and [sced_plot()] to look at it.
#' @export
#' @examples
#' sced_baseline_trend(simulated_data)
sced_baseline_trend <- function(data) {
  baseline_trends(suppressMessages(check_sced_data(data)))
}


# The same, for data from check_sced_data()
baseline_trends <- function(data) {
  baseline <- data[data$Phase == "A1", ]
  # by row, so that names of any type stay as they are
  participants <- unique(data$Participant)
  scores <- lapply(participants, function(x) baseline$Score[baseline$Participant == x])
  nap <- vapply(scores, baseline_nap, numeric(1))
  data.frame(Participant = participants, scores = lengths(scores), nap = nap, trend = classify_trend(nap))
}


# Nonoverlap of the last three scores with all earlier ones, or NA if there is nothing to compare
baseline_nap <- function(score) {
  n <- length(score)
  if (n == 3 && length(unique(score)) == 1) return(0.5)
  if (n < 4) return(NA_real_)
  difference <- outer(score[(n - 2):n], score[seq_len(n - 3)], "-")
  mean((difference > 0) + (difference == 0) / 2)
}


# The tolerance is for rounding errors: exactly .85 is not a trend
classify_trend <- function(nap) {
  ifelse(nap > .85 + 1e-9, "increasing", ifelse(nap < .15 - 1e-9, "decreasing", "none"))
}


# Warn if the direction to leave out is not that of improvement
check_trend_direction <- function(exclude, improvement) {
  if (exclude != "none" && !is.null(improvement) &&
      exclude != c(higher = "increasing", lower = "decreasing")[[improvement]]) {
    warning("`exclude_baseline_trend = \"", exclude, "\"` leaves out participants whose baseline was getting worse, as ",
            improvement, " scores are an improvement. The What Works Clearinghouse only considers trends towards improvement.",
            call. = FALSE)
  }
}


# Say which participants could not be checked, although trends are to be left out
message_unchecked <- function(participants) {
  if (length(participants) > 0) {
    message("Participant(s) with too few baseline scores to check for a trend were kept: ",
            paste(participants, collapse = ", "), ".")
  }
}


# Participants that a result of sced_multilevel() left out, as text. `model` is not a list if there is no model.
left_out <- function(model) {
  if (is.list(model)) as.character(model$baseline_trend$Participant[model$baseline_trend$excluded]) else character()
}


# The same, for the caption of a plot, or NULL if there are none
describe_left_out <- function(model) {
  names <- left_out(model)
  if (length(names) > 0) paste0("\nNot in the model, because of a baseline trend: ", paste(names, collapse = ", "))
}

#' Simulated A-B SCED data
#'
#' Data simulated with a true Cohen's d of 1.5 for all participants.
#'
#' @format A tibble with 180 rows and 4 columns. There are 6 participants with 30 timepoints each, who differ in when phase B starts.
#' \describe{
#'   \item{Timepoint}{Integer order of the measurements within each participant.}
#'   \item{Score}{The dependent variable.}
#'   \item{Participant}{Participant identifier.}
#'   \item{Condition}{"A" before the intervention and "B" after it.}
#' }
#' @source Simulated in R.
"simulated_data"

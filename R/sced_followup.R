#' Estimate changes at follow-up
#'
#' If participants were measured again some time after phase B, label these scores `"FU"` in `Condition`. This function
#' estimates how much the average participant's scores at follow-up differed from their scores in phase A, and from their
#' scores in phase B. The first is about whether they were still changed, and the second about whether they kept, lost, or
#' added to the change.
#'
#' Each comparison is a multilevel model of the scores in the two phases, fitted by [sced_multilevel()] with
#' `time = "none"`. If there were several phases of each condition, as in an ABAB design, phase A is all of them together,
#' and phase B is only the last one. Participants without a follow-up are left out, with a message.
#'
#' Published studies differ in how they analyse a follow-up, and reporting guidelines ask only that it is reported. Some
#' estimate all phases in one model, with phase A as the reference (e.g., Videler et al., 2018), and others compare each
#' phase with the one before (e.g., Shin et al., 2024). The two comparisons here answer both questions. They are separate from the
#' main analysis so that adding a follow-up does not change its results.
#'
#' @section What the follow-up can show:
#' **These changes are not adjusted for time.** Everyone's follow-up comes after everyone's other phases, or
#' nearly so, so natural recovery, or anything else that happened in the meantime, is counted as part of the change.
#' An adjustment would have to assume that the change over time during the study continued in a straight line until the
#' follow-up, which the data cannot check. The staggered starts of a multiple baseline design do not help here as they do for the change from phase A to phase B. Do not
#' compare these changes with those of [sced_multilevel()] if you adjusted the latter for time.
#'
#' **"No significant change" from phase B to follow-up does not show that the effect was maintained.** Look at whether the
#' interval includes losses that would matter. If the effect built up gradually, the mean of phase B is less than the
#' change by its end, so scores can be better than that mean at follow-up although some of the change was lost. Look at
#' [sced_plot()] too.
#'
#' If participants without a follow-up did worse than the others, the results are too optimistic. Report how many there
#' were, and why.
#'
#' A single score per participant at follow-up is enough for the model, because it assumes that scores vary as much there
#' as in the other phases. Several scores give more precise estimates.
#'
#' @inheritParams sced_multilevel
#' @param data A data frame as for [sced_multilevel()], in which the `Condition` of scores from the follow-up is `"FU"`. They
#' must come after all of a participant's other scores. Use the same units of `Timepoint` as in the other phases: e.g., if
#' timepoints are weeks and phase B ended in week 20, a follow-up three months later is at timepoint 33.
#' @param improvement Whether `"higher"` or `"lower"` scores are an improvement. With `"lower"`, positive changes mean that
#' scores were lower at follow-up, so positive changes are always improvements. With `"higher"` or `NULL`, they mean that
#' scores were higher at follow-up. This does not affect the means in `participants`.
#' @return A list with the following elements.
#' \describe{
#'   \item{effect}{Data frame with one row per `comparison`, `"A to FU"` and `"B to FU"`, and the same columns as the `effect` of [sced_multilevel()].}
#'   \item{participants}{Data frame with one row per participant: the number of scores at follow-up (`n_FU`), and the means of their scores in phase A, in the last phase B, and at follow-up.}
#'   \item{models}{The results of [sced_multilevel()] for the two comparisons, in the same order. In these, the follow-up is called condition B, and the phase that it is compared with condition A.}
#'   \item{report}{Text for your article, as a character vector with the elements `method` and `results`. Edit it before you use it.}
#' }
#' @seealso [sced_multilevel()] for the main analysis of the change from phase A to phase B, which does not use the
#' follow-up, and [sced_plot()], which draws it.
#' @references
#' Shin, M., Hart, S. L., & Simmons, M. (2024). Meta-analysis of single-case design research: Application of multilevel
#' modeling. *School Psychology, 39*(6), 625-635. \doi{10.1037/spq0000637}
#'
#' Videler, A. C., van Alphen, S. P. J., van Royen, R. J. J., van der Feltz-Cornelis, C. M., Rossi, G., & Arntz, A. (2018).
#' Schema therapy for personality disorders in older adults: A multiple-baseline study. *Aging & Mental Health, 22*(6),
#' 738-747. \doi{10.1080/13607863.2017.1318260}
#' @export
#' @examples
#' # add three scores for each participant, 10 to 12 timepoints after the end of phase B
#' end <- max(simulated_data$Timepoint)
#' set.seed(1)
#' followup <- data.frame(Participant = rep(unique(simulated_data$Participant), each = 3),
#'                        Timepoint = end + 10:12,
#'                        Score = rnorm(18, mean = 1),
#'                        Condition = "FU")
#' columns <- names(followup)
#' with_followup <- rbind(as.data.frame(simulated_data)[columns], followup)
#'
#' followup <- sced_followup(with_followup)
#' followup$effect
#' followup$participants
#' cat(followup$report, sep = "\n\n")
#'
#' sced_plot(with_followup, time = "calendar")
sced_followup <- function(data, autocorrelation = TRUE, improvement = NULL) {

  lower_is_improvement(improvement)
  data <- as.data.frame(check_sced_data(data, followup = TRUE))
  if (!any(data$Condition == "FU")) {
    stop("There is no follow-up in `data`. Use \"FU\" as the `Condition` of these scores.", call. = FALSE)
  }

  all_participants <- unique(data$Participant)
  followed <- unique(data$Participant[data$Condition == "FU"])
  left_out <- setdiff(all_participants, followed)
  if (length(followed) < 3) {
    stop("At least three participants with a follow-up are needed.", call. = FALSE)
  }
  if (length(left_out) > 0) {
    message("Participant(s) without a follow-up were left out: ", paste(left_out, collapse = ", "), ".")
  }
  data <- data[data$Participant %in% followed, ]
  last_b <- tapply(data$Phase[data$Condition == "B"], as.character(data$Participant[data$Condition == "B"]),
                   function(x) x[length(x)])
  in_last_b <- data$Phase == last_b[as.character(data$Participant)]

  # sced_multilevel() compares "B" with "A"
  compare <- function(before) {
    pair <- data[before | data$Condition == "FU", c("Participant", "Timepoint", "Score", "Condition")]
    pair$Condition <- ifelse(pair$Condition == "FU", "B", "A")
    sced_multilevel(pair, time = "none", autocorrelation = autocorrelation, improvement = improvement)
  }
  models <- list(`A to FU` = compare(data$Condition == "A"), `B to FU` = compare(in_last_b))
  effect <- cbind(comparison = names(models), do.call(rbind, lapply(models, function(x) x$effect)))
  rownames(effect) <- NULL

  phase_mean <- function(rows) as.vector(tapply(data$Score[rows], factor(data$Participant[rows], followed), mean))
  in_followup <- data$Condition == "FU"
  participants <- data.frame(Participant = followed,
                             n_FU = as.vector(table(factor(data$Participant[in_followup], followed))),
                             mean_A = phase_mean(data$Condition == "A"), mean_B = phase_mean(in_last_b),
                             mean_FU = phase_mean(in_followup))

  list(effect = effect, participants = participants, models = models,
       report = report_followup(effect, participants, length(all_participants), improvement, autocorrelation))
}


# Text for a method and a results section. `n` is the number of participants, including those without a follow-up.
report_followup <- function(effect, participants, n, improvement, autocorrelation) {
  digits <- report_decimals(min(effect$se))
  change <- function(row) {
    x <- effect[row, ]
    paste0(format_number(x$estimate, digits), " points, 95% CI [", format_number(x$ci_lwr, digits), ", ",
           format_number(x$ci_upr, digits), "], t(", format_number(x$df, 1), ") = ", format_number(x$estimate / x$se), ", p ",
           format_pval_better(x$p))
  }
  method <- paste0(
    "Scores at follow-up were compared with those in phase A, and with those in the last phase B, in two further multilevel ",
    "models. These allowed participants to differ in their level and in their change", if (autocorrelation) {
      ", and errors to be autocorrelated (first order autoregressive)"
    }, ". Standard errors and degrees of freedom used the method of Kenward and Roger (1997). ",
    "Changes to follow-up were not adjusted for changes over time, so other changes since then may contribute to them. ",
    "[Say when the follow-up took place, and whether you planned these comparisons in advance.]")
  results <- paste0(
    nrow(participants), " of ", n, " participants had a follow-up, with ", sum(participants$n_FU), " scores in total. ",
    if (nrow(participants) < n) "[Say why the others had none.] ",
    "The mean change from phase A to follow-up was ", change(1), ". The mean change from phase B to follow-up was ",
    change(2), ". Positive changes mean ",
    if (is.null(improvement)) "higher scores" else paste0(improvement, " scores"), " at follow-up",
    if (!is.null(improvement)) ", which are an improvement", ".")
  c(method = method, results = results)
}

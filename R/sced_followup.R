#' Estimate the change from baseline to follow-up
#'
#' If participants were measured again some time after phase B, label these scores `"FU"` in `Condition`. This function
#' estimates how much the average participant's scores at follow-up differed from their scores in phase A, the baseline,
#' i.e., whether they were still changed.
#'
#' One multilevel model is fitted to the scores of all phases. Each participant has their own baseline level, and their own
#' changes to phase B and to follow-up. The method is otherwise that of [sced_multilevel()]. The change to phase B is in the
#' model, but is not reported here: use [sced_multilevel()] for it, which leaves out the follow-up so that it does not change
#' the main result. Participants without a follow-up are left out, with a message.
#'
#' @section There is no agreed way to analyse a follow-up:
#' Kratochwill et al. (2026) recommend that follow-up assessments and their number of participants are reported, but do not
#' say how to analyse them. We know of no guideline for single case designs that does. This function compares the follow-up with the baseline, in one model
#' of all phases, as Videler et al. (2018) did. Others also compare each phase with the one before it (e.g., Shin et al.,
#' 2024). Say in your article how you analysed the follow-up, and that you planned it, if you did.
#' [Guidelines and best practice](https://ianhussey.github.io/sced/articles/guidelines.html) has more on reporting.
#'
#' @section Changes over time:
#' By default, **the change is not adjusted for time**, so natural recovery, or anything else that happened since the
#' baseline, is counted as part of it. The staggered starts of a multiple baseline design do not solve this as they do for
#' the change to phase B, because everyone's follow-up comes last. There are no participants who are still in phase A or B at that
#' time to compare with.
#'
#' `time = "linear"` adjusts for a straight trend over `Timepoint`, shared by all participants. **This assumes that the
#' trend during the study continued in a straight line until the follow-up**, which the data cannot check. The longer the
#' gap, the more the result depends on this, and the less precise it is. Scores that level off, as in natural recovery that is complete
#' before the follow-up, are adjusted too much. So are scores if the effect builds up gradually during phase B, because part of the effect is
#' then mistaken for the trend.
#'
#' In simulations with 8 participants and a true change of 0.5 SD, without a trend, both options estimated 0.50, but the intervals with `"linear"`
#' were twice as wide. If scores rose by 0.03 SD per timepoint until the follow-up, `"none"` estimated 1.42 and `"linear"` 0.50. If the
#' rise stopped at the end of phase B, `"none"` estimated 1.00 and `"linear"` 0.09. If there was no trend but the effect built up
#' over 8 timepoints, `"none"` estimated 0.47 and `"linear"` -0.50.
#'
#' Choose before you look at the results, and if you fitted both, report both.
#'
#' @section What else to look out for:
#' If participants without a follow-up did worse than the others, the result is too optimistic. Report how many there were,
#' and why.
#'
#' A change from baseline to follow-up does not show that all of the effect lasted. Compare `mean_B` and `mean_FU` in
#' `participants`, and look at [sced_plot()].
#'
#' A single score per participant at follow-up is enough for the model, because it assumes that scores vary as much there
#' as in the other phases. Several scores give a more precise estimate.
#'
#' @inheritParams sced_multilevel
#' @param data A data frame as for [sced_multilevel()], in which the `Condition` of scores from the follow-up is `"FU"`. They
#' must come after all of a participant's other scores. Use the same units of `Timepoint` as in the other phases: e.g., if
#' timepoints are weeks and phase B ended in week 20, a follow-up three months later is at timepoint 33.
#' @param time `"none"`, the default, does not adjust for changes over time. `"linear"` adjusts for a straight trend that is
#' assumed to continue until the follow-up. See the section on changes over time.
#' @param improvement Whether `"higher"` or `"lower"` scores are an improvement. With `"lower"`, a positive change means that
#' scores were lower at follow-up, so positive changes are always improvements. With `"higher"` or `NULL`, it means that
#' scores were higher at follow-up. This does not affect the means in `participants`, `code`, and `model_fit`.
#' @return A list with the following elements.
#' \describe{
#'   \item{effect}{Data frame with the mean change from phase A to follow-up, with the same columns as the `effect` of [sced_multilevel()].}
#'   \item{participants}{Data frame with one row per participant: the number of scores at follow-up (`n_FU`), and the means of their scores in phase A, in phase B, and at follow-up, which are not adjusted for time.}
#'   \item{code}{The code of the model, as text.}
#'   \item{model_fit}{The fitted model, which can be passed to nlme's functions.}
#'   \item{report}{Text for your article, as a character vector with the elements `method` and `results`. Edit it before you use it.}
#' }
#' @seealso [sced_multilevel()] for the main analysis of the change from phase A to phase B, which does not use the
#' follow-up, and [sced_plot()], which draws it.
#' @references
#' Kratochwill, T. R., Ferron, J. M., & Levin, J. R. (2026). *Journal of School Psychology, 115*, 101528.
#' \doi{10.1016/j.jsp.2025.101528}
#'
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
#' scores <- data.frame(Participant = rep(unique(simulated_data$Participant), each = 3),
#'                      Timepoint = end + 10:12,
#'                      Score = rnorm(18, mean = 1),
#'                      Condition = "FU")
#' with_followup <- rbind(as.data.frame(simulated_data)[names(scores)], scores)
#'
#' followup <- sced_followup(with_followup)
#' followup$effect
#' followup$participants
#' cat(followup$report, sep = "\n\n")
#'
#' sced_plot(with_followup, time = "calendar")
sced_followup <- function(data, time = c("none", "linear"), autocorrelation = TRUE, improvement = NULL,
                          exclude_baseline_trend = c("none", "increasing", "decreasing")) {

  invert <- lower_is_improvement(improvement)
  time <- match.arg(time)
  exclude_baseline_trend <- match.arg(exclude_baseline_trend)
  check_trend_direction(exclude_baseline_trend, improvement)
  data <- as.data.frame(check_sced_data(data, followup = TRUE))
  if (!any(data$Condition == "FU")) {
    stop("There is no follow-up in `data`. Use \"FU\" as the `Condition` of these scores.", call. = FALSE)
  }

  trends <- baseline_trends(data)
  excluded <- trends$Participant[exclude_baseline_trend != "none" & trends$trend %in% exclude_baseline_trend]
  if (exclude_baseline_trend != "none") message_unchecked(trends$Participant[is.na(trends$trend)])
  data <- data[!data$Participant %in% excluded, ]

  all_participants <- unique(data$Participant)
  followed <- unique(data$Participant[data$Condition == "FU"])
  left_out <- setdiff(all_participants, followed)
  k <- length(followed)
  if (k < 3) {
    stop("At least three participants with a follow-up are needed", if (length(excluded) > 0) {
      ", and too few are left without those with a baseline trend"
    }, ".", call. = FALSE)
  }
  if (length(left_out) > 0) {
    message("Participant(s) without a follow-up were left out: ", paste(left_out, collapse = ", "), ".")
  }
  data <- data[data$Participant %in% followed, ]
  data$Participant <- factor(data$Participant)
  check_autocorrelation_data(data, autocorrelation)

  fixed <- if (time == "linear") Score ~ Condition + Timepoint else Score ~ Condition
  # keep the caller's search path out of the formula's environment
  environment(fixed) <- globalenv()
  # optim often fails with the variation of two changes
  fitted <- fit_multilevel(fixed, data, autocorrelation, optimizers = c("nlminb", "optim"))
  fit <- fitted$fit

  estimate <- nlme::fixef(fit)[["ConditionFU"]]
  small_sample <- kenward_roger(fit, "ConditionFU")
  se <- small_sample$se
  sd_change <- suppressWarnings(as.numeric(nlme::VarCorr(fit)["ConditionFU", "StdDev"]))
  if (invert) estimate <- -estimate
  margin <- stats::qt(0.975, small_sample$df) * se
  pi_margin <- stats::qt(0.975, k - 1) * sqrt(se^2 + sd_change^2)
  effect <- data.frame(k = k, estimate = estimate, se = se, df = small_sample$df,
                       p = 2 * stats::pt(-abs(estimate / se), small_sample$df),
                       ci_lwr = estimate - margin, ci_upr = estimate + margin,
                       pi_lwr = estimate - pi_margin, pi_upr = estimate + pi_margin)

  means <- tapply(data$Score, list(data$Participant, data$Condition), mean)
  participants <- data.frame(Participant = levels(data$Participant),
                             n_FU = as.vector(table(data$Participant[data$Condition == "FU"])),
                             mean_A = unname(means[, "A"]), mean_B = unname(means[, "B"]), mean_FU = unname(means[, "FU"]))

  list(effect = effect, participants = participants, code = fitted$code, model_fit = fit,
       report = report_followup(effect, participants, length(all_participants), time, improvement, autocorrelation,
                                excluded))
}


# Text for a method and a results section. `n` is the number of participants, including those without a follow-up.
report_followup <- function(effect, participants, n, time, improvement, autocorrelation, excluded = character()) {
  digits <- report_decimals(effect$se)
  method <- paste0(
    "Scores at follow-up were compared with those in the baseline (phase A) in a further multilevel model of the scores of ",
    "all phases. It allowed participants to differ in their baseline level, and in their changes to phase B and to ",
    "follow-up", if (autocorrelation) ", and errors to be autocorrelated (first order autoregressive)",
    ". Standard errors and degrees of freedom used the method of Kenward and Roger (1997). ",
    if (time == "linear") {
      paste("The change was adjusted for a linear change over time that was the same for all participants, and that was",
            "assumed to continue until the follow-up. ")
    } else {
      "The change was not adjusted for changes over time, so other changes since the baseline may contribute to it. "
    },
    "Reporting guidelines recommend reporting a follow-up, but do not say how to analyse it (Kratochwill et al., 2026). ",
    "[Say when the follow-up took place, and whether you planned this analysis in advance.]")
  results <- paste0(
    nrow(participants), " of ", n, " participants", if (length(excluded) > 0) " without a baseline trend", " had a follow-up, with ", sum(participants$n_FU), " scores in total. ",
    if (nrow(participants) < n) "[Say why the others had none.] ",
    "The mean change from phase A to follow-up was ", format_number(effect$estimate, digits), " points, 95% CI [",
    format_number(effect$ci_lwr, digits), ", ", format_number(effect$ci_upr, digits), "], t(", format_number(effect$df, 1),
    ") = ", format_number(effect$estimate / effect$se), ", p ", format_pval_better(effect$p), ". Positive changes mean ",
    if (is.null(improvement)) "higher scores" else paste0(improvement, " scores"), " at follow-up",
    if (!is.null(improvement)) ", which are an improvement", ".")
  c(method = method, results = results)
}

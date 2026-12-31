#' Fit one multilevel model to all participants' data
#'
#' Models everyone's scores at once, instead of analysing each participant and then meta-analysing their effect sizes.
#' Each participant has their own baseline level and their own change between phases, and both are assumed to vary
#' around a mean across participants. The change is in the units of `Score`.
#'
#' The model is fitted by restricted maximum likelihood with [nlme::lme()]. The equivalent code is returned as `code`,
#' so that you can extend the model yourself. The standard error, degrees of freedom, *p* value, and interval use the
#' method of Kenward and Roger (1997), which is made for small samples. They differ from those of `summary(model_fit)`,
#' whose degrees of freedom are based mostly on the number of measurements, and whose *p* values are too small when
#' there are few participants.
#'
#' **To make use of the staggered starts of a multiple baseline design, include time in the model.** Without it, anything
#' that changes everyone's scores over time, such as natural recovery, is counted as part of the effect. The article
#' [From SCED to multilevel modeling](https://ianhussey.github.io/sced/articles/multilevel-models.html) introduces these
#' models, and shows how often each gives false positives.
#'
#' As with the rest of the package, a difference between phases in a single baseline A-B design does not show that the
#' intervention caused it. See `vignette("uses-and-misuses")`.
#'
#' [Guidelines and best practice](https://ianhussey.github.io/sced/articles/guidelines.html) shows which parts of
#' reporting guidelines the results cover, and where the package departs from common practice.
#'
#' @section Effects that build up gradually:
#' By default, the model assumes that the intervention changes scores at once, and by the same amount from then on.
#' **If the effect builds up gradually and time is in the model, the change is then underestimated, often badly**, because
#' much of the improvement is mistaken for the change over time. Leaving time out is not a solution, as natural recovery
#' is then counted as part of the effect.
#'
#' `effect = "gradual"` lets the change grow (or shrink) in a straight line during phase B. All estimates are then of the
#' mean change over phase B, and `slope` is how much the change grows per timepoint. The mean change is averaged over each
#' participant's own phase B, and then across participants. The estimate is less precise, so if you
#' have good reasons to expect an immediate effect, use the default. **Choose before you look at the results**, from what is
#' known about the intervention. Don't fit both and report the one with the better result: if you fitted both, report both,
#' and say which one you had planned. If phase B is longer for some participants, or the effect levels off, the straight
#' line is an approximation. See
#' [From SCED to multilevel modeling](https://ianhussey.github.io/sced/articles/multilevel-models.html#effects-that-build-up)
#' for simulations.
#'
#' @section More than two phases:
#' In designs such as ABAB, the model estimates one change for each participant: the difference between condition A and
#' condition B. It assumes that this is the same each time that the intervention is introduced, and that scores return to
#' the baseline level each time that it is withdrawn. Check this with [sced_plot()] and [sced_changes()]. Withdrawing
#' the intervention makes it easier to tell its effect from that of time, also if all participants change phase at the
#' same timepoints, but the intervention is still introduced later than the baseline, so include time in the model here too.
#'
#' @section Follow-up:
#' Scores with the condition `"FU"` are not part of the model, so they do not change its results. Use [sced_followup()] for them.
#'
#' @section The prediction interval:
#' The confidence interval is about the mean change. The prediction interval is about individuals: it is where the true
#' change of a new participant, from the same population as these, would be expected to be. If it includes zero, some
#' people may change in the opposite direction to the mean. It uses the estimated standard deviation of the change between
#' participants, and a *t* distribution with one degree of freedom fewer than the number of participants.
#'
#' With few participants, this standard deviation is estimated poorly, so treat the interval as a rough guide. It is
#' sometimes estimated as almost zero, and the interval is then too narrow.
#'
#' @section The standardized change:
#' `standardized` divides the mean change by a standard deviation (SD) that the same model estimates, so that it no longer
#' depends on the units of `Score`. There are two versions, and they answer different questions:
#'
#' - `"total"` divides by the SD of single scores from different people in phase A, i.e., the variation between
#' participants and the error combined. **This is the counterpart of Cohen's d in a study that compares groups.** It is
#' the design-comparable effect size of Pustejovsky, Hedges, and Shadish (2014). Among the versions of Cohen's d for
#' repeated measures, it is closest to d_rm: the estimate is close to both d_rm and d_av, and the interval makes use of
#' the fact that each participant is compared with themselves. It is not comparable with d_z.
#' - `"within"` divides by the SD of the errors only, i.e., how much one participant's scores vary within a phase. This is
#' the counterpart of the Hedges' g that [sced_analysis()] reports for each participant, and is **not** comparable with
#' Cohen's d from group studies. It is at least as large as `"total"`, and often much larger.
#'
#' Always report which one you used. Both have Hedges' correction for small samples. Their intervals combine those of
#' the change and of the SD (Donner & Zou, 2012), so they include zero exactly when the interval of the change does.
#' The prediction interval is calculated in the same way from that of the change. It is where the true change of a new
#' participant, divided by the same SD, would be expected to be, and is as rough with few participants. The
#' article [Standardized effects from the multilevel model](https://ianhussey.github.io/sced/articles/standardized-effects.html)
#' explains the choice and reports simulations.
#'
#' @section Each participant's change:
#' There are two estimates of each participant's change, besides the raw difference between their phase means.
#'
#' `adjusted` is their own change, with an interval. It comes from the same kind of model, but each participant's level
#' and change are estimated separately, instead of being pulled towards the mean. The change over time, the variability
#' of the errors, and the autocorrelation are still assumed to be the same for everyone. Use this one to describe a
#' participant. It is what [sced_plot()] and [sced_plot_brinley()] draw. In simulations with 3 to 10 participants and 20 timepoints, the
#' intervals contained the true change in 94-97% of cases. They are too narrow for participants whose scores are much
#' more variable than the others' (88-89%), and too wide for those whose scores are much less variable.
#'
#' `standardized` is `adjusted` divided by the SD of the errors, i.e., the same SD as `"within"` in the section on the
#' standardized change. It is the model's counterpart of the Hedges' g of [sced_analysis()], but adjusted for time and
#' autocorrelation. It is not comparable with Cohen's d from group studies. The SD is shared by all participants, so for
#' someone whose scores are much more or less variable than the others', the two can differ. In simulations, its intervals
#' contained the true value in 95-96% of cases if participants' scores were equally variable. As with `adjusted`, they are
#' too narrow for participants whose scores are much more variable than the others' (83-87% with 6 to 10 participants).
#'
#' `multilevel` is pulled towards the mean. It is closer to the truth on average, but further from it for someone who
#' differs from the others. In simulations where one of 10 participants did not change, an interval around this
#' estimate wrongly excluded zero for that participant about half of the time, so none is given.
#'
#' Neither has a *p* value, on purpose. Do not count the participants whose intervals exclude zero to judge whether there
#' was a change overall. Use `effect`, which is about all of them.
#'
#' @section Baseline trends:
#' If someone's scores were already improving in phase A, their change is hard to interpret. `baseline_trend` shows who this
#' may apply to, by the check of the What Works Clearinghouse (2022). By default everyone is kept, as the Clearinghouse gives
#' a study with such baselines a lower rating, but does not remove participants. `exclude_baseline_trend` leaves
#' them out instead.
#'
#' **Choose before you look at the data, and preregister the choice.** If you leave participants out, report the
#' results with everyone too. The check is imprecise in short baselines, so it leaves out people without a trend, and keeps
#' people with one. See [sced_baseline_trend()]. Including `time` in the model deals with changes that all participants share,
#' without leaving anyone out. In simulations, leaving participants out did not make the results more accurate, and the
#' estimates became slightly too large. See `vignette("analytic-choices")`.
#'
#' @inheritParams sced_analysis
#' @param time `"none"` models only the change between phases. `"linear"` adds a straight trend over `Timepoint`,
#' shared by all participants. `"calendar"` adds a separate shared level for every timepoint, so that the effect is
#' estimated by comparing participants who have started the intervention with those who have not. `"calendar"` needs a
#' concurrent multiple baseline design, i.e., participants measured at the same timepoints who start the intervention
#' at different ones.
#' If you leave `time` out, `"none"` is used, with a warning. Set `time = "none"` yourself if that is what you want.
#' @param effect `"immediate"` assumes that scores change at once when phase B starts, and stay changed by the same
#' amount. `"gradual"` lets the change grow in a straight line during phase B, and estimates its mean over phase B. See
#' the section on effects that build up gradually.
#' @param autocorrelation If `TRUE`, errors of adjacent timepoints are correlated (first order autoregressive). Requires
#' whole number timepoints. Gaps between timepoints are taken into account.
#' @param improvement Whether `"higher"` or `"lower"` scores are an improvement. With `"lower"`, positive changes in
#' `effect` and `participants` mean that scores were lower in phase B, so positive changes are always improvements. With
#' `"higher"` or `NULL`, they mean that scores were higher in phase B. This does not affect the means in `participants`,
#' `code`, and `model_fit`, which always use the scores as they are.
#' @param exclude_baseline_trend Which participants to leave out because of a trend in their first phase A. `"none"` keeps
#' everyone. `"increasing"` leaves out those whose scores were already increasing: use this if higher scores are an
#' improvement. `"decreasing"` leaves out those whose scores were already decreasing: use this if lower scores are. See the
#' section on baseline trends.
#'
#' @return A list with the following elements.
#' \describe{
#'   \item{effect}{Data frame with the mean change from phase A to phase B, in the units of `Score`, its standard error, degrees of freedom, *p* value, 95% confidence interval (`ci_lwr`, `ci_upr`), and 95% prediction interval (`pi_lwr`, `pi_upr`). See the section on the prediction interval.}
#'   \item{slope}{With `effect = "gradual"`, a data frame with how much the change grows per timepoint in phase B, its standard error, degrees of freedom, and 95% confidence interval. Otherwise `NULL`.}
#'   \item{standardized}{Data frame with the standardized mean change, its 95% confidence interval (`ci_lwr`, `ci_upr`), and its 95% prediction interval (`pi_lwr`, `pi_upr`), with one row per `denominator`: `"total"` and `"within"`. `sd` is the standard deviation that the change was divided by, in the units of `Score`, and `sd_df` its approximate degrees of freedom. See the section on the standardized change.}
#'   \item{participants}{Data frame with each participant's means and change, in the units of `Score`. `mean_A` and `mean_B` are the means of their scores in each condition. `adjusted_mean_B` is `mean_A` plus their adjusted change, i.e., the mean of phase B after taking out the change over time that is shared by all participants. `difference` is `mean_B` minus `mean_A`, which is not adjusted for time. `adjusted` is their own change with its 95% confidence interval (`adjusted_ci_lwr`, `adjusted_ci_upr`), adjusted for time as set by `time`, and for autocorrelation. It is `NA` if the design cannot separate it from time. `standardized` is the same change divided by the standard deviation of the errors, with its 95% confidence interval (`standardized_ci_lwr`, `standardized_ci_upr`). `multilevel` is the model's estimate, which is pulled towards the mean across participants. See the section on each participant's change.}
#'   \item{variation}{Data frame with the standard deviation between participants of the baseline level and of the change, the standard deviation of the errors, and the autocorrelation. [sced_variation()] gives their confidence intervals.}
#'   \item{code}{The code of the model, as text.}
#'   \item{model_fit}{The fitted model, which can be passed to nlme's functions.}
#'   \item{improvement}{The value of `improvement`, for your records and for the plots, or `NA` if it was not set.}
#'   \item{baseline_trend}{The result of [sced_baseline_trend()] for all participants, with the column `excluded` for whether they were left out. All other elements are about the participants who were not.}
#'   \item{report}{Text for your article, as a character vector with the elements `method` and `results`. **Edit it before you use it**: replace "points" with the units of your scores, and complete the part in square brackets. Report the design ([sced_design()]) and the checks of the model ([sced_plot_residuals()]) as well.}
#' }
#' @seealso [sced_randomization_test()] for a test that needs no model of time, if starts were randomly assigned, and
#' [sced_analysis()] and [sced_meta_analysis()] for the two step analysis.
#' @references
#' Donner, A., & Zou, G. Y. (2012). Closed-form confidence intervals for functions of the normal mean and standard
#' deviation. *Statistical Methods in Medical Research, 21*(4), 347-359. \doi{10.1177/0962280210383082}
#'
#' Kenward, M. G., & Roger, J. H. (1997). Small sample inference for fixed effects from restricted maximum likelihood.
#' *Biometrics, 53*(3), 983-997. \doi{10.2307/2533558}
#'
#' Pustejovsky, J. E., Hedges, L. V., & Shadish, W. R. (2014). Design-comparable effect sizes in multiple baseline
#' designs: A general modeling framework. *Journal of Educational and Behavioral Statistics, 39*(5), 368-393.
#' \doi{10.3102/1076998614547577}
#'
#' What Works Clearinghouse. (2022). *What Works Clearinghouse procedures and standards handbook, version 5.0*. U.S.
#' Department of Education, Institute of Education Sciences.
#' @export
#' @examples
#' multilevel <- sced_multilevel(simulated_data, time = "calendar")
#' multilevel$effect
#' multilevel$standardized
#' multilevel$participants
#' cat(multilevel$report, sep = "\n\n")
#' cat(multilevel$code)
sced_multilevel <- function(data, time = c("none", "linear", "calendar"), autocorrelation = TRUE,
                            improvement = NULL, effect = c("immediate", "gradual"),
                            exclude_baseline_trend = c("none", "increasing", "decreasing")) {

  invert <- lower_is_improvement(improvement)
  time_missing <- missing(time)
  time <- match.arg(time)
  gradual <- match.arg(effect) == "gradual"
  data <- as.data.frame(check_sced_data(data))
  exclude_baseline_trend <- match.arg(exclude_baseline_trend)
  check_trend_direction(exclude_baseline_trend, improvement)
  baseline_trend <- baseline_trends(data)
  # "none" is also the value for participants without a trend
  baseline_trend$excluded <- exclude_baseline_trend != "none" & baseline_trend$trend %in% exclude_baseline_trend
  if (exclude_baseline_trend != "none") message_unchecked(baseline_trend$Participant[is.na(baseline_trend$trend)])
  n_excluded <- sum(baseline_trend$excluded)
  data <- data[!data$Participant %in% baseline_trend$Participant[baseline_trend$excluded], ]
  rownames(data) <- NULL
  data$Participant <- factor(data$Participant)
  k <- nlevels(data$Participant)

  if (k < 3 && n_excluded > 0) {
    stop("Only ", k, " participant(s) are left after leaving out ", n_excluded, " with a baseline trend, and a multilevel ",
         "model needs at least three. Use `exclude_baseline_trend = \"none\"` to keep everyone, and report that you did.",
         call. = FALSE)
  }
  if (k < 3) {
    stop("At least three participants are needed for a multilevel model.", call. = FALSE)
  }
  check_autocorrelation_data(data, autocorrelation)
  starts <- tapply(data$Timepoint[data$Condition == "B"], data$Participant[data$Condition == "B"], min)
  if (time == "calendar" && !any(tapply(data$Condition, data$Timepoint, function(x) length(unique(x))) == 2)) {
    stop("`time = \"calendar\"` needs participants to change phase at different timepoints, so that some are in ",
         "phase A while others are in phase B.", call. = FALSE)
  }

  fixed <- switch(time,
                  none = Score ~ Condition,
                  linear = Score ~ Condition + Timepoint,
                  calendar = Score ~ Condition + factor(Timepoint))
  if (gradual) {
    in_b <- time_in_b(data)
    if (!any(in_b$centred != 0)) {
      stop("`effect = \"gradual\"` needs more than one timepoint in phase B.", call. = FALSE)
    }
    data$Time_in_B <- in_b$centred
    fixed <- stats::update(fixed, . ~ . + Time_in_B)
    X <- stats::model.matrix(fixed, data)
    if (qr(X)$rank < ncol(X)) {
      stop("In this design, an effect that builds up gradually cannot be told apart from changes over time. ",
           "It needs more timepoints in phase A, or participants who start phase B at different timepoints.", call. = FALSE)
    }
  }
  # keep the caller's search path out of the formula's environment
  environment(fixed) <- globalenv()

  fitted <- fit_multilevel(fixed, data, autocorrelation)
  fit <- fitted$fit

  estimate <- nlme::fixef(fit)[["ConditionB"]]
  small_sample <- kenward_roger(fit, "ConditionB")
  se <- small_sample$se
  df <- small_sample$df
  effect <- data.frame(k = k, estimate = estimate, se = se, df = df,
                       p = 2 * stats::pt(-abs(estimate / se), df),
                       ci_lwr = estimate - stats::qt(0.975, df) * se,
                       ci_upr = estimate + stats::qt(0.975, df) * se)

  # the true change of a new participant, as in a random effects meta-analysis
  sd_change <- suppressWarnings(as.numeric(nlme::VarCorr(fit)["ConditionB", "StdDev"]))
  pi_margin <- stats::qt(0.975, k - 1) * sqrt(se^2 + sd_change^2)
  effect$pi_lwr <- estimate - pi_margin
  effect$pi_upr <- estimate + pi_margin

  phase_means <- tapply(data$Score, list(data$Participant, data$Condition), mean)
  own <- own_changes(data, time, autocorrelation, gradual)
  participants <- data.frame(Participant = levels(data$Participant),
                             mean_A = unname(phase_means[, "A"]),
                             mean_B = unname(phase_means[, "B"]),
                             adjusted_mean_B = unname(phase_means[, "A"]) + own$adjusted,
                             difference = unname(phase_means[, "B"] - phase_means[, "A"]),
                             own,
                             multilevel = estimate + nlme::ranef(fit)[levels(data$Participant), "ConditionB"])
  slope <- NULL
  if (gradual) {
    growth <- nlme::fixef(fit)[["Time_in_B"]]
    # the model's change is that at the average time in phase B, which differs between participants
    participants$multilevel <- participants$multilevel + growth * in_b$own_mean
    small_sample_slope <- kenward_roger(fit, "Time_in_B")
    margin <- stats::qt(0.975, small_sample_slope$df) * small_sample_slope$se
    slope <- data.frame(estimate = growth, se = small_sample_slope$se, df = small_sample_slope$df,
                        ci_lwr = growth - margin, ci_upr = growth + margin)
  }

  sds <- suppressWarnings(as.numeric(nlme::VarCorr(fit)[, "StdDev"]))
  variation <- data.frame(sd_baseline = sds[1], sd_change = sds[2], sd_error = sds[3],
                          autocorrelation = if (autocorrelation) {
                            unname(stats::coef(fit$modelStruct$corStruct, unconstrained = FALSE))
                          } else {
                            NA_real_
                          })

  # weights of the variances of the baseline level, of the change, and of the errors
  standardized <- do.call(rbind, lapply(list(total = c(1, 0, 1), within = c(0, 0, 1)), function(weights) {
    variance <- sum(weights * sds[1:3]^2)
    variance_se <- sqrt(as.numeric(t(weights) %*% small_sample$variance_vcov[1:3, 1:3] %*% weights))
    result <- standardize_effect(estimate, c(effect$ci_lwr, effect$ci_upr), variance, variance_se)
    prediction <- standardize_effect(estimate, c(effect$pi_lwr, effect$pi_upr), variance, variance_se)
    data.frame(result[c("estimate", "ci_lwr", "ci_upr")], pi_lwr = prediction$ci_lwr, pi_upr = prediction$ci_upr,
               result[c("sd", "sd_df")])
  }))
  standardized <- cbind(denominator = rownames(standardized), standardized)
  rownames(standardized) <- NULL

  # each participant's change, divided by the same standard deviation as the mean change is for "within"
  own <- participants[c("adjusted", "adjusted_ci_lwr", "adjusted_ci_upr")]
  own_standardized <- do.call(rbind, lapply(seq_len(k), function(i) {
    if (anyNA(own[i, ])) return(data.frame(estimate = NA_real_, ci_lwr = NA_real_, ci_upr = NA_real_))
    standardize_effect(own$adjusted[i], c(own$adjusted_ci_lwr[i], own$adjusted_ci_upr[i]), sds[3]^2,
                       sqrt(small_sample$variance_vcov[3, 3]))[c("estimate", "ci_lwr", "ci_upr")]
  }))
  names(own_standardized) <- c("standardized", "standardized_ci_lwr", "standardized_ci_upr")
  participants <- cbind(participants[names(participants) != "multilevel"], own_standardized,
                        participants["multilevel"])

  code <- paste0(if (gradual) paste0(time_in_b_code, "\n\n"), fitted$code)

  if (time_missing) warn_time_not_set(starts)

  result <- list(effect = effect, slope = slope, standardized = standardized, participants = participants, variation = variation,
                 code = code, model_fit = fit,
                 improvement = if (is.null(improvement)) NA_character_ else improvement,
                 baseline_trend = baseline_trend)
  if (invert) result <- invert_multilevel(result)
  result$report <- report_multilevel(result, time, exclude_baseline_trend)
  result
}


# Stop if autocorrelation cannot be estimated from these timepoints
check_autocorrelation_data <- function(data, autocorrelation) {
  if (autocorrelation && any(data$Timepoint != round(data$Timepoint))) {
    stop("`Timepoint` must contain whole numbers to estimate autocorrelation.", call. = FALSE)
  }
  if (autocorrelation && any(duplicated(data[c("Participant", "Timepoint")]))) {
    stop("Timepoints must be unique within participants to estimate autocorrelation.", call. = FALSE)
  }
}


# Fit a multilevel model in which participants differ in their baseline level and in their change to each other condition.
# If the first of the `optimizers` fails, the next one is used. Returns the fit, and its code as text.
fit_multilevel <- function(fixed, data, autocorrelation, optimizers = c("optim", "nlminb")) {
  for (optimizer in optimizers) {
    fit <- tryCatch(
      do.call(nlme::lme, list(
        fixed = fixed,
        random = list(Participant = nlme::pdDiag(~ Condition)),
        correlation = if (autocorrelation) nlme::corAR1(form = ~ Timepoint | Participant),
        data = data,
        control = nlme::lmeControl(opt = optimizer, maxIter = 200, msMaxIter = 500))),
      error = function(e) conditionMessage(e))
    if (is.list(fit)) break
  }
  if (!is.list(fit)) stop("The multilevel model could not be fitted: ", fit, call. = FALSE)

  code <- paste0("nlme::lme(", paste(deparse(fixed), collapse = " "), ",\n",
                 "          random = list(Participant = nlme::pdDiag(~ Condition)),\n",
                 if (autocorrelation) "          correlation = nlme::corAR1(form = ~ Timepoint | Participant),\n",
                 "          data = data,\n",
                 "          control = nlme::lmeControl(opt = \"", optimizer, "\", maxIter = 200, msMaxIter = 500))\n")
  list(fit = fit, code = code)
}


# Decimals to report, with more if the scores are on a small scale
report_decimals <- function(se) if (is.finite(se) && se > 0) min(max(2, 1 - floor(log10(se))), 6) else 2


# Text for a method and a results section, from a result of sced_multilevel()
report_multilevel <- function(result, time, exclude = "none") {

  interval <- function(x, lower = "ci_lwr", upper = "ci_upr", digits = 2) {
    paste0("[", format_number(x[[lower]], digits), ", ", format_number(x[[upper]], digits), "]")
  }
  digits <- report_decimals(result$effect$se)
  effect <- result$effect
  variation <- result$variation
  total <- result$standardized[result$standardized$denominator == "total", ]
  within <- result$standardized[result$standardized$denominator == "within", ]
  gradual <- !is.null(result$slope)
  autocorrelation <- !is.na(variation$autocorrelation)
  direction <- if (is.na(result$improvement)) {
    "higher scores in phase B"
  } else {
    paste0(result$improvement, " scores in phase B, which are an improvement")
  }

  method <- paste0(
    "All participants' scores were analysed with one multilevel model, fitted by restricted maximum likelihood with the R ",
    "packages sced (version ", utils::packageVersion("sced"), ") and nlme (version ", utils::packageVersion("nlme"), "). ",
    "It estimated the mean change from phase A to phase B, and allowed participants to differ in their baseline level and ",
    "in their change. ",
    switch(time,
           none = "It was not adjusted for changes over time. ",
           linear = "It was adjusted for a linear change over time that was the same for all participants. ",
           calendar = paste("It was adjusted for changes over time that were the same for all participants, with a separate",
                            "level for each timepoint. ")),
    if (gradual) {
      paste("The effect could grow or shrink in a straight line during phase B, and the mean change is its mean over phase B. ")
    } else {
      "The effect was assumed to start at once when phase B started, and to stay the same. "
    },
    if (autocorrelation) {
      "Errors were allowed to be autocorrelated (first order autoregressive). "
    } else {
      "Errors were assumed to be independent. "
    },
    "Standard errors and degrees of freedom used the method of Kenward and Roger (1997). ",
    if (exclude != "none") {
      paste0("Participants whose scores were already ", exclude, " in their first phase A were left out. The criterion was that ",
             "of the What Works Clearinghouse (2022) for a baseline trend: a nonoverlap of all pairs above .85 between the last ",
             "three scores and all earlier ones. ")
    },
    "[Say whether you chose this model before you saw the results, and why. Report any other models that you fitted.]")

  trends <- result$baseline_trend
  unchecked <- sum(is.na(trends$trend))
  results <- paste0(
    if (exclude == "none") {
      paste0("By the criterion of the What Works Clearinghouse (2022), scores were already increasing in the first phase A of ",
             sum(trends$trend %in% "increasing"), " of ", nrow(trends), " participants, and decreasing in that of ",
             sum(trends$trend %in% "decreasing"), ". Nobody was left out because of this. ")
    } else if (any(trends$excluded)) {
      paste0(sum(trends$excluded), " of ", nrow(trends), " participants were left out because of a baseline trend (",
             paste(trends$Participant[trends$excluded], collapse = ", "), "). [Report the results with everyone too.] ")
    } else {
      "No participant had such a baseline trend, so nobody was left out. "
    },
    if (unchecked > 0) paste0(unchecked, " had too few baseline scores to check for a trend. "),
    "The mean change from phase A to phase B was ", format_number(effect$estimate, digits), " points, 95% CI ",
    interval(effect, digits = digits),
    ", t(", format_number(effect$df, 1), ") = ", format_number(effect$estimate / effect$se), ", p ",
    format_pval_better(effect$p), " (", effect$k, " participants, ", nrow(result$model_fit$data), " scores). ",
    "Positive changes mean ", direction, ". ",
    "The 95% prediction interval, for the change of a new participant, was ", interval(effect, "pi_lwr", "pi_upr", digits), ". ",
    if (gradual) {
      slope_digits <- report_decimals(result$slope$se)
      paste0("The slope of the change during phase B was ", format_number(result$slope$estimate, slope_digits),
             " points per timepoint, 95% CI ", interval(result$slope, digits = slope_digits), ". ")
    },
    "The standardized mean change was ", format_number(total$estimate), ", 95% CI ", interval(total),
    ", when divided by the total standard deviation (design-comparable d), and ", format_number(within$estimate),
    ", 95% CI ", interval(within), ", when divided by the standard deviation within participants. ",
    "The standard deviation between participants was ", format_number(variation$sd_baseline, digits),
    " for the baseline level and ", format_number(variation$sd_change, digits), " for the change. The standard deviation of the ",
    "errors was ", format_number(variation$sd_error, digits),
    if (autocorrelation) paste0(", and their autocorrelation was ", format_number(variation$autocorrelation)), ".")

  c(method = method, results = results)
}


# Change the sign of all changes in a result of sced_multilevel(). Doing it twice gives the original.
invert_multilevel <- function(result) {
  invert <- function(x, estimates, lower, upper) {
    x[estimates] <- -x[estimates]
    x[c(lower, upper)] <- -x[c(upper, lower)]
    x
  }
  # the text is written for one direction only
  result$report <- NULL
  result$effect <- invert(result$effect, "estimate", c("ci_lwr", "pi_lwr"), c("ci_upr", "pi_upr"))
  if (!is.null(result$slope)) result$slope <- invert(result$slope, "estimate", "ci_lwr", "ci_upr")
  result$standardized <- invert(result$standardized, "estimate", c("ci_lwr", "pi_lwr"), c("ci_upr", "pi_upr"))
  result$participants <- invert(result$participants, c("difference", "adjusted", "standardized", "multilevel"),
                                c("adjusted_ci_lwr", "standardized_ci_lwr"),
                                c("adjusted_ci_upr", "standardized_ci_upr"))
  result
}


# How long each score was after the start of its phase B, for effect = "gradual". `centred` is this minus its average, and
# 0 in condition A, so that the coefficient of Condition is the mean change over phase B. The average is the mean across
# participants of their own means, so that everyone counts equally. `own_mean` is each participant's own mean minus the
# average.
#
# `data` must be sorted by timepoint within participants, with `Participant` as a factor.
time_in_b <- function(data) {
  in_b <- data$Condition == "B"
  phase <- stats::ave(as.numeric(in_b), data$Participant, FUN = function(x) cumsum(c(1, diff(x) != 0)))
  since <- data$Timepoint - stats::ave(data$Timepoint, data$Participant, phase, FUN = min)
  own <- tapply(since[in_b], data$Participant[in_b], mean)
  list(centred = ifelse(in_b, since - mean(own), 0),
       own_centred = ifelse(in_b, since - as.numeric(own[as.integer(data$Participant)]), 0),
       own_mean = as.numeric(own) - mean(own))
}


# The same as `centred`, as code for the user
time_in_b_code <- 'data <- data[order(data$Participant, data$Timepoint), ]
in_B <- data$Condition == "B"
phase <- ave(as.numeric(in_B), data$Participant, FUN = function(x) cumsum(c(1, diff(x) != 0)))
# timepoints since phase B started, minus their mean, and 0 in phase A
since <- data$Timepoint - ave(data$Timepoint, data$Participant, phase, FUN = min)
data$Time_in_B <- ifelse(in_B, since - mean(tapply(since[in_B], as.character(data$Participant[in_B]), mean)), 0)'


# Each participant's own change, with a 95% interval: generalized least squares with a separate level and change for
# each participant. The effect of time, the error variance, and the autocorrelation are shared. Standard errors and
# degrees of freedom use the method of Kenward and Roger (1997), as in kenward_roger().
#
# `data` must be sorted by timepoint within participants, with `Participant` as a factor.
own_changes <- function(data, time, autocorrelation, gradual = FALSE) {

  k <- nlevels(data$Participant)
  id <- as.integer(data$Participant)
  level <- outer(id, seq_len(k), "==") * 1
  X <- cbind(level * (data$Condition == "B"), level,
             switch(time,
                    linear = data$Timepoint - mean(data$Timepoint),
                    calendar = stats::model.matrix(~ factor(Timepoint), data)[, -1]),
             # the growth of the change is shared. Centred for each participant, so that theirs is the mean over their own
             # phase B
             if (gradual) time_in_b(data)$own_centred)

  result <- data.frame(adjusted = rep(NA_real_, k), adjusted_ci_lwr = NA_real_, adjusted_ci_upr = NA_real_)

  # leave out columns that others already determine, and changes that cannot be told apart from time
  decomposed <- qr(X)
  estimable <- rep(TRUE, k)
  if (decomposed$rank < ncol(X)) {
    singular <- svd(X)
    null_space <- singular$v[, singular$d < 1e-8 * singular$d[1], drop = FALSE]
    estimable <- rowSums(abs(null_space[seq_len(k), , drop = FALSE])) < 1e-6
  }
  kept <- sort(decomposed$pivot[seq_len(decomposed$rank)])
  X <- X[, kept, drop = FALSE]
  position <- match(seq_len(k), kept)
  estimable <- estimable & !is.na(position)
  df_residual <- nrow(X) - ncol(X)
  if (df_residual < 1 || !any(estimable)) return(result)

  # transform to independent errors, given the autocorrelation
  gap <- c(Inf, diff(data$Timepoint))
  gap[!duplicated(id)] <- Inf
  fit_given <- function(rho) {
    carried <- ifelse(is.finite(gap), rho^gap, 0)
    scale <- sqrt(1 - carried^2)
    whiten <- function(m) (m - carried * rbind(0, m[-nrow(m), , drop = FALSE])) / scale
    x <- whiten(X)
    y <- whiten(matrix(data$Score))
    x_qr <- qr(x, tol = 1e-12)
    list(x = x, qr = x_qr, coefficients = qr.coef(x_qr, y),
         sigma2 = sum(qr.resid(x_qr, y)^2) / df_residual, log_scale = sum(log(scale)))
  }
  # restricted log likelihood
  profile <- function(rho) {
    fit <- fit_given(rho)
    -df_residual / 2 * log(fit$sigma2) - fit$log_scale - sum(log(abs(diag(fit$qr$qr))))
  }

  # scores that do not vary within phases have no error to estimate
  if (fit_given(0)$sigma2 < 1e-12 * max(stats::var(data$Score), 1e-300)) return(result)
  autocorrelated <- autocorrelation && df_residual > 1 && any(gap == 1)
  rho <- if (autocorrelated) stats::optimize(profile, c(-0.95, 0.95), maximum = TRUE, tol = 1e-5)$maximum else 0

  fit <- fit_given(rho)
  unscaled <- chol2inv(qr.R(fit$qr))
  variance <- fit$sigma2 * diag(unscaled)
  df <- rep(df_residual, length(variance))

  if (autocorrelated) {
    # derivative of the errors' covariance matrix with respect to the autocorrelation, after the transformation
    slopes <- lapply(split(seq_len(nrow(X)), id), function(rows) {
      lag <- abs(outer(data$Timepoint[rows], data$Timepoint[rows], "-"))
      inverse <- solve(t(chol(rho^lag)))
      inverse %*% ifelse(lag >= 1, lag * rho^pmax(lag - 1, 0), 0) %*% t(inverse)
    })
    q <- qr.Q(fit$qr)
    multiply <- function(m) {
      for (i in seq_along(slopes)) m[id == i, ] <- slopes[[i]] %*% m[id == i, , drop = FALSE]
      m
    }
    slope_q <- multiply(q)
    slope_x <- multiply(fit$x)
    inner <- crossprod(q, slope_q)

    # expected information of the error variance and the autocorrelation
    trace_1 <- sum(vapply(slopes, function(m) sum(diag(m)), numeric(1))) - sum(diag(inner))
    trace_2 <- sum(vapply(slopes, function(m) sum(m^2), numeric(1))) - 2 * sum(slope_q^2) + sum(inner^2)
    information <- matrix(c(df_residual / fit$sigma2^2, trace_1 / fit$sigma2, trace_1 / fit$sigma2, trace_2), 2) / 2
    W <- solve(information, tol = 0)

    gradient <- rbind(diag(unscaled),
                      fit$sigma2 * diag(unscaled %*% crossprod(fit$x, slope_x) %*% unscaled))
    df <- 2 * variance^2 / colSums(gradient * (W %*% gradient))
    # the uncertainty that comes from having to estimate the autocorrelation
    spread <- crossprod(slope_x) - crossprod(crossprod(q, slope_x))
    variance <- variance + 2 * W[2, 2] * fit$sigma2 * diag(unscaled %*% spread %*% unscaled)
  }

  chosen <- position[estimable]
  margin <- stats::qt(0.975, pmax(df[chosen], 1)) * sqrt(variance[chosen])
  result$adjusted[estimable] <- fit$coefficients[chosen]
  result$adjusted_ci_lwr[estimable] <- fit$coefficients[chosen] - margin
  result$adjusted_ci_upr[estimable] <- fit$coefficients[chosen] + margin
  result
}


# Warn that the user did not choose how to account for time. `starts` are the participants' first timepoints in phase B.
warn_time_not_set <- function(starts) {
  problem <- "`time` was not set, so any change over time, such as natural recovery, is counted as part of the effect. "
  advice <- if (length(unique(starts)) > 1) {
    "Set `time = \"calendar\"` or `time = \"linear\"` to adjust for it. This matters: see ?sced_multilevel. "
  } else {
    paste("All participants started phase B at the same timepoint, so the two cannot be told apart, unless you assume",
          "that the change over time is a straight line (`time = \"linear\"`). ")
  }
  warning(problem, advice, "To leave time out without this warning, set `time = \"none\"`.", call. = FALSE)
}


# Standard error and degrees of freedom of one fixed effect by the method of Kenward and Roger (1997, Biometrics).
# For a single effect, the degrees of freedom are the same as Satterthwaite's.
#
# `fit` must be a model from sced_multilevel() or sced_followup(), whose covariance parameters are the variances of the
# baseline level, of the change to each other condition, and of the errors, and the autocorrelation.
kenward_roger <- function(fit, term) {

  data <- fit$data
  X <- stats::model.matrix(stats::formula(fit), data)
  sigma2 <- fit$sigma^2
  random <- diag(as.matrix(nlme::getVarCov(fit)))
  autocorrelated <- !is.null(fit$modelStruct$corStruct)
  rho <- if (autocorrelated) stats::coef(fit$modelStruct$corStruct, unconstrained = FALSE)[[1]] else 0

  n_x <- ncol(X)
  # columns of the random effects, i.e., the baseline level and the change to each other condition
  Z <- X[, names(random), drop = FALSE]
  n_random <- ncol(Z)
  # positions of the error variance and of the autocorrelation
  e <- n_random + 1
  r <- n_random + 2
  n_theta <- if (autocorrelated) r else e
  XVX <- matrix(0, n_x, n_x)
  P <- replicate(n_theta, matrix(0, n_x, n_x), simplify = FALSE)
  Q <- S <- replicate(n_theta, P, simplify = FALSE)
  traces <- matrix(0, n_theta, n_theta)

  # the covariance matrix has one block per participant, so sums over participants are enough
  for (rows in split(seq_len(nrow(data)), data$Participant)) {

    x <- X[rows, , drop = FALSE]
    lag <- if (autocorrelated) {
      abs(outer(data$Timepoint[rows], data$Timepoint[rows], "-"))
    } else {
      1 - diag(length(rows))
    }
    correlation <- rho^lag

    # derivatives of the covariance matrix with respect to each parameter
    first <- c(lapply(seq_len(n_random), function(i) outer(Z[rows, i], Z[rows, i])), list(correlation))
    if (autocorrelated) {
      slope <- ifelse(lag >= 1, lag * rho^pmax(lag - 1, 0), 0)
      curvature <- ifelse(lag >= 2, lag * (lag - 1) * rho^pmax(lag - 2, 0), 0)
      first[[r]] <- sigma2 * slope
    }

    V <- Reduce(`+`, Map(`*`, random, first[seq_len(n_random)])) + sigma2 * correlation
    V_inverse <- chol2inv(chol(V))
    Vx <- V_inverse %*% x
    products <- lapply(first, function(d) V_inverse %*% d)

    XVX <- XVX + crossprod(x, Vx)
    for (i in seq_len(n_theta)) {
      P[[i]] <- P[[i]] - crossprod(Vx, first[[i]] %*% Vx)
      for (j in seq_len(n_theta)) {
        Q[[i]][[j]] <- Q[[i]][[j]] + crossprod(Vx, first[[i]] %*% products[[j]] %*% Vx)
        traces[i, j] <- traces[i, j] + sum(products[[i]] * t(products[[j]]))
      }
    }
    if (autocorrelated) {
      mixed <- crossprod(Vx, slope %*% Vx)
      S[[e]][[r]] <- S[[e]][[r]] + mixed
      S[[r]][[e]] <- S[[r]][[e]] + mixed
      S[[r]][[r]] <- S[[r]][[r]] + crossprod(Vx, sigma2 * curvature %*% Vx)
    }
  }

  phi <- solve(XVX)
  trace <- function(m) sum(diag(m))

  # expected information of the covariance parameters under restricted maximum likelihood
  information <- traces
  for (i in seq_len(n_theta)) {
    for (j in seq_len(n_theta)) {
      information[i, j] <- (traces[i, j] - 2 * trace(phi %*% Q[[i]][[j]]) +
                              trace(phi %*% P[[i]] %*% phi %*% P[[j]])) / 2
    }
  }
  W <- solve(information, tol = 0)

  adjustment <- matrix(0, n_x, n_x)
  for (i in seq_len(n_theta)) {
    for (j in seq_len(n_theta)) {
      adjustment <- adjustment + W[i, j] * (Q[[i]][[j]] - P[[i]] %*% phi %*% P[[j]] - S[[i]][[j]] / 4)
    }
  }
  adjusted <- phi + 2 * phi %*% adjustment %*% phi

  position <- match(term, colnames(X))
  gradient <- vapply(P, function(p) (phi %*% p %*% phi)[position, position], numeric(1))
  list(se = sqrt(adjusted[position, position]),
       df = 2 * phi[position, position]^2 / as.numeric(t(gradient) %*% W %*% gradient),
       # of the variances of the baseline level, of each change, and of the errors, and of the autocorrelation
       variance_vcov = W)
}


# Divide an effect by a standard deviation that is estimated from the same model, with Hedges' correction and a 95%
# confidence interval.
#
# `variance` is the square of the standard deviation, and `variance_se` its standard error, which gives its degrees of
# freedom (Pustejovsky, Hedges, & Shadish, 2014). `ci` is the interval of the unstandardized effect. With a prediction interval instead, the result is
# the prediction interval of the standardized effect.
standardize_effect <- function(estimate, ci, variance, variance_se) {
  df <- 2 * variance^2 / variance_se^2
  sd <- sqrt(variance)
  sd_ci <- sd * sqrt(df / stats::qchisq(c(0.975, 0.025), df))
  data.frame(estimate = (1 - 3 / (4 * df - 1)) * estimate / sd,
             ci_lwr = ratio_lower(estimate, ci[1], sd, sd_ci),
             ci_upr = -ratio_lower(-estimate, -ci[2], sd, sd_ci),
             sd = sd, sd_df = df)
}


# Lower limit of a ratio, from the intervals of its two parts (MOVER; Donner & Zou, 2012, Statistical Methods in Medical
# Research). It is above zero exactly when the lower limit of the numerator is, so the interval of a standardized effect
# always agrees with the p value of the effect.
#
# This is the value L at which the lower limit of `estimate - L * sd` is zero.
ratio_lower <- function(estimate, lower, sd, sd_ci) {
  sd_limit <- if (lower > 0) sd_ci[2] else sd_ci[1]
  a <- sd^2 - (sd_limit - sd)^2
  b <- estimate * sd
  c <- estimate^2 - (estimate - lower)^2
  # this form of the solution is also correct if a is zero or negative
  root <- sqrt(max(b^2 - a * c, 0))
  if (lower > 0) c / (b + root) else (b - root) / a
}

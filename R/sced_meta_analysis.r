#' Meta-analyse Hedges' g and Ruscio's A across participants
#'
#' Fits a random effects meta-analysis to the Hedges' g effect sizes provided by [sced_analysis()], treating each
#' participant as a study. Also estimates the mean Ruscio's A across participants, with a confidence interval.
#'
#' **Use [sced_multilevel()] instead if you can.** This two-step approach, of analysing each participant and then combining
#' the results, is a fallback for when that model cannot be used.
#'
#' **This analysis takes no account of time.** It counts anything that changes scores over time, such as natural recovery,
#' as part of the effect. In simulations of 6 participants who changed over time for reasons other than the intervention,
#' it was significant in 49 to 67% of studies, although the intervention did nothing. If participants started phase B at
#' different timepoints, use [sced_multilevel()] with `time = "calendar"` or `time = "linear"` instead, for which this was
#' about 5%. If they all started at the same timepoint, no analysis can separate the intervention from time, so
#' interpret the result only as a description of how much scores changed. See `vignette("multilevel-models")`. The function
#' gives a warning about this each time, and the text that it returns says that the result is not adjusted for time.
#'
#' By default, nobody is left out because of a baseline trend. `exclude_baseline_trend` does the same here as in
#' [sced_multilevel()]: choose it before you look at the data, and preregister the choice. There is no option to leave out
#' participants whose baseline is unusually variable.
#'
#' The model of Hedges' g is fitted by restricted maximum likelihood with [metafor::rma.uni()]. Its defaults were chosen for the
#' small numbers of participants and data points that are typical of Single Case Experimental Designs. The
#' simulations behind them are described in `vignette("analytic-choices")`.
#'
#' Ruscio's A is pooled differently, because its values pile up at the boundary of 1, where its sampling variance is
#' estimated as zero. The estimate is the mean A across participants. Its confidence interval comes from how much A
#' varies between participants, and is calculated on the logit scale so that it stays between 0 and 1. The *p* value
#' tests whether the mean differs from .50. There is no interval or *p* value if every participant has the same A, e.g.,
#' if no participant's phases overlap. The article
#' [Pooling Ruscio's A](https://ianhussey.github.io/sced/articles/pooling-ruscios-a.html) explains this choice and the
#' alternatives, with simulations.
#'
#' @param results Output of [sced_analysis()].
#' @param variance Which sampling variances to use. `"analytic"` uses the large sample variance of Hedges' g, evaluated at the mean effect size across participants, so that participants' weights depend on their number of data points and not on their effect size. `"bootstrap"` uses the bootstrapped standard errors of `sced_analysis(interval = "bootstrap")`, as versions before 0.3.0 did, and underestimates large effects when phases are short.
#' @param test How to calculate the confidence interval and *p* value. `"knha"` uses the Knapp-Hartung method, which accounts for the uncertainty in the estimated heterogeneity. `"z"` uses the normal distribution, as versions before 0.3.0 did, and produces intervals that are too narrow when there are few participants and heterogeneity between them.
#' @param ruscios_A_weights How to weight participants when calculating the mean Ruscio's A. `"equal"` gives every participant the same weight. `"random_effects"` gives more weight to participants with more data points, but less so the more that A varies between participants. This is more precise if A varies little and numbers of data points differ greatly, but is biased if the effect is related to the number of data points.
#'
#' @param exclude_baseline_trend Which participants to leave out because of a trend in their first phase A: `"none"`,
#' those whose scores were already `"increasing"` (if higher scores are an improvement), or already `"decreasing"` (if lower
#' scores are). See [sced_baseline_trend()]. This is about the scores as they are, also if you set `improvement` in
#' [sced_analysis()].
#'
#' @return A list with the following elements.
#' \describe{
#'   \item{data}{The `results` that were analysed, i.e., without any participants who were left out.}
#'   \item{median_median_difference_unstandardized_effect_size}{Median across participants of the difference in medians between phases.}
#'   \item{median_ruscios_A}{Median across participants of Ruscio's A.}
#'   \item{model_fit}{The fitted model, which can be passed to metafor's functions, such as [metafor::forest()].}
#'   \item{meta_analysed_standardized_effect_size}{Data frame with the pooled Hedges' g (`pred`), its standard error, its 95% confidence interval (`ci.lb`, `ci.ub`), and its 95% prediction interval (`pi.lb`, `pi.ub`).}
#'   \item{meta_analysed_ruscios_A}{Data frame with the number of participants (`k`), the mean Ruscio's A (`pred`), its 95% confidence interval (`ci.lb`, `ci.ub`), and the degrees of freedom (`df`) and *p* value (`pval`) of a t test against .50.}
#'   \item{meta_effect_size}{Text that reports the pooled Hedges' g.}
#'   \item{meta_ruscios_A}{Text that reports the mean Ruscio's A.}
#'   \item{meta_heterogeneity}{Text that reports the heterogeneity between participants.}
#' }
#' @seealso The article [Pooling Ruscio's A](https://ianhussey.github.io/sced/articles/pooling-ruscios-a.html) for the
#' method used for Ruscio's A, the options that were discarded, and the simulations that compare them. It is also
#' available with `vignette("pooling-ruscios-a")`. `vignette("analytic-choices")` covers the other choices.
#' @references
#' Hedges, L. V. (1982). Estimation of effect size from a series of independent experiments. *Psychological Bulletin, 92*(2), 490-499. \doi{10.1037/0033-2909.92.2.490}
#'
#' Knapp, G., & Hartung, J. (2003). Improved tests for a random effects meta-regression with a single covariate. *Statistics in Medicine, 22*(17), 2693-2710. \doi{10.1002/sim.1482}
#'
#' Newcombe, R. G. (2006). Confidence intervals for an effect size measure based on the Mann-Whitney statistic. Part 2: Asymptotic methods and evaluation. *Statistics in Medicine, 25*(4), 559-573. \doi{10.1002/sim.2324}
#'
#' Tipton, E. (2015). Small sample adjustments for robust variance estimation with meta-regression. *Psychological Methods, 20*(3), 375-393. \doi{10.1037/met0000011}
#'
#' Viechtbauer, W. (2010). Conducting meta-analyses in R with the metafor package. *Journal of Statistical Software, 36*(3), 1-48. \doi{10.18637/jss.v036.i03}
#' @export
#' @examples
#' results <- sced_analysis(data = simulated_data)
#' # there is a warning that this is not adjusted for time
#' meta <- sced_meta_analysis(results = results)
#'
#' meta$meta_effect_size
#' meta$meta_ruscios_A
#' meta$meta_heterogeneity
#'
#' # forest plot
#' metafor::forest(meta$model_fit,
#'                 xlab = "Hedges' g",
#'                 addpred = TRUE,
#'                 header = c("Participant", "Hedges' g [95% CI]"))
sced_meta_analysis <- function(results,
                               variance = c("analytic", "bootstrap"),
                               test = c("knha", "z"),
                               ruscios_A_weights = c("equal", "random_effects"),
                               exclude_baseline_trend = c("none", "increasing", "decreasing")) {

  variance <- match.arg(variance)
  test <- match.arg(test)
  ruscios_A_weights <- match.arg(ruscios_A_weights)
  exclude_baseline_trend <- match.arg(exclude_baseline_trend)

  if (!is.data.frame(results) || !all(c("Participant", "n_A", "n_B", "ruscios_A", "hedges_g", "hedges_g_se") %in% names(results))) {
    stop("`results` must be the output of sced_analysis().", call. = FALSE)
  }
  if (variance == "bootstrap" && "interval_method" %in% names(results) && !all(results$interval_method == "bootstrap")) {
    stop("`variance = \"bootstrap\"` needs bootstrapped standard errors. Run sced_analysis() with `interval = \"bootstrap\"`.",
         call. = FALSE)
  }
  results <- dplyr::ungroup(results)
  if (exclude_baseline_trend != "none") {
    if (!"baseline_nap" %in% names(results)) {
      stop("`exclude_baseline_trend` needs the column `baseline_nap` of sced_analysis().", call. = FALSE)
    }
    trend <- classify_trend(results$baseline_nap)
    message_unchecked(results$Participant[is.na(trend)])
    results <- results[!trend %in% exclude_baseline_trend, ]
    left_out_text <- paste0(", leaving out ", sum(trend %in% exclude_baseline_trend), " with an ",
                            exclude_baseline_trend, " baseline")
    left_out_text <- sub("an decreasing", "a decreasing", left_out_text)
  } else {
    left_out_text <- ""
  }

  if (sum(!is.na(results$hedges_g)) < 2) {
    stop("At least two participants with a Hedges' g are needed for a meta-analysis.", call. = FALSE)
  }

  model_data <- results
  model_data$yi <- results$hedges_g
  model_data$vi <- if (variance == "analytic") {
    hedges_g_variance(mean(results$hedges_g, na.rm = TRUE), results$n_A, results$n_B)
  } else {
    results$hedges_g_se^2
  }

  meta_fit <- metafor::rma(yi = yi,
                           vi = vi,
                           data = model_data,
                           slab = as.character(Participant),
                           method = "REML",
                           test = test,
                           control = list(stepadj = 0.5, maxiter = 1000))

  predictions <- as.data.frame(stats::predict(meta_fit))
  median_median_difference <- stats::median(results$median_difference, na.rm = TRUE)
  median_ruscios_A <- stats::median(results$ruscios_A, na.rm = TRUE)

  meta_effect_string <-
    paste0("Meta analysis: N = ", meta_fit$k,
           ", unstandardized effect size (median median-difference) = ", format_number(median_median_difference),
           ", median Ruscio's A = ", format_number(median_ruscios_A),
           ", Hedges' g = ", format_number(predictions$pred),
           ", 95% CI [", format_number(predictions$ci.lb), ", ", format_number(predictions$ci.ub), "]",
           ", 95% PI [", format_number(predictions$pi.lb), ", ", format_number(predictions$pi.ub), "]",
           ", p ", format_pval_better(meta_fit$pval), ", not adjusted for time", left_out_text)

  pooled_A <- pool_ruscios_A(results$ruscios_A, results$n_A, results$n_B, weights = ruscios_A_weights)

  meta_ruscios_A_string <-
    paste0("Meta analysis: N = ", pooled_A$k,
           ", mean Ruscio's A = ", format_number(pooled_A$pred),
           if (is.na(pooled_A$ci.lb)) {
             ", 95% CI could not be calculated"
           } else {
             paste0(", 95% CI [", format_number(pooled_A$ci.lb), ", ", format_number(pooled_A$ci.ub), "]",
                    ", p ", format_pval_better(pooled_A$pval))
           },
           ", not adjusted for time", left_out_text)

  meta_heterogeneity_string <-
    paste0("Heterogeneity tests: Q(df = ", meta_fit$k - 1, ") = ", format_number(meta_fit$QE),
           ", p ", format_pval_better(meta_fit$QEp),
           ", tau^2 = ", format_number(meta_fit$tau2),
           ", I^2 = ", format_number(meta_fit$I2),
           ", H^2 = ", format_number(meta_fit$H2))

  warning("This meta-analysis is not adjusted for time, so any change over time, such as natural recovery, is counted as ",
          "part of the effect. Use sced_multilevel() with its `time` argument instead if you can. ",
          "See ?sced_meta_analysis.", call. = FALSE)

  list(data = results,
       median_median_difference_unstandardized_effect_size = median_median_difference,
       median_ruscios_A = median_ruscios_A,
       model_fit = meta_fit,
       meta_analysed_standardized_effect_size = predictions,
       meta_analysed_ruscios_A = pooled_A,
       meta_effect_size = meta_effect_string,
       meta_ruscios_A = meta_ruscios_A_string,
       meta_heterogeneity = meta_heterogeneity_string)
}

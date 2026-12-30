#' Meta-analyse Hedges' g across participants
#'
#' Fits a random effects meta-analysis to the Hedges' g effect sizes provided by [sced_analysis()], treating each
#' participant as a study.
#'
#' The model is fitted by restricted maximum likelihood with [metafor::rma.uni()]. Its defaults were chosen for the
#' small numbers of participants and data points that are typical of Single Case Experimental Designs. The
#' simulations behind them are described in `vignette("analytic-choices")`.
#'
#' Ruscio's A is not meta-analysed. Its values pile up at the boundary of 1, where its sampling variance is estimated
#' as zero, and simulations have found that the available workarounds do not have acceptable bias and coverage. The
#' median A across participants is returned as a descriptive statistic instead.
#'
#' @param results Output of [sced_analysis()].
#' @param baseline_trend_exclusion_criterion If a number, participants whose baseline trend (`trend_A`) has an absolute value greater than this are excluded. Useful for sensitivity analyses.
#' @param baseline_variance_exclude_outliers If `TRUE`, participants whose baseline was flagged as unusually variable are excluded. Requires that `sced_analysis()` was run with `assess_deviation_outliers = TRUE`. Useful for sensitivity analyses.
#' @param variance Which sampling variances to use. `"analytic"` uses the large sample variance of Hedges' g, evaluated at the mean effect size across participants, so that participants' weights depend on their number of data points and not on their effect size. `"bootstrap"` uses the bootstrapped standard errors, as versions before 0.3.0 did, and underestimates large effects when phases are short.
#' @param test How to calculate the confidence interval and *p* value. `"knha"` uses the Knapp-Hartung method, which accounts for the uncertainty in the estimated heterogeneity. `"z"` uses the normal distribution, as versions before 0.3.0 did, and produces intervals that are too narrow when there are few participants and heterogeneity between them.
#'
#' @return A list with the following elements.
#' \describe{
#'   \item{data}{The rows of `results` that remain after any exclusions.}
#'   \item{median_median_difference_unstandardized_effect_size}{Median across participants of the difference in medians between phases.}
#'   \item{median_ruscios_A}{Median across participants of Ruscio's A.}
#'   \item{model_fit}{The fitted model, which can be passed to metafor's functions, such as [metafor::forest()].}
#'   \item{meta_analysed_standardized_effect_size}{Data frame with the pooled Hedges' g (`pred`), its standard error, its 95% confidence interval (`ci.lb`, `ci.ub`), and its 95% prediction interval (`pi.lb`, `pi.ub`).}
#'   \item{meta_effect_size}{Text that reports the effect size.}
#'   \item{meta_heterogeneity}{Text that reports the heterogeneity between participants.}
#' }
#' @references
#' Hedges, L. V. (1982). Estimation of effect size from a series of independent experiments. *Psychological Bulletin, 92*(2), 490-499. \doi{10.1037/0033-2909.92.2.490}
#'
#' Knapp, G., & Hartung, J. (2003). Improved tests for a random effects meta-regression with a single covariate. *Statistics in Medicine, 22*(17), 2693-2710. \doi{10.1002/sim.1482}
#'
#' Viechtbauer, W. (2010). Conducting meta-analyses in R with the metafor package. *Journal of Statistical Software, 36*(3), 1-48. \doi{10.18637/jss.v036.i03}
#' @export
#' @examples
#' \donttest{
#' results <- sced_analysis(data = simulated_data)
#' meta <- sced_meta_analysis(results = results)
#'
#' meta$meta_effect_size
#' meta$meta_heterogeneity
#'
#' # forest plot
#' metafor::forest(meta$model_fit,
#'                 xlab = "Hedges' g",
#'                 addpred = TRUE,
#'                 header = c("Participant", "Hedges' g [95% CI]"))
#' }
sced_meta_analysis <- function(results,
                               baseline_trend_exclusion_criterion = NULL,
                               baseline_variance_exclude_outliers = FALSE,
                               variance = c("analytic", "bootstrap"),
                               test = c("knha", "z")) {

  variance <- match.arg(variance)
  test <- match.arg(test)

  if (!is.data.frame(results) || !all(c("Participant", "hedges_g", "hedges_g_se") %in% names(results))) {
    stop("`results` must be the output of sced_analysis().", call. = FALSE)
  }
  results <- dplyr::ungroup(results)

  if (!is.null(baseline_trend_exclusion_criterion)) {
    if (!is.numeric(baseline_trend_exclusion_criterion) || length(baseline_trend_exclusion_criterion) != 1) {
      stop("`baseline_trend_exclusion_criterion` must be a single number or NULL.", call. = FALSE)
    }
    # participants whose trend could not be calculated cannot be shown to meet the criterion
    results <- dplyr::filter(results, abs(trend_A) <= baseline_trend_exclusion_criterion)
  }

  if (isTRUE(baseline_variance_exclude_outliers)) {
    if (is.null(results[["deviation_A_likely_outlier"]]) || all(is.na(results$deviation_A_likely_outlier))) {
      stop("Baseline outliers were not assessed. Run sced_analysis() with `assess_deviation_outliers = TRUE`.",
           call. = FALSE)
    }
    results <- dplyr::filter(results, !(deviation_A_likely_outlier %in% TRUE))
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
           ", p ", format_pval_better(meta_fit$pval))

  meta_heterogeneity_string <-
    paste0("Heterogeneity tests: Q(df = ", meta_fit$k - 1, ") = ", format_number(meta_fit$QE),
           ", p ", format_pval_better(meta_fit$QEp),
           ", tau^2 = ", format_number(meta_fit$tau2),
           ", I^2 = ", format_number(meta_fit$I2),
           ", H^2 = ", format_number(meta_fit$H2))

  list(data = results,
       median_median_difference_unstandardized_effect_size = median_median_difference,
       median_ruscios_A = median_ruscios_A,
       model_fit = meta_fit,
       meta_analysed_standardized_effect_size = predictions,
       meta_effect_size = meta_effect_string,
       meta_heterogeneity = meta_heterogeneity_string)
}

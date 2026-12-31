#' Analyse each participant's data
#'
#' Calculates effect sizes and descriptive statistics for each participant in a Single Case Experimental Design with two conditions, such as A-B or ABAB.
#'
#' All intervals assume that the data points within a phase are independent of one another. Repeated
#' measurements of one person are often autocorrelated. Positive autocorrelation makes intervals
#' too narrow; see `vignette("analytic-choices")` for how large this effect can be. Use [sced_sensitivity()]
#' to check how strong autocorrelation would have to be to change each participant's result.
#'
#' The interval of Ruscio's A is Newcombe's (2006) method 5. It contains the values of A that the estimate does not
#' differ from significantly, so it has a sensible width even if the phases do not overlap. The interval of Hedges' g
#' comes from the noncentral t distribution, and is exact if scores are normally distributed with the same variance in
#' both phases. It is the same as that of [sced_sensitivity()] for an autocorrelation of 0. The article
#' [Intervals for effect sizes](https://ianhussey.github.io/sced/articles/effect-size-intervals.html) compares these with
#' the alternatives in simulations, and with the results of the SingleCaseES package.
#'
#' The results describe how much each participant's scores changed, and not why. They take no account of changes over
#' time that would have happened anyway.
#'
#' @section Why there are no *p* values:
#' Versions before 0.11.0 returned the *p* value of a permutation test for each participant. This was removed, and we
#' advise against calculating *p* values for individual participants in another way. They invite people to count how
#' many participants had a significant result, and to use that count to judge whether scores changed overall. This is
#' vote counting, and it is invalid: a non-significant result does not show that a participant did not change, and
#' adding participants can make the wrong conclusion more likely. Counting the intervals that exclude zero change is the
#' same mistake. See `vignette("uses-and-misuses")`.
#'
#' To summarize the change across participants, or to generalize beyond them, analyse them together:
#'
#' 1. Use the multilevel model, [sced_multilevel()]. Set its `time` argument to account for changes over time.
#' 2. Only if you cannot use that model, fall back on two steps: `sced_analysis()`, and then [sced_meta_analysis()].
#'    **This does not control for time**, so it counts anything that changes scores over time, such as natural recovery,
#'    as part of the effect.
#'
#' @section More than two phases:
#' In designs that withdraw and reintroduce the intervention, such as ABAB, phases are numbered from the changes in
#' `Condition` over time: A1, B1, A2, B2. The results compare all timepoints in condition A with all those in condition B.
#' Only the trends are for a single phase, the first of each condition. If scores differ between A1 and A2, e.g., because
#' the effect did not wear off, this is counted as variation within condition A, and makes Hedges' g smaller.
#' Use [sced_changes()] to see what happened at each change of phase, which is what these designs are for.
#'
#' @param data A data frame with one row per participant per timepoint, and the columns `Participant`, `Timepoint` (numeric), `Score` (numeric; your dependent variable), and `Condition` ("A" or "B", also if there are several phases of each, or "FU" for scores from a follow-up, which only [sced_followup()], [sced_plot()], and [sced_design()] use). Other columns are ignored. Rows with missing values in these columns are removed. See [simulated_data] for an example.
#' @param n_boots Number of bootstrapped resamples. Only used if `interval = "bootstrap"`.
#' @param invert_effect_sizes Deprecated. Use `improvement = "lower"` instead of `TRUE`.
#' @param adjust_probability_ceiling Deprecated, and has no effect.
#' @param assess_deviation_outliers If `TRUE`, flag participants whose baseline is unusually variable relative to that of the other participants. See `deviation_A_likely_outlier` below.
#' @param seed Seed for the bootstraps, so that results are reproducible. Only used if `interval = "bootstrap"`. Your session's random number generator is left as it was. Use `NULL` to use the session's generator.
#' @param interval How to calculate the standard errors and 95% confidence intervals of Ruscio's A and Hedges' g. `"analytic"` uses formulas (see Details). `"bootstrap"` uses bias corrected and accelerated bootstrapped intervals, as versions before 0.8.0 did. These are too narrow when phases are short, and need the bootES package to be installed.
#' @param improvement Whether `"higher"` or `"lower"` scores are an improvement. With `"lower"`, positive effects mean that scores were lower in phase B, so positive effects are always improvements. With `"higher"` or `NULL`, they mean that scores were higher in phase B. This applies to `median_difference`, `ruscios_A`, and `hedges_g`. It does not affect the trends.
#'
#' @return A tibble with one row per participant and the following columns.
#' \describe{
#'   \item{Participant}{Participant identifier.}
#'   \item{n_A, n_B}{Number of data points in each condition.}
#'   \item{deviation_A, deviation_B}{Median absolute deviation of the scores in each condition, scaled to be comparable with a standard deviation ([stats::mad()]).}
#'   \item{deviation_A_likely_outlier}{`TRUE` if the participant's baseline is unusually variable, or `NA` if this was not assessed. It is determined by a random effects meta-analysis of the log median absolute deviations in phase A, with the influence diagnostics of [metafor::influence.rma.uni()]. Participants are flagged if they are influential and their deviation is above average. It is a description, to be combined with inspection of the plot, and not a reason to exclude participants.}
#'   \item{trend_A, trend_B}{Slope of the ranked scores on the ranked timepoints within phase A and phase B (the first of each, if there are several). This equals Spearman's correlation when there are no tied scores. Trends in phase A make differences between phases difficult to interpret. The `_ci_lwr` and `_ci_upr` columns are 95% confidence intervals.}
#'   \item{baseline_nap}{How much the last three scores of the first phase A are above the earlier ones, from 0 to 1. The What Works Clearinghouse considers values above .85 a trend, if higher scores are an improvement, and below .15 if lower scores are. See [sced_baseline_trend()].}
#'   \item{autocorrelation}{Estimated correlation between the errors of adjacent measurements, corrected for bias in short phases and limited to the range from -.95 to .95. This is very imprecise for one participant, so interpret the pooled estimate of [sced_autocorrelation()] instead. `NA` if scores do not vary within phases.}
#'   \item{median_difference}{Median score in phase B minus median score in phase A. This is useful alongside Ruscio's A, which cannot distinguish between large and very large effects once the phases no longer overlap.}
#'   \item{ruscios_A}{Ruscio's (2008) A: the probability that a randomly selected data point in phase B is higher than a randomly selected data point in phase A, with ties counted as half. Ranges from 0 to 1, where 0.5 is no effect. Also known as the Non-overlap of All Pairs, the area under the curve, the common language effect size, and the probability of superiority. For normal data with equal variances, a Cohen's d of 1.5 corresponds to an A of about .86. The `_se` column is its standard error and `_ci_lwr` and `_ci_upr` its 95% confidence interval.}
#'   \item{hedges_g}{Hedges' g: the difference in means divided by the pooled within-phase standard deviation, corrected for bias in small samples. It is standardized by variation within one person, so it is not comparable with a Cohen's d from a group design, and Cohen's cutoffs for small, medium and large do not apply. The `_se` column is its standard error and `_ci_lwr` and `_ci_upr` its 95% confidence interval. Returned as 0 with no interval if all scores are identical, and as `NA` if scores do not vary within either phase but differ between them.}
#'   \item{interval_method}{The value of `interval`, for your records.}
#' }
#' @seealso [sced_multilevel()] to analyse all participants together, [sced_changes()] for designs with more than two phases, [sced_plot()] and [sced_plot_brinley()] to plot the data, [sced_meta_analysis()] to combine participants if a multilevel model cannot be used, and the article
#' [Pooling Ruscio's A](https://ianhussey.github.io/sced/articles/pooling-ruscios-a.html) for how Ruscio's A is combined.
#' @references
#' Hedges, L. V. (1981). Distribution theory for Glass's estimator of effect size and related estimators. *Journal of Educational Statistics, 6*(2), 107-128. \doi{10.3102/10769986006002107}
#'
#' Newcombe, R. G. (2006). Confidence intervals for an effect size measure based on the Mann-Whitney statistic. Part 2: Asymptotic methods and evaluation. *Statistics in Medicine, 25*(4), 559-573. \doi{10.1002/sim.2324}
#'
#' Ruscio, J. (2008). A probability-based measure of effect size: Robustness to base rates and other factors. *Psychological Methods, 13*(1), 19-30. \doi{10.1037/1082-989X.13.1.19}
#' @export
#' @examples
#' results <- sced_analysis(data = simulated_data)
#' round_df(results, 2)
sced_analysis <- function(data,
                          n_boots = 2000,
                          invert_effect_sizes = FALSE,
                          adjust_probability_ceiling = FALSE,
                          assess_deviation_outliers = FALSE,
                          seed = 1,
                          interval = c("analytic", "bootstrap"),
                          improvement = NULL) {

  interval <- match.arg(interval)
  invert <- lower_is_improvement(improvement, invert_effect_sizes)
  if (interval == "bootstrap" && !requireNamespace("bootES", quietly = TRUE)) {
    stop("`interval = \"bootstrap\"` needs the bootES package. Install it with install.packages(\"bootES\"), ",
         "or use the default, `interval = \"analytic\"`.", call. = FALSE)
  }

  if (!isFALSE(adjust_probability_ceiling)) {
    warning("`adjust_probability_ceiling` is deprecated and has no effect.", call. = FALSE)
  }

  data <- check_sced_data(data)

  descriptives <- data |>
    dplyr::group_by(Participant) |>
    dplyr::summarize(n_A = sum(Condition == "A"),
                     n_B = sum(Condition == "B"),
                     deviation_A = stats::mad(Score[Condition == "A"]),
                     deviation_B = stats::mad(Score[Condition == "B"]),
                     deviation_A_likely_outlier = NA,
                     baseline_nap = baseline_nap(Score[Phase == "A1"]),
                     autocorrelation = estimate_autocorrelation(list(data.frame(Score, Phase))),
                     median_difference = stats::median(Score[Condition == "B"]) -
                       stats::median(Score[Condition == "A"]),
                     .groups = "drop")

  if (assess_deviation_outliers) {
    descriptives$deviation_A_likely_outlier <-
      flag_deviation_outliers(descriptives$deviation_A, descriptives$n_A)
  }

  # of the first phase of each condition, as a trend cannot run through separate phases
  trends <- data |>
    dplyr::filter(Phase %in% c("A1", "B1")) |>
    dplyr::group_by(Participant, Condition) |>
    dplyr::group_modify(~ rank_trend(.x$Score, .x$Timepoint)) |>
    dplyr::ungroup() |>
    tidyr::pivot_wider(names_from = Condition,
                       values_from = c(estimate, ci_lwr, ci_upr),
                       names_glue = "trend_{Condition}_{.value}") |>
    dplyr::rename(trend_A = trend_A_estimate,
                  trend_B = trend_B_estimate)

  effect_sizes <- with_local_seed(seed, {

    hedges_g <- data |>
      dplyr::group_by(Participant) |>
      dplyr::group_modify(~ if (interval == "analytic") {
        hedges_g_analytic(.x$Score, .x$Condition, participant = .y$Participant)
      } else {
        hedges_g_boot(.x$Score, .x$Condition, n_boots = n_boots, participant = .y$Participant)
      }) |>
      dplyr::ungroup()

    ruscios_A <- data |>
      dplyr::group_by(Participant) |>
      dplyr::group_modify(~ if (interval == "analytic") {
        ruscios_A_analytic(.x$Score, .x$Condition)
      } else {
        ruscios_A_boot(.x, B = n_boots, seed = seed)
      }) |>
      dplyr::ungroup()

    dplyr::left_join(hedges_g, ruscios_A, by = "Participant")
  })

  results <- descriptives |>
    dplyr::left_join(trends, by = "Participant") |>
    dplyr::left_join(effect_sizes, by = "Participant") |>
    dplyr::mutate(interval_method = interval)

  if (invert) {
    results <- results |>
      dplyr::mutate(median_difference = -median_difference,
                    ruscios_A = 1 - ruscios_A,
                    ruscios_A_ci = 1 - ruscios_A_ci_lwr,
                    ruscios_A_ci_lwr = 1 - ruscios_A_ci_upr,
                    ruscios_A_ci_upr = ruscios_A_ci,
                    hedges_g = -hedges_g,
                    hedges_g_ci = -hedges_g_ci_lwr,
                    hedges_g_ci_lwr = -hedges_g_ci_upr,
                    hedges_g_ci_upr = hedges_g_ci)
  }

  dplyr::select(results,
                Participant, n_A, n_B,
                deviation_A, deviation_B, deviation_A_likely_outlier,
                trend_A, trend_A_ci_lwr, trend_A_ci_upr, baseline_nap,
                trend_B, trend_B_ci_lwr, trend_B_ci_upr,
                autocorrelation,
                median_difference,
                ruscios_A, ruscios_A_se, ruscios_A_ci_lwr, ruscios_A_ci_upr,
                hedges_g, hedges_g_se, hedges_g_ci_lwr, hedges_g_ci_upr,
                interval_method)
}

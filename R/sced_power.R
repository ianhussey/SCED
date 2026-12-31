#' Plan a study by simulation
#'
#' Estimates how often a planned study would find an effect. It simulates many studies with [simulate_data()], analyses
#' each one, and counts how many are significant. It does this both with the effect that you expect, which gives the
#' **power**, and with an average effect of zero, which gives the **false positives**.
#'
#' Check the false positives first. If they are clearly above `alpha`, the design and analysis cannot separate the
#' intervention from other changes, and the power means nothing. This happens, e.g., if scores change over time
#' (`trend`) and time is left out of the model.
#'
#' All sizes are in units of the standard deviation of one participant's scores within a phase. Effects standardized in
#' this way are often much larger than those of group designs. Results are only as good as these guesses, so try several,
#' including pessimistic ones. In particular, `sd_effect` and `autocorrelation` are rarely 0 in real data. If the
#' effect is likely to build up gradually, set `buildup`, as this can greatly reduce power. Any change over time is a
#' straight line, so real power is likely to be lower.
#'
#' With 200 simulated studies, estimates are accurate to about 7 percentage points. Use more for the final design. For 6
#' participants with 20 timepoints, it takes roughly 10 seconds per 100 studies.
#'
#' The randomization test asks whether the intervention affects anyone. If `sd_effect` is not 0, some people are affected
#' even when the average effect is zero, so its proportion of false positives can be somewhat higher than `alpha`.
#'
#' See `vignette("plan-a-study")` for a guide.
#'
#' @inheritParams simulate_data
#' @param participants Number of participants. At least three for the multilevel model.
#' @param cohens_d The true mean effect to detect. If `buildup` is more than 1, this is its full size, and the mean over
#' phase B is smaller.
#' @param analysis `"multilevel"` for [sced_multilevel()], `"randomization"` for [sced_randomization_test()], or both.
#' The randomization test needs starts that differ between participants.
#' @param time How the multilevel model accounts for time. See [sced_multilevel()].
#' @param effect Whether the multilevel model assumes an `"immediate"` or a `"gradual"` effect. See [sced_multilevel()].
#' This is how the data are analysed. Use `buildup` for how they are simulated.
#' @param n_studies Number of studies to simulate.
#' @param alpha Two-sided significance level.
#' @param seed Seed for the simulation. Your session's random number generator is left as it was. Use `NULL` to use the
#' session's generator.
#' @return A data frame with one row per analysis, and the following columns.
#' \describe{
#'   \item{analysis}{The analysis.}
#'   \item{power}{Proportion of studies that were significant when the true mean effect was `cohens_d`, with its 95% confidence interval (`power_ci_lwr`, `power_ci_upr`), which reflects the limited number of simulated studies.}
#'   \item{false_positives}{Proportion that were significant when the true mean effect was 0, with its 95% confidence interval.}
#'   \item{ci_width}{Median width of the 95% confidence interval of the effect, to judge how precise the estimate would be. `NA` for the randomization test, which gives none.}
#'   \item{failed}{Proportion of simulated studies whose model could not be fitted. They are left out of the other columns.}
#' }
#' @seealso [sced_assign_starts()] to randomly assign participants to starts, and [power_meta()] for the power of the
#' meta-analysis, which takes no account of time.
#' @export
#' @examples
#' # 6 participants with 20 timepoints each, who start the intervention at different ones.
#' # far fewer studies than you should use, so that the example runs quickly
#' baseline <- c(5, 7, 9, 11, 13, 15)
#' sced_power(participants = 6, timepoints_a = baseline, timepoints_b = 20 - baseline, cohens_d = 1.5,
#'            trend = 0.05, sd_baseline = 1, sd_effect = 0.4, n_studies = 5)
sced_power <- function(participants, timepoints_a, timepoints_b, cohens_d, autocorrelation = 0.2, design = "AB",
                       trend = 0, sd_baseline = 1, sd_effect = 0.5, analysis = "multilevel",
                       time = c("linear", "calendar", "none"), n_studies = 200, alpha = 0.05, seed = 1,
                       buildup = 1, effect = c("immediate", "gradual")) {

  time <- match.arg(time)
  assumed <- match.arg(effect)
  analysis <- match.arg(analysis, c("multilevel", "randomization"), several.ok = TRUE)
  if (!is.numeric(n_studies) || length(n_studies) != 1 || is.na(n_studies) || n_studies < 1) {
    stop("`n_studies` must be a single positive number.", call. = FALSE)
  }
  if (!is.numeric(alpha) || length(alpha) != 1 || is.na(alpha) || alpha <= 0 || alpha >= 1) {
    stop("`alpha` must be a single number between 0 and 1.", call. = FALSE)
  }

  # p value and width of the interval from each analysis (columns) of one study
  analyse <- function(data) {
    vapply(analysis, function(name) {
      if (name == "multilevel") {
        effect <- sced_multilevel(data, time = time, effect = assumed)$effect
        c(effect$p, effect$ci_upr - effect$ci_lwr)
      } else {
        c(sced_randomization_test(data, max_assignments = 1000, seed = NULL)$p, NA)
      }
    }, numeric(2))
  }

  simulate_studies <- function(effect) {
    replicate(n_studies, {
      data <- simulate_data(participants, timepoints_a, timepoints_b, cohens_d = effect,
                            autocorrelation = autocorrelation, design = design, trend = trend,
                            sd_baseline = sd_baseline, sd_effect = sd_effect, buildup = buildup)
      tryCatch(analyse(data), error = function(e) {
        problem <<- conditionMessage(e)
        matrix(NA_real_, 2, length(analysis))
      })
    }, simplify = "array")
  }

  problem <- NULL
  studies <- with_local_seed(seed, list(effect = simulate_studies(cohens_d), none = simulate_studies(0)))
  if (all(is.na(studies$effect[1, , ]))) {
    stop("No simulated study could be analysed: ", problem, call. = FALSE)
  }

  proportion <- function(p) {
    p <- p[!is.na(p)]
    if (length(p) == 0) {
      return(rep(NA_real_, 3))
    }
    unname(c(mean(p <= alpha), stats::binom.test(sum(p <= alpha), length(p))$conf.int))
  }

  results <- lapply(seq_along(analysis), function(i) {
    power <- proportion(studies$effect[1, i, ])
    false_positives <- proportion(studies$none[1, i, ])
    data.frame(analysis = if (analysis[i] == "multilevel") {
                 paste0("sced_multilevel(time = \"", time, "\"", if (assumed == "gradual") ", effect = \"gradual\"", ")")
               } else {
                 "sced_randomization_test()"
               },
               power = power[1], power_ci_lwr = power[2], power_ci_upr = power[3],
               false_positives = false_positives[1],
               false_positives_ci_lwr = false_positives[2], false_positives_ci_upr = false_positives[3],
               ci_width = if (analysis[i] == "multilevel") stats::median(studies$effect[2, i, ], na.rm = TRUE) else NA_real_,
               failed = mean(is.na(c(studies$effect[1, i, ], studies$none[1, i, ]))))
  })
  do.call(rbind, results)
}

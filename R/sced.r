#' @details
#' Use [sced_template()] to get an Excel template for your data, and [sced_read()] to load it.
#' Use [sced_plot()] to plot each participant's data, [sced_plot_brinley()] to compare all participants' changes in one
#' plot, [sced_multilevel()] to analyse all participants together, [sced_analysis()] to describe each participant's change,
#' [sced_design()] to describe the design, [sced_plot_residuals()] to check the model, [sced_changes()] to compare consecutive phases in designs such as ABAB, and [sced_meta_analysis()] to combine
#' participants if a multilevel model cannot be used. The included dataset [simulated_data] shows the format that data must be in.
#' See `vignette("sced")` for a worked example, or use [sced_app()] to plot and analyse data without writing code.
#' @keywords internal
#' @importFrom utils globalVariables
"_PACKAGE"

# column names used in dplyr and ggplot2 calls
globalVariables(c(
  "Participant", "Timepoint", "Score", "Condition",
  "trend_A", "trend_A_ci_lwr", "trend_A_ci_upr", "trend_A_estimate",
  "trend_B", "trend_B_ci_lwr", "trend_B_ci_upr", "trend_B_estimate",
  "estimate", "ci_lwr", "ci_upr", "both", "n_A", "n_B",
  "autocorrelation", "deviation_A", "deviation_B", "deviation_A_likely_outlier", "median_difference",
  "ruscios_A", "ruscios_A_se", "ruscios_A_ci", "ruscios_A_ci_lwr", "ruscios_A_ci_upr",
  "hedges_g", "hedges_g_se", "hedges_g_ci", "hedges_g_ci_lwr", "hedges_g_ci_upr",
  "Phase", "change", "n_before", "n_after", "yi", "vi", "median_score", "phase_mad", "intervention_point",
  "first", "last", "start", "end", "lwr", "upr", "reference",
  "condition_change", "score_A", "score_B", "mad_A", "mad_B", "interval_method", "without_score",
  "change_lwr", "change_upr", "p", "scores", "measured", "next_phase", "x", "residual"
))

# Package index

## Getting started

Get your data into R

- [`sced_template()`](https://ianhussey.github.io/sced/reference/sced_template.md)
  : Save a template to enter your data in
- [`sced_read()`](https://ianhussey.github.io/sced/reference/sced_read.md)
  : Load your data from an Excel or .csv file
- [`run_app()`](https://ianhussey.github.io/sced/reference/run_app.md)
  [`list_apps()`](https://ianhussey.github.io/sced/reference/run_app.md)
  : Open the app, to plot and analyse data without writing code

## Analysis

The main workflow

- [`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md)
  : Plot each participant's data
- [`sced_plot_brinley()`](https://ianhussey.github.io/sced/reference/sced_plot_brinley.md)
  : Plot all participants' changes in one modified Brinley plot
- [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  : Fit one multilevel model to all participants' data
- [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
  : Analyse each participant's data

## Follow-up

Whether changes lasted

- [`sced_followup()`](https://ianhussey.github.io/sced/reference/sced_followup.md)
  : Estimate the change from baseline to follow-up

## Reporting

Check the model and describe the study

- [`sced_design()`](https://ianhussey.github.io/sced/reference/sced_design.md)
  : Describe the design as it was carried out
- [`sced_baseline_trend()`](https://ianhussey.github.io/sced/reference/sced_baseline_trend.md)
  : Check each participant's baseline for a trend
- [`sced_plot_residuals()`](https://ianhussey.github.io/sced/reference/sced_plot_residuals.md)
  : Check the assumptions of the multilevel model
- [`sced_variation()`](https://ianhussey.github.io/sced/reference/sced_variation.md)
  : Confidence intervals for how much participants vary

## Two step analysis

The fallback if a multilevel model cannot be used. It does not control
for time.

- [`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md)
  : Meta-analyse Hedges' g and Ruscio's A across participants

## Autocorrelation

Check how much results depend on the assumption of independence

- [`sced_autocorrelation()`](https://ianhussey.github.io/sced/reference/sced_autocorrelation.md)
  : Estimate autocorrelation, pooled across participants
- [`sced_sensitivity()`](https://ianhussey.github.io/sced/reference/sced_sensitivity.md)
  : Check how each participant's results depend on autocorrelation

## Multiple baseline designs

A test that accounts for changes over time without a model

- [`sced_randomization_test()`](https://ianhussey.github.io/sced/reference/sced_randomization_test.md)
  : Randomization test for multiple baseline designs

## More than two phases

Designs that withdraw the intervention, such as ABAB

- [`sced_changes()`](https://ianhussey.github.io/sced/reference/sced_changes.md)
  : Compare consecutive phases in ABAB and similar designs

## Effect size

- [`ruscios_A_boot()`](https://ianhussey.github.io/sced/reference/ruscios_A_boot.md)
  : Bootstrapped Ruscio's A for one participant

## Planning and example data

Assign starts, and check a design before you run it

- [`sced_assign_starts()`](https://ianhussey.github.io/sced/reference/sced_assign_starts.md)
  : Randomly assign participants to starts of the intervention
- [`sced_power()`](https://ianhussey.github.io/sced/reference/sced_power.md)
  : Plan a study by simulation
- [`power_meta()`](https://ianhussey.github.io/sced/reference/power_meta.md)
  : Power analysis for the meta-analysis
- [`simulate_data()`](https://ianhussey.github.io/sced/reference/simulate_data.md)
  : Simulate SCED data
- [`simulated_data`](https://ianhussey.github.io/sced/reference/simulated_data.md)
  : Simulated A-B SCED data

## Formatting

- [`format_pval_better()`](https://ianhussey.github.io/sced/reference/format_pval_better.md)
  : Format p values for reporting
- [`round_df()`](https://ianhussey.github.io/sced/reference/round_df.md)
  : Round all numeric columns of a data frame

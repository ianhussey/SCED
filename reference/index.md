# Package index

## Getting started

Get your data into R

- [`sced_template()`](https://ianhussey.github.io/sced/reference/sced_template.md)
  : Save a template to enter your data in
- [`sced_read()`](https://ianhussey.github.io/sced/reference/sced_read.md)
  : Load your data from an Excel or .csv file

## Analysis

The main workflow, from data to meta-analysis

- [`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md)
  : Plot each participant's data
- [`sced_plot_brinley()`](https://ianhussey.github.io/sced/reference/sced_plot_brinley.md)
  : Plot all participants' changes in one modified Brinley plot
- [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
  : Analyse each participant's data
- [`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md)
  : Meta-analyse Hedges' g and Ruscio's A across participants

## Autocorrelation

Check how much results depend on the assumption of independence

- [`sced_autocorrelation()`](https://ianhussey.github.io/sced/reference/sced_autocorrelation.md)
  : Estimate autocorrelation, pooled across participants
- [`sced_sensitivity()`](https://ianhussey.github.io/sced/reference/sced_sensitivity.md)
  : Check how each participant's results depend on autocorrelation

## Multiple baseline designs

Models and tests that account for changes over time

- [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  : Fit one multilevel model to all participants' data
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

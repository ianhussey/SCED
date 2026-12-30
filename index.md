# sced

sced is an R package to plot, analyse, and meta-analyse data from A-B
Single Case Experimental Designs, where each participant is measured
repeatedly before (A) and after (B) an intervention.

**A single baseline A-B design cannot tell you whether an intervention
works, only whether scores changed.** Read [uses and misuses of
SCED](https://ianhussey.github.io/sced/articles/uses-and-misuses.html)
before you use this package.

## Installation

``` r

# install.packages("remotes")
remotes::install_github("ianhussey/sced")
```

## Usage

Data needs one row per participant per timepoint, with the columns
`Participant`, `Timepoint`, `Score`, and `Condition` (“A” or “B”).

``` r

library(sced)

# plot each participant
sced_plot(simulated_data)

# permutation test and effect sizes for each participant
results <- sced_analysis(simulated_data)

# random effects meta-analysis across participants
meta <- sced_meta_analysis(results)
meta$meta_effect_size
metafor::forest(meta$model_fit)
```

![Plot of six participants’ scores over time, with the start of the
intervention marked](reference/figures/plot.png)

Plot of six participants’ scores over time, with the start of the
intervention marked

See the [worked
example](https://ianhussey.github.io/sced/articles/sced.html) for a full
analysis, and [analytic
choices](https://ianhussey.github.io/sced/articles/analytic-choices.html)
for the reasoning behind the methods and their limits. [Pooling Ruscio’s
A](https://ianhussey.github.io/sced/articles/pooling-ruscios-a.html)
compares ways of combining Ruscio’s A across participants.

## Functions

| Function | Purpose |
|----|----|
| [`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md) | Plot each participant’s scores, with medians and trends for each phase |
| [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md) | For each participant: permutation test, median difference, Ruscio’s A, Hedges’ g, and baseline trend and variability |
| [`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md) | Random effects meta-analysis of Hedges’ g, and mean Ruscio’s A, across participants |
| [`sced_autocorrelation()`](https://ianhussey.github.io/sced/reference/sced_autocorrelation.md) | Estimate autocorrelation, pooled across participants |
| [`sced_sensitivity()`](https://ianhussey.github.io/sced/reference/sced_sensitivity.md) | Check how strong autocorrelation would have to be to change each participant’s result |
| [`power_meta()`](https://ianhussey.github.io/sced/reference/power_meta.md) | Approximate power of the meta-analysis |
| [`simulate_data()`](https://ianhussey.github.io/sced/reference/simulate_data.md) | Simulate data to try out an analysis |
| [`ruscios_A_boot()`](https://ianhussey.github.io/sced/reference/ruscios_A_boot.md) | Ruscio’s A and its bootstrapped interval, for one participant |
| [`format_pval_better()`](https://ianhussey.github.io/sced/reference/format_pval_better.md), [`round_df()`](https://ianhussey.github.io/sced/reference/round_df.md) | Format results for reporting |

**The tests and intervals assume that measurements within a phase are
independent.** Repeated measurements of one person are often
autocorrelated, which makes *p* values too small. Use
[`sced_sensitivity()`](https://ianhussey.github.io/sced/reference/sced_sensitivity.md)
to check how much your results depend on this, and see [analytic
choices](https://ianhussey.github.io/sced/articles/analytic-choices.html#autocorrelation).
To model autocorrelation, trends, and variation between participants
together, use the [scdhlm](https://jepusto.github.io/scdhlm/) package.

## Upgrading

The package was called `SCED` until version 0.5.0. If you have the old
version, run `remove.packages("SCED")` before you install this one.

Version 0.3.0 changes some results, including the default meta-analysis.
Versions 0.2 and 0.2.1 reported Ruscio’s A in the wrong direction. See
the [changelog](https://ianhussey.github.io/sced/news/) before comparing
results between versions.

## Citation

Hussey, I. (2025). sced: An R package for simple and robust
visualization, analysis, and meta-analysis of A-B Single Case
Experimental Designs. <https://github.com/ianhussey/sced>

## License

MIT

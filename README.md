# SCED

<!-- badges: start -->
[![R-CMD-check](https://github.com/ianhussey/SCED/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/ianhussey/SCED/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

SCED is an R package to plot, analyse, and meta-analyse data from A-B Single Case Experimental Designs, where each participant is measured repeatedly before (A) and after (B) an intervention.

## Installation

```r
# install.packages("remotes")
remotes::install_github("ianhussey/SCED")
```

## Usage

Data needs one row per participant per timepoint, with the columns `Participant`, `Timepoint`, `Score`, and `Condition` ("A" or "B").

```r
library(SCED)

# plot each participant
sced_plot(simulated_data)

# permutation test and effect sizes for each participant
results <- sced_analysis(simulated_data)

# random effects meta-analysis across participants
meta <- sced_meta_analysis(results)
meta$meta_effect_size
metafor::forest(meta$model_fit)
```

![Plot of six participants' scores over time, with the start of the intervention marked](man/figures/plot.png)

See the [worked example](https://ianhussey.github.io/SCED/articles/SCED.html) for a full analysis, and [analytic choices](https://ianhussey.github.io/SCED/articles/analytic-choices.html) for the reasoning behind the methods and their limits.

## Functions

| Function | Purpose |
|---|---|
| `sced_plot()` | Plot each participant's scores, with medians and trends for each phase |
| `sced_analysis()` | For each participant: permutation test, median difference, Ruscio's A, Hedges' g, and baseline trend and variability |
| `sced_meta_analysis()` | Random effects meta-analysis of Hedges' g across participants |
| `sced_autocorrelation()` | Estimate autocorrelation, pooled across participants |
| `sced_sensitivity()` | Check how strong autocorrelation would have to be to change each participant's result |
| `power_meta()` | Approximate power of the meta-analysis |
| `simulate_data()` | Simulate data to try out an analysis |
| `ruscios_A_boot()` | Ruscio's A and its bootstrapped interval, for one participant |
| `format_pval_better()`, `round_df()` | Format results for reporting |

**The tests and intervals assume that measurements within a phase are independent.** Repeated measurements of one person are often autocorrelated, which makes *p* values too small. Use `sced_sensitivity()` to check how much your results depend on this, and see [analytic choices](https://ianhussey.github.io/SCED/articles/analytic-choices.html#autocorrelation). To model autocorrelation, trends, and variation between participants together, use the [scdhlm](https://jepusto.github.io/scdhlm/) package.

## Upgrading

Version 0.3.0 changes some results, including the default meta-analysis. Versions 0.2 and 0.2.1 reported Ruscio's A in the wrong direction. See the [changelog](https://ianhussey.github.io/SCED/news/) before comparing results between versions.

## Citation

Hussey, I. (2025). SCED: An R package for simple and robust visualization, analysis, and meta-analysis of A-B Single Case Experimental Designs. https://github.com/ianhussey/SCED

## License

MIT

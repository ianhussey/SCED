# sced

sced is an R package to plot, analyse, and meta-analyse data from Single
Case Experimental Designs, where each participant is measured repeatedly
in different phases, e.g., before (A) and after (B) the start of an
intervention.

**A single baseline A-B design cannot tell you whether an intervention
works, only whether scores changed.** Read [uses and misuses of
SCED](https://ianhussey.github.io/sced/articles/uses-and-misuses.html)
before you use this package.

![Plot of six participants' scores over time, one panel each. A dotted
vertical line marks the start of the intervention, and lines show the
median and trend of each phase](reference/figures/plot.png)

*Example data from six simulated participants, plotted with
[`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md).
Dotted lines mark the start of the intervention, dashed lines are the
median of each phase, and straight solid lines are the trend within each
phase.*

## Installation

``` r

# install.packages("remotes")
remotes::install_github("ianhussey/sced")
```

## Enter your data

**[Download the Excel
template](https://github.com/ianhussey/sced/raw/master/inst/extdata/sced_template.xlsx)**,
or save a copy from R:

``` r

library(sced)

sced_template("my_data.xlsx")
```

Fill it in with one row per participant per timepoint, save it, and load
it:

``` r

my_data <- sced_read("my_data.xlsx")
```

[`sced_read()`](https://ianhussey.github.io/sced/reference/sced_read.md)
checks the data, and tells you which rows to look at if something is
wrong. See [enter your
data](https://ianhussey.github.io/sced/articles/enter-your-data.html)
for a guide.

## Usage

These examples use data that is included in the package,
`simulated_data`. Use `my_data` instead for your own.

Plot each participant, as above:

``` r

sced_plot(simulated_data)
```

Compare all participants in one modified Brinley plot. Each point is a
participant, and points on the diagonal did not change. The diamond is
the mean change, estimated with a multilevel model, and its 95%
confidence interval. The dashed line is the 95% prediction interval, for
the change of a new participant. The grey lines are the intervals of
each participant’s own change:

``` r

sced_plot_brinley(simulated_data, time = "calendar", improvement = "higher", important_change = 1)
```

![Modified Brinley plot of phase B means against phase A means. All six
participants and the mean change are above the diagonal, in the area for
improvements of more than 1 point, and no interval crosses the
diagonal](reference/figures/brinley.png)

The participants started the intervention at different times, so
`time = "calendar"` adjusts the mean change for changes over time that
they share. The plot can also mark a clinical cutoff, and check whether
scores were already changing during the baseline. See the [worked
example](https://ianhussey.github.io/sced/articles/sced.html#compare-participants-in-one-plot).

Run a permutation test and calculate effect sizes for each participant:

``` r

results <- sced_analysis(simulated_data)
```

These are the main columns of the results, rounded, with 95% confidence
intervals in brackets. Ruscio’s A is the chance that a randomly selected
score from phase B is higher than one from phase A.

| Participant | *p* | Median difference | Ruscio’s A | Hedges’ g |
|----|----|----|----|----|
| 1 | .0118 | 1.81 | 0.80 \[0.58, 0.91\] | 1.04 \[0.25, 1.86\] |
| 2 | \< .0001 | 2.42 | 0.89 \[0.68, 0.96\] | 1.89 \[1.02, 2.85\] |
| 3 | .0001 | 1.59 | 0.92 \[0.73, 0.97\] | 1.71 \[0.90, 2.60\] |
| 4 | .0025 | 1.67 | 0.84 \[0.64, 0.93\] | 1.16 \[0.40, 1.96\] |
| 5 | \< .0001 | 2.75 | 0.96 \[0.78, 0.99\] | 2.17 \[1.26, 3.17\] |
| 6 | \< .0001 | 2.15 | 0.95 \[0.76, 0.99\] | 2.17 \[1.26, 3.17\] |

Combine the participants in a random effects meta-analysis:

``` r

meta <- sced_meta_analysis(results)
meta$meta_effect_size
```

> Meta analysis: N = 6, unstandardized effect size (median
> median-difference) = 1.98, median Ruscio’s A = 0.90, Hedges’ g = 1.68,
> 95% CI \[1.17, 2.20\], 95% PI \[0.90, 2.47\], p = .0004

``` r

metafor::forest(meta$model_fit, xlab = "Hedges' g", addpred = TRUE,
                header = c("Participant", "Hedges' g [95% CI]"))
```

![Forest plot of Hedges' g for the six participants, with a
meta-analysed effect of 1.68, 95% CI 1.17 to
2.20](reference/figures/forest.png)

The intervals for each participant differ from those in the table
because the meta-analysis calculates them in another way.

**The tests and intervals assume that measurements within a phase are
independent.** Repeated measurements of one person are often
autocorrelated, which makes *p* values too small. Use
[`sced_sensitivity()`](https://ianhussey.github.io/sced/reference/sced_sensitivity.md)
to check how much your results depend on this, and see [analytic
choices](https://ianhussey.github.io/sced/articles/analytic-choices.html#autocorrelation).
To model autocorrelation, time, and variation between participants
together, use
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md).

**If participants started the intervention at different times**, i.e.,
in a multiple baseline design, use
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
with its `time` argument, instead of the meta-analysis. If they were
randomly assigned to their starts, also use
[`sced_randomization_test()`](https://ianhussey.github.io/sced/reference/sced_randomization_test.md).
These account for changes over time, such as natural recovery, that
[`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md)
counts as part of the effect. In simulations where scores changed but
the intervention did nothing, the meta-analysis was significant in
49-67% of studies, and
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
with time in the model in 5-6%. See [From SCED to multilevel
modeling](https://ianhussey.github.io/sced/articles/multilevel-models.html).

**If you withdrew the intervention and started it again**, as in an ABAB
design, use
[`sced_changes()`](https://ianhussey.github.io/sced/reference/sced_changes.md)
to see whether scores followed it each time. See [ABAB
designs](https://ianhussey.github.io/sced/articles/abab.html).

Most analyses need only
[`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md),
[`sced_plot_brinley()`](https://ianhussey.github.io/sced/reference/sced_plot_brinley.md),
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md),
[`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md),
and
[`sced_sensitivity()`](https://ianhussey.github.io/sced/reference/sced_sensitivity.md).
The [reference page](https://ianhussey.github.io/sced/reference/) lists
every function, including those for power analysis and simulating data.

## Which page do I need?

- [Uses and misuses of
  SCED](https://ianhussey.github.io/sced/articles/uses-and-misuses.html):
  what an A-B design can and cannot show. Read this first.
- [Enter your
  data](https://ianhussey.github.io/sced/articles/enter-your-data.html):
  how to fill in the template and load it. No experience with R is
  needed.
- [Worked example](https://ianhussey.github.io/sced/articles/sced.html):
  a full analysis, from formatting your data to the meta-analysis.
- [From SCED to multilevel
  modeling](https://ianhussey.github.io/sced/articles/multilevel-models.html):
  an introduction to multilevel models, and how to analyse multiple
  baseline designs.
- [ABAB designs](https://ianhussey.github.io/sced/articles/abab.html):
  how to analyse designs that withdraw the intervention and start it
  again.
- [Analytic
  choices](https://ianhussey.github.io/sced/articles/analytic-choices.html):
  the reasoning behind the methods, and their limits.
- [Intervals for effect
  sizes](https://ianhussey.github.io/sced/articles/effect-size-intervals.html):
  why the intervals are calculated from formulas, and how results
  compare with SingleCaseES.
- [Pooling Ruscio’s
  A](https://ianhussey.github.io/sced/articles/pooling-ruscios-a.html):
  how Ruscio’s A is combined across participants, and why.

## Upgrading

**Versions 0.2 and 0.2.1 reported Ruscio’s A in the wrong direction**,
and version 0.3.0 changed other results, so see the
[changelog](https://ianhussey.github.io/sced/news/) before comparing
versions. If you have a version from before 0.5.0, when the package was
called `SCED`, run `remove.packages("SCED")` first.

## Citation

Hussey, I. (2026). sced: An R package for simple and robust
visualization, analysis, and meta-analysis of Single Case Experimental
Designs (Version 0.9.0). <https://github.com/ianhussey/sced>

Give the version that you used, which `packageVersion("sced")` returns.

## License

MIT

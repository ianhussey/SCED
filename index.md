# sced

sced is an R package to plot, analyse, and meta-analyse data from Single
Case Experimental Designs, where each participant is measured repeatedly
in different phases, e.g., before (A) and after (B) the start of an
intervention. These are also called single-case, single-subject, or
N-of-1 designs.

**A single baseline A-B design cannot tell you whether an intervention
works, only whether scores changed.** Read [uses and misuses of
SCED](https://ianhussey.github.io/sced/articles/uses-and-misuses.html)
before you use this package.

![Plot of six participants' scores over time, one panel each. A dotted
vertical line marks the start of the intervention, and blue lines show
the mean of each phase, with a shaded interval around those of phase
B](reference/figures/plot.png)

*Example data from six simulated participants, plotted with
[`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md).
Dotted lines mark the start of the intervention. Blue lines are each
participant’s mean in phase A, and their mean in phase B, adjusted for
time with a multilevel model. If the shaded 95% confidence interval
includes the thin line, it includes no change.*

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

## Use the app

If you would rather not write code, **[open the
app](https://ianhussey.github.io/sced/app/)**. It loads your file, plots
each participant, and estimates the mean change across participants. It
also checks the model, and drafts text for your article. You can
download the plots, the tables, the text, and the R code. You do not
need to install R.

The app runs entirely in your browser, so your data never leaves your
computer. The first start downloads about 100 MB, so it can take a
minute.

You can also open the app from R:

``` r

install.packages(c("shiny", "bslib", "zip"))

sced_app()
```

## Usage

These examples use data that is included in the package,
`simulated_data`. Use `my_data` instead for your own.

Analyse everyone together with one multilevel model. The plots and
tables below all show this model:

``` r

multilevel <- sced_multilevel(simulated_data, time = "calendar", improvement = "higher")
```

The participants started the intervention at different times, so
`time = "calendar"` can adjust for changes over time that they share,
such as natural recovery. If you expect the effect to build up gradually
and not to start at once, add `effect = "gradual"`, because the change
is otherwise underestimated. See [From SCED to multilevel
modeling](https://ianhussey.github.io/sced/articles/multilevel-models.html).

Plot each participant, as above:

``` r

sced_plot(simulated_data, model = multilevel)
```

Compare all participants in one modified Brinley plot ([Blampied,
2017](https://doi.org/10.1016/j.beth.2016.09.002); [Manolov & Tanious,
2022](https://doi.org/10.1177/0145445520982969)). Each point is a
participant, and points on the diagonal did not change. The diamond is
the mean change and its 95% confidence interval. The dashed line is the
95% prediction interval, for the change of a new participant. The points
and grey lines are each participant’s own change and its interval, also
adjusted for time:

``` r

sced_plot_brinley(simulated_data, model = multilevel, important_change = 1)
```

![Modified Brinley plot of phase B means against phase A means. All six
participants and the mean change are above the diagonal. The interval of
the mean change does not cross the diagonal, but those of participants 1
and 4 do](reference/figures/brinley.png)

**Use the numbers to answer questions, and the plots to see what they
describe.** For example, use
[`sced_baseline_trend()`](https://ianhussey.github.io/sced/reference/sced_baseline_trend.md)
to check whether scores were already changing before phase B, and do not
judge this by eye. The plots help you to find errors in the data and
unusual scores. See [how to read the
plots](https://ianhussey.github.io/sced/articles/sced.html#read-the-plots),
which lists a metric for each question.

The Brinley plot can also mark a clinical cutoff, and check whether
scores were already changing during the baseline. See the [worked
example](https://ianhussey.github.io/sced/articles/sced.html#compare-participants-in-one-plot).

The change across participants, which is what to report and to
generalize from:

``` r

multilevel$effect        # in the units of the scores
multilevel$standardized  # in standard deviations (SDs)
```

| Mean change | Estimate \[95% CI\] | Compare it with |
|----|----|----|
| In the units of the scores | 1.26 \[0.59, 1.93\] | Studies that used the same measure |
| Divided by the total SD | 1.25 \[0.58, 1.96\] | Cohen’s d in group studies |
| Divided by the SD within participants | 1.25 \[0.58, 1.96\] | Hedges’ g in single case studies |

The two standardized estimates are the same here because these simulated
participants have the same baseline level. In real data they can differ
greatly, so [say which one you
report](https://ianhussey.github.io/sced/articles/standardized-effects.html).

Scores were 1.26 points higher in phase B on average, 95% CI \[0.59,
1.93\], p = .0005. The 95% prediction interval, for the change of a new
participant, is \[0.31, 2.21\]. If your participants were randomly
assigned to their starts, also use
[`sced_randomization_test()`](https://ianhussey.github.io/sced/reference/sced_randomization_test.md).

**If you measured participants again later**, label those scores `FU`,
and use
[`sced_followup()`](https://ianhussey.github.io/sced/reference/sced_followup.md).
They are drawn by
[`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md),
and left out of the main analysis.

**To write up the study**, start from the text in `multilevel$report`.
[`sced_design()`](https://ianhussey.github.io/sced/reference/sced_design.md)
makes a table of the phases, and
[`sced_plot_residuals()`](https://ianhussey.github.io/sced/reference/sced_plot_residuals.md)
checks the model. See the [worked
example](https://ianhussey.github.io/sced/articles/sced.html#check-the-model),
and [what reporting guidelines ask
for](https://ianhussey.github.io/sced/articles/guidelines.html).

The same numbers as in the plots, for each participant, and their change
divided by the SD within participants:

``` r

multilevel$participants
```

| Participant | Phase A mean | Phase B mean, adjusted | Change, adjusted | Standardized change, adjusted |
|----|----|----|----|----|
| 1 | 0.41 | 0.96 | 0.55 \[-0.46, 1.57\] | 0.55 \[-0.46, 1.58\] |
| 2 | -0.16 | 1.29 | 1.45 \[0.44, 2.47\] | 1.44 \[0.43, 2.50\] |
| 3 | -0.21 | 1.03 | 1.24 \[0.26, 2.22\] | 1.23 \[0.26, 2.25\] |
| 4 | 0.35 | 1.17 | 0.82 \[-0.16, 1.80\] | 0.82 \[-0.16, 1.82\] |
| 5 | 0.07 | 2.15 | 2.08 \[1.07, 3.10\] | 2.07 \[1.06, 3.15\] |
| 6 | -0.01 | 1.43 | 1.44 \[0.43, 2.46\] | 1.44 \[0.43, 2.49\] |

**There are no *p* values for individual participants, on purpose**, and
we advise against calculating them in another way. They invite people to
count how many participants had a significant result, which is an
[invalid way to judge whether scores
changed](https://ianhussey.github.io/sced/articles/uses-and-misuses.html#counting-p-values).

[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
describes each participant’s scores with effect sizes that do not depend
on the units of the scores. **These are not adjusted for time**, so they
do not show the same thing as the plots and the tables above:

``` r

results <- sced_analysis(simulated_data)
```

These are its main columns, with 95% confidence intervals in brackets.
Ruscio’s A is the chance that a randomly selected score from phase B is
higher than one from phase A.

| Participant | Median difference | Ruscio’s A          | Hedges’ g           |
|-------------|-------------------|---------------------|---------------------|
| 1           | 1.81              | 0.80 \[0.58, 0.91\] | 1.04 \[0.25, 1.86\] |
| 2           | 2.42              | 0.89 \[0.68, 0.96\] | 1.89 \[1.02, 2.85\] |
| 3           | 1.59              | 0.92 \[0.73, 0.97\] | 1.71 \[0.90, 2.60\] |
| 4           | 1.67              | 0.84 \[0.64, 0.93\] | 1.16 \[0.40, 1.96\] |
| 5           | 2.75              | 0.96 \[0.78, 0.99\] | 2.17 \[1.26, 3.17\] |
| 6           | 2.15              | 0.95 \[0.76, 0.99\] | 2.17 \[1.26, 3.17\] |

**If you cannot use the multilevel model**, the fallback is to combine
the results of
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
in a random effects meta-analysis. **This does not control for time**,
so it counts anything that changes scores over time, such as natural
recovery, as part of the effect. In simulations where scores changed but
the intervention did nothing, it was significant in 49-67% of studies,
and
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
with time in the model in 5-6%:

``` r

meta <- sced_meta_analysis(results)
meta$meta_effect_size
```

> Meta analysis: N = 6, unstandardized effect size (median
> median-difference) = 1.98, median Ruscio’s A = 0.90, Hedges’ g = 1.68,
> 95% CI \[1.17, 2.20\], 95% PI \[0.90, 2.47\], p = .0004, not adjusted
> for time

``` r

metafor::forest(meta$model_fit, xlab = "Hedges' g", addpred = TRUE,
                header = c("Participant", "Hedges' g [95% CI]"))
```

![Forest plot of Hedges' g for the six participants, with a
meta-analysed effect of 1.68, 95% CI 1.17 to
2.20](reference/figures/forest.png)

The intervals for each participant differ from those in the table of
effect sizes because the meta-analysis calculates them in another way.

**The intervals of
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md),
and the meta-analysis, assume that measurements within a phase are
independent.** Repeated measurements of one person are often
autocorrelated, which makes intervals too narrow. Use
[`sced_sensitivity()`](https://ianhussey.github.io/sced/reference/sced_sensitivity.md)
to check how much your results depend on this, and see [analytic
choices](https://ianhussey.github.io/sced/articles/analytic-choices.html#autocorrelation).
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
estimates autocorrelation as part of the model.

**If you withdrew the intervention and started it again**, as in an ABAB
design, use
[`sced_changes()`](https://ianhussey.github.io/sced/reference/sced_changes.md)
to see whether scores followed it each time. See [ABAB
designs](https://ianhussey.github.io/sced/articles/abab.html).

**If you are planning a study**, use
[`sced_power()`](https://ianhussey.github.io/sced/reference/sced_power.md)
to check how many participants and timepoints you need, and
[`sced_assign_starts()`](https://ianhussey.github.io/sced/reference/sced_assign_starts.md)
to randomly assign participants to starts. See [plan a
study](https://ianhussey.github.io/sced/articles/plan-a-study.html).

Most analyses need only
[`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md),
[`sced_plot_brinley()`](https://ianhussey.github.io/sced/reference/sced_plot_brinley.md),
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md),
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md),
and
[`sced_sensitivity()`](https://ianhussey.github.io/sced/reference/sced_sensitivity.md).
The [reference page](https://ianhussey.github.io/sced/reference/) lists
every function, including those for power analysis and simulating data.

## Which page do I need?

- [Uses and misuses of
  SCED](https://ianhussey.github.io/sced/articles/uses-and-misuses.html):
  what an A-B design can and cannot show. Read this first.
- [Estimating efficacy: Adding a control
  arm](https://ianhussey.github.io/sced/articles/estimating-efficacy.html):
  how to find out whether an intervention works, with a randomized
  control arm.
- [Plan a
  study](https://ianhussey.github.io/sced/articles/plan-a-study.html):
  how to choose a design, the number of participants and timepoints, and
  when each participant starts.
- [Enter your
  data](https://ianhussey.github.io/sced/articles/enter-your-data.html):
  how to fill in the template and load it. No experience with R is
  needed.
- [Worked example](https://ianhussey.github.io/sced/articles/sced.html):
  a full analysis, from formatting your data to checking the model and
  writing up the study.
- [From SCED to multilevel
  modeling](https://ianhussey.github.io/sced/articles/multilevel-models.html):
  an introduction to multilevel models, and how to analyse multiple
  baseline designs.
- [Standardized effects from the multilevel
  model](https://ianhussey.github.io/sced/articles/standardized-effects.html):
  how to get a counterpart of Cohen’s d, and which standard deviation to
  divide by.
- [ABAB designs](https://ianhussey.github.io/sced/articles/abab.html):
  how to analyse designs that withdraw the intervention and start it
  again.
- [Guidelines and best
  practice](https://ianhussey.github.io/sced/articles/guidelines.html):
  where sced follows reporting guidelines and recommendations, where it
  departs from them, and why.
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
Designs (Version 0.24.3). <https://github.com/ianhussey/sced>

Give the version that you used, which `packageVersion("sced")` returns.

## License

MIT

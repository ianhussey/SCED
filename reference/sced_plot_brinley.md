# Plot all participants' changes in one modified Brinley plot

Plots every participant's phase B score against their phase A score, one
point per participant. Points on the solid diagonal did not change.
Points above it had higher scores in phase B, and points below it had
lower scores.

## Usage

``` r
sced_plot_brinley(
  data,
  compare = c("phases", "baseline"),
  summary = c("mean", "median"),
  pooled = c("multilevel", "mean", "none"),
  time = c("none", "linear", "calendar"),
  improvement = NULL,
  important_change = NULL,
  cutoff = NULL,
  show_data = FALSE,
  show_MAD_interval = FALSE,
  show_change_interval = summary == "mean" && !show_MAD_interval,
  show_prediction_interval = pooled == "multilevel",
  label = TRUE,
  limits = NULL,
  model = NULL
)
```

## Arguments

- data:

  A data frame with one row per participant per timepoint, and the
  columns `Participant`, `Timepoint` (numeric), `Score` (numeric; your
  dependent variable), and `Condition` ("A" or "B", also if there are
  several phases of each, or "FU" for scores from a follow-up, which
  only
  [`sced_followup()`](https://ianhussey.github.io/sced/reference/sced_followup.md),
  [`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md),
  and
  [`sced_design()`](https://ianhussey.github.io/sced/reference/sced_design.md)
  use). Other columns are ignored. Rows with missing values in these
  columns are removed. See
  [simulated_data](https://ianhussey.github.io/sced/reference/simulated_data.md)
  for an example.

- compare:

  Plot phase B against phase A (`"phases"`), or the second half of phase
  A against the first half (`"baseline"`). See the section on checking
  the baseline.

- summary:

  Use the `"mean"` or `"median"` of each phase, or of each half of
  phase A. This affects the participants' points. The multilevel model
  always estimates a difference in means, so with `"median"` the points
  are not adjusted for time.

- pooled:

  How to estimate the mean change that is drawn as a diamond.
  `"multilevel"` uses
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md),
  which is recommended. It needs at least three participants. If the
  model cannot be fitted, `"mean"` is used instead, with a warning.
  `"mean"` is the mean of the participants' changes, with a *t*
  interval, and `"none"` draws no diamond.

- time:

  How the multilevel model accounts for time: `"none"`, `"linear"`, or
  `"calendar"`. See
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  for how to choose. Decide before you look at the results. If you leave
  it out, the change is not adjusted for time, and there is a warning.
  Set `time = "none"` yourself if that is what you want.

- improvement:

  Whether `"higher"` or `"lower"` scores are an improvement. If given,
  the sides of the diagonal are labelled as improvement and
  deterioration. If `NULL`, they are labelled only as higher and lower.

- important_change:

  An optional number: the smallest change, in the units of `Score`, that
  would matter in practice. Dashed lines are drawn this far either side
  of the diagonal. If `improvement` is also given, the areas beyond them
  are shaded. Choose it before seeing the results, from previous
  research or clinical judgement.

- cutoff:

  An optional score to mark on both axes, such as a clinical cutoff.

- show_data:

  If `TRUE`, draw every score in a lighter colour. Each participant's
  scores form a cross through their point: phase A scores are spread
  horizontally, and phase B scores vertically. Best with few
  participants.

- show_MAD_interval:

  If `TRUE`, draw a cross on each point that extends one median absolute
  deviation either side, to show how much that participant's scores
  varied within each phase or half. It does not show whether they
  changed. The points are then not adjusted for time.

- show_change_interval:

  If `TRUE`, draw the 95% confidence interval of each participant's
  change as a vertical line through their point, which is read in the
  same way as the diamond's: it includes zero change if it crosses the
  diagonal. Shown by default, unless `summary = "median"` or
  `show_MAD_interval = TRUE`. It needs `summary = "mean"`. With
  `pooled = "multilevel"`, these are the intervals of
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md),
  which are adjusted for time and autocorrelation. See there for how
  accurate they are. With other values of `pooled`, or
  `compare = "baseline"`, they are Welch *t* intervals of the difference
  in means, which are not adjusted for either. Do not count the
  intervals that exclude zero to judge whether there was a change
  overall. Use the diamond and its interval.

- show_prediction_interval:

  If `TRUE`, draw the 95% prediction interval of the change as a dashed
  line. It needs `pooled = "multilevel"`, and is shown by default
  whenever that is used.

- label:

  If `TRUE`, label points with the participant.

- limits:

  An optional pair of numbers for the ends of both axes, such as the
  lowest and highest possible scores.

- model:

  An optional result of
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  for the same `data`. The plot then draws this model instead of fitting
  its own, so that it always matches the results that you report. This
  is also how to draw a model with `effect = "gradual"`. Its `time` is
  used, so leave out the `time` argument, and so is its `improvement`,
  if it has one. If `NULL`, the model is fitted for the plot, with
  autocorrelation. It is the same as that of
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  with the same `time`.

## Value

A ggplot object, which can be modified with ggplot2's functions.

## Details

The diamond is the mean change across participants, and the vertical
line through it is its 95% confidence interval. By default, the change
is estimated with a multilevel model,
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md).
It is in the units of `Score`, so it is not the standardized estimate of
[`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md).
The dashed line is its 95% prediction interval: where the true change of
a new, similar participant would be expected to be. It is usually wider
than the confidence interval, because people differ. See
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
for its limits. The grey lines are the 95% confidence intervals of each
participant's own change, adjusted for time in the same way as the
diamond. All of these lines are read in the same way: they include zero
change if they cross the diagonal.

The diamond is placed above or below the mean of the participants' phase
A scores. The caption says what is drawn.

**If participants started the intervention at different times, set
`time`.** Without it, anything that changes everyone's scores over time,
such as natural recovery, is counted as part of the change. With it, the
diamond and the participants' points are both adjusted for time. Each
point is drawn at the participant's phase A mean plus their adjusted
change, which is `adjusted` in the `participants` of
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md).
To draw the means of phase B as they were, use `time = "none"`.

Do not count how many participants' intervals exclude zero change to
judge whether there was a change overall, as this is vote counting. Use
the diamond and its interval. See the section on *p* values in
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md).

## What to use the plot for

**Answer questions about the data with estimates, and not by eye.** The
plot shows what the numbers describe:

- **Mean change** (the diamond and its interval): `effect` in
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md).
  If the interval crosses the diagonal, no change on average is
  compatible with the data. This does not show that there was no change.

- **How much people differ in their change** (the spread of the points
  around a line parallel to the diagonal): `sd_change` in
  [`sced_variation()`](https://ianhussey.github.io/sced/reference/sced_variation.md),
  and the prediction interval. Some of the spread is always chance.

- **Each person's change** (the points and grey lines): `participants`
  in
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md).

Points at the extremes of phase A are often further from the diagonal.
Regression to the mean alone can cause this, so it does not show that
the intervention works better for some people. Use the plot to find
errors in the data and unusual participants.

## Why "improvement" and not "benefit"

The sides of the diagonal are labelled "Improvement" and
"Deterioration", and not "Benefit" and "Harm", on purpose. Improvement
and deterioration describe what happened to the scores. Benefit and harm
say that the intervention caused it, which a single baseline A-B design
cannot show. Scores can also change because of natural recovery,
regression to the mean, or something else that happened at the same
time. A participant in the improvement area may have improved without
the intervention, and one in the deterioration area may have got worse
despite it.

Use the same wording when you describe the plot: "7 of 10 participants
improved", not "7 of 10 participants benefited". See [Uses and misuses
of
SCED](https://ianhussey.github.io/sced/articles/uses-and-misuses.html),
or
[`vignette("uses-and-misuses")`](https://ianhussey.github.io/sced/articles/uses-and-misuses.md),
for the reasons and for designs that can support causal claims.

## Checking the baseline

The plot does not show time, so a trend that began in the baseline can
look like a change between phases. Inspect
[`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md)
too. `compare = "baseline"` plots the second half of phase A against the
first half, to check whether scores were already changing before the
intervention. Points should be scattered around the diagonal. If most
are on one side of it, the change between phases may be a continuation
of that trend. With an odd number of timepoints, the middle one is in
the second half. Participants with only one timepoint in phase A are
left out, with a warning.

Points near the diagonal do not prove that there was no trend,
especially when baselines are short. The two halves are also closer
together in time than phases A and B are, so a steady trend looks
smaller in this plot than in the plot of the phases.

## References

Blampied, N. M. (2017). Analyzing therapeutic change using modified
Brinley plots: History, construction, and interpretation. *Behavior
Therapy, 48*(1), 115-127.
[doi:10.1016/j.beth.2016.09.002](https://doi.org/10.1016/j.beth.2016.09.002)

Manolov, R., & Tanious, R. (2022). Assessing consistency in single-case
data features using modified Brinley plots. *Behavior Modification,
46*(3), 581-627.
[doi:10.1177/0145445520982969](https://doi.org/10.1177/0145445520982969)

## See also

[`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md)
to plot each participant's scores over time, and
[`vignette("sced")`](https://ianhussey.github.io/sced/articles/sced.md)
for a worked example.

## Examples

``` r
sced_plot_brinley(simulated_data, time = "calendar")


sced_plot_brinley(simulated_data, time = "calendar", improvement = "higher", important_change = 1)


# draw a model that you have already fitted
multilevel <- sced_multilevel(simulated_data, time = "calendar")
sced_plot_brinley(simulated_data, model = multilevel)


# were scores already changing during the baseline?
sced_plot_brinley(simulated_data, compare = "baseline")
```

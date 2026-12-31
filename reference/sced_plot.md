# Plot each participant's data

Each panel is a participant, labelled on the right. Participants are
ordered by the timepoint at which phase B first starts. Points and the
line through them are scores, and dotted lines mark the changes of
phase. If any participant has more than two phases, as in an ABAB
design, or a follow-up (`"FU"`), each phase is labelled with its
condition. The multilevel model does not include the follow-up. See
[`sced_followup()`](https://ianhussey.github.io/sced/reference/sced_followup.md).

## Usage

``` r
sced_plot(
  data,
  show_MAD_interval = FALSE,
  stepped_phase_change = TRUE,
  level = c("multilevel", "mean", "median", "none"),
  time = c("none", "linear", "calendar"),
  show_trend = level == "median",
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
  `sced_plot()`, and
  [`sced_design()`](https://ianhussey.github.io/sced/reference/sced_design.md)
  use). Other columns are ignored. Rows with missing values in these
  columns are removed. See
  [simulated_data](https://ianhussey.github.io/sced/reference/simulated_data.md)
  for an example.

- show_MAD_interval:

  If `TRUE`, shade the interval of one median absolute deviation either
  side of each phase's median. This draws medians instead of the
  multilevel model.

- stepped_phase_change:

  If `TRUE`, the default, the vertical lines of neighbouring panels are
  joined, so that one stepped line runs down the plot. This is a common
  way to show the staggered starts of a multiple baseline design. With
  `FALSE`, each panel has its own separate line. It changes only the
  lines. If you add your own facets to the plot, the panels are no
  longer joined.

- level:

  What to draw as the level of each phase. `"multilevel"` is the
  multilevel model, which needs at least three participants. If it
  cannot be fitted, `"mean"` is used instead, with a warning. `"mean"`
  and `"median"` describe the scores of each phase, and are not adjusted
  for time. `"none"` draws only the scores.

- time:

  How the multilevel model accounts for time: `"none"`, `"linear"`, or
  `"calendar"`. See
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  for how to choose. If you leave it out, the change is not adjusted for
  time, and there is a warning. Set `time = "none"` yourself if that is
  what you want.

- show_trend:

  If `TRUE`, draw the linear trend within each phase as a straight line.
  It describes the scores, and is not part of the multilevel model.
  Shown by default only with `level = "median"`.

- model:

  An optional result of
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  for the same `data`. The plot then draws this model instead of fitting
  its own, so that it always matches the results that you report. This
  is also how to draw a model with `effect = "gradual"`. Its `time` is
  used, so leave out the `time` argument.

## Value

A ggplot object, which can be modified with ggplot2's functions.

## Details

The blue lines are the participant's means in each phase. By default,
they come from the same multilevel model as in
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
and
[`sced_plot_brinley()`](https://ianhussey.github.io/sced/reference/sced_plot_brinley.md),
so all three show the same results. The caption says which method is
drawn, and how it accounts for time.

## How to read the means of the multilevel model

The line in phase A is the mean of the participant's scores. The line in
phase B is that mean plus the participant's own change, which is
`adjusted` in the `participants` of
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md).
The shaded area is the 95% confidence interval of the change. The phase
A mean continues through phase B as a thin line: if the shaded area
includes it, the interval includes no change.

If the model includes time, the line in phase B is not in the middle of
that phase's scores when scores change over time for everyone. The gap
between the line and the scores is what the model attributes to time. To
draw the means of the scores as they were, without the model, use
`level = "mean"`.

Do not count how many participants' intervals exclude zero change to
judge whether there was a change overall. Use `effect` from
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md).

## What to use the plot for

**Answer questions about the data with estimates, and not by eye.** The
plot shows what the numbers describe. For the usual questions of visual
analysis, use these:

- **Change in level:** `effect` and `participants` in
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md).

- **Trend in phase A:**
  [`sced_baseline_trend()`](https://ianhussey.github.io/sced/reference/sced_baseline_trend.md),
  and `trend_A` in
  [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md).

- **Changes that everyone shares over time:** `time` in
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md).

- **A change that builds up:** `slope` in
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md),
  with `effect = "gradual"`.

- **Overlap between phases:** `ruscios_A` in
  [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md).

- **Variability:** `sd_error` in
  [`sced_variation()`](https://ianhussey.github.io/sced/reference/sced_variation.md),
  and `deviation_A` and `deviation_B` in
  [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md).

Use the plot to find what no metric was planned for, such as errors in
the data, unusual scores, and unexpected patterns. Do not remove a score
only because it is extreme. If you notice something that matters,
quantify it, and report that you did so after seeing the data. See [Read
the
plots](https://ianhussey.github.io/sced/articles/sced.html#read-the-plots).

## See also

[`sced_plot_brinley()`](https://ianhussey.github.io/sced/reference/sced_plot_brinley.md)
to compare all participants' changes in one plot.

## Examples

``` r
sced_plot(simulated_data, time = "calendar")


# draw a model that you have already fitted
multilevel <- sced_multilevel(simulated_data, time = "calendar")
sced_plot(simulated_data, model = multilevel) +
  ggplot2::ylab("Symptom severity")


# a separate line in each panel for the change of phase
sced_plot(simulated_data, model = multilevel, stepped_phase_change = FALSE)


# describe the scores of each phase, without a model
sced_plot(simulated_data, level = "median")
```

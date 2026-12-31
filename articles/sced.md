# Analysing Single Case Experimental Designs with sced

This vignette works through an analysis, from raw data to the results
across participants. Before you start, read
[`vignette("uses-and-misuses")`](https://ianhussey.github.io/sced/articles/uses-and-misuses.md):
a single baseline A-B design cannot tell you whether an intervention
caused a change. For the reasoning behind the methods, and their limits,
see
[`vignette("analytic-choices")`](https://ianhussey.github.io/sced/articles/analytic-choices.md).

``` r

library(sced)
```

## Enter your data

**[Download the Excel
template](https://github.com/ianhussey/sced/raw/master/inst/extdata/sced_template.xlsx)**,
or save a copy with
[`sced_template()`](https://ianhussey.github.io/sced/reference/sced_template.md).
Fill it in, save it, and load it with
[`sced_read()`](https://ianhussey.github.io/sced/reference/sced_read.md):

``` r

sced_template("my_data.xlsx")

# once you have filled it in
my_data <- sced_read("my_data.xlsx")
```

[`vignette("enter-your-data")`](https://ianhussey.github.io/sced/articles/enter-your-data.md)
explains each step.

Data has one row per participant per timepoint, with these four columns:

- `Participant`: an identifier.
- `Timepoint`: a number that orders the measurements within a
  participant.
- `Score`: the dependent variable, as a number.
- `Condition`: “A” before the intervention and “B” after it. For designs
  that withdraw the intervention, see
  [`vignette("abab")`](https://ianhussey.github.io/sced/articles/abab.md).

The rest of this example uses a dataset that is included in the package,
`simulated_data`. Use `my_data` in its place for your own.

``` r

head(simulated_data)
```

    ##   Timepoint Score Participant Condition
    ## 1         1  0.36           1         A
    ## 2         2  0.57           1         A
    ## 3         3  3.52           1         A
    ## 4         4  1.26           1         A
    ## 5         5 -0.21           1         A
    ## 6         6 -0.36           1         A

## Analyse all participants together

One multilevel model gives the results for everyone: the mean change,
and each participant’s own change. **The plots and tables in the next
three sections all show this one model**, so they always agree.

``` r

multilevel <- sced_multilevel(simulated_data, time = "calendar")
```

The participants started the intervention at different times. This makes
it possible to separate the intervention from changes over time that
everyone shares, such as natural recovery, and `time = "calendar"` does
so. Without it, natural recovery would count as part of the change. The
function warns you if you do not choose.
[`vignette("multilevel-models")`](https://ianhussey.github.io/sced/articles/multilevel-models.md)
introduces these models, and explains why this matters and which option
to use.

The model also assumes that scores change at once when phase B starts.
If you expect the effect to build up gradually, set
`effect = "gradual"`, because the change is otherwise underestimated.
Decide this before you look at the results.

If all your participants started at the same timepoint, no analysis can
separate the intervention from changes over time. The results then
describe how much scores changed, and cannot show why.

## Plot each participant

Each panel is a participant, and vertical dotted lines mark the start of
the intervention. Blue lines are the participant’s mean in phase A, and
their mean in phase B, adjusted for time. The shaded area is the 95%
confidence interval of their change. If it includes the thin blue line,
which continues the phase A mean, the interval includes no change. Use
`level = "mean"` to draw the means without the adjustment.

``` r

sced_plot(simulated_data, model = multilevel)
```

![One panel per participant, with scores over time. Blue lines mark the
mean of each phase, which is higher in phase B for all six. The shaded
intervals of participants 1 and 4 include their phase A
mean.](sced_files/figure-html/unnamed-chunk-6-1.png)

The plot is a ggplot object, so you can change it further, e.g., with
`sced_plot(simulated_data, model = multilevel) + ggplot2::ylab("Symptom severity")`.

If the intervention started at different times for different
participants, as in a multiple baseline design, you can join the
vertical lines into one stepped line that runs through all panels. This
changes only how the plot looks.

``` r

sced_plot(simulated_data, model = multilevel, stepped_phase_change = TRUE)
```

![](sced_files/figure-html/unnamed-chunk-7-1.png)

The same numbers as a table, with standardized changes:

``` r

multilevel$participants[c("Participant", "mean_A", "adjusted_mean_B",
                          "adjusted", "adjusted_ci_lwr", "adjusted_ci_upr",
                          "standardized", "standardized_ci_lwr", "standardized_ci_upr")] |>
  round_df(2) |>
  knitr::kable(col.names = c("Participant", "Phase A mean", "Phase B mean, adjusted for time",
                             "Change, adjusted for time", "Lower", "Upper",
                             "Standardized change, adjusted for time", "Lower", "Upper"))
```

| Participant | Phase A mean | Phase B mean, adjusted for time | Change, adjusted for time | Lower | Upper | Standardized change, adjusted for time | Lower | Upper |
|:---|---:|---:|---:|---:|---:|---:|---:|---:|
| 1 | 0.41 | 0.96 | 0.55 | -0.46 | 1.57 | 0.55 | -0.46 | 1.58 |
| 2 | -0.16 | 1.29 | 1.45 | 0.44 | 2.47 | 1.44 | 0.43 | 2.50 |
| 3 | -0.21 | 1.03 | 1.24 | 0.26 | 2.22 | 1.23 | 0.26 | 2.25 |
| 4 | 0.35 | 1.17 | 0.82 | -0.16 | 1.80 | 0.82 | -0.16 | 1.82 |
| 5 | 0.07 | 2.15 | 2.08 | 1.07 | 3.10 | 2.07 | 1.06 | 3.15 |
| 6 | -0.01 | 1.43 | 1.44 | 0.43 | 2.46 | 1.44 | 0.43 | 2.49 |

The change is in the units of the scores. The standardized change is the
same change divided by how much one participant’s scores vary within a
phase, as estimated by the model. In these data that is 1, so the two
are almost the same. It is on the scale of Hedges’ g for single cases,
and should not be compared with Cohen’s d from group studies.

**There are no *p* values for individual participants, on purpose.**
Please do not calculate them in another way, or count how many
participants’ intervals exclude zero. Such counts are often used to
judge whether an intervention “worked”, and this is invalid
([`vignette("uses-and-misuses")`](https://ianhussey.github.io/sced/articles/uses-and-misuses.md)
explains why). To draw conclusions across participants, use the mean
change across participants, below.

## The mean change

``` r

multilevel$effect |>
  round_df(2)
```

    ##   k estimate   se    df p ci_lwr ci_upr pi_lwr pi_upr
    ## 1 6     1.26 0.33 37.32 0   0.59   1.93   0.31   2.21

`estimate` is the mean change from phase A to phase B, in the units of
the scores. `ci_lwr` and `ci_upr` are its 95% confidence interval, and
`pi_lwr` and `pi_upr` the 95% prediction interval for the change of a
new participant. Use this to summarize the change across participants,
or to generalize beyond them.

To compare the change with studies that used other measures, use the
standardized mean change from the same model:

``` r

multilevel$standardized |>
  round_df(2)
```

    ##   denominator estimate ci_lwr ci_upr pi_lwr pi_upr sd  sd_df
    ## 1       total     1.25   0.58   1.96   0.31   2.24  1 138.90
    ## 2      within     1.25   0.58   1.96   0.31   2.24  1 138.15

There are two versions, so say which one you report. `"total"` divides
by how much scores vary between and within people, and can be compared
with Cohen’s d from group studies. `"within"` divides by how much one
participant’s scores vary, as in the table of participants above. They
are the same here because these simulated participants do not differ in
their baseline level, but in real data `"total"` is often much smaller.
[`vignette("standardized-effects")`](https://ianhussey.github.io/sced/articles/standardized-effects.md)
explains the choice.

## Compare participants in one plot

A modified Brinley plot ([Blampied,
2017](https://doi.org/10.1016/j.beth.2016.09.002); [Manolov & Tanious,
2022](https://doi.org/10.1177/0145445520982969)) shows everyone’s change
at once. Each point is a participant, with their mean in phase A on one
axis and in phase B on the other. Points on the diagonal did not change.
The diamond is the mean change, and the black line through it is its 95%
confidence interval. The dashed line is its 95% prediction interval,
which is where the change of a new, similar participant would be
expected to be. The grey lines are the 95% confidence intervals of each
participant’s own change. The points and intervals are adjusted for
time, in the same way as the mean change. An interval includes no change
if it crosses the diagonal.

``` r

sced_plot_brinley(simulated_data, model = multilevel)
```

![Modified Brinley plot. All six participants and the mean change are
above the diagonal. The intervals of participants 1 and 4 cross
it.](sced_files/figure-html/unnamed-chunk-11-1.png)

You can add what you know about the outcome. Here, higher scores are
better, and we suppose that changes of less than 1 point are too small
to matter. Choose this amount before you see the results.

``` r

sced_plot_brinley(simulated_data, model = multilevel, improvement = "higher",
                  important_change = 1)
```

![The same plot with areas shaded for improvement and deterioration of
more than 1 point. Four black points are in the improvement area, and
two are between the
lines.](sced_files/figure-html/unnamed-chunk-12-1.png)

Both plots can also fit the model themselves. Without `model`, set
`time` in the same way as in
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md).

The plot says “improvement” and not “benefit” because it cannot show
that the intervention caused the change. It also hides time, so check
whether scores were already changing during the baseline. This compares
the two halves of phase A:

``` r

sced_plot_brinley(simulated_data, compare = "baseline")
```

![Modified Brinley plot of the second half of phase A against the first
half. Four points are above the diagonal, one is on it, and one is
below.](sced_files/figure-html/unnamed-chunk-13-1.png)

Four of the six participants’ scores rose a little during the baseline,
but one fell by more, and the interval of the mean change includes zero.
There is no clear sign that the group was already changing. This does
not prove that baselines were stable, especially when they are short.
Use `show_data = TRUE` to draw every score,
`show_change_interval = FALSE` and `show_prediction_interval = FALSE`
for a simpler plot, `cutoff` to mark a clinical cutoff, and see
[`?sced_plot_brinley`](https://ianhussey.github.io/sced/reference/sced_plot_brinley.md)
for the other options.

## Read the plots

**Answer questions about the data with estimates, and not by eye.** The
plots show the data and the model’s results, so that you and your
readers can see what the numbers describe. People who judge plots by eye
often disagree, and cannot say how uncertain their judgement is. [Much
of visual analysis is quantitative analysis by
hand](https://ianhussey.github.io/sced/articles/guidelines.html#much-of-visual-analysis-is-quantitative-analysis-by-hand),
and each of its usual questions has a metric:

| Question | Metric |
|----|----|
| Did the level of the scores change? | `effect` in [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md), and `participants` for each person |
| Were scores already changing in phase A? | [`sced_baseline_trend()`](https://ianhussey.github.io/sced/reference/sced_baseline_trend.md), and `trend_A` with its interval in [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md) |
| Did scores change for everyone at the same time, whatever the phase? | `time` in [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md) adjusts for this |
| Did the change build up during phase B? | `slope` in [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md) with `effect = "gradual"` |
| How much do the scores of the two phases overlap? | `ruscios_A` in [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md) |
| How much do one person’s scores vary? | `sd_error` in [`sced_variation()`](https://ianhussey.github.io/sced/reference/sced_variation.md), and `deviation_A` and `deviation_B` in [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md) |
| Did people change by different amounts? | `sd_change` in [`sced_variation()`](https://ianhussey.github.io/sced/reference/sced_variation.md), and the prediction interval in `effect` |

Choose the options of the model before you see the results or the plots.
In short phases, metrics such as the baseline trend are imprecise.
Looking at the plot does not solve this, because it shows the same few
scores.

**Use the plots for what no metric was planned for**, and to check that
the numbers make sense:

- **Errors in the data**, such as a score that is impossible, or a phase
  that starts at the wrong timepoint.
- **Unusual scores.** Find out what happened. Do not remove a score only
  because it is extreme.
- **Unexpected patterns**, such as scores that all reach the end of the
  scale.

If you notice something that matters, quantify it, and report that you
did so after seeing the data. Report the analysis that you planned as
well. No pattern in an A-B design can show that the intervention caused
the change.

## Add a follow-up

If you measured participants again some time after phase B, write `FU`
as the `Condition` of these scores. The multilevel model above does not
use them, so its results stay the same, but
[`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md)
draws them. These are simulated scores from 10 to 12 timepoints after
the end of phase B:

``` r

set.seed(1)
followup <- data.frame(Participant = rep(unique(simulated_data$Participant), each = 3),
                       Timepoint = max(simulated_data$Timepoint) + 10:12,
                       Score = rnorm(18, mean = 1),
                       Condition = "FU")
columns <- c("Participant", "Timepoint", "Score", "Condition")
with_followup <- rbind(simulated_data[columns], followup)

sced_plot(with_followup, model = multilevel, stepped_phase_change = TRUE)
```

![The same plot of six participants' scores, with three more scores for
each at the right, labelled
FU](sced_files/figure-html/unnamed-chunk-14-1.png)

[`sced_followup()`](https://ianhussey.github.io/sced/reference/sced_followup.md)
estimates the mean change from the baseline to the follow-up:

``` r

sced_followup(with_followup)$effect |>
  round_df(2) |>
  knitr::kable(row.names = FALSE)
```

|   k | estimate |   se |   df |    p | ci_lwr | ci_upr | pi_lwr | pi_upr |
|----:|---------:|-----:|-----:|-----:|-------:|-------:|-------:|-------:|
|   6 |     1.07 | 0.27 | 7.07 | 0.01 |   0.44 |    1.7 |   0.38 |   1.75 |

**This change is not adjusted for time**, because everyone’s follow-up
comes last. Natural recovery is counted as part of it. `time = "linear"`
adjusts for a straight trend, but only by assuming that it continued
until the follow-up. Decide before you look at the results.

Reporting guidelines recommend reporting a follow-up ([Kratochwill et
al., 2026](https://doi.org/10.1016/j.jsp.2025.101528)), but we know of
none that says how to analyse it.
[`?sced_followup`](https://ianhussey.github.io/sced/reference/sced_followup.md)
explains the choice.

## Check the model

Scores should vary around the model’s expectations in the same way
everywhere. This plots the differences between the two:

``` r

sced_plot_residuals(multilevel)
```

![Three panels of residuals. Their mean stays close to zero before and
after the start of phase B, their spread is similar for all expected
scores, and they lie close to the line of a normal
distribution.](sced_files/figure-html/unnamed-chunk-16-1.png)

There are no clear patterns here.
[`?sced_plot_residuals`](https://ianhussey.github.io/sced/reference/sced_plot_residuals.md)
explains what to look for, e.g., an effect that builds up gradually, or
scores that vary more when they are higher, as counts often do. If you
see a problem, still report the model that you planned, and describe the
problem and any other model next to it.

How much participants differ is hard to estimate from only six of them.
[`sced_variation()`](https://ianhussey.github.io/sced/reference/sced_variation.md)
adds confidence intervals:

``` r

sced_variation(multilevel) |>
  round_df(2) |>
  knitr::kable(col.names = c("", "Estimate", "Lower", "Upper"))
```

|                 | Estimate | Lower | Upper |
|:----------------|---------:|------:|------:|
| sd_baseline     |     0.01 |  0.00 |  0.35 |
| sd_change       |     0.17 |  0.00 |  0.72 |
| sd_error        |     1.00 |  0.89 |  1.13 |
| autocorrelation |     0.06 | -0.11 |  0.24 |

The estimated standard deviation of the change (`sd_change`) is small,
but its interval is wide. These data therefore do not show that everyone
changed by the same amount.

## Write up the study

The model comes with text for the method and results sections:

``` r

cat(paste(">", multilevel$report), sep = "\n\n")
```

> All participants’ scores were analysed with one multilevel model,
> fitted by restricted maximum likelihood with the R packages sced
> (version 0.24.3) and nlme (version 3.1.171). It estimated the mean
> change from phase A to phase B, and allowed participants to differ in
> their baseline level and in their change. It was adjusted for changes
> over time that were the same for all participants, with a separate
> level for each timepoint. The effect was assumed to start at once when
> phase B started, and to stay the same. Errors were allowed to be
> autocorrelated (first order autoregressive). Standard errors and
> degrees of freedom used the method of Kenward and Roger (1997). \[Say
> whether you chose this model before you saw the results, and why.
> Report any other models that you fitted.\]

> By the criterion of the What Works Clearinghouse (2022), scores were
> already increasing in the first phase A of 0 of 6 participants, and
> decreasing in that of 0. Nobody was left out because of this. The mean
> change from phase A to phase B was 1.26 points, 95% CI \[0.59, 1.93\],
> t(37.3) = 3.81, p = .0005 (6 participants, 180 scores). Positive
> changes mean higher scores in phase B. The 95% prediction interval,
> for the change of a new participant, was \[0.31, 2.21\]. The
> standardized mean change was 1.25, 95% CI \[0.58, 1.96\], when divided
> by the total standard deviation (design-comparable d), and 1.25, 95%
> CI \[0.58, 1.96\], when divided by the standard deviation within
> participants. The standard deviation between participants was 0.01 for
> the baseline level and 0.17 for the change. The standard deviation of
> the errors was 1.00, and their autocorrelation was 0.06.

Edit it before you use it: replace “points” with the units of your
scores, and complete the part in square brackets.

Also report the design as it was carried out:

``` r

design <- sced_design(simulated_data)
knitr::kable(design$phases)
```

| Participant | Phase | Condition | first | last | scores | without_score |
|------------:|:------|:----------|------:|-----:|-------:|--------------:|
|           1 | A1    | A         |     1 |   10 |     10 |             0 |
|           1 | B1    | B         |    11 |   30 |     20 |             0 |
|           2 | A1    | A         |     1 |   10 |     10 |             0 |
|           2 | B1    | B         |    11 |   30 |     20 |             0 |
|           3 | A1    | A         |     1 |   15 |     15 |             0 |
|           3 | B1    | B         |    16 |   30 |     15 |             0 |
|           4 | A1    | A         |     1 |   15 |     15 |             0 |
|           4 | B1    | B         |    16 |   30 |     15 |             0 |
|           5 | A1    | A         |     1 |   20 |     20 |             0 |
|           5 | B1    | B         |    21 |   30 |     10 |             0 |
|           6 | A1    | A         |     1 |   20 |     20 |             0 |
|           6 | B1    | B         |    21 |   30 |     10 |             0 |

``` r

design$summary
```

    ##   participants scores different_starts shortest_baseline shortest_later_phase
    ## 1            6    180                3                10                   10
    ##   without_score participants_with_followup
    ## 1             0                          0

Reviewers often check the number of scores in each phase, and how many
different starts there were.
[`?sced_design`](https://ianhussey.github.io/sced/reference/sced_design.md)
lists the criteria of the What Works Clearinghouse. Give your reasons
for the length of the phases, and say how starts were assigned.

[Kratochwill et al. (2026)](https://doi.org/10.1016/j.jsp.2025.101528)
and the [SCRIBE
checklist](https://pmc.ncbi.nlm.nih.gov/articles/PMC4873717/) list what
else to report.
[`vignette("guidelines")`](https://ianhussey.github.io/sced/articles/guidelines.md)
shows which parts sced helps with, and which you have to add.

## Describe each participant with effect sizes

[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
compares each participant’s phases without a model. **These results are
not adjusted for time**, so they do not show the same thing as the plots
and tables above. They describe how far apart the scores of the two
phases were, in a way that does not depend on the units of the scores.

``` r

results <- sced_analysis(simulated_data)
```

This returns one row per participant. The main results are three effect
sizes, two of them with 95% confidence intervals.

``` r

results[c("Participant", "median_difference",
          "ruscios_A", "ruscios_A_ci_lwr", "ruscios_A_ci_upr",
          "hedges_g", "hedges_g_ci_lwr", "hedges_g_ci_upr")] |>
  round_df(2) |>
  knitr::kable(col.names = c("Participant", "Median difference",
                             "Ruscio's A", "Lower", "Upper", "Hedges' g", "Lower", "Upper"))
```

| Participant | Median difference | Ruscio’s A | Lower | Upper | Hedges’ g | Lower | Upper |
|------------:|------------------:|-----------:|------:|------:|----------:|------:|------:|
|           1 |              1.81 |       0.80 |  0.58 |  0.91 |      1.04 |  0.25 |  1.86 |
|           2 |              2.42 |       0.89 |  0.68 |  0.96 |      1.89 |  1.02 |  2.85 |
|           3 |              1.59 |       0.92 |  0.73 |  0.97 |      1.71 |  0.90 |  2.60 |
|           4 |              1.67 |       0.84 |  0.64 |  0.93 |      1.16 |  0.40 |  1.96 |
|           5 |              2.75 |       0.96 |  0.78 |  0.99 |      2.17 |  1.26 |  3.17 |
|           6 |              2.15 |       0.95 |  0.76 |  0.99 |      2.17 |  1.26 |  3.17 |

For participant 2, for example, the median score was 2.42 points higher
in phase B than in phase A. There was a 88% chance that a randomly
selected score from phase B was higher than one from phase A.

If lower scores are better, use
`sced_analysis(data, improvement = "lower")`, so that positive effects
mean improvement.
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
and
[`sced_plot_brinley()`](https://ianhussey.github.io/sced/reference/sced_plot_brinley.md)
have the same option.

To see these descriptions in the plot instead of the model, use
`sced_plot(simulated_data, level = "median")`. It also draws the linear
trend within each phase. The caption of every plot says which method it
shows.

### Check the baselines

Differences between phases are difficult to interpret if scores were
already changing during the baseline. The `trend_A` column is the slope
of the ranked scores on time. Values near 1 or -1 are strong trends.

``` r

results[c("Participant", "trend_A", "trend_A_ci_lwr", "trend_A_ci_upr", "deviation_A")] |>
  round_df(2) |>
  knitr::kable(col.names = c("Participant", "Baseline trend", "Lower", "Upper",
                             "Baseline median absolute deviation"))
```

| Participant | Baseline trend | Lower | Upper | Baseline median absolute deviation |
|------------:|---------------:|------:|------:|-----------------------------------:|
|           1 |          -0.58 | -1.24 |  0.09 |                               0.53 |
|           2 |           0.14 | -0.67 |  0.95 |                               0.86 |
|           3 |           0.36 | -0.20 |  0.92 |                               1.25 |
|           4 |           0.04 | -0.56 |  0.64 |                               0.79 |
|           5 |           0.17 | -0.31 |  0.66 |                               1.68 |
|           6 |           0.05 | -0.44 |  0.54 |                               0.52 |

Intervals on trends are wide when there are few timepoints, so a
baseline without a clear trend is not evidence that there was no trend.
Do not use these columns to decide whom to leave out after you have seen
the data. That can bias the result.

The What Works Clearinghouse checks baselines in another way. It
compares the last three scores with all earlier ones, and considers it a
trend if almost all of them are better:

``` r

sced_baseline_trend(simulated_data) |>
  round_df(2) |>
  knitr::kable(col.names = c("Participant", "Baseline scores", "Nonoverlap", "Trend"))
```

| Participant | Baseline scores | Nonoverlap | Trend |
|------------:|----------------:|-----------:|:------|
|           1 |              10 |       0.29 | none  |
|           2 |              10 |       0.57 | none  |
|           3 |              15 |       0.81 | none  |
|           4 |              15 |       0.58 | none  |
|           5 |              20 |       0.55 | none  |
|           6 |              20 |       0.69 | none  |

[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
reports this too, and keeps everyone, as the Clearinghouse does. To
leave out participants whose baseline was already improving, use
`exclude_baseline_trend = "increasing"`, or `"decreasing"` if lower
scores are better. **Preregister this choice**, and report the results
with everyone too. This check is often wrong in short baselines, as the
[simulations](https://ianhussey.github.io/sced/articles/analytic-choices.html#baseline-trends)
show.

### Check for autocorrelation

The intervals of
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
assume that measurements are independent of one another. Measurements of
one person are often positively autocorrelated, i.e., more similar the
closer together they are, which makes these intervals too narrow. The
multilevel model estimates autocorrelation and accounts for it.

[`sced_autocorrelation()`](https://ianhussey.github.io/sced/reference/sced_autocorrelation.md)
estimates this, pooled across participants. An estimate of 0 means that
adjacent measurements are no more similar than others in the same phase.

``` r

sced_autocorrelation(simulated_data)
```

    ## # A tibble: 1 × 4
    ##   participants autocorrelation autocorrelation_ci_lwr autocorrelation_ci_upr
    ##          <int>           <dbl>                  <dbl>                  <dbl>
    ## 1            6          0.0196                 -0.174                  0.213

Even the pooled estimate is often imprecise.
[`sced_sensitivity()`](https://ianhussey.github.io/sced/reference/sced_sensitivity.md)
therefore shows each participant’s Hedges’ g and its interval under
several assumed autocorrelations:

``` r

sensitivity <- sced_sensitivity(simulated_data)

subset(sensitivity$results, Participant == 1) |>
  round_df(2) |>
  knitr::kable(col.names = c("Participant", "Autocorrelation", "Hedges' g", "Lower", "Upper"))
```

| Participant | Autocorrelation | Hedges’ g | Lower | Upper |
|------------:|----------------:|----------:|------:|------:|
|           1 |             0.0 |      1.04 |  0.25 |  1.86 |
|           1 |             0.2 |      1.01 |  0.09 |  1.96 |
|           1 |             0.4 |      0.86 | -0.20 |  1.95 |
|           1 |             0.6 |      0.59 | -0.58 |  1.78 |

The stronger the autocorrelation, the less certain participant 1’s
effect size is. Use this to judge how precisely an effect is known, and
not to count the intervals that exclude zero.

## If you cannot use the multilevel model

The fallback is a two-step analysis:
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
for each participant, and then a meta-analysis of the results.

**This does not control for time.** It counts anything that changes
scores over time as part of the effect. If participants improve for
another reason, such as natural recovery, it will often be significant
even though the intervention does nothing. This happened in 49-67% of
simulated studies with 6 participants.

[`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md)
fits a random effects meta-analysis to the Hedges’ g values, and returns
text that reports the results. It warns you each time that it is not
adjusted for time.

``` r

meta <- sced_meta_analysis(results)
```

    ## Warning: This meta-analysis is not adjusted for time, so any change over time,
    ## such as natural recovery, is counted as part of the effect. Use
    ## sced_multilevel() with its `time` argument instead if you can. See
    ## ?sced_meta_analysis.

- Meta analysis: N = 6, unstandardized effect size (median
  median-difference) = 1.98, median Ruscio’s A = 0.90, Hedges’ g = 1.68,
  95% CI \[1.17, 2.20\], 95% PI \[0.90, 2.47\], p = .0004, not adjusted
  for time
- Heterogeneity tests: Q(df = 5) = 6.49, p = .2613, tau^2 = 0.05, I^2 =
  22.64, H^2 = 1.29

The mean Ruscio’s A across participants is also returned:

- Meta analysis: N = 6, mean Ruscio’s A = 0.89, 95% CI \[0.81, 0.94\], p
  = .0005, not adjusted for time

This is the chance that a randomly selected score from phase B is higher
than one from phase A, for the average participant.
[`vignette("pooling-ruscios-a")`](https://ianhussey.github.io/sced/articles/pooling-ruscios-a.md)
explains how it is calculated.

For Hedges’ g, the confidence interval (CI) is for the mean effect
across participants. The prediction interval (PI) is for the true effect
in a new participant, so it is wider when effects differ between
participants.

The fitted model can be passed to metafor’s functions, e.g., to draw a
forest plot.

``` r

metafor::forest(meta$model_fit,
                xlab = "Hedges' g",
                addpred = TRUE,
                header = c("Participant", "Hedges' g [95% CI]"))
```

![](sced_files/figure-html/unnamed-chunk-27-1.png)

The participants’ intervals in the forest plot come from the
meta-analysis’s sampling variances, so they differ somewhat from the
intervals that
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
returns.

## Plan a study

[`vignette("plan-a-study")`](https://ianhussey.github.io/sced/articles/plan-a-study.md)
is a guide to planning a multiple baseline study:
[`sced_power()`](https://ianhussey.github.io/sced/reference/sced_power.md)
checks how often a design would find an effect, and
[`sced_assign_starts()`](https://ianhussey.github.io/sced/reference/sced_assign_starts.md)
randomly assigns participants to starts.

[`power_meta()`](https://ianhussey.github.io/sced/reference/power_meta.md)
approximates the power of the meta-analysis, which takes no account of
time. `tau2` is the variance of true effects between participants, on
the same scale as the tau² that
[`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md)
reports.

``` r

power_meta(yi = 1,       # mean Hedges' g to detect
           ni = 15,      # data points per phase
           k = 6,        # participants
           tau2 = 0.25)  # variance between participants
```

    ## [1] 0.8677076

If you have no estimate of tau², use `heterogeneity_ratio` for
conventional levels of heterogeneity instead: 0.33 is small, 1 is
moderate, and 3 is large.

[`simulate_data()`](https://ianhussey.github.io/sced/reference/simulate_data.md)
creates data that you can use to try out an analysis before you collect
or look at the real data.

``` r

set.seed(42)
simulate_data(participants = 2, timepoints_a = 10, timepoints_b = 10, cohens_d = 2)
```

    ## # A tibble: 40 × 4
    ##    Timepoint Score Participant Condition
    ##        <int> <dbl>       <int> <chr>    
    ##  1         1  1.37           1 A        
    ##  2         2 -0.56           1 A        
    ##  3         3  0.36           1 A        
    ##  4         4  0.63           1 A        
    ##  5         5  0.4            1 A        
    ##  6         6 -0.11           1 A        
    ##  7         7  1.51           1 A        
    ##  8         8 -0.09           1 A        
    ##  9         9  2.02           1 A        
    ## 10        10 -0.06           1 A        
    ## # ℹ 30 more rows

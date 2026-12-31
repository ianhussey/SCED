# ABAB designs

In an ABAB design, the intervention is started, withdrawn, and started
again. If scores follow it each time, a coincidence is a much less
plausible explanation than in an A-B design, which has only one change.

**This only works if the effect of the intervention wears off.** Someone
who has learned a skill does not unlearn it when the teaching stops, so
psychotherapy and teaching are often unsuitable. Consider too whether it
is ethical to withdraw an intervention that seems to help.

## Enter your data

Use the same template as for any other design (see
[`vignette("enter-your-data")`](https://ianhussey.github.io/sced/articles/enter-your-data.md)).
Write A in the `Condition` column whenever the intervention was absent,
and B whenever it was present. Do not number the phases. They are
numbered for you, in order of time: A1, B1, A2, B2.

Other designs that alternate between two conditions, such as ABA or
ABABAB, work in the same way.

## Plot

These data are simulated. The intervention raises scores by 1.5 standard
deviations, and its effect wears off at once.

``` r

library(sced)

set.seed(42)
abab <- simulate_data(participants = 4, timepoints_a = 8, timepoints_b = 8, design = "ABAB")

sced_plot(abab, time = "linear")
```

![Four participants' scores over 32 timepoints, in the phases A, B, A,
and B. Scores are higher in both phases
B.](abab_files/figure-html/unnamed-chunk-2-1.png)

The blue lines are from the [multilevel
model](#analyse-all-participants) below, which estimates one change for
each participant and adjusts it for a linear trend over time. The shaded
area is its 95% confidence interval.

Use the plot to check the data, and the estimates below to judge whether
scores followed the intervention each time. See [how to read the
plots](https://ianhussey.github.io/sced/articles/sced.html#read-the-plots).

## Look at each change

[`sced_changes()`](https://ianhussey.github.io/sced/reference/sced_changes.md)
compares each phase with the one before it. It is not adjusted for time.
Positive values mean that scores went up.

``` r

changes <- sced_changes(abab)

changes[c("Participant", "change", "median_difference", "ruscios_A", "hedges_g", "hedges_g_ci_lwr", "hedges_g_ci_upr")] |>
  round_df(2) |>
  knitr::kable()
```

| Participant | change | median_difference | ruscios_A | hedges_g | hedges_g_ci_lwr | hedges_g_ci_upr |
|---:|:---|---:|---:|---:|---:|---:|
| 1 | A1 to B1 | 1.41 | 0.85 | 1.49 | 0.41 | 2.69 |
| 1 | B1 to A2 | -2.09 | 0.05 | -1.82 | -3.11 | -0.69 |
| 1 | A2 to B2 | 1.90 | 0.88 | 1.56 | 0.48 | 2.79 |
| 2 | A1 to B1 | 2.12 | 0.94 | 1.87 | 0.73 | 3.17 |
| 2 | B1 to A2 | -1.13 | 0.13 | -1.31 | -2.47 | -0.26 |
| 2 | A2 to B2 | 1.44 | 0.86 | 1.06 | 0.05 | 2.17 |
| 3 | A1 to B1 | 0.93 | 0.78 | 1.21 | 0.17 | 2.34 |
| 3 | B1 to A2 | -1.48 | 0.10 | -1.52 | -2.73 | -0.45 |
| 3 | A2 to B2 | 2.25 | 0.94 | 1.84 | 0.71 | 3.14 |
| 4 | A1 to B1 | 1.18 | 0.83 | 1.33 | 0.28 | 2.49 |
| 4 | B1 to A2 | -2.04 | 0.13 | -1.64 | -2.88 | -0.55 |
| 4 | A2 to B2 | 1.19 | 0.77 | 0.78 | -0.21 | 1.84 |

If the intervention works, scores should go up when it starts, down when
it is withdrawn, and up again when it starts again. (If it should lower
scores, use `improvement = "lower"`.) Look out for two other patterns:

- **Scores do not return to the baseline when the intervention is
  withdrawn.** Either the intervention did not cause the first change,
  or its effect lasts. The data cannot tell you which.
- **Scores change in the same direction throughout.** This suggests
  recovery or practice, and not an effect of the intervention.

Each phase is short, so the intervals are wide. Judge the pattern across
all changes, and do not count how many intervals exclude zero.

## Analyse each participant

[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
compares all timepoints in condition A with all those in condition B. It
is not adjusted for time either.

``` r

results <- sced_analysis(abab)

results[c("Participant", "n_A", "n_B", "median_difference", "ruscios_A", "hedges_g")] |>
  round_df(2) |>
  knitr::kable()
```

| Participant | n_A | n_B | median_difference | ruscios_A | hedges_g |
|------------:|----:|----:|------------------:|----------:|---------:|
|           1 |  16 |  16 |              1.80 |      0.87 |     1.51 |
|           2 |  16 |  16 |              1.64 |      0.89 |     1.48 |
|           3 |  16 |  16 |              1.85 |      0.87 |     1.60 |
|           4 |  16 |  16 |              1.67 |      0.77 |     1.04 |

It describes the overall difference. It does not check whether scores
returned to the baseline, so report it together with the plot and the
changes. The trends in its results are those of the first phase A and
the first phase B.

## Describe the design

[`sced_design()`](https://ianhussey.github.io/sced/reference/sced_design.md)
counts the scores in each of a participant’s phases, which reporting
guidelines ask for:

``` r

sced_design(abab)$phases |>
  knitr::kable()
```

| Participant | Phase | Condition | first | last | scores | without_score |
|------------:|:------|:----------|------:|-----:|-------:|--------------:|
|           1 | A1    | A         |     1 |    8 |      8 |             0 |
|           1 | B1    | B         |     9 |   16 |      8 |             0 |
|           1 | A2    | A         |    17 |   24 |      8 |             0 |
|           1 | B2    | B         |    25 |   32 |      8 |             0 |
|           2 | A1    | A         |     1 |    8 |      8 |             0 |
|           2 | B1    | B         |     9 |   16 |      8 |             0 |
|           2 | A2    | A         |    17 |   24 |      8 |             0 |
|           2 | B2    | B         |    25 |   32 |      8 |             0 |
|           3 | A1    | A         |     1 |    8 |      8 |             0 |
|           3 | B1    | B         |     9 |   16 |      8 |             0 |
|           3 | A2    | A         |    17 |   24 |      8 |             0 |
|           3 | B2    | B         |    25 |   32 |      8 |             0 |
|           4 | A1    | A         |     1 |    8 |      8 |             0 |
|           4 | B1    | B         |     9 |   16 |      8 |             0 |
|           4 | A2    | A         |    17 |   24 |      8 |             0 |
|           4 | B2    | B         |    25 |   32 |      8 |             0 |

## Analyse all participants

Use the multilevel model, with time in it:

``` r

model <- sced_multilevel(abab, time = "linear")
round_df(model$effect, 2)
```

    ##   k estimate   se  df p ci_lwr ci_upr pi_lwr pi_upr
    ## 1 4     1.59 0.23 8.7 0   1.06   2.12   0.61   2.57

`estimate` is the mean difference between conditions, in the units of
the scores. The model assumes that the effect is the same each time that
the intervention starts, and that it wears off at once. See
[`vignette("multilevel-models")`](https://ianhussey.github.io/sced/articles/multilevel-models.md)
for an introduction.

`time = "calendar"` is the better choice if participants changed phase
at different timepoints. If everyone changed at the same timepoints, as
here, it gives an error, because the effect cannot be told apart from
what happened at those timepoints.

### How well does this work?

This table shows how often the model was significant (p ≤ .05) in 400
simulated ABAB studies per condition. There were 6 participants and four
phases of 5 timepoints, and everyone changed phase at the same
timepoints. In the first three columns there is no true effect, so the
values should be 5%. Ranges are for autocorrelations of 0 and 0.4.

| Model | Nothing changes | Everyone slowly recovers | An event affects everyone | True effect of 1 SD |
|:---|---:|---:|---:|---:|
| `time = "none"` | 3-4% | 9-16% | 21-32% | 86-93% |
| `time = "linear"` | 3-4% | 3-4% | 12% | 83-91% |

- **Include time.** It removed the false positives caused by steady
  recovery, and cost little power.
- **An event is still a problem if it happens when the intervention
  first starts**, as it did here. But it did much less harm than in an
  A-B design in which everyone starts at the same timepoint, for which
  `time = "linear"` was significant in 57-66% of studies. If
  participants change phase at different timepoints, `time = "calendar"`
  accounts for events that affect everyone.
- **Four participants gave a power of 56-64%** with time in the model.

These simulations are favourable: scores were normally distributed, and
the effect started and wore off at once. The code is in the
[repository](https://github.com/ianhussey/sced/blob/master/simulations/abab.R).

## What is not supported

- **Effects that carry over into the next phase.** The model assumes
  that scores return to the baseline level at once. This matters most
  for N-of-1 trials in medicine: see [what their guidelines ask
  for](https://ianhussey.github.io/sced/articles/guidelines.html#n-of-1-trials-in-medicine).
- **More than two conditions**, such as ABAC, or a different
  intervention in each phase B.
- **Designs that alternate between conditions from one timepoint to the
  next.** You get a warning if a phase has only one timepoint.
- **[`sced_randomization_test()`](https://ianhussey.github.io/sced/reference/sced_randomization_test.md)**,
  which is for multiple baseline designs with one change per
  participant.

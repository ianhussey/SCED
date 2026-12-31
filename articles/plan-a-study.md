# Plan a study

Decide on the design and the analysis before you collect data, because
no analysis can repair a design that cannot answer the question. This
article plans a multiple baseline study: what to choose, how many
participants and timepoints to aim for, and how to assign participants
to starts.

``` r

library(sced)
```

## Choose a design

If you want to know whether an intervention works, a single baseline A-B
design is not enough, however many timepoints it has. See
[`vignette("uses-and-misuses")`](https://ianhussey.github.io/sced/articles/uses-and-misuses.md).
Consider these instead:

- **A randomized controlled trial**, if you can recruit enough people.
  It is the strongest option. It can also have many measurements per
  person. See
  [`vignette("estimating-efficacy")`](https://ianhussey.github.io/sced/articles/estimating-efficacy.md).
- **An ABAB design**, if the effect of the intervention wears off. See
  [`vignette("abab")`](https://ianhussey.github.io/sced/articles/abab.md).
- **A multiple baseline design**, in which participants start the
  intervention at different, randomly assigned timepoints. The rest of
  this article uses this one.

## Look at an example

[`simulate_data()`](https://ianhussey.github.io/sced/reference/simulate_data.md)
shows you what the data could look like. Here, six participants have 20
timepoints each. All sizes are in units of the standard deviation (SD)
of one person’s scores within a phase.

``` r

baseline <- c(5, 7, 9, 11, 13, 15)  # timepoints in phase A

set.seed(42)
example <- simulate_data(participants = 6,
                         timepoints_a = baseline,
                         timepoints_b = 20 - baseline,
                         cohens_d = 1,           # mean effect
                         sd_effect = 0.5,        # how much the effect differs between people
                         sd_baseline = 1,        # how much baselines differ between people
                         trend = 0.05,           # change per timepoint without the intervention
                         autocorrelation = 0.2)

sced_plot(example, time = "calendar", stepped_phase_change = TRUE)
```

![Six simulated participants, who start phase B at different
timepoints.](plan-a-study_files/figure-html/unnamed-chunk-3-1.png)

## Check the design

[`sced_power()`](https://ianhussey.github.io/sced/reference/sced_power.md)
simulates many such studies and analyses each one. It counts how many
are significant when there is an effect (**power**) and when the average
effect is zero (**false positives**).

``` r

power <- sced_power(participants = 6,
                    timepoints_a = baseline,
                    timepoints_b = 20 - baseline,
                    cohens_d = 1,
                    sd_effect = 0.5,
                    sd_baseline = 1,
                    trend = 0.05,
                    autocorrelation = 0.2,
                    analysis = c("multilevel", "randomization"),
                    n_studies = 50)  # use more, e.g., 1000, for your own study

power[c("analysis", "power", "false_positives", "ci_width")] |>
  round_df(2) |>
  knitr::kable()
```

| analysis                         | power | false_positives | ci_width |
|:---------------------------------|------:|----------------:|---------:|
| sced_multilevel(time = “linear”) |  0.68 |            0.02 |     1.81 |
| sced_randomization_test()        |  0.64 |            0.02 |       NA |

- **Look at `false_positives` first.** It should be about .05. If it is
  much higher, the analysis mistakes other changes for an effect, and
  high power means nothing.
- **`power`** is the chance of finding the effect, if your guesses are
  right. A common target is .80.
- **`ci_width`** is how wide the 95% confidence interval is likely to
  be. If it is wider than the effects that you want to tell apart, the
  study will not be informative even if it is significant.

With only 50 studies, these numbers are rough: the columns ending in
`_ci_lwr` and `_ci_upr`, which are not shown here, say how rough.

### Where do the guesses come from?

Use earlier data with the same measure if you can.
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
estimates how much baselines and effects differ between people, and the
autocorrelation. Divide its standard deviations by `sd_error` to get the
units used here.

Do not take the effect size from a group study. Those are standardized
by the differences between people, so they are often much smaller than
effects standardized within one person.

You will still be unsure, so try several values. A design that only
works if everything goes well is not a good design.

## How many participants and timepoints?

This table shows the power for a mean effect of 1 SD, with the same
guesses as above, if everyone starts at a different timepoint. In the
studies with 40 timepoints, the change over the whole study is the same
as in those with 20. Each number is based on 400 simulated studies.

| Participants | 20 timepoints, multilevel | 20 timepoints, randomization test | 40 timepoints, multilevel | 40 timepoints, randomization test |
|---:|---:|---:|---:|---:|
| 4 | 37% | 32% | 48% | 49% |
| 6 | 61% | 62% | 79% | 82% |
| 8 | 75% | 74% | 90% | 91% |
| 10 | 86% | 84% | 96% | 96% |

- **Four participants are not enough** to find an effect of this size
  reliably, even with 40 timepoints each.
- **More participants usually help more than more timepoints**, because
  people differ in how much they benefit. Eight participants with 20
  timepoints had about the same power as six with 40, from two thirds of
  the measurements.
- **False positives** were 3-6% for the multilevel model with
  `time = "linear"`, and 5-9% for the randomization test. The test’s
  highest values are for 8 and 10 participants. It tests whether the
  intervention affects *anyone*. In these simulations it affected people
  in different directions, and only the average was zero.

The simulated trend is a straight line and the effect starts at once, so
real studies are likely to have less power. **If you expect the effect
to build up gradually, power can be far lower.** Set `buildup` to the
number of timepoints that it needs, and `effect = "gradual"` to analyse
it with a [model that allows for
this](https://ianhussey.github.io/sced/articles/multilevel-models.html#effects-that-build-up).
The code is in the
[repository](https://github.com/ianhussey/sced/blob/master/simulations/planning.R).

## Assign participants to starts

Do this at random, before the study begins. If you wait until each
person’s baseline looks stable, the randomization test is not valid, and
people are more likely to start after an unusually good or bad period.

``` r

starts <- sced_assign_starts(participants = c("P01", "P02", "P03", "P04", "P05", "P06"),
                             starts = baseline + 1,
                             seed = 2027)
starts
```

    ##   Participant start seed
    ## 1         P01    10 2027
    ## 2         P02    16 2027
    ## 3         P03     8 2027
    ## 4         P04    14 2027
    ## 5         P05     6 2027
    ## 6         P06    12 2027

`start` is each participant’s first timepoint in phase B. Choose your
own `seed`, or leave it out to have one chosen for you, and report it so
that others can check the assignment. Do not repeat this until you like
the result.

Use as many different starts as you can. With few participants there are
few ways to assign them, and the randomization test then cannot give a
small *p* value. There is a warning if it could not go below .05.

## Before you start

- **Plan any follow-up**, including when it takes place and how you will
  analyse it.
  [`sced_followup()`](https://ianhussey.github.io/sced/reference/sced_followup.md)
  estimates the change from the baseline, but this includes other
  changes over time unless you assume that they follow a straight line.
  Try to measure everyone, because those who drop out may have done
  worse.
- **Give a reason for the length of each phase**, because reporting
  guidelines ask for one ([Kratochwill et al.,
  2026](https://doi.org/10.1016/j.jsp.2025.101528)). The What Works
  Clearinghouse’s highest rating for a multiple baseline study needs at
  least three different starts, 6 scores in each first baseline, and 5
  in each later phase. After the study,
  [`sced_design()`](https://ianhussey.github.io/sced/reference/sced_design.md)
  shows what you achieved.
- **Write down your analysis**, including the `time`, `effect`, and
  `exclude_baseline_trend` options and the test’s direction, and
  preregister it.
- **Keep to the assigned starts.** If one changes, report it.
- **Read what you will have to report**, because some of it, such as
  dates and the reasons for changes, has to be recorded during the
  study. See
  [`vignette("guidelines")`](https://ianhussey.github.io/sced/articles/guidelines.md).
- **Get the data template** with
  [`sced_template()`](https://ianhussey.github.io/sced/reference/sced_template.md).
  See
  [`vignette("enter-your-data")`](https://ianhussey.github.io/sced/articles/enter-your-data.md).

# From SCED to multilevel modeling

The main workflow of this package has two steps:
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
estimates each participant’s effect, and
[`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md)
combines them. A **multilevel model** does both at once. If you
understand the two steps, you already understand most of a multilevel
model.

The reason to take the extra step is that a multilevel model can include
other things that affect scores, such as time. In a multiple baseline
study, this makes use of the fact that participants started the
intervention at different times. **Without it, a multiple baseline study
is no more informative than an A-B design.**

``` r

library(sced)
```

The examples use data that is included in the package. For your own,
fill in the Excel template and load it, as
[`vignette("enter-your-data")`](https://ianhussey.github.io/sced/articles/enter-your-data.md)
explains.

## The same analysis in one model

Here are the two steps, in their simplest form. First, calculate the
difference between phases for each participant in the example data. Then
average the differences.

``` r

differences <- sapply(split(simulated_data, simulated_data$Participant), function(x) {
  mean(x$Score[x$Condition == "B"]) - mean(x$Score[x$Condition == "A"])
})
round(differences, 2)
```

    ##    1    2    3    4    5    6 
    ## 1.14 2.02 1.68 1.25 2.61 1.94

``` r

mean(differences)
```

    ## [1] 1.773667

[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
estimates the same thing from everyone’s scores together. Like the
average above, the result is in the units of the scores, and is not
standardized. The model also returns [a standardized
version](https://ianhussey.github.io/sced/articles/standardized-effects.html),
in `model$standardized`. We leave time out for now, with
`time = "none"`, and return to it [below](#add-time). If you do not set
`time`, there is a warning.

``` r

model <- sced_multilevel(simulated_data, time = "none")
round_df(model$effect, 2)
```

    ##   k estimate  se   df p ci_lwr ci_upr pi_lwr pi_upr
    ## 1 6     1.75 0.2 9.33 0    1.3   2.19   0.86   2.63

The estimated mean change is 1.75, 95% CI \[1.30, 2.19\]. The true value
in these simulated data is 1.5.

This interval is about the mean. The 95% prediction interval \[0.86,
2.63\] is about individuals: it is where the change of a new, similar
participant would be expected to be. With so few participants, it is
only a rough guide.

### What the model assumes

The model says that each score is made up of:

- the participant’s own baseline level
- the participant’s own change, if the score is from phase B
- an error, which can be similar for measurements that are close
  together in time, i.e., autocorrelated.

Participants’ levels and changes are assumed to vary around a mean,
following a normal distribution. The second step of a random effects
meta-analysis makes the same assumption about effects. The model’s
estimates of this variation are:

``` r

round_df(model$variation, 2)
```

    ##   sd_baseline sd_change sd_error autocorrelation
    ## 1        0.01      0.28     1.03            0.01

`sd_change` is the counterpart of tau in the meta-analysis: how much the
true change differs between participants. With few participants, it is a
rough estimate.

[`sced_plot_residuals()`](https://ianhussey.github.io/sced/reference/sced_plot_residuals.md)
helps you to check some of these assumptions, and
[`sced_variation()`](https://ianhussey.github.io/sced/reference/sced_variation.md)
shows how uncertain the estimates of the variation are. See [Check the
model](https://ianhussey.github.io/sced/articles/sced.html#check-the-model)
for an example. To write up the results, start from the text in the
model’s `report`.

### Participants borrow from each other

The model also estimates each participant’s change. Most of these
estimates are closer to the mean than the participants’ own differences,
which is called **shrinkage** or partial pooling. The more extreme the
difference, the more it moves. Participants’ baseline levels are pooled
in the same way, which is why participant 3’s estimate moved slightly
further from the mean.

``` r

ggplot(model$participants, aes(y = factor(Participant))) +
  geom_vline(xintercept = model$effect$estimate, linetype = "dashed") +
  geom_segment(aes(x = difference, xend = multilevel, yend = factor(Participant)), colour = "grey60") +
  geom_point(aes(x = difference, shape = "Alone"), size = 2.5) +
  geom_point(aes(x = multilevel, shape = "Multilevel model"), size = 2.5) +
  scale_shape_manual(values = c(1, 16)) +
  labs(x = "Change from phase A to phase B", y = "Participant", shape = "Estimated",
       caption = "Dashed line: mean change.") +
  theme_classic()
```

![Each participant's change, estimated from their data alone and by the
model. Most of the model's estimates are closer to the
mean.](multilevel-models_files/figure-html/unnamed-chunk-7-1.png)

Part of any extreme result is luck, so an estimate that leans towards
the other participants is more accurate on average. It is not an
unbiased estimate for one person, so do not use it if your question is
only about that person. For that, there is [another
estimate](#one-participants-change).

## Add time

So far this is only a tidier version of the same analysis, and it has
the same weakness: anything that changes scores over time counts as an
effect of the intervention.

Here, six participants improve slowly and steadily, and **the
intervention does nothing**. They start it at different timepoints.

``` r

set.seed(42)
starts <- sample(c(6, 8, 10, 12, 14, 16))  # randomly assigned

recovery <- do.call(rbind, lapply(1:6, function(i) {
  data <- simulate_data(participants = 1, timepoints_a = starts[i] - 1, timepoints_b = 21 - starts[i],
                        cohens_d = 0)  # no effect of the intervention
  data$Participant <- i
  data$Score <- data$Score + 0.1 * data$Timepoint  # recovery
  data
}))

sced_plot(recovery, level = "median")
```

![Six participants whose scores rise steadily throughout, with phase B
starting at different
timepoints.](multilevel-models_files/figure-html/unnamed-chunk-8-1.png)

The two step analysis finds a large effect:

- Meta analysis: N = 6, unstandardized effect size (median
  median-difference) = 0.53, median Ruscio’s A = 0.66, Hedges’ g = 0.55,
  95% CI \[0.25, 0.84\], 95% PI \[0.25, 0.84\], p = .0049, not adjusted
  for time

The `time` argument of
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
adds time to the model in one of two ways:

- `time = "linear"` adds a straight trend, shared by everyone.
- `time = "calendar"` adds a separate level for every timepoint, shared
  by everyone. Changes over time can then have any shape.

``` r

options <- c("none", "linear", "calendar")
effects <- do.call(rbind, lapply(options, function(time) {
  data.frame(time = time, sced_multilevel(recovery, time = time)$effect)
}))

effects |>
  transform(p = format_pval_better(p)) |>
  round_df(2) |>
  knitr::kable()
```

| time     |   k | estimate |   se |    df | p       | ci_lwr | ci_upr | pi_lwr | pi_upr |
|:---------|----:|---------:|-----:|------:|:--------|-------:|-------:|-------:|-------:|
| none     |   6 |     0.52 | 0.21 | 12.97 | = .0294 |   0.06 |   0.98 |  -0.03 |   1.07 |
| linear   |   6 |    -0.06 | 0.34 | 28.59 | = .8709 |  -0.74 |   0.63 |  -0.92 |   0.81 |
| calendar |   6 |     0.07 | 0.34 | 26.16 | = .8371 |  -0.63 |   0.77 |  -0.81 |   0.95 |

Modified Brinley plots show the difference. Each point is a participant,
and points on the diagonal did not change. The participants’ scores did
rise, so without an adjustment for time, the points are above the
diagonal:

``` r

sced_plot_brinley(recovery, time = "none")
```

![Modified Brinley plot, not adjusted for time. All participants and the
mean change are above the
diagonal.](multilevel-models_files/figure-html/unnamed-chunk-12-1.png)

Adjusted for time, the points are scattered around the diagonal, and all
of the intervals cross it:

``` r

sced_plot_brinley(recovery, time = "calendar")
```

![Modified Brinley plot. The participants' time-adjusted changes are
scattered around the diagonal, and all intervals cross
it.](multilevel-models_files/figure-html/unnamed-chunk-13-1.png)

Once time is in the model, there is no longer evidence of an effect.
This works because at most timepoints, some participants have started
the intervention and others have not. If the intervention matters, those
who have started should differ from what time alone would lead you to
expect.

This is why the starts must differ. If everyone starts at the same
timepoint, nothing in the data can tell the effect of the intervention
from that of time. `time = "calendar"` then gives an error, and
`time = "linear"` relies entirely on the trend being straight.

### Which one to use

**Use `"calendar"` if timepoints mean the same thing for everyone**,
e.g., timepoint 5 is the same week for all participants. This is called
a concurrent design. It is the only option that can account for events,
such as a holiday that affects everyone.

If participants took part at different times, as in a nonconcurrent
design, they do not share events. Time since joining the study can still
matter, e.g., because people recover or get used to the measure.
`"linear"` accounts for this if the change is steady. `"calendar"` does
if it follows the same course for everyone.

Decide before you look at the results. Adding time makes intervals
wider, because part of the difference between phases can no longer be
attributed to either cause. That uncertainty is real, and not a reason
to leave time out.

## Effects that build up

So far, the models have assumed that the intervention **changes scores
at once, and by the same amount from then on**. Therapy and teaching
often work gradually instead. The adjustment for time then mistakes much
of the improvement for something that would have happened anyway.

Here, the intervention does work. Its effect grows over 10 timepoints to
2 points, and nothing else changes:

``` r

set.seed(7)
gradual <- simulate_data(participants = 6, timepoints_a = starts - 1, timepoints_b = 21 - starts,
                         cohens_d = 2, buildup = 10)

sced_plot(gradual, level = "none")
```

![Six participants whose scores are flat in phase A, and rise steadily
for the first ten timepoints of phase
B.](multilevel-models_files/figure-html/unnamed-chunk-14-1.png)

`effect = "gradual"` lets the change grow in a straight line during
phase B, and estimates its mean over phase B:

``` r

immediate_model <- sced_multilevel(gradual, time = "calendar")
gradual_model <- sced_multilevel(gradual, time = "calendar", effect = "gradual")

rbind(data.frame(effect = "immediate", immediate_model$effect),
      data.frame(effect = "gradual", gradual_model$effect))[c("effect", "estimate", "ci_lwr", "ci_upr")] |>
  round_df(2) |>
  knitr::kable()
```

| effect    | estimate | ci_lwr | ci_upr |
|:----------|---------:|-------:|-------:|
| immediate |    -0.15 |  -1.23 |   0.93 |
| gradual   |     0.99 |   0.19 |   1.79 |

The true mean change over phase B is 1.05. `gradual_model$slope` is how
much the change grew per timepoint. To plot this model, use, e.g.,
`sced_plot(gradual, model = gradual_model)`.

This table shows the results of 400 simulated studies per condition,
with 6 participants, 20 timepoints, slow natural recovery, an
autocorrelation of 0.2, and an effect that grows to 1.5 SD on average.

|  | Full effect at once | After 5 timepoints | After 10 timepoints |
|:---|---:|---:|---:|
| **True mean change over phase B** | **1.49** | **1.15** | **0.78** |
| Estimate, `"immediate"` | 1.52 | 0.61-0.63 | 0.19-0.21 |
| Estimate, `"gradual"` | 1.53-1.56 | 1.08-1.12 | 0.81-0.82 |
| Intervals that contain it, `"immediate"` | 97-98% | 79-82% | 75-77% |
| Intervals that contain it, `"gradual"` | 96-97% | 96% | 97% |
| Significant, `"immediate"` | 89-91% | 24-27% | 4-5% |
| Significant, `"gradual"` | 62-79% | 38-51% | 25-34% |
| Significant, [`sced_randomization_test()`](https://ianhussey.github.io/sced/reference/sced_randomization_test.md) | 89% | 26% | 6% |

Ranges are for `time = "linear"` and `"calendar"`. Without an effect, 6%
of studies were significant with `"immediate"`, and 3-5% with
`"gradual"`.

- **If the effect builds up, the default can miss most of it.**
- **`"gradual"` is less precise**, so it finds immediate effects less
  often. Gradual effects are hard to find with any of these methods,
  because they look like a change over time. With 4 participants, power
  was only 10-16% for the slowest effect.
- **The randomization test is still valid**, but it compares phase
  means, so it often misses gradual effects too.
- **Leaving time out is not a solution**, because natural recovery is
  then counted as part of the effect.

The code is in the
[repository](https://github.com/ianhussey/sced/blob/master/simulations/gradual_effects.R).

### Choose the model in advance

**Choose between `"immediate"` and `"gradual"` before you look at the
results**, from what is known about the intervention, and preregister
the choice. sced doesn’t choose for you, and can’t tell whether you
tried both. If you did, report both, and say which one you had planned.

This table shows what happens if people fit both models and then choose.
It uses the same design as above, with `time = "linear"`, 1000 simulated
studies per condition without an effect, and 400 with one. Ranges are
for 4 and 6 participants.

|  | No effect | Full effect at once | After 10 timepoints |
|:---|---:|---:|---:|
| Significant, `"immediate"` | 3% | 70-92% | 2-4% |
| Significant, `"gradual"` | 3% | 52-78% | 15-32% |
| Significant, at least one of the two | 4-5% | 73-92% | 16-33% |
| Significant, at least one of four (also with `"calendar"`) | 6% | 76-94% | 18-38% |
| Significant, model with the lower AIC | 4% | 64-87% | 15-32% |
| Intervals that contain the true change, model with the lower AIC | 96% | 96-98% | 90-94% |
| Lower AIC for `"gradual"` | 18-24% | 17-22% | 57-75% |

- **Picking whichever model is significant increased false positives**,
  from 3% to 4-5%, and to 6% with four models. The increase is small
  here because the models mostly agree when there is no effect, and each
  has fewer than 5% false positives to begin with. It would grow with
  every other choice, such as which outcome to report or which
  participants to exclude.
- **The models can still give very different estimates**, as in the
  example above. Reporting only the larger one is misleading, even if
  both are significant.
- **Model fit is not a reliable guide in studies this small.** The AIC
  preferred the wrong model in 17-22% of studies with an immediate
  effect, and in 25-43% with a gradual one. If you compare the AIC
  anyway, refit both models with maximum likelihood first
  (`method = "ML"`): the default, REML, can’t be used to compare models
  with different fixed effects.

The code is in the
[repository](https://github.com/ianhussey/sced/blob/master/simulations/choosing_models.R).

### Further reading

The same problem is known from stepped wedge trials, in which groups
also start an intervention at different times ([Kenny et al.,
2022](https://doi.org/10.1002/sim.9511)). Models for single case studies
often include a change in slope for this reason ([Van den Noortgate &
Onghena, 2024](https://doi.org/10.5334/pb.1307)).

## One participant’s change

The black points in the plot above are in the model’s `participants`,
with their 95% intervals:

``` r

sced_multilevel(recovery, time = "calendar")$participants[c("Participant", "difference", "adjusted", "adjusted_ci_lwr",
                                                           "adjusted_ci_upr", "multilevel")] |>
  round_df(2) |>
  knitr::kable(col.names = c("Participant", "Difference in means", "Adjusted", "Lower", "Upper", "Pulled towards the mean"))
```

| Participant | Difference in means | Adjusted | Lower | Upper | Pulled towards the mean |
|:------------|--------------------:|---------:|------:|------:|------------------------:|
| 1           |                0.40 |    -0.27 | -1.67 |  1.13 |                    0.07 |
| 2           |                0.45 |     0.00 | -1.30 |  1.30 |                    0.07 |
| 3           |                0.40 |    -0.15 | -1.55 |  1.24 |                    0.07 |
| 4           |                0.81 |     0.45 | -0.81 |  1.72 |                    0.07 |
| 5           |                0.93 |     0.41 | -0.89 |  1.71 |                    0.07 |
| 6           |                0.43 |    -0.02 | -1.28 |  1.25 |                    0.07 |

`adjusted` is each participant’s own change, in the units of the scores,
after taking out the change over time that everyone shares. Participants
do not borrow from each other here, except to estimate that shared
change, how much scores vary, and their autocorrelation.

Why not use the estimates that are pulled towards the mean, which are
more accurate on average? Because they fail for the participant who
differs from the others. This table shows how often 95% intervals
contained the true change in 250 simulated studies per condition, with
20 timepoints and different starts, and autocorrelations of 0 and 0.4.

|  | Difference in means (Welch) | Pulled towards the mean | Adjusted |
|:---|---:|---:|---:|
| All participants, scores change over time | 58-70% | 93-100% | 94-97% |
| One participant does not change, the other 3 do | 61-72% | 96% | 96-98% |
| One participant does not change, the other 5 do | 57-67% | 81-82% | 93-95% |
| One participant does not change, the other 9 do | 56-66% | 48-51% | 97% |

With 10 participants, intervals around the estimates that are pulled
towards the mean would wrongly show a change for the one person who did
not change in about half of studies.
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
therefore gives intervals only for `adjusted`.

These intervals have limits too:

- **They assume that everyone’s scores are equally variable.** When they
  were not, those of the most variable participants contained the true
  change in 88-89% of cases, and those of the least variable in 99% or
  more.
- **They share one estimate of the change over time.** If it is off,
  they are all off together.
- **They are not for counting.** To judge whether there was a change
  overall, use `effect`.

The code is in the
[repository](https://github.com/ianhussey/sced/blob/master/simulations/person_intervals.R).

## A test without a model

If participants were **randomly assigned to their starts**, there is a
test that needs no assumptions about time or autocorrelation. If the
intervention does nothing, it would make no difference who started when.
[`sced_randomization_test()`](https://ianhussey.github.io/sced/reference/sced_randomization_test.md)
moves participants to each other’s starts in every possible way, and
checks whether the actual assignment gives an unusually large change.

``` r

test <- sced_randomization_test(recovery)
round_df(test, 3)
```

    ##   k starts mean_difference expected_difference assignments exact     p
    ## 1 6      6            0.57               0.571         720  TRUE 0.992
    ##   smallest_p
    ## 1      0.001

Scores were 0.57 points higher in phase B. But they would have been 0.57
points higher on average whoever had started when, so the actual
assignment is not unusual, p = .9917.

This test has two limits:

- **It is not valid if starts were not random**, e.g., if each
  participant started once their baseline looked stable.
- **It needs enough participants.** Three participants can be assigned
  to three starts in only 6 ways, so *p* can never be below 0.17. Five
  participants have 120.

It gives no estimate of the size of the effect, so report it together
with the model.

## How well do these work?

This table shows how often each analysis was significant (p ≤ .05) in
400 simulated studies per condition, with 6 participants, 20 timepoints,
and different starts for everyone. In the first three columns there is
no true effect, so the values should be 5%. Ranges are for
autocorrelations of 0 and 0.4.

| Analysis | Nothing changes | Everyone slowly recovers | An event affects everyone | True effect of 1 SD |
|:---|---:|---:|---:|---:|
| Two steps, [`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md) | 6% | 53-67% | 49-65% | 67-87% |
| [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md), `time = "none"` | 4% | 37-66% | 29-63% | 73-88% |
| [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md), `time = "linear"` | 6% | 6% | 5-6% | 56-70% |
| [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md), `time = "calendar"` | 5% | 5% | 5% | 56-66% |
| [`sced_randomization_test()`](https://ianhussey.github.io/sced/reference/sced_randomization_test.md) | 6% | 6% | 6% | 53-71% |

- **Analyses that ignore time are often wrong when scores change for
  another reason.** Those that include it are not.
- **Including time costs some power.** The higher power of the other
  analyses is of no use if you cannot tell what caused the change.
- **Four participants are few.** False positives were still 3-6% with
  time in the model, but power was only 31-47%, and 28-39% for the
  randomization test.
- **Different starts are essential.** When everyone started at the same
  timepoint, and the event happened then, `time = "linear"` was
  significant in 57-66% of studies with 6 participants, although there
  was no effect.

The 95% intervals of the models with time contained the true effect in
94-97% of studies. The scores were normally distributed, and the effect
was immediate, so these are favourable conditions. The code is in the
[repository](https://github.com/ianhussey/sced/blob/master/simulations/multiple_baseline.R).

## What this still cannot do

These analyses account for changes over time that are **shared by all
participants**. They do not account for reactions to starting an
intervention, such as expectations, or for an event that happened to
coincide with one participant’s start. They also do not make up for a
small number of participants, and results from a few people say little
about others. See
[`vignette("uses-and-misuses")`](https://ianhussey.github.io/sced/articles/uses-and-misuses.md).

By default, the models also assume that the intervention changes scores
at once. See [effects that build up](#effects-that-build-up).

## Fit it yourself

[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
is meant as a first step. It returns the code of its model, which uses
the nlme package:

``` r

cat(model$code)
```

    ## nlme::lme(Score ~ Condition,
    ##           random = list(Participant = nlme::pdDiag(~ Condition)),
    ##           correlation = nlme::corAR1(form = ~ Timepoint | Participant),
    ##           data = data,
    ##           control = nlme::lmeControl(opt = "optim", maxIter = 200, msMaxIter = 500))

- `Score ~ Condition` is the part that is the same for everyone: the
  mean baseline level, and the mean change.
- `random` lets each participant have their own level and change.
  `pdDiag` means that these two are not correlated, because a few
  participants cannot tell you whether they are.
- `correlation` lets the errors of adjacent timepoints be correlated.

You can copy this code and change it. For example, this version lets
some participants’ scores vary more than others’:

``` r

data <- as.data.frame(simulated_data)

fit <- nlme::lme(Score ~ Condition + Timepoint,
                 random = list(Participant = nlme::pdDiag(~ Condition)),
                 correlation = nlme::corAR1(form = ~ Timepoint | Participant),
                 weights = nlme::varIdent(form = ~ 1 | Participant),
                 data = data,
                 control = nlme::lmeControl(opt = "optim"))
round(summary(fit)$tTable, 2)
```

    ##             Value Std.Error  DF t-value p-value
    ## (Intercept) -0.18      0.17 172   -1.04    0.30
    ## ConditionB   1.35      0.26 172    5.13    0.00
    ## Timepoint    0.03      0.02 172    1.71    0.09

Complicated models need more data than most single case studies have, so
add terms because you have a reason to, and report how much the results
depend on them.

[`summary()`](https://rdrr.io/r/base/summary.html) of an nlme model uses
degrees of freedom that are too large when there are few participants,
so its *p* values are too small.
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
corrects this with the method of Kenward and Roger (1997). For your own
models, the [lmerTest](https://CRAN.R-project.org/package=lmerTest)
package does this for models without autocorrelation.

### Where to go next

To report your analysis, see what guidelines ask for in
[`vignette("guidelines")`](https://ianhussey.github.io/sced/articles/guidelines.md).

- [lme4](https://CRAN.R-project.org/package=lme4) is the most widely
  used package for multilevel models, but cannot model autocorrelation.
- [glmmTMB](https://CRAN.R-project.org/package=glmmTMB) can, and also
  fits models for counts and proportions.
- [brms](https://CRAN.R-project.org/package=brms) fits Bayesian models,
  which suit small numbers of participants if you have good prior
  information.
- [scdhlm](https://jepusto.github.io/scdhlm/) is made for single case
  designs, and calculates effect sizes that are comparable with those of
  group designs for a wider range of models than
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md).

## References

Kenny, A., Voldal, E. C., Xia, F., Heagerty, P. J., & Hughes, J. P.
(2022). Analysis of stepped wedge cluster randomized trials in the
presence of a time-varying treatment effect. *Statistics in Medicine,
41*(22), 4311-4339. <https://doi.org/10.1002/sim.9511>

Kenward, M. G., & Roger, J. H. (1997). Small sample inference for fixed
effects from restricted maximum likelihood. *Biometrics, 53*(3),
983-997. <https://doi.org/10.2307/2533558>

Van den Noortgate, W., & Onghena, P. (2024). Harnessing available
evidence in single-case experimental studies: The use of multilevel
meta-analysis. *Psychologica Belgica, 64*(1), 164-184.
<https://doi.org/10.5334/pb.1307>

Wampold, B. E., & Worsham, N. L. (1986). Randomization tests for
multiple-baseline designs. *Behavioral Assessment, 8*(2), 135-143.

# Estimating efficacy: Adding a control arm

**To estimate whether an intervention works, add a control arm, and
randomly assign people to the arms.** A single baseline A-B design
cannot do this, because it shows only that scores changed, and not why.
See
[`vignette("uses-and-misuses")`](https://ianhussey.github.io/sced/articles/uses-and-misuses.md)
for the reasons.

This article keeps the many measurements of an A-B design, and adds a
second group that does not receive the intervention. It covers what to
call such a study, how many people it needs, and how to analyse it.

**sced’s own functions do not compare arms.** They would treat everyone
as one group, and there is a warning if your data has a column such as
`Arm`. The analysis below uses short code with base R, nlme, and ggplot2
instead.

## What the control arm adds

People often improve without the intervention, e.g., through natural
recovery or regression to the mean. If they are randomly assigned to
arms, these things affect both arms alike on average. The change in the
control arm shows what would have happened anyway, and **the effect of
the intervention is how much more the intervention arm changed**.

Here is a simulated trial with 20 people per arm, and 14 daily
measurements in each phase. Everyone’s symptoms improve slowly,
whichever arm they are in. The intervention adds an improvement of 6
points.

``` r

library(sced)

simulate_arm <- function(arm, effect) {
  data <- simulate_data(participants = 20, timepoints_a = 14, timepoints_b = 14,
                        cohens_d = effect,       # effect of the intervention, in SDs of a person's scores
                        trend = -0.04,           # natural recovery
                        sd_baseline = 1,         # how much people's baselines differ
                        sd_effect = 0.6,         # how much people's changes differ, in both arms
                        autocorrelation = 0.3)
  data$Participant <- paste(arm, data$Participant)
  data$Arm <- arm
  data$Score <- 30 + 5 * data$Score
  data
}

set.seed(42)
trial <- rbind(simulate_arm("Control", 0),
               simulate_arm("Intervention", -1.2))
trial$Arm <- factor(trial$Arm, levels = c("Control", "Intervention"))
```

In both arms, `Condition` is `"A"` before people were assigned to an
arm, and `"B"` afterwards. **For the control arm, phase B is the time in
the control condition**, e.g., on a waitlist.

``` r

library(ggplot2)

ggplot(trial, aes(Timepoint, Score, colour = Arm, fill = Arm)) +
  geom_line(aes(group = Participant), alpha = 0.15, linewidth = 0.3) +
  stat_summary(aes(group = interaction(Arm, Condition)), fun.data = mean_se, fun.args = list(mult = 1.96),
               geom = "ribbon", alpha = 0.2, colour = NA) +
  stat_summary(aes(group = interaction(Arm, Condition)), fun = mean, geom = "line", linewidth = 1) +
  geom_vline(xintercept = 14.5, linetype = "dotted") +
  scale_colour_manual(values = c("#f47230", "#257de0"), aesthetics = c("colour", "fill")) +
  labs(y = "Symptoms", caption = "Thin lines: individuals. Thick lines: means, with 95% intervals.") +
  theme_classic() +
  theme(legend.position = "top")
```

![Mean scores of each arm at each timepoint, with thin lines for
individuals. The arms overlap in phase A, and the intervention arm is
lower in phase
B.](estimating-efficacy_files/figure-html/unnamed-chunk-3-1.png)

Symptoms fell by 8.4 points in the intervention arm. An A-B study would
have had only this number. They also fell by 3.3 points in the control
arm, so that part was not caused by the intervention.

## What to call it

**With random allocation, this is a randomized controlled trial (RCT)
with repeated measurement.** Terms that are easily confused with it
describe other things:

| Term | What it describes | Does it apply? |
|----|----|----|
| Randomized controlled trial | How people come to receive the intervention | Yes, if allocation was random |
| Single Case Experimental Design (SCED) | A comparison between phases within the same person | No, if the main comparison is between arms |
| Ecological momentary assessment (EMA), experience sampling | How scores are collected: repeatedly, in daily life, about the present moment | Only if they were collected in this way |
| Intensive longitudinal data | The kind of data: many timepoints per person | Yes |

So a trial can use EMA, and it does not become a SCED by having many
timepoints. In an article, you could write “a two-arm randomized
controlled trial with daily measurement during a baseline and an
intervention phase”. Report it with the CONSORT guideline for randomized
trials ([Hopewell et al.,
2025](https://doi.org/10.1371/journal.pmed.1004587)).

If people were not randomly assigned, call it a non-randomized
controlled study. The arms may then have differed from the start in ways
that explain the result, so it is much weaker evidence of efficacy.

If the control arm is a waitlist and you keep measuring once they
receive the intervention, the study is also a multiple baseline design
with two starts. See
[`vignette("multilevel-models")`](https://ianhussey.github.io/sced/articles/multilevel-models.md).

## How many people and timepoints?

**With the same number of people and the same measure, many timepoints
give more power than a single timepoint, often much more.** This table
shows the power to find an effect of 0.5 standard deviations (SDs), from
4000 simulated trials for each number:

| People per arm | 1 timepoint per phase |   5 |  14 |  28 |
|---------------:|----------------------:|----:|----:|----:|
|             10 |                   22% | 33% | 42% | 46% |
|             20 |                   42% | 60% | 74% | 79% |
|             30 |                   59% | 80% | 90% | 93% |
|             50 |                   82% | 94% | 99% | 99% |

To reach 80% power, you would need about 57 people per arm with 1
timepoint per phase, and 23 with 14.

These numbers assume that half of the variance of single scores is
stable differences between people, that people’s true levels in the two
phases correlate at .7, and that autocorrelation is .3. The effect is
immediate, its SD is that of single scores from different people, and
nobody drops out. The code is in the
[repository](https://github.com/ianhussey/sced/blob/master/simulations/two_arm.R),
so that you can change these assumptions.

There are limits to what more timepoints can do:

- **Power levels off.** More timepoints reduce the noise in each
  person’s mean, but people also truly differ in how they change. Here,
  you would need about 18 people per arm even with unlimited timepoints.
  [Vickers (2003)](https://doi.org/10.1186/1471-2288-3-22) likewise
  found little value in more than about four to seven measurements,
  unless they correlate weakly.
- **People are worth more than timepoints.** With 560 scores per arm, 56
  people with 5 timepoints per phase had 97% power. With 20 people and
  14 timepoints, it was 74%.
- **A better measure can replace many timepoints.** Suppose that 80% of
  the variance of a questionnaire is stable differences between people,
  but only 30% for a single daily item. If the true effect is the same,
  the questionnaire needs 39 people per arm when used once per phase.
  The item needs 41 when used 14 times per phase. Effects can also be
  smaller on EMA than on questionnaires, as in the trials that [Webb et
  al. (2025)](https://doi.org/10.2196/69297) analysed.
- **Averaging over phase B can hide an effect that builds up.** See the
  next section.

**This is not a way to do a trial with very few people.** The control
arm is what supports the causal claim, and timepoints only make the
estimate more precise. With 10 people per arm, power was below 50% even
with 28 timepoints per phase.

## Analyse the data

### Compare means, adjusted for the baseline

The simplest good analysis has one row per person. It compares the arms’
means in phase B, adjusted for each person’s mean in phase A. This is
known as analysis of covariance (ANCOVA).

``` r

means <- aggregate(Score ~ Participant + Arm + Condition, data = trial, FUN = mean)
people <- reshape(means, idvar = c("Participant", "Arm"), timevar = "Condition", direction = "wide")

ancova <- lm(Score.B ~ Score.A + Arm, data = people)

cbind(estimate = coef(ancova), confint(ancova))["ArmIntervention", ] |>
  round(2)
```

    ## estimate    2.5 %   97.5 % 
    ##    -4.83    -7.57    -2.09

**This is the estimated effect of the intervention.** Symptoms were 4.8
points lower in the intervention arm than in the control arm, 95% CI
\[2.1, 7.6\]. The true effect in this simulation is 6 points.

The intervention arm happened to start with slightly worse symptoms,
which is normal with random allocation. The adjustment takes this into
account. It also gives more precise estimates than comparing the
changes, or phase B alone ([Frison & Pocock,
1992](https://doi.org/10.1002/sim.4780111304)). In simulations without
an effect, 5% of trials were significant with 5, 10, or 20 people per
arm, as they should be.

### Use a multilevel model

ANCOVA leaves out people who have no scores in one of the phases, and
gives everyone the same weight, however many scores they have. If scores
are missing, a multilevel model of all scores makes better use of the
data. [Coffman et
al. (2016)](https://doi.org/10.1136/bmjopen-2016-013096) recommend this
version for randomized trials:

``` r

library(nlme)

trial$phase_B <- as.numeric(trial$Condition == "B")
trial$intervention <- as.numeric(trial$Condition == "B" & trial$Arm == "Intervention")

model <- lme(Score ~ phase_B + intervention,
             random = ~ phase_B | Participant,
             correlation = corAR1(form = ~ Timepoint | Participant),
             data = trial,
             control = lmeControl(opt = "optim", maxIter = 200, msMaxIter = 500))

result <- summary(model)$tTable["intervention", ]
df <- length(unique(trial$Participant)) - 3
margin <- qt(0.975, df) * result[["Std.Error"]]

c(estimate = result[["Value"]],
  ci_lwr = result[["Value"]] - margin,
  ci_upr = result[["Value"]] + margin,
  p = 2 * pt(-abs(result[["Value"]] / result[["Std.Error"]]), df)) |>
  signif(2)
```

    ## estimate   ci_lwr   ci_upr        p 
    ## -5.10000 -7.70000 -2.50000  0.00037

- `phase_B` is the change in the control arm.
- `intervention` is how much more the intervention arm changed, i.e.,
  **the effect**.
- **There is no term for a difference between arms in phase A**, because
  random allocation means that any such difference is due to chance.
  This has the same purpose as adjusting for the baseline in ANCOVA. If
  people were not randomly assigned, this model is wrong.
- `random` lets each person have their own baseline level and their own
  change, and lets the two be correlated.

**Do not use the *p* value that `summary(model)` prints if you have few
people.** Its degrees of freedom are based on the number of scores and
not of people. In 400 simulated trials without an effect, 14% were
significant with 5 people per arm, and 8% with 10. With the number of
people minus 3, as in the code above, it was 8% and 6%. With so few
people, ANCOVA is the safer choice.

### If the effect builds up

Both analyses estimate the mean effect over all of phase B, including
the time before the intervention has had its full effect. In our
calculations for 30 people per arm and 28 timepoints per phase, this
mattered a lot:

| Time until the full effect | 1 timepoint per phase, the second at the end | Mean of all of phase B | Mean of the last 7 timepoints |
|----|---:|---:|---:|
| Immediate | 53% | 93% | 86% |
| Half of phase B | 53% | 76% | 86% |
| All of phase B | 53% | 43% | 78% |

If you expect a gradual effect, choose in advance to compare the arms at
the end of phase B. For example, this uses all of phase A, and the last
7 timepoints of phase B:

``` r

end_of_trial <- subset(trial, Condition == "A" | Timepoint > 21)
```

You can then use the same code as above. Preregister which timepoints
you will use, because trying several and reporting the best one gives
false positives.

### What not to do

- **Do not test each arm on its own.** A significant change in one arm
  and not in the other does not show that the arms differ ([Gelman &
  Stern, 2006](https://doi.org/10.1198/000313006X152649)). Test the
  difference between them.
- **Do not treat scores as people.** 20 people with 28 scores each are
  not 560 people.
- **Do not use
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  or
  [`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md)
  for everyone together.** They would average the two arms. You can use
  [`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md)
  for each arm, to look at individuals.

## Word your conclusions

With random allocation, a comparison between arms supports causal
language that an A-B design does not:

| Result | Example |
|----|----|
| Difference between arms | “The intervention reduced symptoms, compared with a waitlist” |
| Change within one arm | “Symptoms fell in the intervention arm” |
| One person’s change | “This person’s symptoms improved” |

- **Always name the control condition**, because the effect is relative
  to it. A waitlist controls for natural recovery, but not for attention
  or expectations.
- **“Benefit” and “harm” are about the arms, not about individuals.** We
  never see how a person would have done in the other arm, so one
  person’s change is still only an improvement or a deterioration.

## What can still go wrong

- **Dropout.** If people leave one arm for different reasons than the
  other, the arms are no longer comparable. Report how many people
  dropped out of each arm. Keep everyone in the arm that they were
  assigned to.
- **Allocation that is not random**, e.g., by preference, or by who
  arrives first. Use a random sequence that the person who recruits
  cannot foresee.
- **Arms of unequal size.** If people’s changes also vary more in the
  smaller arm, there are too many false positives. This was 8% with
  ANCOVA in our simulation of 20 people in the control arm, and 10 in
  the intervention arm whose changes varied more. Equal arms avoid most
  of this.
- **Reactions to measurement.** Many measurements are a burden, and
  answering them can itself change how people feel. This affects both
  arms, but not always equally.

## References

Coffman, C. J., Edelman, D., & Woolson, R. F. (2016). To condition or
not condition? Analysing ‘change’ in longitudinal randomised controlled
trials. *BMJ Open, 6*(12), e013096.
<https://doi.org/10.1136/bmjopen-2016-013096>

Frison, L., & Pocock, S. J. (1992). Repeated measures in clinical
trials: Analysis using mean summary statistics and its implications for
design. *Statistics in Medicine, 11*(13), 1685-1704.
<https://doi.org/10.1002/sim.4780111304>

Gelman, A., & Stern, H. (2006). The difference between “significant” and
“not significant” is not itself statistically significant. *The American
Statistician, 60*(4), 328-331.
<https://doi.org/10.1198/000313006X152649>

Hopewell, S., Chan, A.-W., Collins, G. S., et al. (2025). CONSORT 2025
statement: Updated guideline for reporting randomised trials. *PLOS
Medicine, 22*(4), e1004587.
<https://doi.org/10.1371/journal.pmed.1004587>

Vickers, A. J. (2003). How many repeated measures in repeated measures
designs? Statistical issues for comparative trials. *BMC Medical
Research Methodology, 3*, 22. <https://doi.org/10.1186/1471-2288-3-22>

Webb, C. A., Hilt, L. M., Swords, C. M., Bolt, D. M., Fisher, H., &
Goldberg, S. B. (2025). Ecological momentary assessment as a measure of
intervention change: Evaluation in 4 digital mental health trials.
*Journal of Medical Internet Research, 27*, e69297.
<https://doi.org/10.2196/69297>

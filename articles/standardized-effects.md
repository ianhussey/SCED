# Standardized effects from the multilevel model

[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
estimates the mean change in the units of the scores. To compare studies
that used different measures, you need an effect size without units,
such as Cohen’s d. **The model can provide one. The question is what to
divide the change by.**

- **To compare with group studies, use `"total"`.** It divides by how
  much single scores differ between people. This is the counterpart of
  Cohen’s d. Among the versions for repeated measures, it is closest to
  d_(rm) and d_(av), and not to d_(z).
- **To compare with other single case effect sizes, use `"within"`.** It
  divides by how much one person’s scores vary within a phase, like the
  Hedges’ g of
  [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md).
- **The two can differ greatly, so always say which one you report.**

If everyone in your field uses the same measure, the unstandardized
change is easier to interpret, and needs none of this.

## Example

Six simulated participants start the intervention at different
timepoints. The true change is 1.5 points on average. One person’s
scores vary with a standard deviation (SD) of 1, and people’s baseline
levels differ with an SD of 1.5.

``` r

library(sced)

set.seed(5)
starts <- c(6, 8, 10, 12, 14, 16)
data <- simulate_data(participants = 6, timepoints_a = starts - 1, timepoints_b = 21 - starts, cohens_d = 1.5,
                      autocorrelation = 0.2, trend = 0.05, sd_baseline = 1.5, sd_effect = 0.5)

model <- sced_multilevel(data, time = "calendar")
round_df(model$standardized, 2)
```

    ##   denominator estimate ci_lwr ci_upr pi_lwr pi_upr   sd sd_df
    ## 1       total     0.76   0.28   1.54  -0.04   1.91 1.97  8.42
    ## 2      within     1.60   0.65   2.66  -0.09   3.40 1.02 59.69

It is the same change in both rows. Compared with the differences
between people, it is 0.76, 95% CI \[0.28, 1.54\]. Compared with how
much one person varies, it is 1.60, 95% CI \[0.65, 2.66\]. The true
values are 0.83 and 1.50.

You could report this as:

> Scores were 1.65 points higher in phase B, 95% CI \[0.67, 2.63\]. The
> design-comparable standardized mean difference, i.e., divided by the
> total standard deviation between single scores of different people,
> was 0.76, 95% CI \[0.28, 1.54\].

## Why there is more than one answer

In a group study with one score per person, there is only one SD:
people’s scores differ, and it does not matter why. When each person is
measured repeatedly, the model separates this variation into parts:

| Part | In `model$variation` | What it is |
|----|----|----|
| Between people | `sd_baseline` | People have different levels |
| Within people | `sd_error` | One person’s scores vary from one timepoint to the next |
| Change | `sd_change` | The intervention changes some people more than others |

Each choice of parts gives a different effect size:

| Divide by | Formula | What it tells you |
|----|----|----|
| **Total** | √(`sd_baseline`² + `sd_error`²) | How large is the change compared with differences between people? |
| **Within** | `sd_error` | How large is the change compared with one person’s usual ups and downs? |
| Total, both phases | √(`sd_baseline`² + `sd_error`² + `sd_change`²/2) | As total, but also counts that people change by different amounts, as the pooled SD of a group study does |
| Between | `sd_baseline` | How large is the change compared with differences between people’s true levels? |
| Change | `sd_change` | How consistent is the change across people? This is a relative of d_(z) |

### Total matches a group study

Suppose the same people had taken part in a trial with one score per
person, and half of them had received the intervention. With enough
people to make chance unimportant:

``` r

set.seed(1)
n <- 100000
level <- rnorm(2 * n, sd = 1.5)
change <- rnorm(n, mean = 1.5, sd = 0.5)
control <- level[1:n] + rnorm(n)
intervention <- level[n + 1:n] + change + rnorm(n)

# Cohen's d with the SD of the control group, and with the pooled SD
difference <- mean(intervention) - mean(control)
c(control_sd = difference / sd(control),
  pooled_sd = difference / sqrt((var(control) + var(intervention)) / 2)) |>
  round(2)
```

    ## control_sd  pooled_sd 
    ##       0.83       0.82

Both are close to the true total value of 0.83, and far from the within
value of 1.50. **Comparing a within value with group studies, or with
Cohen’s cutoffs of 0.2, 0.5, and 0.8, makes a single case study look
much better than it is.**

### Is this d_(av), d_(rm), or d_(z)?

Studies that measure each person once before and once after an
intervention use several versions of Cohen’s d (Lakens, 2013). They
differ in what they divide the mean change by:

- **d_(av)**: the average of the SDs before and after.
- **d_(rm)**: the SD of the change scores, corrected for the correlation
  between before and after. It is the same as d_(av) if the two SDs are
  equal.
- **d_(z)**: the SD of the change scores, without a correction.

**`"total"` is closest to d_(rm).** This is because of the interval:

- **The estimate is close to both d_(av) and d_(rm).** All three divide
  by an SD of single scores from different people. `"total"` uses the SD
  in phase A only, which differs little from the others unless people
  change by very different amounts.
- **The interval is like that of d_(rm)**, if d_(rm) is given an
  interval that takes the correlation between a person’s scores into
  account, and d_(av) one that does not. The model compares each person
  with themselves, so stable differences between people do not make the
  estimated change less certain. In simulated studies like the example,
  its standard error was 0.44 whether baselines differed with an SD of
  0.5, 1.5, or 3. If the phases had come from different people, it would
  have been about 0.52, 0.95, and 1.76.

The interval is not identical to one for d_(rm), because it also adjusts
for time and autocorrelation, and includes the uncertainty of the SD.

These are the true values for the example, ignoring autocorrelation:

|  | One score per person and phase | Average of 10 scores per person and phase |
|----|---:|---:|
| d_(av) | 0.82 | 0.95 |
| d_(rm) | 0.82 | 0.95 |
| d_(z) | 1.00 | 2.24 |
| **`"total"`** | **0.83** | **0.83** |
| `"within"` | 1.50 | 1.50 |

- **`"within"` has no exact counterpart.** Like d_(z), it ignores
  differences between people. If everyone changes by the same amount, it
  is √2 times the d_(z) of single scores.
- **Averaging each person’s scores first makes effect sizes larger**,
  above all d_(z), because averages vary less than single scores. The
  model’s versions do not depend on the number of timepoints in this
  way. Check whether a study averaged its scores before you compare it
  with `"total"`.

## What others recommend

This question has been discussed for a long time, both for single case
designs and for repeated measures in general. **Those who want a
counterpart of Cohen’s d mostly agree on the total SD.**

**In single case research:**

- Hedges, Pustejovsky, and Shadish (2012, 2013) defined an effect size
  for single case designs that has the same meaning as d in a group
  study, by dividing by the total SD. Shadish et al. (2014) introduce it
  to applied researchers. Pustejovsky, Hedges, and Shadish (2014)
  extended it to multilevel models with trends and with changes that
  vary between people. It is known as the **design-comparable** or
  **between-case** standardized mean difference. **Our `"total"` is this
  effect size**, and the estimate is the same as that of their lmeInfo
  and scdhlm packages.
- The online [Methods Guide for Effect Estimation and Synthesis of
  Single-Case Studies](https://jepusto.github.io/SCD-Methods-Guide/)
  recommends it for combining single case with group studies. It needs
  at least three participants. The guide treats effect sizes that are
  standardized within a person separately, as descriptions of individual
  participants.
- Ugille et al. (2012) standardized by the SD within each participant,
  for meta-analyses of single case studies. Without a correction, this
  overestimated large effects in short series.
- Manolov, Moeyaert, and Fingerhut (2022) discuss how to choose an
  effect size for single case designs in advance, including between-case
  and within-case versions.
- There are critics. Kratochwill et al. (2021) discuss limitations of
  design-comparable effect sizes in the What Works Clearinghouse
  standards. King et al. (2024) found that 60% of a sample of single
  case studies in special education did not meet the requirements for
  calculating them.

**In mixed models and repeated measures more generally:**

- Lakens (2013) explains d_(av), d_(rm), and d_(z), and recommends
  reporting d_(av) or d_(rm), with d_(av) for meta-analysis.
- Jake Westfall’s blog post [Five different “Cohen’s d” statistics for
  within-subject
  designs](https://jakewestfall.org/blog/index.php/2016/03/25/five-different-cohens-d-statistics-for-within-subject-designs/) (2016)
  shows how far the versions can differ for the same data. He prefers
  the SD of all responses, ignoring the design, because it can be
  compared across designs. He argues that versions such as d_(z), or
  those that use the residual SD (our `"within"`), should not be called
  Cohen’s d. He is also skeptical of standardized effect sizes in
  general.
- Westfall, Kenny, and Judd (2014) divide by the square root of the sum
  of all variances in the model, including those of the effect.
  Brysbaert and Stevens (2018) explain this for a wider audience.
- Feingold (2009) showed that effect sizes from different designs agree
  if all of them use the SD of raw scores, and recommended the SD at
  baseline for models of change over time. Solomon Kurz’s [blog
  post](https://solomonkurz.netlify.app/blog/2021-04-22-effect-sizes-for-experimental-trials-analyzed-with-multilevel-growth-models-two-of-two/) (2021)
  works through this in R, and also recommends the baseline SD.

They differ on whether to include the variation of the change.
Pustejovsky and colleagues and Feingold use the baseline, as we do,
because the intervention cannot have affected it. In our simulations
this made little difference.

## Simulations

Can these be estimated from a handful of people? We simulated 1,000
multiple baseline studies in each of 39 conditions, with 4, 6, or 10
participants. Most had 20 timepoints, an average change of 1.5 times the
SD within a person, and an autocorrelation of 0 to 0.4. Differences
between people were half as large as, equal to, or twice the variation
within a person. Scores also rose over time regardless of the
intervention. All were analysed with
`sced_multilevel(time = "calendar")`.

The simulation can be reproduced with
[`standardized_effect.R`](https://github.com/ianhussey/sced/blob/master/simulations/standardized_effect.R).

### Which denominators can be estimated?

This table shows by how much the average estimate differed from the true
value, as a percentage of it. Ranges are across all conditions with a
true change. For between and change, averages are meaningless, because
some estimates were extremely large, so medians are shown instead. The
row for change leaves out the condition in which everyone changed by the
same amount.

| Divide by | 4 participants | 6 participants | 10 participants |
|----|---:|---:|---:|
| **From the model** |  |  |  |
| Total | +1 to +6% | 0 to +6% | -1 to +5% |
| Total, both phases | 0 to +7% | 0 to +7% | -1 to +6% |
| Within | +1 to +9% | 0 to +5% | -2 to +3% |
| Between (median) | -53 to -20% | -45 to -9% | -32 to +3% |
| Change (median) | -63 to +2250% | -53 to +1254% | -50 to -17% |
| **Calculated directly from the scores** |  |  |  |
| SD of all baseline scores | +2 to +33% | +1 to +19% | -5 to +10% |
| SD of all scores | -38 to +3% | -39 to -2% | -40 to -6% |
| SD within participants and phases, pooled | -10 to +7% | -9 to +5% | -12 to +3% |

- **Total and within work, even with 4 participants.** The larger values
  for total are from the condition in which people with higher baselines
  changed less, and for within from the one in which some people’s
  scores were much more variable than others’.
- **Between and change do not work.** With few participants, the model
  often estimates that people do not differ at all, and dividing by
  almost zero gives an absurdly large effect. In addition, a perfectly
  consistent change would have an infinite effect size.
- **Do not calculate the SD directly from the scores.** The SD of all
  scores includes the change itself, so larger effects are
  underestimated more. All three also include changes over time, which
  the model removes.
- **The correction for small samples is needed.** Without it, total
  would have been 4 to 21% too large with 4 participants. This is the
  same type of correction that turns Cohen’s d into Hedges’ g.

An unbiased estimate can still be imprecise. With 4 participants and
equal variation between and within people, the true total effect was
1.06, and a typical 95% interval was 1.8 wide. With 10 participants, it
was 1.1. **Report the interval, and do not interpret the estimate of one
small study as exact.**

### Which interval?

The interval has to reflect that both the change and the SD are
estimated. We compared three:

- **Combined.** Combines the interval of the change from
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  with the interval of the SD (Donner & Zou, 2012).
- **Symmetric.** The estimate plus or minus a multiple of its standard
  error, as in Pustejovsky et al. (2014). This is the default of the
  lmeInfo package.
- **Noncentral *t*.** The other option in lmeInfo, and what
  [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
  uses for Hedges’ g.

The latter two were calculated with the standard error of
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md),
so they can differ slightly from those of lmeInfo. Coverage is the
percentage of 95% intervals that contained the true value, and should be
95%. Ranges are across conditions in which participants’ scores were
equally variable.

|                | 4 participants | 6 participants | 10 participants |
|----------------|---------------:|---------------:|----------------:|
| **Total**      |                |                |                 |
| Combined       |         93-96% |         92-95% |          93-96% |
| Symmetric      |         95-99% |         94-97% |          94-96% |
| Noncentral *t* |         92-96% |         91-96% |          93-95% |
| **Within**     |                |                |                 |
| Combined       |         95-97% |         94-96% |          95-96% |
| Symmetric      |         93-97% |         94-96% |          95-96% |
| Noncentral *t* |         92-95% |         93-95% |          94-96% |

**All three are acceptable, and coverage does not single out a winner.**
We chose the combined interval for a different reason: it includes zero
exactly when the interval of the unstandardized change does. The same
analysis therefore cannot be significant in points and not significant
in SDs. The noncentral *t* interval disagreed with the *p* value of the
change in up to 13% of studies with 4 participants.

### Where it is still weak

- **People whose scores are not equally variable.** When this differed
  widely between participants, the interval of within covered 91-93%,
  and the estimate was 3 to 9% too large. Total was less affected, with
  coverage of 94-95%.
- **Very large effects.** With a change of 3 times the SD within a
  person, the interval of total covered 92-93%.
- **Only normally distributed scores were simulated.** Chen et
  al. (2024) simulated the design-comparable effect size with non-normal
  scores. They found it to be unbiased, but very imprecise with few
  participants who differ a lot, and give recommendations on when to use
  it.

## Each participant’s standardized change

The model’s `participants` include each person’s own time-adjusted
change, in the units of the scores (`adjusted`) and standardized
(`standardized`):

``` r

model$participants[c("Participant", "adjusted", "adjusted_ci_lwr", "adjusted_ci_upr",
                     "standardized", "standardized_ci_lwr", "standardized_ci_upr")] |>
  round_df(2) |>
  knitr::kable(col.names = c("Participant", "Change", "Lower", "Upper", "Standardized change", "Lower", "Upper"))
```

| Participant | Change | Lower | Upper | Standardized change | Lower | Upper |
|:------------|-------:|------:|------:|--------------------:|------:|------:|
| 1           |   1.06 | -0.56 |  2.67 |                1.02 | -0.55 |  2.67 |
| 2           |   1.83 |  0.29 |  3.36 |                1.77 |  0.29 |  3.38 |
| 3           |   1.24 | -0.25 |  2.74 |                1.20 | -0.25 |  2.74 |
| 4           |   1.98 |  0.49 |  3.48 |                1.92 |  0.47 |  3.50 |
| 5           |   3.01 |  1.47 |  4.54 |                2.91 |  1.41 |  4.60 |
| 6           |   0.63 | -0.99 |  2.24 |                0.61 | -0.97 |  2.23 |

These are divided by the same SD as `"within"`, so they are the
counterpart of the Hedges’ g of
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md),
but adjusted for time and autocorrelation. There is no version with the
total SD: a comparison with differences between people is about the
group, and not about one person.

Everyone’s change is divided by the same SD, which is estimated from all
participants’ scores. Hedges’ g divides by the person’s own SD, which is
imprecise when there are few timepoints. The two differ most for someone
whose scores are much more or less variable than the others’.

We simulated 300 studies in each of 15 conditions, with 3, 6, or 10
participants, 20 timepoints, autocorrelations of 0 to 0.4, and scores
that rose over time regardless of the intervention
([`standardized_participants.R`](https://github.com/ianhussey/sced/blob/master/simulations/standardized_participants.R)):

|  | Coverage of 95% intervals |
|:---|---:|
| Participants’ scores are equally variable | 95-96% |
| One participant does not change, and the others do: all participants | 95-96% |
| The same, only the one who does not change | 93-97% |
| Participants’ scores are not equally variable: all participants | 93-94% |
| The same, only those with an SD at least 30% larger than typical, 6 or 10 participants | 83-87% |

As with the unstandardized intervals, **do not rely on the interval of a
participant whose scores vary much more than the others’**, and do not
count the participants whose intervals exclude zero.

## Before you compare with group studies

Even with the right denominator, a comparison is only fair if:

- **The participants are similar.** The total SD depends on who took
  part. If you selected people with similar scores, they differ less
  than those in a typical group study, so the same change gives a larger
  effect size. With few participants, the SD between people is also a
  rough estimate.
- **The scores are similar.** Total is based on single scores, e.g., one
  day’s rating. If the group study used an average of a week’s ratings,
  or a questionnaire about the past month, its scores vary less.
- **The change means the same thing.** The model’s estimate is the
  average change during phase B, and not the difference at a follow-up.
  Unlike a randomized trial, the study may have no control for other
  causes of the change. See
  [`vignette("uses-and-misuses")`](https://ianhussey.github.io/sced/articles/uses-and-misuses.md).

The effect size is one average for all participants, and does not
describe any one of them. For that, see [each participant’s
change](#each-participants-standardized-change).

## References

Brysbaert, M., & Stevens, M. (2018). Power analysis and effect size in
mixed effects models: A tutorial. *Journal of Cognition, 1*(1), 9.
<https://doi.org/10.5334/joc.10>

Chen, L.-T., Chen, Y.-K., Yang, T.-R., Chiang, Y.-S., Hsieh, C.-Y.,
Cheng, C., Ding, Q.-W., Wu, P.-J., & Peng, C.-Y. J. (2024). Examining
the normality assumption of a design-comparable effect size in
single-case designs. *Behavior Research Methods, 56*(1), 379-405.
<https://doi.org/10.3758/s13428-022-02035-8>

Donner, A., & Zou, G. Y. (2012). Closed-form confidence intervals for
functions of the normal mean and standard deviation. *Statistical
Methods in Medical Research, 21*(4), 347-359.
<https://doi.org/10.1177/0962280210383082>

Feingold, A. (2009). Effect sizes for growth-modeling analysis for
controlled clinical trials in the same metric as for classical analysis.
*Psychological Methods, 14*(1), 43-53.
<https://doi.org/10.1037/a0014699>

Hedges, L. V., Pustejovsky, J. E., & Shadish, W. R. (2012). A
standardized mean difference effect size for single case designs.
*Research Synthesis Methods, 3*(3), 224-239.
<https://doi.org/10.1002/jrsm.1052>

Hedges, L. V., Pustejovsky, J. E., & Shadish, W. R. (2013). A
standardized mean difference effect size for multiple baseline designs
across individuals. *Research Synthesis Methods, 4*(4), 324-341.
<https://doi.org/10.1002/jrsm.1086>

King, S. A., Nylen, B., Enders, O., Wang, L., & Opeoluwa, O. (2024).
Examining the impact of design-comparable effect size on the analysis of
single-case design in special education. *School Psychology, 39*(6),
601-612. <https://doi.org/10.1037/spq0000628>

Kratochwill, T. R., Horner, R. H., Levin, J. R., Machalicek, W., Ferron,
J., & Johnson, A. (2021). Single-case design standards: An update and
proposed upgrades. *Journal of School Psychology, 89*, 91-105.
<https://doi.org/10.1016/j.jsp.2021.10.006>

Lakens, D. (2013). Calculating and reporting effect sizes to facilitate
cumulative science: A practical primer for t-tests and ANOVAs.
*Frontiers in Psychology, 4*, 863.
<https://doi.org/10.3389/fpsyg.2013.00863>

Manolov, R., Moeyaert, M., & Fingerhut, J. E. (2022). A priori
justification for effect measures in single-case experimental designs.
*Perspectives on Behavior Science, 45*(1), 153-186.
<https://doi.org/10.1007/s40614-021-00282-2>

Pustejovsky, J. E., Hedges, L. V., & Shadish, W. R. (2014).
Design-comparable effect sizes in multiple baseline designs: A general
modeling framework. *Journal of Educational and Behavioral Statistics,
39*(5), 368-393. <https://doi.org/10.3102/1076998614547577>

Shadish, W. R., Hedges, L. V., & Pustejovsky, J. E. (2014). Analysis and
meta-analysis of single-case designs with a standardized mean difference
statistic: A primer and applications. *Journal of School Psychology,
52*(2), 123-147. <https://doi.org/10.1016/j.jsp.2013.11.005>

Ugille, M., Moeyaert, M., Beretvas, S. N., Ferron, J., & Van den
Noortgate, W. (2012). Multilevel meta-analysis of single-subject
experimental designs: A simulation study. *Behavior Research Methods,
44*(4), 1244-1254. <https://doi.org/10.3758/s13428-012-0213-1>

Westfall, J., Kenny, D. A., & Judd, C. M. (2014). Statistical power and
optimal design in experiments in which samples of participants respond
to samples of stimuli. *Journal of Experimental Psychology: General,
143*(5), 2020-2045. <https://doi.org/10.1037/xge0000014>

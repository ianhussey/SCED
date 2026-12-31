# Analytic choices

This article explains why the package uses the methods that it does, and
where they are weak.
[`vignette("guidelines")`](https://ianhussey.github.io/sced/articles/guidelines.md)
compares them with reporting guidelines and common practice. The
simulations can be reproduced with the scripts in the [`simulations`
folder](https://github.com/ianhussey/sced/tree/master/simulations).

## What an A-B design can show

An A-B design has one change of phase per participant. Anything else
that changes at the same time, such as practice, natural recovery, or
another treatment, can produce a difference between phases. No statistic
in this package can rule those out. Staggering the start of the
intervention across participants (a multiple baseline design) makes them
less plausible. See
[`vignette("uses-and-misuses")`](https://ianhussey.github.io/sced/articles/uses-and-misuses.md).

## Autocorrelation

All of the package’s tests and intervals treat the measurements within a
phase as independent. Measurements of one person close together in time
are often similar, i.e., positively autocorrelated. There is then less
information in the data than the number of timepoints suggests, so *p*
values are too small and intervals are too narrow.

This table shows how often a permutation test of one participant’s data
is significant (p ≤ .05) when there is no effect. It should be 5%.
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
returned this test before version 0.11.0.

| Autocorrelation | 10 timepoints per phase | 20 timepoints per phase |
|----------------:|------------------------:|------------------------:|
|               0 |                      4% |                      5% |
|             0.2 |                      9% |                     10% |
|             0.4 |                     18% |                     19% |
|             0.6 |                     31% |                     32% |

The permutation test makes no assumption about the distribution of
scores, but it does assume that they are exchangeable, and
autocorrelated scores are not. Intervals for each participant’s effect
sizes are affected in the same way. The test of the mean effect in the
meta-analysis is much more robust, because it also takes into account
how much effects vary between participants. Its false positive rate
remained at 5% with an autocorrelation of 0.4, six participants, and 10
timepoints per phase.

### Estimating it

[`sced_autocorrelation()`](https://ianhussey.github.io/sced/reference/sced_autocorrelation.md)
estimates the correlation between adjacent measurements. Autocorrelation
is underestimated in short phases, because each phase’s mean is
calculated from the same few scores. The function corrects for this.

In this simulation of 6 participants, the pooled estimates were right on
average. So were most of the estimates for one participant, but these
varied enormously between samples.

| True autocorrelation | Timepoints per phase | Mean pooled estimate | Mean estimate for one participant | SD of estimates for one participant |
|---:|---:|---:|---:|---:|
| 0 | 5 | 0.01 | 0.03 | 0.52 |
| 0 | 10 | 0.00 | -0.01 | 0.28 |
| 0 | 20 | 0.00 | 0.00 | 0.18 |
| 0.2 | 5 | 0.22 | 0.23 | 0.53 |
| 0.2 | 10 | 0.20 | 0.20 | 0.31 |
| 0.2 | 20 | 0.20 | 0.20 | 0.18 |
| 0.4 | 5 | 0.42 | 0.39 | 0.51 |
| 0.4 | 10 | 0.41 | 0.40 | 0.32 |
| 0.4 | 20 | 0.40 | 0.40 | 0.18 |
| 0.6 | 5 | 0.60 | 0.51 | 0.49 |
| 0.6 | 10 | 0.61 | 0.59 | 0.30 |
| 0.6 | 20 | 0.60 | 0.60 | 0.18 |

This is why the package has no test for the presence of autocorrelation.
In short phases, a nonsignificant result would say very little.

### Checking its consequences

[`sced_sensitivity()`](https://ianhussey.github.io/sced/reference/sced_sensitivity.md)
recalculates each participant’s Hedges’ g and its interval under several
assumed autocorrelations. This table shows how often the 95% interval
excludes zero when there is no effect. It should be 5%.

| True autocorrelation | Timepoints per phase | Assuming none | Assuming the true value | Using the participant’s own estimate | Using the pooled estimate |
|---:|---:|---:|---:|---:|---:|
| 0 | 5 | 6% | 6% | 10% | 7% |
| 0 | 10 | 5% | 5% | 8% | 6% |
| 0 | 20 | 5% | 5% | 6% | 5% |
| 0.2 | 5 | 10% | 5% | 12% | 7% |
| 0.2 | 10 | 10% | 5% | 8% | 6% |
| 0.2 | 20 | 11% | 6% | 6% | 6% |
| 0.4 | 5 | 15% | 5% | 13% | 7% |
| 0.4 | 10 | 19% | 6% | 10% | 7% |
| 0.4 | 20 | 19% | 5% | 6% | 5% |
| 0.6 | 5 | 25% | 4% | 14% | 7% |
| 0.6 | 10 | 28% | 5% | 11% | 5% |
| 0.6 | 20 | 28% | 5% | 7% | 6% |

Results are correct if the assumed value is correct. Using a
participant’s own estimate is unreliable with fewer than about 20
timepoints per phase. The pooled estimate works much better, provided
that participants have a similar autocorrelation, as they did in this
simulation.

The recommended approach is therefore:

1.  Estimate autocorrelation with
    [`sced_autocorrelation()`](https://ianhussey.github.io/sced/reference/sced_autocorrelation.md),
    and consider its confidence interval, which was itself too narrow
    with 5 timepoints per phase and strong autocorrelation.
2.  Report how each participant’s interval for Hedges’ g changes across
    the range of autocorrelations that is plausible for your measure,
    with
    [`sced_sensitivity()`](https://ianhussey.github.io/sced/reference/sced_sensitivity.md).
3.  For a participant’s change in the units of the scores, use the
    `participants` of
    [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md),
    whose intervals account for autocorrelation and, if you ask for it,
    time.
4.  Base conclusions about the participants as a group on
    [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md),
    which estimates autocorrelation, and not on how many participants
    have a significant result.

Autocorrelation also makes Hedges’ g too large, because scores within a
short phase then vary less than they would over a longer time. With an
autocorrelation of 0.6 and 5 timepoints per phase, a true effect of 1.5
was estimated as 1.95 on average when autocorrelation was ignored. The
meta-analysis uses the uncorrected values, so this applies to its pooled
effect too.

These methods assume that measurements are evenly spaced, and that
autocorrelation follows a first order autoregressive process. A trend
within phases also appears as autocorrelation.

### When to use another package

If autocorrelation is a central concern, or if there are trends, use a
model that estimates these together with the variation between
participants.
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
does this, and
[`vignette("multilevel-models")`](https://ianhussey.github.io/sced/articles/multilevel-models.md)
introduces it. The [scdhlm](https://jepusto.github.io/scdhlm/) package
has more options. Both give effect sizes that are comparable with those
of group designs, unlike the Hedges’ g of
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md).
See
[`vignette("standardized-effects")`](https://ianhussey.github.io/sced/articles/standardized-effects.md).
scdhlm needs several participants, and more decisions about the model.

When you design a study, leaving more time between measurements can
reduce autocorrelation. You can use the `autocorrelation` argument of
[`simulate_data()`](https://ianhussey.github.io/sced/reference/simulate_data.md)
to check how your design would be affected.

## No *p* values for each participant

Until version 0.11.0,
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
returned the *p* value of a permutation test for each participant. We
removed it, and advise against calculating such *p* values in another
way, because they invite people to count how many participants had a
significant result. That is vote counting, and it is invalid.
[`vignette("uses-and-misuses")`](https://ianhussey.github.io/sced/articles/uses-and-misuses.md)
explains why. The table above shows a second problem: with
autocorrelation, these tests are significant far too often.

To summarize the change across participants, or to generalize beyond
them, use the multilevel model,
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md).
If you cannot use it, fall back on the two steps of
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
and
[`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md).
**The two steps do not control for time**, so they count anything that
changes scores over time as part of the effect.

For the same reason,
[`sced_sensitivity()`](https://ianhussey.github.io/sced/reference/sced_sensitivity.md)
no longer returns *p* values since version 0.12.0. Do not count the
intervals that exclude zero either.

## Effect sizes for each participant

**Median difference.** The difference in the original units is the
easiest to judge for clinical importance, but it cannot be compared
between different measures.

**Ruscio’s A.** This is the probability that a random score from phase B
is higher than a random score from phase A. It is the same quantity as
the Non-overlap of All Pairs that is common in this literature. It makes
no assumption about distributions, but has a ceiling: once the phases do
not overlap, A is 1 however far apart they are.

**Hedges’ g.** This has no ceiling, but it depends on the means and
standard deviations, so it is sensitive to outliers and to unequal
variances. It is standardized by how much *one person’s* scores vary
over time. That is usually less than scores vary between people, so
values are larger than those of group designs. They should not be
compared with those from group designs or with Cohen’s cutoffs. For an
effect size that can be compared with group designs, see
[`vignette("standardized-effects")`](https://ianhussey.github.io/sced/articles/standardized-effects.md).

**Their intervals.** Before version 0.8.0, these were bootstrapped. They
now come from formulas, because in simulations of short phases the
bootstrapped intervals often missed the true effect.
[`vignette("effect-size-intervals")`](https://ianhussey.github.io/sced/articles/effect-size-intervals.md)
reports the simulations, and how the results compare with those of the
SingleCaseES package.

## Meta-analysis

### When to use a multilevel model instead

[`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md)
takes no account of time, so it counts natural recovery and shared
events as part of the effect. In simulations of these with 6
participants, it was significant in 49-67% of studies in which the
intervention did nothing. When nothing else changed, this was 6%.

If participants started phase B at different timepoints, use
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
with `time = "calendar"` or `time = "linear"` instead, which kept false
positives at 5-6%. A multilevel model without time is no better than the
meta-analysis. If everyone started at the same timepoint, neither can
separate the intervention from time.
[`vignette("multilevel-models")`](https://ianhussey.github.io/sced/articles/multilevel-models.md)
has the full results.

### Hedges’ g and Ruscio’s A

[`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md)
fits a random effects model to Hedges’ g. This does not work for
Ruscio’s A, whose values pile up at 1, where their estimated sampling
variance is zero. The function instead returns the mean A across
participants, with a confidence interval based on how much A varies
between them.
[`vignette("pooling-ruscios-a")`](https://ianhussey.github.io/sced/articles/pooling-ruscios-a.md)
compares this with the alternatives.

The rest of this section is about Hedges’ g.

### Sampling variances

Until version 0.3.0, the meta-analysis used the square of each
participant’s bootstrapped standard error. The usual formula for the
variance of g is an alternative. Both have the same problem:
participants with a larger g also have a larger estimated variance, so
they get less weight, and the pooled effect is too small. The bootstrap
makes this worse in short phases, because some resamples contain almost
no variation.

The default is now the usual formula, evaluated at the mean g across
participants and not at each participant’s own g. Weights then depend
only on the number of data points.

### Confidence intervals

Single case studies often have fewer than ten participants. The variance
between participants is then estimated poorly, and the standard method
ignores this. The default is now the Knapp-Hartung method, which takes
it into account and uses the t distribution.

This table compares the defaults of versions 0.2 and 0.3 with 6
participants. Coverage is the percentage of 95% intervals that contained
the true mean effect, so it should be 95%.

| Timepoints per phase | True effect | SD between participants | Mean estimate, 0.2 | Mean estimate, 0.3 | Coverage, 0.2 | Coverage, 0.3 |
|---:|---:|---:|---:|---:|---:|---:|
| 5 | 0 | 0 | -0.01 | -0.01 | 99% | 94% |
| 10 | 0 | 0 | -0.01 | -0.01 | 98% | 96% |
| 20 | 0 | 0 | 0.00 | 0.00 | 96% | 96% |
| 5 | 0 | 0.5 | 0.00 | 0.00 | 97% | 95% |
| 10 | 0 | 0.5 | -0.01 | -0.01 | 93% | 95% |
| 20 | 0 | 0.5 | 0.01 | 0.01 | 90% | 95% |
| 5 | 1.5 | 0 | 1.29 | 1.48 | 96% | 94% |
| 10 | 1.5 | 0 | 1.44 | 1.50 | 95% | 95% |
| 20 | 1.5 | 0 | 1.47 | 1.50 | 95% | 95% |
| 5 | 1.5 | 0.5 | 1.25 | 1.50 | 92% | 94% |
| 10 | 1.5 | 0.5 | 1.42 | 1.49 | 92% | 94% |
| 20 | 1.5 | 0.5 | 1.48 | 1.51 | 90% | 96% |

These simulations used normally distributed scores without
autocorrelation, so they show how the methods perform in favourable
conditions. With few participants, heterogeneity statistics and
prediction intervals remain uncertain whichever method is used.

## Baseline checks

**Trend.** This is a regression of the ranked scores on the ranked
timepoints. The package does not correct effect sizes for baseline
trends, because this requires assuming that the trend would have
continued unchanged.

**Variability.** Participants are flagged if their baseline is much more
variable than others’. Because this is relative to the sample, it cannot
show whether baselines are stable in general.

### Baseline trends

If someone was already improving before the intervention started, their
change is hard to interpret.
[`sced_baseline_trend()`](https://ianhussey.github.io/sced/reference/sced_baseline_trend.md)
checks this with the method of the What Works Clearinghouse (2022). It
compares the last three scores of the first phase A with all earlier
ones. There is a trend if more than 85% of these pairs show an
improvement (nonoverlap of all pairs, with ties counting as half).

**The Clearinghouse does not remove participants with such a trend.** It
gives the study a lower rating, unless enough other participants meet
all of its criteria.
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
follows this: it reports the trends and keeps everyone.
`exclude_baseline_trend` leaves these participants out instead. If you
want this, preregister it.

#### How often is the check wrong?

This table shows how often different checks found an improving baseline,
in 3000 simulated baselines per cell. “No trend” is false alarms, which
should be rare. “Trend” is an improvement of 0.1 standard deviations per
timepoint, which should be found often.

| Check | No trend, 6 scores | 10 scores | 15 scores | Trend, 6 scores | 10 scores | 15 scores |
|:---|---:|---:|---:|---:|---:|---:|
| Clearinghouse: nonoverlap above .85 | 10% | 6% | 4% | 17% | 17% | 19% |
| Slope of the ranks (`trend_A`) above 0.5 | 15% | 7% | 3% | 25% | 26% | 35% |
| 95% interval of `trend_A` above 0 | 3% | 3% | 3% | 6% | 13% | 33% |
| Kendall’s test, one-sided | 3% | 4% | 5% | 6% | 15% | 42% |

- **No check works well in short baselines.** Those that miss fewer
  trends also give more false alarms. With 4 scores, the Clearinghouse’s
  check gave 27% false alarms.
- **The Clearinghouse’s check hardly improves with longer baselines**,
  because it always looks at only the last three scores. With 15 scores,
  the others found more trends.
- **Autocorrelation adds false alarms.** At an autocorrelation of 0.3,
  the Clearinghouse’s check gave 15% with 6 scores, and 11% with 10.

We use the Clearinghouse’s check because it is an established convention
that can be named in a preregistration, and not because it is accurate.

#### Does leaving participants out help?

This table compares the results of
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
with everyone and without participants with an improving baseline. There
were 400 simulated studies per row, with 6 participants, 20 timepoints,
staggered starts, an autocorrelation of 0.2, and time in the model
(`time = "linear"`). The bias is in standard deviations of one
participant’s scores, and power is for a true change of 1.

| Changes that the intervention did not cause | Studies with such a baseline | Bias, everyone | Bias, left out | Power, everyone | Power, left out |
|:---|---:|---:|---:|---:|---:|
| None | 38% | 0.04 | 0.09 | 68% | 66% |
| Everyone improves equally | 53% | 0.04 | 0.11 | 68% | 65% |
| Everyone improves, but some faster | 55% | 0.01 | 0.08 | 52% | 51% |
| A third improve during the first 6 timepoints | 51% | -0.01 | 0.03 | 60% | 55% |

- **Leaving participants out did not make the results more accurate in
  any of these conditions**, even if participants had different trends.
  The estimates were slightly too large, because people with high scores
  just before phase B are the ones who are removed.
- **It does not replace time in the model.** If everyone improved
  equally and time was left out of the model, the bias was 0.48 with
  everyone and 0.49 after leaving participants out.
- **Some studies became too small.** With 4 participants, 4-10% of
  studies had fewer than three left, which is too few for the model.
- **Choosing afterwards adds false positives.** Without an effect, 3-4%
  of studies were significant with everyone, and 4-5% if whichever
  result was significant was reported.

These simulations cover only a few situations. There can be good reasons
to require a stable baseline, such as an outcome that is known to
recover by itself. A better way to do so is to plan longer baselines and
random starts. See
[`vignette("plan-a-study")`](https://ianhussey.github.io/sced/articles/plan-a-study.md).

There is no option to leave out participants with an unusually variable
baseline.
[`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md)
had one until version 0.13.0.

## Power

[`power_meta()`](https://ianhussey.github.io/sced/reference/power_meta.md)
uses the large sample formula of Valentine, Pigott, and Rothstein
(2010), with the t distribution to match the Knapp-Hartung test. It
assumes independent timepoints, so real power will be lower if there is
positive autocorrelation.

## References

Hedges, L. V. (1982). Estimation of effect size from a series of
independent experiments. *Psychological Bulletin, 92*(2), 490-499.
<https://doi.org/10.1037/0033-2909.92.2.490>

Knapp, G., & Hartung, J. (2003). Improved tests for a random effects
meta-regression with a single covariate. *Statistics in Medicine,
22*(17), 2693-2710. <https://doi.org/10.1002/sim.1482>

Ruscio, J. (2008). A probability-based measure of effect size:
Robustness to base rates and other factors. *Psychological Methods,
13*(1), 19-30. <https://doi.org/10.1037/1082-989X.13.1.19>

Valentine, J. C., Pigott, T. D., & Rothstein, H. R. (2010). How many
studies do you need? A primer on statistical power for meta-analysis.
*Journal of Educational and Behavioral Statistics, 35*(2), 215-247.
<https://doi.org/10.3102/1076998609346961>

What Works Clearinghouse. (2022). *What Works Clearinghouse procedures
and standards handbook, version 5.0*. U.S. Department of Education,
Institute of Education Sciences.

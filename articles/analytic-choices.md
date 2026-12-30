# Analytic choices

This article explains why the package uses the methods that it does, and
where they are weak. The simulations can be reproduced with
[`simulations/analytic_choices.R`](https://github.com/ianhussey/SCED/blob/master/simulations/analytic_choices.R).

## What an A-B design can show

An A-B design has one change of phase per participant. Anything else
that changes at the same time, such as practice, natural recovery, or
another treatment, can produce a difference between phases. No statistic
in this package can rule those out. Staggering the start of the
intervention across participants (a multiple baseline design) makes them
less plausible.

## Autocorrelation

All of the package’s tests and intervals treat the measurements within a
phase as independent. Measurements of one person close together in time
are often similar, i.e., positively autocorrelated. There is then less
information in the data than the number of timepoints suggests, and *p*
values are too small.

This table shows how often the permutation test in
[`sced_analysis()`](https://ianhussey.github.io/SCED/reference/sced_analysis.md)
is significant (p ≤ .05) when there is no effect. It should be 5%.

| Autocorrelation | 10 timepoints per phase | 20 timepoints per phase |
|----------------:|------------------------:|------------------------:|
|               0 |                      4% |                      5% |
|             0.2 |                      9% |                     10% |
|             0.4 |                     18% |                     19% |
|             0.6 |                     31% |                     32% |

The permutation test makes no assumption about the distribution of
scores, but it does assume that they are exchangeable, and
autocorrelated scores are not. Bootstrapped intervals are affected in
the same way. The test of the mean effect in the meta-analysis is much
more robust, because it also takes into account how much effects vary
between participants. Its false positive rate remained at 5% with an
autocorrelation of 0.4, six participants, and 10 timepoints per phase.

If you expect autocorrelation, put more weight on the meta-analysis than
on participants’ *p* values, and leave more time between measurements
when you design a study. You can use the `autocorrelation` argument of
[`simulate_data()`](https://ianhussey.github.io/SCED/reference/simulate_data.md)
to check how your design would be affected. Autocorrelation can be
estimated from the data, but only poorly when phases are short.

## Effect sizes for each participant

**Median difference.** The difference in the original units is the
easiest to judge for clinical importance, but it cannot be compared
between different measures.

**Ruscio’s A.** This is the probability that a random score from phase B
is higher than a random score from phase A. It is the same quantity as
the Non-overlap of All Pairs that is common in this literature. It makes
no assumption about distributions, but has a ceiling: once the phases do
not overlap, A is 1 however far apart they are.

Its bootstrapped interval is also unreliable near the ceiling. When
phases do not overlap at all, the interval is \[1, 1\], which should not
be read as certainty. Intervals for values close to 1 are too narrow
when phases are short.

**Hedges’ g.** This has no ceiling, but it depends on the means and
standard deviations, so it is sensitive to outliers and to unequal
variances. It is standardized by how much *one person’s* scores vary
over time. That is usually less than scores vary between people, so
values are larger than those of group designs. They should not be
compared with those from group designs or with Cohen’s cutoffs.

## Meta-analysis

### Why Hedges’ g and not Ruscio’s A

A meta-analysis needs an effect size and its sampling variance for each
participant. Probabilities such as A cause problems for both:

- Values pile up at 1, which is common when interventions work. The
  estimated variance is then zero, which would give those participants
  extreme weight.
- A model of the raw probabilities can return intervals beyond 1.
- A logit transformation keeps intervals within bounds, but the logit of
  1 is infinite. Such values have to be replaced with an arbitrary one
  just below 1.
- Beta regression models how a set of proportions is distributed. It has
  no place for the known precision of each participant’s estimate, and
  it also excludes values of exactly 0 and 1.

[Pustejovsky and
colleagues](https://jepusto.netlify.app/files/AERA-2022-synthesis-of-NAP.pdf)
simulated the two most promising options, a model of logit-transformed
values and a binomial mixed model. Neither had acceptable bias and
coverage, and they concluded that neither was ready for practical use.

[`sced_meta_analysis()`](https://ianhussey.github.io/SCED/reference/sced_meta_analysis.md)
therefore pools Hedges’ g only. It returns the median A across
participants as a description of the sample.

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
continued unchanged. Any cutoff for exclusion is a convention, so choose
it in advance.

**Variability.** Participants are flagged if their baseline is much more
variable than others’. Because this is relative to the sample, it cannot
show whether baselines are stable in general. Excluding participants
based on it is best kept to sensitivity analyses.

## Power

[`power_meta()`](https://ianhussey.github.io/SCED/reference/power_meta.md)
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

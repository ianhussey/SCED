# Pooling Ruscio's A

[`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md)
combines Ruscio’s A across participants by taking the **mean A, with
every participant weighted equally, and a *t* interval calculated on the
logit scale**. This article explains why, which options were discarded,
and how they compared in simulations. The simulations can be reproduced
with
[`ruscios_A_methods.R`](https://github.com/ianhussey/sced/blob/master/simulations/ruscios_A_methods.R)
and
[`ruscios_A_weights.R`](https://github.com/ianhussey/sced/blob/master/simulations/ruscios_A_weights.R).

``` r

library(sced)

results <- sced_analysis(simulated_data)
sced_meta_analysis(results)$meta_ruscios_A
```

    ## [1] "Meta analysis: N = 6, mean Ruscio's A = 0.89, 95% CI [0.81, 0.94], p = .0005, not adjusted for time"

## The problem

Ruscio’s A is the probability that a random score from phase B is higher
than a random score from phase A, with ties counted as half (Ruscio,
2008). In the single case literature it is better known as the
Non-overlap of All Pairs, or NAP (Parker & Vannest, 2009). It makes no
assumption about how scores are distributed, but it is hard to
meta-analyse.

A standard meta-analysis weights each effect size by the inverse of its
sampling variance. When a participant’s phases do not overlap, A is
exactly 1 and its estimated variance is 0. That participant would then
get nearly all of the weight. This is common when changes are large and
phases are short. Intervals can also go beyond 1.

Two solutions had been suggested: transform A to the logit scale, or fit
a binomial mixed model. Ryu and Agresti (2008) had modelled A on the
logit scale outside of meta-analysis. [Pustejovsky and Chen
(2022)](https://jepusto.netlify.app/files/AERA-2022-synthesis-of-NAP.pdf)
simulated both for single case designs with several participants per
study. Both were biased when there was an effect, their intervals were
not well calibrated, and the authors concluded that neither was ready
for practical use. Both depend on an estimated variance, or a quantity
derived from one, for each participant. That is the part that fails near
1.

## The solution

The solution is to not use the participants’ variances at all.

- **The estimate needs no correction.** When measurements are
  representative of their phase, each participant’s A is an unbiased
  estimate of that participant’s true A, even if it happens to be
  exactly 1. The mean is then an unbiased estimate of the average true
  A.
- **The interval comes from the variation between participants.** The
  spread of the observed values already contains both real differences
  between participants and sampling error. This is the ordinary standard
  error of a mean, SD / √*k*, for *k* participants.
- **The logit scale keeps the interval within 0 and 1.** Only the mean
  is transformed, not the participants’ values, so an A of 1 is not a
  problem.

In code:

``` r

A  <- results$ruscios_A
k  <- length(A)
m  <- mean(A)
se <- sd(A) / sqrt(k) / (m * (1 - m))  # standard error of logit(m), by the delta method

plogis(qlogis(m) + c(-1, 1) * qt(.975, k - 1) * se)
```

    ## [1] 0.8061610 0.9408998

The *p* value tests whether the mean A differs from .50, using the same
standard error.

## Comparison with other methods

These options were compared:

- **Random effects model of A.** The standard model, using each
  participant’s sampling variance.
- **Random effects model of logit A.** Each A is transformed, after
  values of 1 are replaced with one just below it. This is similar to
  one of the options that Pustejovsky and Chen tested.
- **Zero-one inflated beta regression.** A Bayesian model for
  proportions that treats 0 and 1 as separate outcomes. It was fitted
  with the default priors of the brms package, and with weaker priors on
  the 0s and 1s.
- **Ordinal mixed model.** A cumulative probit model of the raw scores,
  with random intercepts and phase effects, whose estimates are
  converted to A (Agresti & Kateri, 2017).
- **Pooled Hedges’ g, converted to A.** Assumes that scores are normally
  distributed.

They were applied to 500 simulated datasets in each of 14 conditions.
These had 6 or 15 participants, and 10 timepoints per phase or 6 in
phase A and 12 in phase B. Scores were normal with no effect, a large
effect, or a very large effect; normal with an autocorrelation of 0.4;
ratings from 0 to 10; counts; or normal with a larger SD in phase B. The
true mean A was between .50 and .94, and participants’ true effects
varied.

The table shows the lowest and highest bias across conditions, the
typical size of the error (root mean square error), and the percentage
of 95% intervals that contained the true mean A, which should be 95%.

| Method                                 |        Bias | Typical error | Coverage |
|:---------------------------------------|------------:|--------------:|---------:|
| **Mean A, logit *t* interval**         | -.01 to .00 |          .045 |   91-96% |
| Ordinal mixed model                    | -.02 to .01 |          .045 |  92-100% |
| Pooled Hedges’ g, converted to A       | -.02 to .01 |          .045 |   89-96% |
| Random effects model of logit A        | -.01 to .00 |          .046 |   89-97% |
| Zero-one inflated beta, weaker priors  | -.03 to .00 |          .047 |   94-98% |
| Zero-one inflated beta, default priors | -.10 to .00 |          .063 |   80-99% |
| Random effects model of A              | -.01 to .07 |          .074 |    0-92% |

The mean A was as accurate as the best alternatives, and the least
biased. These are its results in each condition:

| Data | True mean A | Bias, 6 participants | Bias, 15 participants | Coverage, 6 participants | Coverage, 15 participants |
|:---|---:|---:|---:|---:|---:|
| Normal, no effect | .50 | -.007 | -.001 | 95% | 95% |
| Normal, large effect | .84 | .003 | .004 | 95% | 96% |
| Normal, large effect, autocorrelation of 0.4 | .84 | .004 | .001 | 95% | 94% |
| Normal, very large effect | .94 | .003 | .001 | 91% | 95% |
| Ratings from 0 to 10 | .83 | -.002 | .001 | 95% | 94% |
| Counts | .82 | .002 | .000 | 95% | 94% |
| Normal, larger SD in phase B | .71 | -.002 | -.002 | 94% | 94% |

### Why the others were discarded

**Random effects model of A.** Participants with an A of 1 dominated, so
it overestimated large effects and its intervals were far too narrow.
With a true mean A of .94 and 15 participants, almost none contained the
true value.

**Random effects model of logit A.** This did better here than in
Pustejovsky and Chen’s simulations, which had shorter phases, more
participants, and several studies. It still needs an arbitrary
replacement for values of 1, which underestimated very large effects.

**Zero-one inflated beta regression.** With few participants, the
default priors pull high values of A towards .50. Weaker priors reduce
this, but the choice of prior then matters. The model also treats an A
of 1 as a different kind of outcome, when it is often just what sampling
error produces in a short phase. It cannot use the number of data
points, or separate real differences between participants from sampling
error.

**Ordinal mixed model.** This is the best option if you want to model
the raw scores, and it can estimate how much participants differ. It was
not chosen because it assumes that scores are equally variable in both
phases, was slightly biased when they were not, and would need an
additional modelling package.

**Pooled Hedges’ g, converted to A.** This is accurate when scores are
normal, but A is most useful when they are not. It was biased when the
SDs differed. The conversion is Φ(g / √(2 + τ²)), and is a useful check.

## Should participants with more data count for more?

Participants often have different numbers of data points, and an A from
40 timepoints is more precise than one from 5. It is natural to give it
more weight. Three options were compared:

- **Equal weights.**
- **Weights proportional to the number of data points.**
- **Random effects weights.** These also depend on the number of data
  points, but become more equal the more that true effects vary between
  participants. The sampling variances are calculated with
  Newcombe’s (2006) formula at the mean A, so that they do not depend on
  each participant’s own A.

The last two used robust standard errors with a small sample correction
(Tipton, 2015). With equal weights, this is identical to the interval
above.

The simulations used normal data, 4, 6, or 15 participants, and true
effects of *d* = 0, 1.5, and 2.5. There were 1,000 datasets per
condition. The SD of true effects between participants was 0, 0.5, or 1.
The table shows results for unequal phase lengths. In the last two rows,
participants with shorter phases had larger effects, as could happen if
people who improve quickly stop treatment early.

| Timepoints per phase | SD of effects | Typical error, equal | Typical error, data points | Typical error, random effects | Coverage, equal | Coverage, data points | Coverage, random effects |
|:---|---:|---:|---:|---:|---:|---:|---:|
| 3-10 in A, 3-30 in B | 0 | .039 | .037 | .037 | 94-97% | 93-97% | 94-97% |
| Half have 5, half have 40 | 0 | .037 | .022 | .023 | 94-99% | 95-98% | 95-98% |
| One has 100, the rest have 8 | 0 | .034 | .022 | .025 | 95-98% | 97-100% | 97-99% |
| 3-10 in A, 3-30 in B | 0.5 | .052 | .052 | .051 | 94-97% | 94-96% | 94-96% |
| Half have 5, half have 40 | 0.5 | .050 | .048 | .046 | 94-97% | 93-97% | 93-97% |
| One has 100, the rest have 8 | 0.5 | .048 | .060 | .047 | 94-96% | 94-96% | 94-96% |
| 3-10 in A, 3-30 in B | 1 | .078 | .080 | .078 | 92-96% | 92-96% | 92-96% |
| Half have 5, half have 40 | 1 | .075 | .085 | .074 | 92-96% | 90-97% | 89-97% |
| One has 100, the rest have 8 | 1 | .073 | .113 | .073 | 91-97% | 94-97% | 93-98% |
| Half have 5, half have 40, related to effect | 0.5 | .048 | .068 | .057 | 95-98% | 50-96% | 71-96% |
| Half have 5, half have 40, related to effect | 1 | .073 | .130 | .084 | 93-96% | 34-95% | 88-96% |

**Weights proportional to the number of data points were discarded.**
They are the best choice only if everyone has the same true effect. If
effects differ, more data from one person says more about that person,
but not about the others. The estimate then depends largely on whoever
was measured most.

**Random effects weights are available, but are not the default.** They
were clearly more accurate when effects were similar and phase lengths
very unequal. Once effects varied, as is usual between people, there was
little left to gain. They were biased when phase length was related to
the effect. This resembles a known problem in other meta-analyses, where
weights that are related to the effect sizes cause bias (Bakbergenuly et
al., 2020).

**Equal weights are the default** because their coverage was at least
91% in every condition, whatever the phase lengths. They also have the
simplest interpretation: the mean A is for the average participant, and
not for the average measurement.

If you expect similar effects and phase lengths differ greatly, choose
the weights before looking at the results:

``` r

sced_meta_analysis(results, ruscios_A_weights = "random_effects")$meta_ruscios_A
```

    ## [1] "Meta analysis: N = 6, mean Ruscio's A = 0.89, 95% CI [0.81, 0.94], p = .0004, not adjusted for time"

## Limits

- **There is no interval if every participant has the same A**, such as
  when nobody’s phases overlap. The mean is still returned, with a
  warning. In the simulations this happened in up to 12% of datasets,
  with 4 participants, 5 timepoints per phase, and very large effects.
  Report Hedges’ g and the median difference in that case.
- **There is no measure of heterogeneity or prediction interval.**
  Separating real differences in A from sampling error needs the
  sampling variances that this method avoids. In exploratory
  simulations, prediction intervals from a random effects model
  contained the true A of a new participant only about 70-90% of the
  time when effects varied. Use the heterogeneity statistics and
  prediction interval for Hedges’ g.
- **Intervals can be slightly too narrow for very large effects.** With
  a true mean A above .90, coverage was between 91% and 99%.
- **A still has a ceiling.** It cannot distinguish large from very large
  effects once phases do not overlap.
- **The simulations are simplified.** The comparison of weights used
  only normal data without autocorrelation, and trends were not
  simulated.
- **None of this makes the change attributable to the intervention.**
  See
  [`vignette("uses-and-misuses")`](https://ianhussey.github.io/sced/articles/uses-and-misuses.md).

## References

Agresti, A., & Kateri, M. (2017). Ordinal probability effect measures
for group comparisons in multinomial cumulative link models.
*Biometrics, 73*(1), 214-219. <https://doi.org/10.1111/biom.12565>

Bakbergenuly, I., Hoaglin, D. C., & Kulinskaya, E. (2020). Estimation in
meta-analyses of response ratios. *BMC Medical Research Methodology,
20*, 263. <https://doi.org/10.1186/s12874-020-01137-1>

Newcombe, R. G. (2006). Confidence intervals for an effect size measure
based on the Mann-Whitney statistic. Part 2: Asymptotic methods and
evaluation. *Statistics in Medicine, 25*(4), 559-573.
<https://doi.org/10.1002/sim.2324>

Parker, R. I., & Vannest, K. (2009). An improved effect size for
single-case research: Nonoverlap of all pairs. *Behavior Therapy,
40*(4), 357-367. <https://doi.org/10.1016/j.beth.2008.10.006>

Pustejovsky, J. E., & Chen, M. (2022, April 21). *Synthesis of
non-overlap of all pairs using logistic transformation or binomial
generalized linear mixed model* \[Conference presentation\]. American
Educational Research Association annual convention, San Diego, CA,
United States.
<https://jepusto.netlify.app/presentations/AERA-2022-synthesis-of-NAP.html>

Ruscio, J. (2008). A probability-based measure of effect size:
Robustness to base rates and other factors. *Psychological Methods,
13*(1), 19-30. <https://doi.org/10.1037/1082-989X.13.1.19>

Ryu, E., & Agresti, A. (2008). Modeling and inference for an ordinal
effect size measure. *Statistics in Medicine, 27*(10), 1703-1717.
<https://doi.org/10.1002/sim.3079>

Tipton, E. (2015). Small sample adjustments for robust variance
estimation with meta-regression. *Psychological Methods, 20*(3),
375-393. <https://doi.org/10.1037/met0000011>

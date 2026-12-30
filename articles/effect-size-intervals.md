# Intervals for effect sizes

Version 0.8.0 changed how
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
calculates each participant’s 95% confidence intervals. They used to be
bootstrapped, and now come from formulas. **The reason is a simulation,
reported below, in which our bootstrapped intervals often missed the
true effect when phases were short.**

The authors of the
[SingleCaseES](https://jepusto.github.io/SingleCaseES/) package, James
Pustejovsky, Man Chen, and Daniel Swan, already used formulas for both
effect sizes. The simulation shows that they were right to, and that our
earlier choice of the bootstrap was not. The change also means that the
two packages now agree more closely.

The simulation can be reproduced with
[`effect_size_intervals.R`](https://github.com/ianhussey/sced/blob/master/simulations/effect_size_intervals.R).

## What changed

|  | Before 0.8.0 | From 0.8.0 |
|----|----|----|
| Ruscio’s A, interval | Bootstrap (BCa) | Newcombe’s (2006) method 5 |
| Ruscio’s A, standard error | Bootstrap | Unbiased estimate of its variance (Sen, 1967; Mee, 1990) |
| Hedges’ g, interval | Bootstrap (BCa) | Noncentral *t* distribution |
| Hedges’ g, standard error | Bootstrap | Large sample formula |

The effect sizes themselves are the same as before. So is the
meta-analysis, whose defaults did not use the bootstrap.

``` r

library(sced)

results <- sced_analysis(simulated_data)
results[c("Participant", "ruscios_A", "ruscios_A_ci_lwr", "ruscios_A_ci_upr",
          "hedges_g", "hedges_g_ci_lwr", "hedges_g_ci_upr")] |>
  round_df(2) |>
  knitr::kable(col.names = c("Participant", "Ruscio's A", "Lower", "Upper", "Hedges' g", "Lower", "Upper"))
```

| Participant | Ruscio’s A | Lower | Upper | Hedges’ g | Lower | Upper |
|------------:|-----------:|------:|------:|----------:|------:|------:|
|           1 |       0.80 |  0.58 |  0.91 |      1.04 |  0.25 |  1.86 |
|           2 |       0.89 |  0.68 |  0.96 |      1.89 |  1.02 |  2.85 |
|           3 |       0.92 |  0.73 |  0.97 |      1.71 |  0.90 |  2.60 |
|           4 |       0.84 |  0.64 |  0.93 |      1.16 |  0.40 |  1.96 |
|           5 |       0.96 |  0.78 |  0.99 |      2.17 |  1.26 |  3.17 |
|           6 |       0.95 |  0.76 |  0.99 |      2.17 |  1.26 |  3.17 |

Use `interval = "bootstrap"` for the previous method. This needs the
bootES package, which is not installed along with sced since version
0.11.0: run `install.packages("bootES")`. The standard error and
interval of Hedges’ g differ slightly from those of earlier versions,
because they use different random numbers.

## Why the bootstrap fails

The bootstrap treats the observed scores as if they were the whole
population, and draws new samples from them. With five scores per phase
there is little to draw from.

**Ruscio’s A.** If the phases do not overlap in the data, they do not
overlap in any resample either. Every resampled A is 1, so the interval
is \[1, 1\]. This claims certainty based on a handful of scores. With 5
timepoints per phase and a true difference of 3 SD, it happened in 78%
of samples.

**Hedges’ g.** Resampled phases often contain the same few scores
several times, so their standard deviation is too small or even zero.
The authors of the bootES package, which we used, advise about 20 or
more scores per group (Kirby & Gerlanc, 2013). Phases in single case
designs are often shorter.

## What replaced it

**Newcombe’s method 5** finds the values of A that the observed A does
not differ from significantly. It uses the standard error that A would
have at each of those values, and not at the observed one, so it does
not collapse at 1. Newcombe (2006) recommended it after comparing
several methods, and it is closely related to the Wilcoxon-Mann-Whitney
test (Fay & Malinovsky, 2018).

**The noncentral *t* interval** does the same for Hedges’ g. It is exact
if scores are normally distributed with equal variances.
[`sced_sensitivity()`](https://ianhussey.github.io/sced/reference/sced_sensitivity.md)
already used it, so the package previously gave two different intervals
for the same effect size. They are now the same when no autocorrelation
is assumed.

## Simulation

We simulated 2,000 participants in each of 120 conditions:

- **Phase lengths** of 3, 5, 10, or 20 timepoints in both phases, or 5
  in phase A and 15 in phase B.
- **True differences** of 0, 1.5, or 3 SD.
- **Scores** that were normal, normal with autocorrelation of 0.2 or
  0.4, normal with an SD twice as large in one of the phases, skewed,
  ratings from 0 to 10, or counts.

Coverage is the percentage of 95% intervals that contained the true
value. It should be 95%.

### Normal scores without autocorrelation

|  | True difference | 3 per phase | 5 per phase | 10 per phase | 20 per phase |
|----|---:|---:|---:|---:|---:|
| **Ruscio’s A** |  |  |  |  |  |
| Bootstrap | 0 | 89% | 95% | 97% | 96% |
|  | 1.5 | 53% | 79% | 95% | 96% |
|  | 3 | 11% | 22% | 50% | 83% |
| Newcombe | 0 | 90% | 95% | 95% | 95% |
|  | 1.5 | 96% | 96% | 96% | 96% |
|  | 3 | 96% | 95% | 96% | 98% |
| **Hedges’ g** |  |  |  |  |  |
| Bootstrap | 0 | 87% | 95% | 96% | 95% |
|  | 1.5 | 80% | 90% | 94% | 95% |
|  | 3 | 61% | 82% | 89% | 93% |
| Noncentral *t* | 0 | 95% | 95% | 95% | 94% |
|  | 1.5 | 95% | 94% | 95% | 95% |
|  | 3 | 94% | 95% | 95% | 96% |

The new intervals are better, or about as good, in all of these. The
bootstrap does well only in long phases with effects that are not too
large.

### Other kinds of scores

This table shows the lowest and highest coverage across phase lengths
and true differences, without autocorrelation.

| Scores               | A, bootstrap | A, Newcombe | g, bootstrap | g, noncentral *t* |
|----------------------|-------------:|------------:|-------------:|------------------:|
| Normal               |       11-97% |      90-98% |       61-96% |            94-96% |
| Ratings from 0 to 10 |       17-96% |      95-97% |       62-96% |            94-96% |
| Counts               |       33-97% |      94-97% |       69-96% |            94-98% |
| Skewed               |        9-98% |      89-95% |       55-96% |            87-96% |
| Larger SD in phase B |       33-97% |      88-99% |       72-96% |            93-99% |
| Larger SD in phase A |       34-98% |      88-98% |       71-96% |            84-95% |

With ratings and only 3 timepoints per phase, the bootstrap also gave no
interval for Hedges’ g in about 28% of samples, because scores varied
too little.

### Where the new intervals are still weak

- **A short phase that is also the more variable one.** With 5
  timepoints in phase A, 15 in phase B, and twice the SD in phase A, the
  noncentral *t* interval covered 84-86%. The bootstrap was a little
  better, at 89-90%. Without an effect, Newcombe’s interval for A
  covered 88% here, and the bootstrap 92%.
- **Skewed scores with very large effects.** Coverage of the interval
  for g was 87-92% at a true difference of 3 SD. The bootstrap was
  better only with 20 timepoints per phase, at 89% against 87%.
- **Three timepoints per phase.** Coverage for A was 88-90% in some
  conditions without an effect. Intervals are also so wide that they say
  little.

### Autocorrelation

No method here corrects for autocorrelation. This table shows average
coverage across phase lengths and true differences, for normal scores.

| Autocorrelation | A, bootstrap | A, Newcombe | g, bootstrap | g, noncentral *t* |
|----------------:|-------------:|------------:|-------------:|------------------:|
|               0 |          73% |         95% |          89% |               95% |
|             0.2 |          69% |         93% |          84% |               92% |
|             0.4 |          63% |         90% |          77% |               86% |

The new intervals are the better of the two, but still too narrow. Use
[`sced_sensitivity()`](https://ianhussey.github.io/sced/reference/sced_sensitivity.md)
to see how each participant’s interval for Hedges’ g changes with the
autocorrelation that you assume, and see
[`vignette("analytic-choices")`](https://ianhussey.github.io/sced/articles/analytic-choices.md).

## Agreement with SingleCaseES

The same effect size should not depend on which package calculated it.
This is how the two now compare. The package’s tests check the first
three rows against SingleCaseES.

|  | sced | SingleCaseES 0.7.4 | Same result? |
|----|----|----|----|
| Ruscio’s A, or NAP | `ruscios_A` | `NAP()` | Yes |
| Its standard error and interval | Newcombe | Newcombe | Yes, unless the phases do not overlap |
| Hedges’ g and its standard error | `hedges_g` | `SMD(std_dev = "pool")` | Yes, to about two decimals |
| Interval of Hedges’ g | Noncentral *t* | *g* ± 1.96 standard errors | Similar, but ours is wider in short phases |

Three differences remain.

**The standard deviation used for Hedges’ g.** By default, `SMD()`
divides by the SD of phase A only. Ours is pooled across both phases.
These are different effect sizes, so report which one you used. Set
`std_dev = "pool"` to get ours.

**Phases that do not overlap.** SingleCaseES uses the same formula for
A, but 0.7.4 returns \[1, 1\] when NAP is 1. The equation has two
solutions there. One is always 1, and the other is the limit. With 5
timepoints per phase the limit is .64:

``` r

separated <- data.frame(Participant = 1, Timepoint = 1:10, Score = 1:10, Condition = rep(c("A", "B"), each = 5))
sced_analysis(separated)[c("ruscios_A", "ruscios_A_ci_lwr", "ruscios_A_ci_upr")]
```

    ## # A tibble: 1 × 3
    ##   ruscios_A ruscios_A_ci_lwr ruscios_A_ci_upr
    ##       <dbl>            <dbl>            <dbl>
    ## 1         1            0.643                1

This is a detail of how the equation is solved, and not of the method
that its authors chose. It matters in short phases, though. With 5
timepoints per phase and a true difference of 3 SD, coverage was 18%
with \[1, 1\], and 95% with the other solution.

**The interval for Hedges’ g.** We use the noncentral *t* interval
because it did better in the shortest phases. The simpler formula of
SingleCaseES covered 84-92% with 3 normal scores per phase, and 92-95%
with 5. The noncentral *t* interval covered 94-95% in both. From 10
timepoints per phase there was little difference between them.

SingleCaseES also has effect sizes that this package does not, such as
the log response ratio for counts and other scores with a true zero. It
accepts data in this package’s format:

``` r

SingleCaseES::batch_calc_ES(
  dat = simulated_data,
  grouping = Participant,
  condition = Condition,
  outcome = Score,
  baseline_phase = "A",
  intervention_phase = "B",
  ES = c("NAP", "SMD"),
  std_dev = "pool"
)
```

## References

Fay, M. P., & Malinovsky, Y. (2018). Confidence intervals of the
Mann-Whitney parameter that are compatible with the
Wilcoxon-Mann-Whitney test. *Statistics in Medicine, 37*(27), 3991-4006.
<https://doi.org/10.1002/sim.7890>

Kirby, K. N., & Gerlanc, D. (2013). BootES: An R package for bootstrap
confidence intervals on effect sizes. *Behavior Research Methods,
45*(4), 905-927. <https://doi.org/10.3758/s13428-013-0330-5>

Mee, R. W. (1990). Confidence intervals for probabilities and tolerance
regions based on a generalization of the Mann-Whitney statistic.
*Journal of the American Statistical Association, 85*(411), 793-800.
<https://doi.org/10.1080/01621459.1990.10474942>

Newcombe, R. G. (2006). Confidence intervals for an effect size measure
based on the Mann-Whitney statistic. Part 2: Asymptotic methods and
evaluation. *Statistics in Medicine, 25*(4), 559-573.
<https://doi.org/10.1002/sim.2324>

Pustejovsky, J. E., Chen, M., & Swan, D. M. SingleCaseES: A calculator
for single-case effect sizes. R package.
<https://CRAN.R-project.org/package=SingleCaseES>

Sen, P. K. (1967). A note on asymptotically distribution-free confidence
bounds for P{X \< Y}, based on two independent samples. *Sankhya, Series
A, 29*(1), 95-102.

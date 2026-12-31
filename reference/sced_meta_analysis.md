# Meta-analyse Hedges' g and Ruscio's A across participants

Fits a random effects meta-analysis to the Hedges' g effect sizes
provided by
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md),
treating each participant as a study. Also estimates the mean Ruscio's A
across participants, with a confidence interval.

## Usage

``` r
sced_meta_analysis(
  results,
  variance = c("analytic", "bootstrap"),
  test = c("knha", "z"),
  ruscios_A_weights = c("equal", "random_effects"),
  exclude_baseline_trend = c("none", "increasing", "decreasing")
)
```

## Arguments

- results:

  Output of
  [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md).

- variance:

  Which sampling variances to use. `"analytic"` uses the large sample
  variance of Hedges' g, evaluated at the mean effect size across
  participants, so that participants' weights depend on their number of
  data points and not on their effect size. `"bootstrap"` uses the
  bootstrapped standard errors of
  `sced_analysis(interval = "bootstrap")`, as versions before 0.3.0 did,
  and underestimates large effects when phases are short.

- test:

  How to calculate the confidence interval and *p* value. `"knha"` uses
  the Knapp-Hartung method, which accounts for the uncertainty in the
  estimated heterogeneity. `"z"` uses the normal distribution, as
  versions before 0.3.0 did, and produces intervals that are too narrow
  when there are few participants and heterogeneity between them.

- ruscios_A_weights:

  How to weight participants when calculating the mean Ruscio's A.
  `"equal"` gives every participant the same weight. `"random_effects"`
  gives more weight to participants with more data points, but less so
  the more that A varies between participants. This is more precise if A
  varies little and numbers of data points differ greatly, but is biased
  if the effect is related to the number of data points.

- exclude_baseline_trend:

  Which participants to leave out because of a trend in their first
  phase A: `"none"`, those whose scores were already `"increasing"` (if
  higher scores are an improvement), or already `"decreasing"` (if lower
  scores are). See
  [`sced_baseline_trend()`](https://ianhussey.github.io/sced/reference/sced_baseline_trend.md).
  This is about the scores as they are, also if you set `improvement` in
  [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md).

## Value

A list with the following elements.

- data:

  The `results` that were analysed, i.e., without any participants who
  were left out.

- median_median_difference_unstandardized_effect_size:

  Median across participants of the difference in medians between
  phases.

- median_ruscios_A:

  Median across participants of Ruscio's A.

- model_fit:

  The fitted model, which can be passed to metafor's functions, such as
  [`metafor::forest()`](https://wviechtb.github.io/metafor/reference/forest.html).

- meta_analysed_standardized_effect_size:

  Data frame with the pooled Hedges' g (`pred`), its standard error, its
  95% confidence interval (`ci.lb`, `ci.ub`), and its 95% prediction
  interval (`pi.lb`, `pi.ub`).

- meta_analysed_ruscios_A:

  Data frame with the number of participants (`k`), the mean Ruscio's A
  (`pred`), its 95% confidence interval (`ci.lb`, `ci.ub`), and the
  degrees of freedom (`df`) and *p* value (`pval`) of a t test against
  .50.

- meta_effect_size:

  Text that reports the pooled Hedges' g.

- meta_ruscios_A:

  Text that reports the mean Ruscio's A.

- meta_heterogeneity:

  Text that reports the heterogeneity between participants.

## Details

**Use
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
instead if you can.** This two-step approach, of analysing each
participant and then combining the results, is a fallback for when that
model cannot be used.

**This analysis takes no account of time.** It counts anything that
changes scores over time, such as natural recovery, as part of the
effect. In simulations of 6 participants who changed over time for
reasons other than the intervention, it was significant in 49 to 67% of
studies, although the intervention did nothing. If participants started
phase B at different timepoints, use
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
with `time = "calendar"` or `time = "linear"` instead, for which this
was about 5%. If they all started at the same timepoint, no analysis can
separate the intervention from time, so interpret the result only as a
description of how much scores changed. See
[`vignette("multilevel-models")`](https://ianhussey.github.io/sced/articles/multilevel-models.md).
The function gives a warning about this each time, and the text that it
returns says that the result is not adjusted for time.

By default, nobody is left out because of a baseline trend.
`exclude_baseline_trend` does the same here as in
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md):
choose it before you look at the data, and preregister the choice. There
is no option to leave out participants whose baseline is unusually
variable.

The model of Hedges' g is fitted by restricted maximum likelihood with
[`metafor::rma.uni()`](https://wviechtb.github.io/metafor/reference/rma.uni.html).
Its defaults were chosen for the small numbers of participants and data
points that are typical of Single Case Experimental Designs. The
simulations behind them are described in
[`vignette("analytic-choices")`](https://ianhussey.github.io/sced/articles/analytic-choices.md).

Ruscio's A is pooled differently, because its values pile up at the
boundary of 1, where its sampling variance is estimated as zero. The
estimate is the mean A across participants. Its confidence interval
comes from how much A varies between participants, and is calculated on
the logit scale so that it stays between 0 and 1. The *p* value tests
whether the mean differs from .50. There is no interval or *p* value if
every participant has the same A, e.g., if no participant's phases
overlap. The article [Pooling Ruscio's
A](https://ianhussey.github.io/sced/articles/pooling-ruscios-a.html)
explains this choice and the alternatives, with simulations.

## References

Hedges, L. V. (1982). Estimation of effect size from a series of
independent experiments. *Psychological Bulletin, 92*(2), 490-499.
[doi:10.1037/0033-2909.92.2.490](https://doi.org/10.1037/0033-2909.92.2.490)

Knapp, G., & Hartung, J. (2003). Improved tests for a random effects
meta-regression with a single covariate. *Statistics in Medicine,
22*(17), 2693-2710.
[doi:10.1002/sim.1482](https://doi.org/10.1002/sim.1482)

Newcombe, R. G. (2006). Confidence intervals for an effect size measure
based on the Mann-Whitney statistic. Part 2: Asymptotic methods and
evaluation. *Statistics in Medicine, 25*(4), 559-573.
[doi:10.1002/sim.2324](https://doi.org/10.1002/sim.2324)

Tipton, E. (2015). Small sample adjustments for robust variance
estimation with meta-regression. *Psychological Methods, 20*(3),
375-393. [doi:10.1037/met0000011](https://doi.org/10.1037/met0000011)

Viechtbauer, W. (2010). Conducting meta-analyses in R with the metafor
package. *Journal of Statistical Software, 36*(3), 1-48.
[doi:10.18637/jss.v036.i03](https://doi.org/10.18637/jss.v036.i03)

## See also

The article [Pooling Ruscio's
A](https://ianhussey.github.io/sced/articles/pooling-ruscios-a.html) for
the method used for Ruscio's A, the options that were discarded, and the
simulations that compare them. It is also available with
[`vignette("pooling-ruscios-a")`](https://ianhussey.github.io/sced/articles/pooling-ruscios-a.md).
[`vignette("analytic-choices")`](https://ianhussey.github.io/sced/articles/analytic-choices.md)
covers the other choices.

## Examples

``` r
results <- sced_analysis(data = simulated_data)
# there is a warning that this is not adjusted for time
meta <- sced_meta_analysis(results = results)
#> Warning: This meta-analysis is not adjusted for time, so any change over time, such as natural recovery, is counted as part of the effect. Use sced_multilevel() with its `time` argument instead if you can. See ?sced_meta_analysis.

meta$meta_effect_size
#> [1] "Meta analysis: N = 6, unstandardized effect size (median median-difference) = 1.98, median Ruscio's A = 0.90, Hedges' g = 1.68, 95% CI [1.17, 2.20], 95% PI [0.90, 2.47], p = .0004, not adjusted for time"
meta$meta_ruscios_A
#> [1] "Meta analysis: N = 6, mean Ruscio's A = 0.89, 95% CI [0.81, 0.94], p = .0005, not adjusted for time"
meta$meta_heterogeneity
#> [1] "Heterogeneity tests: Q(df = 5) = 6.49, p = .2613, tau^2 = 0.05, I^2 = 22.64, H^2 = 1.29"

# forest plot
metafor::forest(meta$model_fit,
                xlab = "Hedges' g",
                addpred = TRUE,
                header = c("Participant", "Hedges' g [95% CI]"))
```

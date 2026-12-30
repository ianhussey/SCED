# Meta-analyse Hedges' g across participants

Fits a random effects meta-analysis to the Hedges' g effect sizes
provided by
[`sced_analysis()`](https://ianhussey.github.io/SCED/reference/sced_analysis.md),
treating each participant as a study.

## Usage

``` r
sced_meta_analysis(
  results,
  baseline_trend_exclusion_criterion = NULL,
  baseline_variance_exclude_outliers = FALSE,
  variance = c("analytic", "bootstrap"),
  test = c("knha", "z")
)
```

## Arguments

- results:

  Output of
  [`sced_analysis()`](https://ianhussey.github.io/SCED/reference/sced_analysis.md).

- baseline_trend_exclusion_criterion:

  If a number, participants whose baseline trend (`trend_A`) has an
  absolute value greater than this are excluded. Useful for sensitivity
  analyses.

- baseline_variance_exclude_outliers:

  If `TRUE`, participants whose baseline was flagged as unusually
  variable are excluded. Requires that
  [`sced_analysis()`](https://ianhussey.github.io/SCED/reference/sced_analysis.md)
  was run with `assess_deviation_outliers = TRUE`. Useful for
  sensitivity analyses.

- variance:

  Which sampling variances to use. `"analytic"` uses the large sample
  variance of Hedges' g, evaluated at the mean effect size across
  participants, so that participants' weights depend on their number of
  data points and not on their effect size. `"bootstrap"` uses the
  bootstrapped standard errors, as versions before 0.3.0 did, and
  underestimates large effects when phases are short.

- test:

  How to calculate the confidence interval and *p* value. `"knha"` uses
  the Knapp-Hartung method, which accounts for the uncertainty in the
  estimated heterogeneity. `"z"` uses the normal distribution, as
  versions before 0.3.0 did, and produces intervals that are too narrow
  when there are few participants and heterogeneity between them.

## Value

A list with the following elements.

- data:

  The rows of `results` that remain after any exclusions.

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

- meta_effect_size:

  Text that reports the effect size.

- meta_heterogeneity:

  Text that reports the heterogeneity between participants.

## Details

The model is fitted by restricted maximum likelihood with
[`metafor::rma.uni()`](https://wviechtb.github.io/metafor/reference/rma.uni.html).
Its defaults were chosen for the small numbers of participants and data
points that are typical of Single Case Experimental Designs. The
simulations behind them are described in
[`vignette("analytic-choices")`](https://ianhussey.github.io/SCED/articles/analytic-choices.md).

Ruscio's A is not meta-analysed. Its values pile up at the boundary of
1, where its sampling variance is estimated as zero, and simulations
have found that the available workarounds do not have acceptable bias
and coverage. The median A across participants is returned as a
descriptive statistic instead.

## References

Hedges, L. V. (1982). Estimation of effect size from a series of
independent experiments. *Psychological Bulletin, 92*(2), 490-499.
[doi:10.1037/0033-2909.92.2.490](https://doi.org/10.1037/0033-2909.92.2.490)

Knapp, G., & Hartung, J. (2003). Improved tests for a random effects
meta-regression with a single covariate. *Statistics in Medicine,
22*(17), 2693-2710.
[doi:10.1002/sim.1482](https://doi.org/10.1002/sim.1482)

Viechtbauer, W. (2010). Conducting meta-analyses in R with the metafor
package. *Journal of Statistical Software, 36*(3), 1-48.
[doi:10.18637/jss.v036.i03](https://doi.org/10.18637/jss.v036.i03)

## Examples

``` r
# \donttest{
results <- sced_analysis(data = simulated_data)
meta <- sced_meta_analysis(results = results)

meta$meta_effect_size
#> [1] "Meta analysis: N = 6, unstandardized effect size (median median-difference) = 1.98, median Ruscio's A = 0.90, Hedges' g = 1.68, 95% CI [1.17, 2.20], 95% PI [0.90, 2.47], p = .0004"
meta$meta_heterogeneity
#> [1] "Heterogeneity tests: Q(df = 5) = 6.49, p = .2613, tau^2 = 0.05, I^2 = 22.64, H^2 = 1.29"

# forest plot
metafor::forest(meta$model_fit,
                xlab = "Hedges' g",
                addpred = TRUE,
                header = c("Participant", "Hedges' g [95% CI]"))

# }
```

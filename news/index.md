# Changelog

## sced 0.6.0

- [`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md)
  now also pools Ruscio’s A. It returns the mean A across participants,
  with a 95% confidence interval that stays between 0 and 1 and a *p*
  value, in `meta_analysed_ruscios_A` and as text in `meta_ruscios_A`.
  The results for Hedges’ g are unchanged. Participants have equal
  weights by default. Use `ruscios_A_weights = "random_effects"` to
  weight by the number of data points and the variation between
  participants.
- New article, [Pooling Ruscio’s
  A](https://ianhussey.github.io/sced/articles/pooling-ruscios-a.html),
  compares this method with the alternatives in simulations. It is
  linked from the help pages.

## sced 0.5.0

- The package is now called `sced`, in lower case. Use
  [`library(sced)`](https://github.com/ianhussey/sced), and change
  `SCED::` to `sced::` in existing code. The old version stays installed
  under its old name until you run `remove.packages("SCED")`. On
  computers whose file system ignores case, which includes most Macs and
  Windows computers, do this before you install the new version. The
  functions are unchanged.

## sced 0.4.0

- New function
  [`sced_sensitivity()`](https://ianhussey.github.io/sced/reference/sced_sensitivity.md)
  recalculates each participant’s *p* value and Hedges’ g under a range
  of assumed autocorrelations, and returns how strong autocorrelation
  would have to be for the result to no longer be significant.
- New function
  [`sced_autocorrelation()`](https://ianhussey.github.io/sced/reference/sced_autocorrelation.md)
  estimates autocorrelation, pooled across participants.
- [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
  returns a new column, `autocorrelation`, with the estimate for each
  participant. Its other results are unchanged.
- The documentation now covers how to check for autocorrelation, and
  when to use the scdhlm package instead.

## sced 0.3.0

This version changes some results. Report which version you used.

### Changes to results

- [`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md)
  has new defaults. It uses the Knapp-Hartung method for confidence
  intervals and *p* values, and analytic sampling variances evaluated at
  the mean effect. In simulations of short phases, the previous method
  underestimated large effects, and its intervals were too narrow when
  effects differed between participants. Use
  `variance = "bootstrap", test = "z"` for the previous method. See
  [`vignette("analytic-choices")`](https://ianhussey.github.io/sced/articles/analytic-choices.md).
- [`power_meta()`](https://ianhussey.github.io/sced/reference/power_meta.md)
  now treats `tau2` as the variance between participants, as documented.
  It was previously treated as a multiple of the sampling variance, so
  power was wrong if you supplied the tau^2 from a meta-analysis. Use
  the new `heterogeneity_ratio` argument to supply a multiple. Power is
  now for the Knapp-Hartung test by default, which is lower than for the
  z test when there are few participants.
- `sced_analysis(invert_effect_sizes = TRUE)` now also inverts
  `median_difference`. Previously it had the opposite sign to the other
  effect sizes.
- Confidence intervals on trends now use the t distribution. They were
  too narrow, especially in short phases.
- Trends are now calculated in order of `Timepoint`. They previously
  used the order of the rows.
- Permutation *p* values now count the observed data as one of the
  permutations, so they are never exactly zero.
- `assess_deviation_outliers` now compares participants on the log scale
  with a variance suited to median absolute deviations. It flags only
  unusually variable baselines, and no longer unusually stable ones.
- Hedges’ g is now `NA`, with a warning, when scores differ between
  phases but do not vary within them. It was previously reported as 0.
  When all scores are identical it is still 0, but its standard error
  and interval are now `NA`.

### Bug fixes

- `sced_meta_analysis(baseline_variance_exclude_outliers = TRUE)` had no
  effect. It now excludes the flagged participants.
- `sced_analysis(adjust_probability_ceiling = TRUE)` replaced the
  standard error of Hedges’ g with its lower confidence limit. This
  argument is now deprecated and has no effect.
- [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
  no longer drops `deviation_A_likely_outlier` when
  `invert_effect_sizes = TRUE`.
- `format_pval_better(0.0001)` returned “= 1e-04”, and now returns “=
  .0001”.
- [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
  and
  [`ruscios_A_boot()`](https://ianhussey.github.io/sced/reference/ruscios_A_boot.md)
  no longer reset the seed of your R session.

### Other changes

- [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
  returns `p` as a number and not as text. Use
  [`format_pval_better()`](https://ianhussey.github.io/sced/reference/format_pval_better.md)
  to format it. `deviation_A_likely_outlier` is `TRUE` or `FALSE`, or
  `NA` if it was not assessed, and is always included.
- [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
  has a `seed` argument, so all of its results are reproducible.
- [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
  and
  [`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md)
  check the data, and report problems such as missing columns or phases.
- [`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md)
  also returns the median Ruscio’s A across participants.
- [`simulate_data()`](https://ianhussey.github.io/sced/reference/simulate_data.md)
  can simulate autocorrelated data. It no longer uses the simstudy
  package, so a given seed produces different data than before.
- The package no longer depends on broom, finalfit, forcats, purrr,
  simstudy, or stringr. It now requires R 4.1.0 or later.
- New website, vignettes, and tests. Read
  [`vignette("uses-and-misuses")`](https://ianhussey.github.io/sced/articles/uses-and-misuses.md)
  for what A-B designs can and cannot show.

## sced 0.2.2

- Fixed the direction of Ruscio’s A in
  [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
  and
  [`ruscios_A_boot()`](https://ianhussey.github.io/sced/reference/ruscios_A_boot.md).
  Version 0.2 introduced a bug that reported P(A \> B) rather than the
  documented P(B \> A). Results from versions 0.2 and 0.2.1 should be
  re-run. If you set `invert_effect_sizes = TRUE` only to work around
  this, remove it. Hedges’ g was not affected.
- Confidence intervals on Ruscio’s A now match
  [`RProbSup::A()`](https://rdrr.io/pkg/RProbSup/man/A.html) when phase
  B is entered as its first group, and can no longer fall outside 0 to
  1.
- `n_boots` is now also used for Ruscio’s A, and the `variable` and
  `group` arguments of
  [`ruscios_A_boot()`](https://ianhussey.github.io/sced/reference/ruscios_A_boot.md)
  now work.

## sced 0.2

- Removed meta-analysis of Ruscio’s A effect size. There are too many
  ways for this to go wrong, and too many compromises to be made (e.g.,
  linear probability model has prediction problems, zero-one-inflated
  Beta regression is overly complex and probably requires a switch to
  Bayesian, logit transformations have problems with values at 0 or 1 or
  with no variance, etc).
- Removed the adjust_ceiling options from
  [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md),
  as this was an attempted solution to the problem of 0 or 1 values of
  Ruscio’s A.

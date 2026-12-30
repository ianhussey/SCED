# Changelog

## sced 0.9.0

ABAB designs are now supported, along with others that alternate between
two conditions, such as ABA. Results for A-B designs are unchanged.

- Phases are numbered from the changes in `Condition` over time: A1, B1,
  A2, B2. In your data, still use only “A” and “B”. Such data previously
  gave a warning.
- New function
  [`sced_changes()`](https://ianhussey.github.io/sced/reference/sced_changes.md)
  compares each phase with the one before it, to show whether scores
  follow the intervention.
- [`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md)
  draws every change of phase, and the median and trend of each phase.
  It labels the phases if there are more than two.
- [`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md)
  now always puts the participant labels on the right of the panels, and
  not only with `stepped_phase_change = TRUE`.
- [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
  compares all timepoints in condition A with all those in condition B.
  Its trends are those of the first phase A and phase B. Autocorrelation
  is estimated within phases, here and in
  [`sced_autocorrelation()`](https://ianhussey.github.io/sced/reference/sced_autocorrelation.md).
- [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  and
  [`sced_plot_brinley()`](https://ianhussey.github.io/sced/reference/sced_plot_brinley.md)
  also accept these designs. `sced_plot_brinley(compare = "baseline")`
  uses the first phase A.
- [`simulate_data()`](https://ianhussey.github.io/sced/reference/simulate_data.md)
  has a new argument, `design`, e.g., `design = "ABAB"`.
- There are new warnings if a participant’s data starts with phase B, or
  if there are more than two phases and one has a single timepoint, as
  these can be errors in the data.
- New article, [ABAB
  designs](https://ianhussey.github.io/sced/articles/abab.html), with an
  example and simulations.

## sced 0.8.0

This version changes each participant’s confidence intervals. Report
which version you used.

- [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
  now calculates the standard errors and 95% confidence intervals of
  Ruscio’s A and Hedges’ g with formulas instead of the bootstrap. In
  simulations of short phases, the bootstrapped intervals often missed
  the true effect. With 5 timepoints per phase and a true difference of
  1.5 SD, they contained it 79% of the time for Ruscio’s A and 90% for
  Hedges’ g, and the new ones 96% and 94%. The authors of the
  SingleCaseES package already used formulas for both, and the
  simulations show that they were right to. Use `interval = "bootstrap"`
  for the previous method.
- The interval of Ruscio’s A now has a width when phases do not overlap.
  It was previously \[1, 1\].
- Effect sizes and the default meta-analysis are unchanged. Permutation
  *p* values can differ in their last digits.
- Results have a new column, `interval_method`.
  `sced_meta_analysis(variance = "bootstrap")` now needs results from
  `sced_analysis(interval = "bootstrap")`.
- The interval of Hedges’ g is now the same as that of
  [`sced_sensitivity()`](https://ianhussey.github.io/sced/reference/sced_sensitivity.md)
  for an autocorrelation of 0.
  [`sced_sensitivity()`](https://ianhussey.github.io/sced/reference/sced_sensitivity.md)
  now also returns intervals for extremely large effects, which were
  previously `NA`.
- [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  now also returns a 95% prediction interval, for the change of a new
  participant.
- [`sced_plot_brinley()`](https://ianhussey.github.io/sced/reference/sced_plot_brinley.md)
  now draws this prediction interval, and the 95% confidence interval of
  each participant’s change, by default. Use
  `show_prediction_interval = FALSE` and `show_change_interval = FALSE`
  to leave them out.
- New article, [Intervals for effect
  sizes](https://ianhussey.github.io/sced/articles/effect-size-intervals.html),
  reports the simulations and compares the results with those of
  SingleCaseES. The package’s tests now check that the two agree.

## sced 0.7.0

The first version prepared for CRAN. Results are unchanged.

- New functions to get your data into R.
  [`sced_template()`](https://ianhussey.github.io/sced/reference/sced_template.md)
  saves an Excel or .csv template to fill in.
  [`sced_read()`](https://ianhussey.github.io/sced/reference/sced_read.md)
  loads and checks the file, and says which rows to look at if something
  is wrong. A new article, [Enter your
  data](https://ianhussey.github.io/sced/articles/enter-your-data.html),
  is a guide for people who are new to R.
- New function
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  fits one multilevel model to all participants. It can include a shared
  trend, or a shared level for each timepoint, which makes use of the
  staggered starts of a multiple baseline design. It returns the code of
  the model, so that you can extend it.
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  and
  [`sced_plot_brinley()`](https://ianhussey.github.io/sced/reference/sced_plot_brinley.md)
  warn if you do not choose how to account for time.
- New function
  [`sced_randomization_test()`](https://ianhussey.github.io/sced/reference/sced_randomization_test.md)
  tests for an effect in multiple baseline studies in which participants
  were randomly assigned to their starts. It needs no assumptions about
  trends or autocorrelation.
- New article, [From SCED to multilevel
  modeling](https://ianhussey.github.io/sced/articles/multilevel-models.html),
  introduces multilevel models to users of the two step analysis.
- The documentation now warns that
  [`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md)
  often gives false positives when scores change over time for other
  reasons, and recommends
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  when participants started the intervention at different timepoints.
- New function
  [`sced_plot_brinley()`](https://ianhussey.github.io/sced/reference/sced_plot_brinley.md)
  draws a modified Brinley plot, which shows every participant’s change
  between phases in one panel. The mean change and its 95% confidence
  interval come from
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md),
  and can be adjusted for time. The plot can also show every score, the
  smallest change that would matter, which side is an improvement, a
  clinical cutoff, and which participants’ changes were significant.
  `compare = "baseline"` plots the two halves of phase A instead, to
  check whether scores were already changing before the intervention.
- [`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md)
  has a new option, `stepped_phase_change = TRUE`, which joins the phase
  change lines of neighbouring panels into one stepped line. This is a
  common way to show the staggered starts of a multiple baseline design.
  The default plot is unchanged.
- New title and description, which are no longer limited to A-B designs.
  The functions still analyse A-B designs only.
- `citation("sced")` now gives the recommended citation.
- The license is now in the format that CRAN requires. It is still the
  MIT license.
- The package now uses withr to restore your session’s random number
  generator.
- The examples of
  [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
  and
  [`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md)
  use fewer resamples, so that they run quickly.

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

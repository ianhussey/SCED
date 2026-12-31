# Plan a study by simulation

Estimates how often a planned study would find an effect. It simulates
many studies with
[`simulate_data()`](https://ianhussey.github.io/sced/reference/simulate_data.md),
analyses each one, and counts how many are significant. It does this
both with the effect that you expect, which gives the **power**, and
with an average effect of zero, which gives the **false positives**.

## Usage

``` r
sced_power(
  participants,
  timepoints_a,
  timepoints_b,
  cohens_d,
  autocorrelation = 0.2,
  design = "AB",
  trend = 0,
  sd_baseline = 1,
  sd_effect = 0.5,
  analysis = "multilevel",
  time = c("linear", "calendar", "none"),
  n_studies = 200,
  alpha = 0.05,
  seed = 1,
  buildup = 1,
  effect = c("immediate", "gradual")
)
```

## Arguments

- participants:

  Number of participants. At least three for the multilevel model.

- timepoints_a:

  Number of timepoints in each phase A. Either one number, or one per
  participant, e.g., for the staggered starts of a multiple baseline
  design.

- timepoints_b:

  Number of timepoints in each phase B. Either one number, or one per
  participant.

- cohens_d:

  The true mean effect to detect. If `buildup` is more than 1, this is
  its full size, and the mean over phase B is smaller.

- autocorrelation:

  Correlation between the errors of adjacent timepoints (first order
  autoregressive), between -1 and 1. The default of 0 means that
  timepoints are independent.

- design:

  The order of the phases, starting with A and alternating, e.g.,
  `"AB"`, `"ABA"`, or `"ABAB"`. The effect is the same in every phase B,
  and wears off at once.

- trend:

  Change per timepoint that happens regardless of the intervention, such
  as natural recovery. The same for all participants.

- sd_baseline:

  Standard deviation of the baseline level between participants. The
  default of 0 means that all have the same level.

- sd_effect:

  Standard deviation of the true effect between participants. The
  default of 0 means that all have the same effect.

- analysis:

  `"multilevel"` for
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md),
  `"randomization"` for
  [`sced_randomization_test()`](https://ianhussey.github.io/sced/reference/sced_randomization_test.md),
  or both. The randomization test needs starts that differ between
  participants.

- time:

  How the multilevel model accounts for time. See
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md).

- n_studies:

  Number of studies to simulate.

- alpha:

  Two-sided significance level.

- seed:

  Seed for the simulation. Your session's random number generator is
  left as it was. Use `NULL` to use the session's generator.

- buildup:

  Number of timepoints until the effect reaches its full size,
  `cohens_d`, growing in equal steps from the start of each phase B. The
  default of 1 means that it does so at once.

- effect:

  Whether the multilevel model assumes an `"immediate"` or a `"gradual"`
  effect. See
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md).
  This is how the data are analysed. Use `buildup` for how they are
  simulated.

## Value

A data frame with one row per analysis, and the following columns.

- analysis:

  The analysis.

- power:

  Proportion of studies that were significant when the true mean effect
  was `cohens_d`, with its 95% confidence interval (`power_ci_lwr`,
  `power_ci_upr`), which reflects the limited number of simulated
  studies.

- false_positives:

  Proportion that were significant when the true mean effect was 0, with
  its 95% confidence interval.

- ci_width:

  Median width of the 95% confidence interval of the effect, to judge
  how precise the estimate would be. `NA` for the randomization test,
  which gives none.

- failed:

  Proportion of simulated studies whose model could not be fitted. They
  are left out of the other columns.

## Details

Check the false positives first. If they are clearly above `alpha`, the
design and analysis cannot separate the intervention from other changes,
and the power means nothing. This happens, e.g., if scores change over
time (`trend`) and time is left out of the model.

All sizes are in units of the standard deviation of one participant's
scores within a phase. Effects standardized in this way are often much
larger than those of group designs. Results are only as good as these
guesses, so try several, including pessimistic ones. In particular,
`sd_effect` and `autocorrelation` are rarely 0 in real data. If the
effect is likely to build up gradually, set `buildup`, as this can
greatly reduce power. Any change over time is a straight line, so real
power is likely to be lower.

With 200 simulated studies, estimates are accurate to about 7 percentage
points. Use more for the final design. For 6 participants with 20
timepoints, it takes roughly 10 seconds per 100 studies.

The randomization test asks whether the intervention affects anyone. If
`sd_effect` is not 0, some people are affected even when the average
effect is zero, so its proportion of false positives can be somewhat
higher than `alpha`.

See
[`vignette("plan-a-study")`](https://ianhussey.github.io/sced/articles/plan-a-study.md)
for a guide.

## See also

[`sced_assign_starts()`](https://ianhussey.github.io/sced/reference/sced_assign_starts.md)
to randomly assign participants to starts, and
[`power_meta()`](https://ianhussey.github.io/sced/reference/power_meta.md)
for the power of the meta-analysis, which takes no account of time.

## Examples

``` r
# 6 participants with 20 timepoints each, who start the intervention at different ones.
# far fewer studies than you should use, so that the example runs quickly
baseline <- c(5, 7, 9, 11, 13, 15)
sced_power(participants = 6, timepoints_a = baseline, timepoints_b = 20 - baseline, cohens_d = 1.5,
           trend = 0.05, sd_baseline = 1, sd_effect = 0.4, n_studies = 5)
#>                           analysis power power_ci_lwr power_ci_upr
#> 1 sced_multilevel(time = "linear")     1    0.4781762            1
#>   false_positives false_positives_ci_lwr false_positives_ci_upr ci_width failed
#> 1               0                      0              0.5218238 1.562063      0
```

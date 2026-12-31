# Randomization test for multiple baseline designs

Tests for an effect of the intervention in a multiple baseline study in
which **participants were randomly assigned to the timepoints at which
phase B started**. It compares the observed change between phases with
the changes that would have been found if participants had been assigned
to those starts differently (Wampold & Worsham, 1986).

## Usage

``` r
sced_randomization_test(
  data,
  alternative = c("two.sided", "greater", "less"),
  max_assignments = 10000,
  seed = 1
)
```

## Arguments

- data:

  A data frame with one row per participant per timepoint, and the
  columns `Participant`, `Timepoint` (numeric), `Score` (numeric; your
  dependent variable), and `Condition` ("A" or "B", also if there are
  several phases of each, or "FU" for scores from a follow-up, which
  only
  [`sced_followup()`](https://ianhussey.github.io/sced/reference/sced_followup.md),
  [`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md),
  and
  [`sced_design()`](https://ianhussey.github.io/sced/reference/sced_design.md)
  use). Other columns are ignored. Rows with missing values in these
  columns are removed. See
  [simulated_data](https://ianhussey.github.io/sced/reference/simulated_data.md)
  for an example.

- alternative:

  The direction of the effect that is tested: `"two.sided"`, `"greater"`
  if scores should be higher in phase B, or `"less"` if they should be
  lower. Choose this before looking at the data.

- max_assignments:

  If there are more possible assignments than this, a random sample of
  this many is used instead.

- seed:

  Seed for that sample. Your session's random number generator is left
  as it was. Use `NULL` to use the session's generator.

## Value

A data frame with one row and the following columns.

- k:

  Number of participants.

- starts:

  Number of different timepoints at which phase B started.

- mean_difference:

  Mean across participants of the difference in mean scores between
  phases, in the units of `Score`.

- expected_difference:

  Mean of the same quantity across all assignments. A value far from 0
  shows that scores changed over time whenever phase B started. Part of
  it can be due to the intervention, so the difference between the two
  columns is not an estimate of the effect. Use
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  for that.

- assignments:

  Number of assignments that the *p* value is based on.

- exact:

  `TRUE` if these were all the possible assignments.

- p:

  The *p* value: the proportion of assignments that are at least as
  extreme as the actual one. For the two-sided test, this is judged by
  distance from `expected_difference`.

- smallest_p:

  The smallest *p* value that these data could have produced under any
  assignment.

## Details

If the intervention does nothing, each participant's scores would have
been the same whenever they had started. The test can therefore move the
start of phase B within each participant's data to every start that was
used in the study, and see whether the actual assignment produces an
unusually large change. Trends, natural recovery, and autocorrelation
affect every assignment, so they do not produce false positives. No
model of them is needed.

**The test is only valid if participants were randomly assigned to
starts.** It is not valid if, e.g., each participant started once their
baseline looked stable, or once a therapist became available. It cannot
be used if all participants started at the same timepoint. It does not
rule out other reactions to starting an intervention, such as
expectations.

It compares phase means, so it has little power if the effect builds up
gradually. See [From SCED to multilevel
modeling](https://ianhussey.github.io/sced/articles/multilevel-models.html#effects-that-build-up).

It is only for designs in which each participant changes once from phase
A to phase B, and not for, e.g., ABAB.

With few participants there are few possible assignments, which limits
how small *p* can be. With different starts for everyone, there are 6
for 3 participants, 24 for 4, and 120 for 5.

## References

Wampold, B. E., & Worsham, N. L. (1986). Randomization tests for
multiple-baseline designs. *Behavioral Assessment, 8*(2), 135-143.

## See also

[`sced_assign_starts()`](https://ianhussey.github.io/sced/reference/sced_assign_starts.md)
to randomly assign participants to starts,
[`sced_power()`](https://ianhussey.github.io/sced/reference/sced_power.md)
to plan the study, and
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
to estimate the size of the effect.

## Examples

``` r
# if the participants had been randomly assigned to their starts
sced_randomization_test(simulated_data)
#>   k starts mean_difference expected_difference assignments exact          p
#> 1 6      3        1.773667            1.457213         720  TRUE 0.01111111
#>   smallest_p
#> 1 0.01111111
```

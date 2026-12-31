# Compare consecutive phases in ABAB and similar designs

Estimates how much each participant's scores changed at every change of
phase. In an ABAB design, these are the changes from A1 to B1, from B1
to A2, and from A2 to B2.

## Usage

``` r
sced_changes(data, invert_effect_sizes = FALSE, improvement = NULL)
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

- invert_effect_sizes:

  Deprecated. Use `improvement = "lower"` instead of `TRUE`.

- improvement:

  Whether `"higher"` or `"lower"` scores are an improvement. With
  `"lower"`, positive values mean that scores went down from one phase
  to the next. With `"higher"` or `NULL`, they mean that scores went up.

## Value

A tibble with one row per participant and change, and the following
columns. The effect sizes are described in
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md).

- Participant:

  Participant identifier.

- change:

  The phases that are compared, e.g., "A1 to B1".

- n_before, n_after:

  Number of data points in the two phases.

- median_difference:

  Median score in the later phase minus median score in the earlier
  phase.

- ruscios_A:

  Ruscio's A: the probability that a randomly selected data point in the
  later phase is higher than one in the earlier phase, with its 95%
  confidence interval.

- hedges_g:

  Hedges' g for the difference between the two phases, with its 95%
  confidence interval. It is standardized by the variation within these
  two phases, so it can differ between changes of the same size.

## Details

Each phase is compared with the one before it, and positive values mean
that scores went up, unless `improvement = "lower"`. If scores follow
the intervention, the signs should alternate: e.g., up when it starts,
down when it is withdrawn, and up when it starts again. If they do, it
is less plausible that something else that happened at the same time
caused the changes. If scores do not return towards the baseline when
the intervention is withdrawn, then either it did not cause the first
change, or its effect lasts. The data cannot tell you which.

There are no *p* values, because the pattern across all changes is what
matters, and not whether each is significant. The intervals assume that
measurements are independent, and are imprecise when phases are short.
Look at them together with
[`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md).
For the overall difference between conditions, use
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
for each participant and
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
across participants.

## See also

[`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md)
to plot the phases.

## Examples

``` r
set.seed(42)
abab <- simulate_data(participants = 3, timepoints_a = 8, timepoints_b = 8, design = "ABAB")
sced_plot(abab, time = "linear")


round_df(sced_changes(abab), 2)
#> # A tibble: 9 × 11
#>   Participant change   n_before n_after median_difference ruscios_A
#>         <dbl> <chr>       <dbl>   <dbl>             <dbl>     <dbl>
#> 1           1 A1 to B1        8       8              1.41      0.85
#> 2           1 B1 to A2        8       8             -2.09      0.05
#> 3           1 A2 to B2        8       8              1.9       0.88
#> 4           2 A1 to B1        8       8              2.12      0.94
#> 5           2 B1 to A2        8       8             -1.13      0.13
#> 6           2 A2 to B2        8       8              1.44      0.86
#> 7           3 A1 to B1        8       8              0.93      0.78
#> 8           3 B1 to A2        8       8             -1.48      0.1 
#> 9           3 A2 to B2        8       8              2.25      0.94
#> # ℹ 5 more variables: ruscios_A_ci_lwr <dbl>, ruscios_A_ci_upr <dbl>,
#> #   hedges_g <dbl>, hedges_g_ci_lwr <dbl>, hedges_g_ci_upr <dbl>
```

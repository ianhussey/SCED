# Check how each participant's results depend on autocorrelation

Recalculates each participant's Hedges' g and its interval under a range
of assumed autocorrelations.

## Usage

``` r
sced_sensitivity(
  data,
  autocorrelation = c(0, 0.2, 0.4, 0.6),
  invert_effect_sizes = FALSE,
  improvement = NULL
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

- autocorrelation:

  Numeric vector of autocorrelations to assume, each between -1 and 1.

- invert_effect_sizes:

  Deprecated. Use `improvement = "lower"` instead of `TRUE`.

- improvement:

  Whether `"higher"` or `"lower"` scores are an improvement. With
  `"lower"`, positive effects mean that scores were lower in phase B.
  With `"higher"` or `NULL`, they mean that scores were higher.

## Value

A list with the following element.

- results:

  A tibble with one row per participant per assumed autocorrelation, and
  the columns `Participant`, `autocorrelation`, `hedges_g`, and its 95%
  confidence interval `hedges_g_ci_lwr` and `hedges_g_ci_upr`. Values
  are `NA` if scores do not vary within phases.

## Details

[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
assumes that measurements are independent. If they are positively
autocorrelated, its intervals are too narrow. One participant's
autocorrelation can rarely be estimated well enough to correct for it,
so this function shows the results for several values instead. Compare
these values with the estimate of
[`sced_autocorrelation()`](https://ianhussey.github.io/sced/reference/sced_autocorrelation.md),
and with what is plausible for your measure and the time between
measurements.

The phases are compared by generalized least squares, for a first order
autoregressive process with the assumed autocorrelation. The intervals
are exact if scores are normally distributed and the assumed value is
correct. At an autocorrelation of 0, they are those of
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md).
Measurements are treated as evenly spaced, and trends are not modelled.

Do not count how many participants' intervals exclude zero to judge
whether scores changed overall. This is vote counting, and it is
invalid. See the section on *p* values in
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md).

For a model that estimates autocorrelation along with trends and the
variation between participants, see
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md).

## See also

[`vignette("analytic-choices")`](https://ianhussey.github.io/sced/articles/analytic-choices.md)
for the effect of autocorrelation on intervals.

## Examples

``` r
sensitivity <- sced_sensitivity(simulated_data)
sensitivity$results
#> # A tibble: 24 × 5
#>    Participant autocorrelation hedges_g hedges_g_ci_lwr hedges_g_ci_upr
#>          <dbl>           <dbl>    <dbl>           <dbl>           <dbl>
#>  1           1             0      1.04           0.248             1.86
#>  2           1             0.2    1.01           0.0855            1.96
#>  3           1             0.4    0.859         -0.199             1.95
#>  4           1             0.6    0.592         -0.577             1.78
#>  5           2             0      1.89           1.02              2.85
#>  6           2             0.2    1.81           0.825             2.87
#>  7           2             0.4    1.63           0.526             2.80
#>  8           2             0.6    1.38           0.177             2.63
#>  9           3             0      1.71           0.897             2.60
#> 10           3             0.2    1.52           0.606             2.49
#> # ℹ 14 more rows
```

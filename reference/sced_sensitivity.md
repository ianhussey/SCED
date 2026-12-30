# Check how each participant's results depend on autocorrelation

Recalculates each participant's *p* value and Hedges' g under a range of
assumed autocorrelations, and finds how strong autocorrelation would
have to be for the difference between phases to no longer be
significant.

## Usage

``` r
sced_sensitivity(
  data,
  autocorrelation = c(0, 0.2, 0.4, 0.6),
  invert_effect_sizes = FALSE,
  alpha = 0.05
)
```

## Arguments

- data:

  A data frame with one row per participant per timepoint, and the
  columns `Participant`, `Timepoint` (numeric), `Score` (numeric; your
  dependent variable), and `Condition` (must contain only "A" and "B",
  also if there are several phases of each). Other columns are ignored.
  Rows with missing values in these columns are removed. See
  [simulated_data](https://ianhussey.github.io/sced/reference/simulated_data.md)
  for an example.

- autocorrelation:

  Numeric vector of autocorrelations to assume, each between -1 and 1.

- invert_effect_sizes:

  If `TRUE`, positive effects mean that scores are lower in phase B.

- alpha:

  Two-sided significance level used for the tipping points.

## Value

A list with the following elements.

- results:

  A tibble with one row per participant per assumed autocorrelation, and
  the columns `Participant`, `autocorrelation`, `p`, `hedges_g`, and its
  95% confidence interval `hedges_g_ci_lwr` and `hedges_g_ci_upr`.
  Values are `NA` if scores do not vary within phases.

- tipping_points:

  A tibble with one row per participant. `tipping_point` is the lowest
  autocorrelation from 0 to .95, in steps of .01, at which the
  difference is not significant. It is 0 if the difference is not
  significant even without autocorrelation, and `Inf` if it is
  significant at all of these values.

## Details

[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
assumes that measurements are independent. If they are positively
autocorrelated, its *p* values are too small. One participant's
autocorrelation can rarely be estimated well enough to correct for it,
so this function shows the results for several values instead. Compare
the tipping points with
[`sced_autocorrelation()`](https://ianhussey.github.io/sced/reference/sced_autocorrelation.md),
and with what is plausible for your measure and the time between
measurements.

The phases are compared by generalized least squares, for a first order
autoregressive process with the assumed autocorrelation. The *p* values
and intervals are exact if scores are normally distributed and the
assumed value is correct. At an autocorrelation of 0, the intervals are
those of
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md),
and the *p* values are those of a t test, so they differ somewhat from
its permutation *p* values. Measurements are treated as evenly spaced,
and trends are not modelled.

For a model that estimates autocorrelation along with trends and the
variation between participants, see
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md).

## See also

[`vignette("analytic-choices")`](https://ianhussey.github.io/sced/articles/analytic-choices.md)
for the effect of autocorrelation on false positives.

## Examples

``` r
sensitivity <- sced_sensitivity(simulated_data)
sensitivity$tipping_points
#> # A tibble: 6 × 2
#>   Participant tipping_point
#>         <dbl>         <dbl>
#> 1           1          0.27
#> 2           2          0.71
#> 3           3          0.46
#> 4           4          0.37
#> 5           5          0.52
#> 6           6          0.74
sensitivity$results
#> # A tibble: 24 × 6
#>    Participant autocorrelation        p hedges_g hedges_g_ci_lwr hedges_g_ci_upr
#>          <dbl>           <dbl>    <dbl>    <dbl>           <dbl>           <dbl>
#>  1           1             0    1.04e-2    1.04           0.248             1.86
#>  2           1             0.2  3.25e-2    1.01           0.0855            1.96
#>  3           1             0.4  1.10e-1    0.859         -0.199             1.95
#>  4           1             0.6  3.17e-1    0.592         -0.577             1.78
#>  5           2             0    2.59e-5    1.89           1.02              2.85
#>  6           2             0.2  3.66e-4    1.81           0.825             2.87
#>  7           2             0.4  4.06e-3    1.63           0.526             2.80
#>  8           2             0.6  2.48e-2    1.38           0.177             2.63
#>  9           3             0    4.59e-5    1.71           0.897             2.60
#> 10           3             0.2  1.24e-3    1.52           0.606             2.49
#> # ℹ 14 more rows
```

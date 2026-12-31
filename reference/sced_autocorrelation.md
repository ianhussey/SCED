# Estimate autocorrelation, pooled across participants

Estimates the correlation between the errors of adjacent measurements
(lag 1), assuming that it is the same for all participants.

## Usage

``` r
sced_autocorrelation(data)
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

## Value

A tibble with one row and the following columns.

- participants:

  Number of participants that contributed to the estimate. Those whose
  scores do not vary within phases, or who have fewer than three
  timepoints in every phase, cannot contribute.

- autocorrelation:

  The estimate, which is limited to the range from -.95 to .95.

- autocorrelation_ci_lwr, autocorrelation_ci_upr:

  95% confidence interval, from a jackknife over participants. `NA` if
  there are fewer than three participants.

## Details

An estimate from one participant is very imprecise with the number of
timepoints that is typical of Single Case Experimental Designs. This
function therefore combines participants.
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
returns the estimate for each participant.

The autocorrelation is calculated from the deviations of scores from
their phase's mean, so an effect of the intervention does not count as
autocorrelation. Such deviations underestimate autocorrelation in short
phases, and the estimate is corrected for this. A trend within a phase
does count as autocorrelation. Measurements are treated as evenly
spaced.

## See also

[`sced_sensitivity()`](https://ianhussey.github.io/sced/reference/sced_sensitivity.md)
for how results depend on autocorrelation.

## Examples

``` r
sced_autocorrelation(simulated_data)
#> # A tibble: 1 × 4
#>   participants autocorrelation autocorrelation_ci_lwr autocorrelation_ci_upr
#>          <int>           <dbl>                  <dbl>                  <dbl>
#> 1            6          0.0196                 -0.174                  0.213
```

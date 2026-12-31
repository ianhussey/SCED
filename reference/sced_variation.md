# Confidence intervals for how much participants vary

[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
estimates how much participants differ in their baseline level and in
their change, how much scores vary within a participant, and their
autocorrelation. With few participants these estimates are very
imprecise, and an estimate near zero does not show that participants
responded alike. This function adds 95% confidence intervals.

## Usage

``` r
sced_variation(model)
```

## Arguments

- model:

  A result of
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md).

## Value

A data frame with one row per estimate: `sd_baseline` and `sd_change`,
the standard deviations between participants of the baseline level and
of the change, `sd_error`, the standard deviation of the errors, and, if
the model has it, `autocorrelation`. The columns are `estimate`,
`ci_lwr`, and `ci_upr`.

## Details

The intervals are those values that a likelihood ratio test would not
reject (profile likelihood), based on the restricted likelihood of the
model. Standard deviations cannot be negative, so their intervals can
start at zero. The intervals are approximate. This takes a few seconds.

## Examples

``` r
# \donttest{
multilevel <- sced_multilevel(simulated_data, time = "calendar")
sced_variation(multilevel)
#>         parameter    estimate     ci_lwr    ci_upr
#> 1     sd_baseline 0.009286223  0.0000000 0.3470521
#> 2       sd_change 0.165478411  0.0000000 0.7196695
#> 3        sd_error 1.000733280  0.8937311 1.1324319
#> 4 autocorrelation 0.063037779 -0.1099516 0.2366115
# }
```

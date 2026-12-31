# Check the assumptions of the multilevel model

Plots the residuals of a
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
model, i.e., the differences between the scores and what the model
expects for that participant and timepoint. Reporting guidelines ask
authors to check whether the data are consistent with the model
(Kratochwill et al., 2026).

## Usage

``` r
sced_plot_residuals(model)
```

## Arguments

- model:

  A result of
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md).

## Value

A ggplot object, which can be modified with ggplot2's functions.

## How to read the plot

Residuals are in standard deviations, after taking out the estimated
autocorrelation. Blue lines are means or, in the last panel, where
points would be if residuals were normally distributed.

- Time since the start of phase B:

  The blue line should stay close to zero. If it falls below zero just
  after the start and then rises above it (or the reverse), the effect
  may have built up gradually. With `time = "calendar"` or `"linear"`,
  much of this pattern can be absorbed by time, so a flat line does not
  rule it out.

- Expected score:

  Points should be spread equally from left to right. If they fan out,
  e.g., because the scores are counts, scores vary more where they are
  higher.

- Normal distribution:

  Points should be close to the line. Points far above or below zero are
  unusual scores, which are worth checking for errors.

Small samples often look irregular by chance, so look for clear patterns
only. Do not use this plot to choose the model with the best result:
report the model that you planned, and describe any problems and other
models next to it.

## References

Kratochwill, T. R., Ferron, J. M., & Levin, J. R. (2026). *Journal of
School Psychology, 115*, 101528.
[doi:10.1016/j.jsp.2025.101528](https://doi.org/10.1016/j.jsp.2025.101528)

## Examples

``` r
multilevel <- sced_multilevel(simulated_data, time = "calendar")
sced_plot_residuals(multilevel)
```

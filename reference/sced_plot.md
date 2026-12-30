# Plot each participant's data

Each panel is a participant. Participants are ordered by the timepoint
at which phase B starts. Points and solid lines are scores, dashed lines
are the median of each phase, straight solid lines are the linear trend
within each phase, and vertical dotted lines mark the change of phase.

## Usage

``` r
sced_plot(data, show_MAD_interval = FALSE)
```

## Arguments

- data:

  A data frame with one row per participant per timepoint, and the
  columns `Participant`, `Timepoint` (numeric), `Score` (numeric; your
  dependent variable), and `Condition` (must contain only "A" and "B").
  Other columns are ignored. Rows with missing values in these columns
  are removed. See
  [simulated_data](https://ianhussey.github.io/sced/reference/simulated_data.md)
  for an example.

- show_MAD_interval:

  If `TRUE`, shade the interval of one median absolute deviation either
  side of each phase's median.

## Value

A ggplot object, which can be modified with ggplot2's functions.

## Examples

``` r
sced_plot(data = simulated_data)


sced_plot(data = simulated_data, show_MAD_interval = TRUE) +
  ggplot2::ylab("Symptom severity")
```

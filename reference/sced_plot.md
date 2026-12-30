# Plot each participant's data

Each panel is a participant, labelled on the right. Participants are
ordered by the timepoint at which phase B first starts. Points and solid
lines are scores, dashed lines are the median of each phase, straight
solid lines are the linear trend within each phase, and vertical dotted
lines mark the changes of phase. If any participant has more than two
phases, as in an ABAB design, each phase is labelled with its condition.

## Usage

``` r
sced_plot(data, show_MAD_interval = FALSE, stepped_phase_change = FALSE)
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

- show_MAD_interval:

  If `TRUE`, shade the interval of one median absolute deviation either
  side of each phase's median.

- stepped_phase_change:

  If `TRUE`, join the vertical lines of neighbouring panels, so that one
  stepped line runs down the plot. This is a common way to show the
  staggered starts of a multiple baseline design. It changes only the
  plot: no analysis in this package makes use of the staggered start. If
  you add your own facets to the plot, the panels are no longer joined.

## Value

A ggplot object, which can be modified with ggplot2's functions.

## See also

[`sced_plot_brinley()`](https://ianhussey.github.io/sced/reference/sced_plot_brinley.md)
to compare all participants' changes in one plot.

## Examples

``` r
sced_plot(data = simulated_data)


sced_plot(data = simulated_data, show_MAD_interval = TRUE) +
  ggplot2::ylab("Symptom severity")


# one line through all panels, for multiple baseline designs
sced_plot(data = simulated_data, stepped_phase_change = TRUE)
```

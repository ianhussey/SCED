# Describe the design as it was carried out

Counts the scores in each participant's phases, and lists when each
participant started the intervention. Reporting guidelines ask for the
sequence that each participant completed, and for the number of
measurements in each phase.

## Usage

``` r
sced_design(data)
```

## Arguments

- data:

  A data frame with the columns `Participant`, `Timepoint`, `Score`, and
  `Condition`, as in
  [simulated_data](https://ianhussey.github.io/sced/reference/simulated_data.md).
  Rows with a missing `Score` count as timepoints without a score.

## Value

A list with the following elements.

- phases:

  Data frame with one row per phase of each participant: `Phase` (e.g.,
  A1), its `first` and `last` timepoint with a score, the number of
  `scores`, and the number of timepoints `without_score`. The latter are
  whole numbers of `Timepoint` that have no score between the start of
  the phase and the start of the next phase. If you numbered timepoints
  in another way, e.g., by day, they are not necessarily missing. `NA`
  if timepoints are not whole numbers, and for a follow-up (`"FU"`). The
  time between phase B and a follow-up does not count.

- starts:

  Data frame with one row per participant, in the order of their starts:
  the timepoint at which phase B first `start`s, the number of
  `baseline_scores` before it, and the `lag` in timepoints since the
  previous different start.

- summary:

  Data frame with one row: the number of `participants` and `scores`,
  the number of `different_starts`, the fewest scores in any first
  baseline (`shortest_baseline`) and in any later phase
  (`shortest_later_phase`), `without_score`, in total, and the number of
  `participants_with_followup`. `scores` includes the follow-up, and
  `shortest_later_phase` does not.

## What reviewers look for

The What Works Clearinghouse (2022) gives its highest rating to a
multiple baseline study only if at least three participants (or other
units) started the intervention at different times, with at least 6
scores in each first baseline and at least 5 in each later phase. Such
numbers are conventions, and Kratochwill et al. (2026) ask authors to
give their reasons for the length of each phase instead. `summary` has
the numbers to compare. The Clearinghouse has further criteria that
cannot be checked from these data, and this function does not rate the
study. Do not leave participants out because their phases are short
after you have seen the results. [Guidelines and best
practice](https://ianhussey.github.io/sced/articles/guidelines.html)
lists what else to report.

`Timepoint` counts measurements, so report the calendar time between
them, and between participants' starts, yourself.

## References

Kratochwill, T. R., Ferron, J. M., & Levin, J. R. (2026). *Journal of
School Psychology, 115*, 101528.
[doi:10.1016/j.jsp.2025.101528](https://doi.org/10.1016/j.jsp.2025.101528)

What Works Clearinghouse. (2022). *What Works Clearinghouse procedures
and standards handbook, version 5.0*. U.S. Department of Education,
Institute of Education Sciences.

## See also

[`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md)
to plot the design and the scores.

## Examples

``` r
design <- sced_design(simulated_data)
design$phases
#>    Participant Phase Condition first last scores without_score
#> 1            1    A1         A     1   10     10             0
#> 2            1    B1         B    11   30     20             0
#> 3            2    A1         A     1   10     10             0
#> 4            2    B1         B    11   30     20             0
#> 5            3    A1         A     1   15     15             0
#> 6            3    B1         B    16   30     15             0
#> 7            4    A1         A     1   15     15             0
#> 8            4    B1         B    16   30     15             0
#> 9            5    A1         A     1   20     20             0
#> 10           5    B1         B    21   30     10             0
#> 11           6    A1         A     1   20     20             0
#> 12           6    B1         B    21   30     10             0
design$starts
#>   Participant start baseline_scores lag
#> 1           1    11              10  NA
#> 2           2    11              10  NA
#> 3           3    16              15   5
#> 4           4    16              15   5
#> 5           5    21              20   5
#> 6           6    21              20   5
design$summary
#>   participants scores different_starts shortest_baseline shortest_later_phase
#> 1            6    180                3                10                   10
#>   without_score participants_with_followup
#> 1             0                          0
```

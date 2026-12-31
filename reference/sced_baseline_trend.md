# Check each participant's baseline for a trend

If scores were already improving before the intervention started, a
difference between the phases is hard to interpret. This checks each
participant's first phase A with the method of the What Works
Clearinghouse (2022).

## Usage

``` r
sced_baseline_trend(data)
```

## Arguments

- data:

  A data frame with the columns `Participant`, `Timepoint`, `Score`, and
  `Condition`, as in
  [simulated_data](https://ianhussey.github.io/sced/reference/simulated_data.md).

## Value

A data frame with one row per participant: the number of `scores` in
their first phase A, the `nap`, and the `trend`, which is
`"increasing"`, `"decreasing"`, or `"none"`. The last two are `NA` if
there are fewer than four scores, as nothing can then be compared. The
exception is three identical scores, which the Clearinghouse accepts as
having no trend.

## Details

The last three scores of the first phase A are compared with all the
earlier ones. `nap` is the nonoverlap of all pairs (Parker & Vannest,
2009): the proportion of these pairs in which the later score is higher,
with ties counting as half. There is a trend if it is above .85
(`"increasing"`) or below .15 (`"decreasing"`). The Clearinghouse looks
only for a trend in the direction of improvement, so ignore those in the
other direction.

**The Clearinghouse does not leave out participants because of this.**
If any baseline in a multiple baseline study has a trend towards
improvement, the study cannot get the highest rating, unless enough
other participants remain that meet all of its criteria.
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
therefore keeps everyone unless you ask for something else.

## How good is this check?

**It is a rough guide.** In simulations of baselines without any trend,
it wrongly found one in the direction of improvement in 27% of baselines
with 4 scores, 10% of those with 6, and 6% of those with 10. When scores
improved by 1 standard deviation over 10 timepoints, it found that in
only 17% of baselines with 10 scores. Autocorrelation makes false alarms
more common. No other check was much better: baselines this short
contain little information about trends. So no flag does not mean that
there was no trend, and a flag does not mean that there was one. See
[`vignette("analytic-choices")`](https://ianhussey.github.io/sced/articles/analytic-choices.md).

## Leaving participants out

If you want to leave out participants with a baseline trend, use the
argument `exclude_baseline_trend` of
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md).
**Decide this before you see the data, and preregister it.** Choosing
after you have seen the results makes false positives more likely.
Report the results with everyone too.

## References

Parker, R. I., & Vannest, K. (2009). An improved effect size for
single-case research: Nonoverlap of all pairs. *Behavior Therapy,
40*(4), 357-367.
[doi:10.1016/j.beth.2008.10.006](https://doi.org/10.1016/j.beth.2008.10.006)

What Works Clearinghouse. (2022). *What Works Clearinghouse procedures
and standards handbook, version 5.0*. U.S. Department of Education,
Institute of Education Sciences.

## See also

[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
for the slope of each baseline, and
[`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md)
to look at it.

## Examples

``` r
sced_baseline_trend(simulated_data)
#>   Participant scores       nap trend
#> 1           1     10 0.2857143  none
#> 2           2     10 0.5714286  none
#> 3           3     15 0.8055556  none
#> 4           4     15 0.5833333  none
#> 5           5     20 0.5490196  none
#> 6           6     20 0.6862745  none
```

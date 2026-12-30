# Bootstrapped Ruscio's A for one participant

Calculates Ruscio's (2008) A, its bootstrapped standard error, and a
bias corrected and accelerated (BCa) bootstrapped confidence interval.
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
uses this only if `interval = "bootstrap"`. Its default interval is more
accurate when phases are short; see the article [Intervals for effect
sizes](https://ianhussey.github.io/sced/articles/effect-size-intervals.html).
The code is adapted from John Ruscio's implementation in the RProbSup
package.

## Usage

``` r
ruscios_A_boot(
  data,
  variable = "Score",
  group = "Condition",
  value1 = "B",
  value2 = "A",
  B = 1999,
  Conf.Level = 0.95,
  seed = 1
)
```

## Arguments

- data:

  A data frame containing one participant's data.

- variable:

  Name of the column containing the scores.

- group:

  Name of the column containing the condition.

- value1:

  Value of `group` that is expected to have higher scores. Usually "B",
  after the intervention.

- value2:

  Value of `group` that is expected to have lower scores. Usually "A",
  before the intervention.

- B:

  Number of bootstrapped resamples.

- Conf.Level:

  Confidence level of the interval.

- seed:

  Seed for the bootstrap, so that results are reproducible. Your
  session's random number generator is left as it was.

## Value

A tibble with one row and the columns `ruscios_A`, `ruscios_A_se`,
`ruscios_A_ci_lwr`, and `ruscios_A_ci_upr`.

## Details

The estimate is the probability that a randomly chosen score from
`value1` is larger than a randomly chosen score from `value2`, with ties
counted as half. The default is therefore P(B \> A).

Given the same group order, seed, and number of resamples, results match
[`RProbSup::A()`](https://rdrr.io/pkg/RProbSup/man/A.html). The
exception is where
[`RProbSup::A()`](https://rdrr.io/pkg/RProbSup/man/A.html) (version 3.0)
fails to set the upper interval limit and returns pi. The BCa interval
is not symmetric with respect to group order when resampled values tie
with the observed estimate, so swapping `value1` and `value2` does not
necessarily give exactly 1 minus the original interval.

When the phases do not overlap at all, every resample also has an A of
exactly 0 or 1, so the standard error is 0 and the interval has no
width. This reflects a limitation of the bootstrap and not certainty
about the effect. More generally, the interval is too narrow for values
of A near 0 or 1 when phases are short.

## References

Ruscio, J. (2008). A probability-based measure of effect size:
Robustness to base rates and other factors. *Psychological Methods,
13*(1), 19-30.
[doi:10.1037/1082-989X.13.1.19](https://doi.org/10.1037/1082-989X.13.1.19)

Ruscio, J., & Mullen, T. (2012). Confidence intervals for the
probability of superiority effect size measure and the area under a
receiver operating characteristic curve. *Multivariate Behavioral
Research, 47*(2), 201-223.
[doi:10.1080/00273171.2012.658329](https://doi.org/10.1080/00273171.2012.658329)

## See also

[`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md)
to combine participants, and the article [Pooling Ruscio's
A](https://ianhussey.github.io/sced/articles/pooling-ruscios-a.html) for
how Ruscio's A is combined.

## Examples

``` r
ruscios_A_boot(data = subset(simulated_data, Participant == 1))
#> # A tibble: 1 × 4
#>   ruscios_A ruscios_A_se ruscios_A_ci_lwr ruscios_A_ci_upr
#>       <dbl>        <dbl>            <dbl>            <dbl>
#> 1       0.8        0.103             0.47            0.945
```

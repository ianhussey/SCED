# Fit one multilevel model to all participants' data

Models everyone's scores at once, instead of analysing each participant
and then meta-analysing their effect sizes. Each participant has their
own baseline level and their own change between phases, and both are
assumed to vary around a mean across participants. The change is in the
units of `Score`.

## Usage

``` r
sced_multilevel(
  data,
  time = c("none", "linear", "calendar"),
  autocorrelation = TRUE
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

- time:

  `"none"` models only the change between phases. `"linear"` adds a
  straight trend over `Timepoint`, shared by all participants.
  `"calendar"` adds a separate shared level for every timepoint, so that
  the effect is estimated by comparing participants who have started the
  intervention with those who have not. `"calendar"` needs a concurrent
  multiple baseline design, i.e., participants measured at the same
  timepoints who start the intervention at different ones. If you leave
  `time` out, `"none"` is used, with a warning. Set `time = "none"`
  yourself if that is what you want.

- autocorrelation:

  If `TRUE`, errors of adjacent timepoints are correlated (first order
  autoregressive). Requires whole number timepoints. Gaps between
  timepoints are taken into account.

## Value

A list with the following elements.

- effect:

  Data frame with the mean change from phase A to phase B, in the units
  of `Score`, its standard error, degrees of freedom, *p* value, 95%
  confidence interval (`ci_lwr`, `ci_upr`), and 95% prediction interval
  (`pi_lwr`, `pi_upr`). See the section on the prediction interval.

- participants:

  Data frame with each participant's change, both as estimated from
  their data alone (`difference`, the difference between phase means)
  and as estimated by the model (`multilevel`), which is pulled towards
  the mean across participants. If `time` is not `"none"`, only the
  second is adjusted for time.

- variation:

  Data frame with the standard deviation between participants of the
  baseline level and of the change, the standard deviation of the
  errors, and the autocorrelation.

- code:

  The code of the model, as text.

- model_fit:

  The fitted model, which can be passed to nlme's functions.

## Details

The model is fitted by restricted maximum likelihood with
[`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html). The equivalent
code is returned as `code`, so that you can extend the model yourself.
The standard error, degrees of freedom, *p* value, and interval use the
method of Kenward and Roger (1997), which is made for small samples.
They differ from those of `summary(model_fit)`, whose degrees of freedom
are based mostly on the number of measurements, and whose *p* values are
too small when there are few participants.

**To make use of the staggered starts of a multiple baseline design,
include time in the model.** Without it, anything that changes
everyone's scores over time, such as natural recovery, is counted as
part of the effect. The article [From SCED to multilevel
modeling](https://ianhussey.github.io/sced/articles/multilevel-models.html)
introduces these models, and shows how often each gives false positives.

As with the rest of the package, a difference between phases in a single
baseline A-B design does not show that the intervention caused it. See
[`vignette("uses-and-misuses")`](https://ianhussey.github.io/sced/articles/uses-and-misuses.md).

## More than two phases

In designs such as ABAB, the model estimates one change for each
participant: the difference between condition A and condition B. It
assumes that this is the same each time that the intervention is
introduced, and that scores return to the baseline level each time that
it is withdrawn. Check this with
[`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md)
and
[`sced_changes()`](https://ianhussey.github.io/sced/reference/sced_changes.md).
Withdrawing the intervention makes it easier to tell its effect from
that of time, also if all participants change phase at the same
timepoints, but the intervention is still introduced later than the
baseline, so include time in the model here too.

## The prediction interval

The confidence interval is about the mean change. The prediction
interval is about individuals: it is where the true change of a new
participant, from the same population as these, would be expected to be.
If it includes zero, some people may change in the opposite direction to
the mean. It uses the estimated standard deviation of the change between
participants, and a *t* distribution with one degree of freedom fewer
than the number of participants.

With few participants, this standard deviation is estimated poorly, so
treat the interval as a rough guide. It is sometimes estimated as almost
zero, and the interval is then too narrow.

## References

Kenward, M. G., & Roger, J. H. (1997). Small sample inference for fixed
effects from restricted maximum likelihood. *Biometrics, 53*(3),
983-997. [doi:10.2307/2533558](https://doi.org/10.2307/2533558)

## See also

[`sced_randomization_test()`](https://ianhussey.github.io/sced/reference/sced_randomization_test.md)
for a test that needs no model of time, if starts were randomly
assigned, and
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
and
[`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md)
for the two step analysis.

## Examples

``` r
multilevel <- sced_multilevel(simulated_data, time = "calendar")
multilevel$effect
#>   k estimate        se       df            p    ci_lwr   ci_upr    pi_lwr
#> 1 6  1.25934 0.3306354 37.32125 0.0005050523 0.5896038 1.929077 0.3089099
#>    pi_upr
#> 1 2.20977
multilevel$participants
#>   Participant difference multilevel
#> 1           1     1.1390   1.196385
#> 2           2     2.0195   1.300582
#> 3           3     1.6840   1.179299
#> 4           4     1.2540   1.217890
#> 5           5     2.6060   1.402292
#> 6           6     1.9395   1.259593
cat(multilevel$code)
#> nlme::lme(Score ~ Condition + factor(Timepoint),
#>           random = list(Participant = nlme::pdDiag(~ Condition)),
#>           correlation = nlme::corAR1(form = ~ Timepoint | Participant),
#>           data = data,
#>           control = nlme::lmeControl(opt = "optim", maxIter = 200, msMaxIter = 500))
```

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
  autocorrelation = TRUE,
  improvement = NULL,
  effect = c("immediate", "gradual"),
  exclude_baseline_trend = c("none", "increasing", "decreasing")
)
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

- improvement:

  Whether `"higher"` or `"lower"` scores are an improvement. With
  `"lower"`, positive changes in `effect` and `participants` mean that
  scores were lower in phase B, so positive changes are always
  improvements. With `"higher"` or `NULL`, they mean that scores were
  higher in phase B. This does not affect the means in `participants`,
  `code`, and `model_fit`, which always use the scores as they are.

- effect:

  `"immediate"` assumes that scores change at once when phase B starts,
  and stay changed by the same amount. `"gradual"` lets the change grow
  in a straight line during phase B, and estimates its mean over
  phase B. See the section on effects that build up gradually.

- exclude_baseline_trend:

  Which participants to leave out because of a trend in their first
  phase A. `"none"` keeps everyone. `"increasing"` leaves out those
  whose scores were already increasing: use this if higher scores are an
  improvement. `"decreasing"` leaves out those whose scores were already
  decreasing: use this if lower scores are. See the section on baseline
  trends.

## Value

A list with the following elements.

- effect:

  Data frame with the mean change from phase A to phase B, in the units
  of `Score`, its standard error, degrees of freedom, *p* value, 95%
  confidence interval (`ci_lwr`, `ci_upr`), and 95% prediction interval
  (`pi_lwr`, `pi_upr`). See the section on the prediction interval.

- slope:

  With `effect = "gradual"`, a data frame with how much the change grows
  per timepoint in phase B, its standard error, degrees of freedom, and
  95% confidence interval. Otherwise `NULL`.

- standardized:

  Data frame with the standardized mean change, its 95% confidence
  interval (`ci_lwr`, `ci_upr`), and its 95% prediction interval
  (`pi_lwr`, `pi_upr`), with one row per `denominator`: `"total"` and
  `"within"`. `sd` is the standard deviation that the change was divided
  by, in the units of `Score`, and `sd_df` its approximate degrees of
  freedom. See the section on the standardized change.

- participants:

  Data frame with each participant's means and change, in the units of
  `Score`. `mean_A` and `mean_B` are the means of their scores in each
  condition. `adjusted_mean_B` is `mean_A` plus their adjusted change,
  i.e., the mean of phase B after taking out the change over time that
  is shared by all participants. `difference` is `mean_B` minus
  `mean_A`, which is not adjusted for time. `adjusted` is their own
  change with its 95% confidence interval (`adjusted_ci_lwr`,
  `adjusted_ci_upr`), adjusted for time as set by `time`, and for
  autocorrelation. It is `NA` if the design cannot separate it from
  time. `standardized` is the same change divided by the standard
  deviation of the errors, with its 95% confidence interval
  (`standardized_ci_lwr`, `standardized_ci_upr`). `multilevel` is the
  model's estimate, which is pulled towards the mean across
  participants. See the section on each participant's change.

- variation:

  Data frame with the standard deviation between participants of the
  baseline level and of the change, the standard deviation of the
  errors, and the autocorrelation.
  [`sced_variation()`](https://ianhussey.github.io/sced/reference/sced_variation.md)
  gives their confidence intervals.

- code:

  The code of the model, as text.

- model_fit:

  The fitted model, which can be passed to nlme's functions.

- improvement:

  The value of `improvement`, for your records and for the plots, or
  `NA` if it was not set.

- baseline_trend:

  The result of
  [`sced_baseline_trend()`](https://ianhussey.github.io/sced/reference/sced_baseline_trend.md)
  for all participants, with the column `excluded` for whether they were
  left out. All other elements are about the participants who were not.

- report:

  Text for your article, as a character vector with the elements
  `method` and `results`. **Edit it before you use it**: replace
  "points" with the units of your scores, and complete the part in
  square brackets. Report the design
  ([`sced_design()`](https://ianhussey.github.io/sced/reference/sced_design.md))
  and the checks of the model
  ([`sced_plot_residuals()`](https://ianhussey.github.io/sced/reference/sced_plot_residuals.md))
  as well.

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

[Guidelines and best
practice](https://ianhussey.github.io/sced/articles/guidelines.html)
shows which parts of reporting guidelines the results cover, and where
the package departs from common practice.

## Effects that build up gradually

By default, the model assumes that the intervention changes scores at
once, and by the same amount from then on. **If the effect builds up
gradually and time is in the model, the change is then underestimated,
often badly**, because much of the improvement is mistaken for the
change over time. Leaving time out is not a solution, as natural
recovery is then counted as part of the effect.

`effect = "gradual"` lets the change grow (or shrink) in a straight line
during phase B. All estimates are then of the mean change over phase B,
and `slope` is how much the change grows per timepoint. The mean change
is averaged over each participant's own phase B, and then across
participants. The estimate is less precise, so if you have good reasons
to expect an immediate effect, use the default. **Choose before you look
at the results**, from what is known about the intervention. Don't fit
both and report the one with the better result: if you fitted both,
report both, and say which one you had planned. If phase B is longer for
some participants, or the effect levels off, the straight line is an
approximation. See [From SCED to multilevel
modeling](https://ianhussey.github.io/sced/articles/multilevel-models.html#effects-that-build-up)
for simulations.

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

## Follow-up

Scores with the condition `"FU"` are not part of the model, so they do
not change its results. Use
[`sced_followup()`](https://ianhussey.github.io/sced/reference/sced_followup.md)
for them.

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

## The standardized change

`standardized` divides the mean change by a standard deviation (SD) that
the same model estimates, so that it no longer depends on the units of
`Score`. There are two versions, and they answer different questions:

- `"total"` divides by the SD of single scores from different people in
  phase A, i.e., the variation between participants and the error
  combined. **This is the counterpart of Cohen's d in a study that
  compares groups.** It is the design-comparable effect size of
  Pustejovsky, Hedges, and Shadish (2014). Among the versions of Cohen's
  d for repeated measures, it is closest to d_rm: the estimate is close
  to both d_rm and d_av, and the interval makes use of the fact that
  each participant is compared with themselves. It is not comparable
  with d_z.

- `"within"` divides by the SD of the errors only, i.e., how much one
  participant's scores vary within a phase. This is the counterpart of
  the Hedges' g that
  [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
  reports for each participant, and is **not** comparable with Cohen's d
  from group studies. It is at least as large as `"total"`, and often
  much larger.

Always report which one you used. Both have Hedges' correction for small
samples. Their intervals combine those of the change and of the SD
(Donner & Zou, 2012), so they include zero exactly when the interval of
the change does. The prediction interval is calculated in the same way
from that of the change. It is where the true change of a new
participant, divided by the same SD, would be expected to be, and is as
rough with few participants. The article [Standardized effects from the
multilevel
model](https://ianhussey.github.io/sced/articles/standardized-effects.html)
explains the choice and reports simulations.

## Each participant's change

There are two estimates of each participant's change, besides the raw
difference between their phase means.

`adjusted` is their own change, with an interval. It comes from the same
kind of model, but each participant's level and change are estimated
separately, instead of being pulled towards the mean. The change over
time, the variability of the errors, and the autocorrelation are still
assumed to be the same for everyone. Use this one to describe a
participant. It is what
[`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md)
and
[`sced_plot_brinley()`](https://ianhussey.github.io/sced/reference/sced_plot_brinley.md)
draw. In simulations with 3 to 10 participants and 20 timepoints, the
intervals contained the true change in 94-97% of cases. They are too
narrow for participants whose scores are much more variable than the
others' (88-89%), and too wide for those whose scores are much less
variable.

`standardized` is `adjusted` divided by the SD of the errors, i.e., the
same SD as `"within"` in the section on the standardized change. It is
the model's counterpart of the Hedges' g of
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md),
but adjusted for time and autocorrelation. It is not comparable with
Cohen's d from group studies. The SD is shared by all participants, so
for someone whose scores are much more or less variable than the
others', the two can differ. In simulations, its intervals contained the
true value in 95-96% of cases if participants' scores were equally
variable. As with `adjusted`, they are too narrow for participants whose
scores are much more variable than the others' (83-87% with 6 to 10
participants).

`multilevel` is pulled towards the mean. It is closer to the truth on
average, but further from it for someone who differs from the others. In
simulations where one of 10 participants did not change, an interval
around this estimate wrongly excluded zero for that participant about
half of the time, so none is given.

Neither has a *p* value, on purpose. Do not count the participants whose
intervals exclude zero to judge whether there was a change overall. Use
`effect`, which is about all of them.

## Baseline trends

If someone's scores were already improving in phase A, their change is
hard to interpret. `baseline_trend` shows who this may apply to, by the
check of the What Works Clearinghouse (2022). By default everyone is
kept, as the Clearinghouse gives a study with such baselines a lower
rating, but does not remove participants. `exclude_baseline_trend`
leaves them out instead.

**Choose before you look at the data, and preregister the choice.** If
you leave participants out, report the results with everyone too. The
check is imprecise in short baselines, so it leaves out people without a
trend, and keeps people with one. See
[`sced_baseline_trend()`](https://ianhussey.github.io/sced/reference/sced_baseline_trend.md).
Including `time` in the model deals with changes that all participants
share, without leaving anyone out. In simulations, leaving participants
out did not make the results more accurate, and the estimates became
slightly too large. See
[`vignette("analytic-choices")`](https://ianhussey.github.io/sced/articles/analytic-choices.md).

## References

Donner, A., & Zou, G. Y. (2012). Closed-form confidence intervals for
functions of the normal mean and standard deviation. *Statistical
Methods in Medical Research, 21*(4), 347-359.
[doi:10.1177/0962280210383082](https://doi.org/10.1177/0962280210383082)

Kenward, M. G., & Roger, J. H. (1997). Small sample inference for fixed
effects from restricted maximum likelihood. *Biometrics, 53*(3),
983-997. [doi:10.2307/2533558](https://doi.org/10.2307/2533558)

Pustejovsky, J. E., Hedges, L. V., & Shadish, W. R. (2014).
Design-comparable effect sizes in multiple baseline designs: A general
modeling framework. *Journal of Educational and Behavioral Statistics,
39*(5), 368-393.
[doi:10.3102/1076998614547577](https://doi.org/10.3102/1076998614547577)

What Works Clearinghouse. (2022). *What Works Clearinghouse procedures
and standards handbook, version 5.0*. U.S. Department of Education,
Institute of Education Sciences.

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
multilevel$standardized
#>   denominator estimate    ci_lwr   ci_upr    pi_lwr   pi_upr       sd    sd_df
#> 1       total 1.251556 0.5846311 1.958486 0.3077859 2.236685 1.000776 138.9019
#> 2      within 1.251573 0.5846289 1.958722 0.3077937 2.236922 1.000733 138.1483
multilevel$participants
#>   Participant     mean_A   mean_B adjusted_mean_B difference  adjusted
#> 1           1  0.4060000 1.545000       0.9598581     1.1390 0.5538581
#> 2           2 -0.1620000 1.857500       1.2890310     2.0195 1.4510310
#> 3           3 -0.2100000 1.474000       1.0286081     1.6840 1.2386081
#> 4           4  0.3526667 1.606667       1.1746730     1.2540 0.8220063
#> 5           5  0.0710000 2.677000       2.1547241     2.6060 2.0837241
#> 6           6 -0.0105000 1.929000       1.4342127     1.9395 1.4447127
#>   adjusted_ci_lwr adjusted_ci_upr standardized standardized_ci_lwr
#> 1      -0.4618140        1.569530    0.5504422          -0.4626440
#> 2       0.4353589        2.466703    1.4420817           0.4333895
#> 3       0.2573655        2.219851    1.2309690           0.2565779
#> 4      -0.1592363        1.803249    0.8169366          -0.1592630
#> 5       1.0680520        3.099396    2.0708726           1.0574824
#> 6       0.4290406        2.460385    1.4358024           0.4271231
#>   standardized_ci_upr multilevel
#> 1            1.581959   1.196385
#> 2            2.498436   1.300582
#> 3            2.246350   1.179299
#> 4            1.820489   1.217890
#> 5            3.149946   1.402292
#> 6            2.491951   1.259593
cat(multilevel$report, sep = "\n\n")
#> All participants' scores were analysed with one multilevel model, fitted by restricted maximum likelihood with the R packages sced (version 0.24.2) and nlme (version 3.1.171). It estimated the mean change from phase A to phase B, and allowed participants to differ in their baseline level and in their change. It was adjusted for changes over time that were the same for all participants, with a separate level for each timepoint. The effect was assumed to start at once when phase B started, and to stay the same. Errors were allowed to be autocorrelated (first order autoregressive). Standard errors and degrees of freedom used the method of Kenward and Roger (1997). [Say whether you chose this model before you saw the results, and why. Report any other models that you fitted.]
#> 
#> By the criterion of the What Works Clearinghouse (2022), scores were already increasing in the first phase A of 0 of 6 participants, and decreasing in that of 0. Nobody was left out because of this. The mean change from phase A to phase B was 1.26 points, 95% CI [0.59, 1.93], t(37.3) = 3.81, p = .0005 (6 participants, 180 scores). Positive changes mean higher scores in phase B. The 95% prediction interval, for the change of a new participant, was [0.31, 2.21]. The standardized mean change was 1.25, 95% CI [0.58, 1.96], when divided by the total standard deviation (design-comparable d), and 1.25, 95% CI [0.58, 1.96], when divided by the standard deviation within participants. The standard deviation between participants was 0.01 for the baseline level and 0.17 for the change. The standard deviation of the errors was 1.00, and their autocorrelation was 0.06.
cat(multilevel$code)
#> nlme::lme(Score ~ Condition + factor(Timepoint),
#>           random = list(Participant = nlme::pdDiag(~ Condition)),
#>           correlation = nlme::corAR1(form = ~ Timepoint | Participant),
#>           data = data,
#>           control = nlme::lmeControl(opt = "optim", maxIter = 200, msMaxIter = 500))
```

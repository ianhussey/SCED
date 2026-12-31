# Estimate the change from baseline to follow-up

If participants were measured again some time after phase B, label these
scores `"FU"` in `Condition`. This function estimates how much the
average participant's scores at follow-up differed from their scores in
phase A, the baseline, i.e., whether they were still changed.

## Usage

``` r
sced_followup(
  data,
  time = c("none", "linear"),
  autocorrelation = TRUE,
  improvement = NULL,
  exclude_baseline_trend = c("none", "increasing", "decreasing")
)
```

## Arguments

- data:

  A data frame as for
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md),
  in which the `Condition` of scores from the follow-up is `"FU"`. They
  must come after all of a participant's other scores. Use the same
  units of `Timepoint` as in the other phases: e.g., if timepoints are
  weeks and phase B ended in week 20, a follow-up three months later is
  at timepoint 33.

- time:

  `"none"`, the default, does not adjust for changes over time.
  `"linear"` adjusts for a straight trend that is assumed to continue
  until the follow-up. See the section on changes over time.

- autocorrelation:

  If `TRUE`, errors of adjacent timepoints are correlated (first order
  autoregressive). Requires whole number timepoints. Gaps between
  timepoints are taken into account.

- improvement:

  Whether `"higher"` or `"lower"` scores are an improvement. With
  `"lower"`, a positive change means that scores were lower at
  follow-up, so positive changes are always improvements. With
  `"higher"` or `NULL`, it means that scores were higher at follow-up.
  This does not affect the means in `participants`, `code`, and
  `model_fit`.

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

  Data frame with the mean change from phase A to follow-up, with the
  same columns as the `effect` of
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md).

- participants:

  Data frame with one row per participant: the number of scores at
  follow-up (`n_FU`), and the means of their scores in phase A, in phase
  B, and at follow-up, which are not adjusted for time.

- code:

  The code of the model, as text.

- model_fit:

  The fitted model, which can be passed to nlme's functions.

- report:

  Text for your article, as a character vector with the elements
  `method` and `results`. Edit it before you use it.

## Details

One multilevel model is fitted to the scores of all phases. Each
participant has their own baseline level, and their own changes to phase
B and to follow-up. The method is otherwise that of
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md).
The change to phase B is in the model, but is not reported here: use
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
for it, which leaves out the follow-up so that it does not change the
main result. Participants without a follow-up are left out, with a
message.

## There is no agreed way to analyse a follow-up

Kratochwill et al. (2026) recommend that follow-up assessments and their
number of participants are reported, but do not say how to analyse them.
We know of no guideline for single case designs that does. This function
compares the follow-up with the baseline, in one model of all phases, as
Videler et al. (2018) did. Others also compare each phase with the one
before it (e.g., Shin et al., 2024). Say in your article how you
analysed the follow-up, and that you planned it, if you did. [Guidelines
and best
practice](https://ianhussey.github.io/sced/articles/guidelines.html) has
more on reporting.

## Changes over time

By default, **the change is not adjusted for time**, so natural
recovery, or anything else that happened since the baseline, is counted
as part of it. The staggered starts of a multiple baseline design do not
solve this as they do for the change to phase B, because everyone's
follow-up comes last. There are no participants who are still in phase A
or B at that time to compare with.

`time = "linear"` adjusts for a straight trend over `Timepoint`, shared
by all participants. **This assumes that the trend during the study
continued in a straight line until the follow-up**, which the data
cannot check. The longer the gap, the more the result depends on this,
and the less precise it is. Scores that level off, as in natural
recovery that is complete before the follow-up, are adjusted too much.
So are scores if the effect builds up gradually during phase B, because
part of the effect is then mistaken for the trend.

In simulations with 8 participants and a true change of 0.5 SD, without
a trend, both options estimated 0.50, but the intervals with `"linear"`
were twice as wide. If scores rose by 0.03 SD per timepoint until the
follow-up, `"none"` estimated 1.42 and `"linear"` 0.50. If the rise
stopped at the end of phase B, `"none"` estimated 1.00 and `"linear"`
0.09. If there was no trend but the effect built up over 8 timepoints,
`"none"` estimated 0.47 and `"linear"` -0.50.

Choose before you look at the results, and if you fitted both, report
both.

## What else to look out for

If participants without a follow-up did worse than the others, the
result is too optimistic. Report how many there were, and why.

A change from baseline to follow-up does not show that all of the effect
lasted. Compare `mean_B` and `mean_FU` in `participants`, and look at
[`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md).

A single score per participant at follow-up is enough for the model,
because it assumes that scores vary as much there as in the other
phases. Several scores give a more precise estimate.

## References

Kratochwill, T. R., Ferron, J. M., & Levin, J. R. (2026). *Journal of
School Psychology, 115*, 101528.
[doi:10.1016/j.jsp.2025.101528](https://doi.org/10.1016/j.jsp.2025.101528)

Shin, M., Hart, S. L., & Simmons, M. (2024). Meta-analysis of
single-case design research: Application of multilevel modeling. *School
Psychology, 39*(6), 625-635.
[doi:10.1037/spq0000637](https://doi.org/10.1037/spq0000637)

Videler, A. C., van Alphen, S. P. J., van Royen, R. J. J., van der
Feltz-Cornelis, C. M., Rossi, G., & Arntz, A. (2018). Schema therapy for
personality disorders in older adults: A multiple-baseline study. *Aging
& Mental Health, 22*(6), 738-747.
[doi:10.1080/13607863.2017.1318260](https://doi.org/10.1080/13607863.2017.1318260)

## See also

[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
for the main analysis of the change from phase A to phase B, which does
not use the follow-up, and
[`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md),
which draws it.

## Examples

``` r
# add three scores for each participant, 10 to 12 timepoints after the end of phase B
end <- max(simulated_data$Timepoint)
set.seed(1)
scores <- data.frame(Participant = rep(unique(simulated_data$Participant), each = 3),
                     Timepoint = end + 10:12,
                     Score = rnorm(18, mean = 1),
                     Condition = "FU")
with_followup <- rbind(as.data.frame(simulated_data)[names(scores)], scores)

followup <- sced_followup(with_followup)
followup$effect
#>   k estimate        se       df           p    ci_lwr  ci_upr    pi_lwr
#> 1 6 1.068103 0.2670456 7.070604 0.005086187 0.4379167 1.69829 0.3816405
#>     pi_upr
#> 1 1.754566
followup$participants
#>   Participant n_FU     mean_A   mean_B   mean_FU
#> 1           1    3  0.4060000 1.545000 0.5738536
#> 2           2    3 -0.1620000 1.857500 1.3681067
#> 3           3    3 -0.2100000 1.474000 1.6005117
#> 4           4    3  0.3526667 1.606667 1.5320787
#> 5           5    3  0.0710000 2.677000 0.4296635
#> 6           6    3 -0.0105000 1.929000 1.2942374
cat(followup$report, sep = "\n\n")
#> Scores at follow-up were compared with those in the baseline (phase A) in a further multilevel model of the scores of all phases. It allowed participants to differ in their baseline level, and in their changes to phase B and to follow-up, and errors to be autocorrelated (first order autoregressive). Standard errors and degrees of freedom used the method of Kenward and Roger (1997). The change was not adjusted for changes over time, so other changes since the baseline may contribute to it. Reporting guidelines recommend reporting a follow-up, but do not say how to analyse it (Kratochwill et al., 2026). [Say when the follow-up took place, and whether you planned this analysis in advance.]
#> 
#> 6 of 6 participants had a follow-up, with 18 scores in total. The mean change from phase A to follow-up was 1.07 points, 95% CI [0.44, 1.70], t(7.1) = 4.00, p = .0051. Positive changes mean higher scores at follow-up.

sced_plot(with_followup, time = "calendar")
```

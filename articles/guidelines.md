# Guidelines and best practice

This article compares sced with reporting guidelines and recent
recommendations for the analysis of Single Case Experimental Designs
(SCEDs). It says where the package follows them, where it departs from
them on purpose and why, and where something is missing.

**Using sced does not make a study compliant with a guideline.** Most of
what guidelines ask for concerns how the study was done, which no
package can know. The comparison is our own assessment. No author of a
guideline has checked it.

## Which guideline should I use?

There is no extension of PRISMA for reviews of SCEDs that we know of.
These cover single studies:

| Guideline | Use it for | What it is |
|----|----|----|
| [SCRIBE 2016](https://pmc.ncbi.nlm.nih.gov/articles/PMC4873717/) | Reports of SCEDs in the behavioural sciences | A consensus of experts, with a checklist of 26 items |
| [Kratochwill et al. (2026)](https://doi.org/10.1016/j.jsp.2025.101528) | The analysis section, in more detail than SCRIBE | The views of three experts, and not a consensus, as they say themselves. Builds on SCRIBE and the standards of the American Psychological Association |
| [CENT 2015](https://doi.org/10.1136/bmj.h1738) | Medical N-of-1 trials, in which a participant crosses over between treatments several times | An extension of CONSORT. **Not meant for other SCEDs**, as it says itself. See [below](#n-of-1-trials-in-medicine) |
| [SPENT 2019](https://doi.org/10.1136/bmj.m122) | Protocols of medical N-of-1 trials | An extension of SPIRIT |

The [What Works Clearinghouse (2022)](#references) is different: it
rates the quality of finished studies, and is not a reporting guideline.

For most users of sced, **SCRIBE is the checklist to complete**, and
Kratochwill et al. add what to say about the analysis.

## Where sced helps you to follow them

“Kratochwill” is Kratochwill et al. (2026), whose Appendix A is a
checklist for multilevel models.

| What to report | Asked for by | In sced |
|----|----|----|
| The sequence that each participant completed | SCRIBE item 19 | `sced_design()$phases` |
| Number of scores in each phase | Kratochwill | `sced_design()$phases` |
| Each participant’s results, including the raw data | SCRIBE item 20 | [`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md) draws every score. Share the data file too |
| How the data were analysed | SCRIBE item 18, Kratochwill | `sced_multilevel()$report`, which you edit |
| Whether the model was chosen in advance, and why | Kratochwill | `report` has a gap for you to complete |
| Software and its version | Kratochwill | `report` |
| Autocorrelation | Kratochwill | Estimated in the model, and stated in `report` |
| Whether the data fit the model’s assumptions | Kratochwill | [`sced_plot_residuals()`](https://ianhussey.github.io/sced/reference/sced_plot_residuals.md) |
| Mean change, unstandardized and standardized, with intervals, and what it was standardized by | Kratochwill | `effect`, `standardized`, and `report` |
| If the effect grows, the time that the estimate refers to, and the change in slope | Kratochwill | `effect = "gradual"` returns the mean change over phase B, and `slope` |
| Each participant’s change with an interval, and how it was estimated | Kratochwill | `participants` |
| Trends in the baseline | Kratochwill | `sced_multilevel()$baseline_trend`, and `report` |
| How much participants differ, with intervals | Kratochwill | `variation`, and [`sced_variation()`](https://ianhussey.github.io/sced/reference/sced_variation.md) for the intervals |
| Randomization, and how it was done | SCRIBE item 8, Kratochwill | [`sced_assign_starts()`](https://ianhussey.github.io/sced/reference/sced_assign_starts.md) returns a seed to report |
| Number of participants and power | Kratochwill | [`sced_power()`](https://ianhussey.github.io/sced/reference/sced_power.md) |
| Number of participants with a follow-up | Kratochwill | `sced_design()$summary`, [`sced_followup()`](https://ianhussey.github.io/sced/reference/sced_followup.md) |

The checklist also asks for the equation of the model. `report`
describes the model only in words. With its default options, and without
time, it is:

    score = (b0 + u0) + (b1 + u1) * B + e

`B` is 0 in phase A and 1 in phase B. `b0` is the mean baseline level
and `b1` the mean change. `u0` and `u1` are how far a participant is
from these means. They are normally distributed and not correlated with
one another. `e` is the error, which is normally distributed with first
order autocorrelation within each participant. `time = "linear"` adds
`b2 * timepoint`, and `time = "calendar"` adds a separate level for each
timepoint. `effect = "gradual"` adds a slope in phase B. In `code`, you
find the model as it was fitted.

### N-of-1 trials in medicine

“N-of-1” has two meanings, as CENT points out. In the behavioural
sciences, it can be any SCED. In medicine, it is a trial in which one
person alternates several times between a treatment and a comparison,
ideally in random order and blinded. CENT and SPENT are for the second
kind, alone or in a series. They call it an ABAB design too, but **their
A is the treatment and B the comparison. In sced, A is always the
baseline or comparison.**

sced can analyse a series of at least three such trials that compare two
conditions, but it was not made for them. This is how it relates to what
CENT and SPENT ask for beyond the table above:

| Topic | Item | In sced |
|----|----|----|
| Results of each period, with a figure | CENT 17a.1 | [`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md), and [`sced_changes()`](https://ianhussey.github.io/sced/reference/sced_changes.md) for each change of phase |
| Sequence completed, and periods analysed | CENT 13a.1, 16 | `sced_design()$phases` |
| Correlation between a person’s scores | CENT 12c, SPENT 20a | Modelled in [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md) |
| Period effects, i.e., changes that time alone would cause | CENT 12c, SPENT 20a | `time` in [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md), if they are the same for everyone |
| How much people differ in the effect | CENT 12b, SPENT 20a | `variation`, and the prediction interval |
| Numbers of participants, periods, and measurements in each period | SPENT 14 | [`sced_power()`](https://ianhussey.github.io/sced/reference/sced_power.md), with its `design` argument |
| Missing data | SPENT 20c | Scores that are missing are left out, and [`sced_design()`](https://ianhussey.github.io/sced/reference/sced_design.md) counts them. This assumes that they are not missing because of what they would have been |
| **Carryover** of an effect into the next period | CENT 12c, SPENT 20a | **Not supported.** The model assumes that scores return to the baseline level at once |
| Random order of the periods | CENT 8 | **Not supported.** [`sced_assign_starts()`](https://ianhussey.github.io/sced/reference/sced_assign_starts.md) randomizes when phase B starts, and [`sced_randomization_test()`](https://ianhussey.github.io/sced/reference/sced_randomization_test.md) is only for that |
| The effect for one person, in a trial on their own | CENT 17a.2 | **Only without an adjustment for time or autocorrelation**, with [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md) |

If carryover is possible, plan a washout between periods and leave its
scores out, or use a model that includes it.

## What you have to report yourself

sced cannot know these, so check that you have covered them:

- the setting, participants, how they were recruited, ethics approval,
  and funding
- the intervention, and whether it was delivered as planned
- how outcomes were measured, their reliability, and which outcome is
  the primary one
- blinding, and whether participants knew when phase B would start
- **why each phase was as long as it was**, and what decided when phases
  changed
- calendar time: the interval between measurements, any long gaps, and
  when each participant started
- changes to the plan after the study began, dropouts and their reasons,
  and adverse events
- all outcomes that you measured, including those without an effect.
  Selective reporting is a particular concern in SCEDs ([Tincani et al.,
  2026](https://doi.org/10.1007/s40614-026-00526-z))
- where to find the protocol or preregistration, the data, and the code.

## Where sced departs from common practice

These are deliberate choices.

### A-B designs are analysed, but not as evidence of an effect

The What Works Clearinghouse and most other standards want at least
three opportunities to demonstrate an effect. A single baseline A-B
design has one. sced analyses such data anyway.

**Why:** people collect these data, and describing them well is useful.
The package reports how much scores changed, and its documentation says
that this does not show why. It does not refuse to analyse a weak
design, but it does not let the analysis make up for one either. See
[`vignette("uses-and-misuses")`](https://ianhussey.github.io/sced/articles/uses-and-misuses.md),
and
[`vignette("estimating-efficacy")`](https://ianhussey.github.io/sced/articles/estimating-efficacy.md)
for how to add a control arm.

### Statistics come first, and visual analysis second

Visual analysis is traditionally the main way to judge a SCED. Recent
guidance keeps it in every analysis plan ([Wolfe & Ferron,
2026](https://doi.org/10.1007/s40614-026-00522-3)), with statistics as a
complement (Kratochwill et al., 2026). sced leads with the estimates of
a multilevel model, and uses plots to show the data and to check them.

**Why:** an estimate with an interval says how large a change was and
how uncertain it is, and others can reproduce it. If a guideline or
journal asks for level, trend, variability, overlap, or how soon scores
changed, report the metric for each and not a judgement by eye. The
worked example [lists
them](https://ianhussey.github.io/sced/articles/sced.html#read-the-plots).
[`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md)
draws every score, so that readers can see what the numbers describe,
and to find errors in the data and patterns that nobody planned for.
sced has no protocol for a formal visual analysis with several raters.

#### Much of visual analysis is quantitative analysis by hand

Visual and quantitative analysis are often presented as two different
kinds of evidence. This deserves more scrutiny than it gets, because
many forms of visual analysis are quantitative. What differs is whether
a person with a pencil or a computer does the calculation:

| Visual analysis | The quantity |
|----|----|
| Level | A mean or median |
| Trend, e.g., a split-middle line drawn by hand | A slope |
| Variability | A range or standard deviation |
| Overlap, e.g., counting the points above the highest baseline score | A nonoverlap statistic, such as the Percentage of Nonoverlapping Data (PND) |
| Counting the points above lines that extend the baseline’s level and trend (the dual criteria method) | A test against a criterion |

The last one shows how thin the line is. [Fisher et
al. (2003)](https://doi.org/10.1901/jaba.2003.36-387) present it as a
refinement of visual inspection, and evaluated its Type I error and
power in simulations, as one would for any statistical test.

Ease of calculation by hand has been put forward as an advantage of such
methods. [Parker et
al. (2011)](https://doi.org/10.1177/0145445511399147) point out that all
nine nonoverlap techniques that they review can be calculated with a
pencil and straightedge from a plot. This was useful when computers and
raw data were hard to come by. **We see no scientific benefit in it
today.** It says nothing about whether a statistic answers the question,
and it has costs:

- **Simple statistics can have poor properties.** PND depends on a
  single baseline score, the most extreme one. It therefore tends to be
  lower the longer the baseline is, even if the effect is the same
  ([Pustejovsky, 2019](https://doi.org/10.1037/met0000179)).
- **What is hard to do by hand gets left out**: the uncertainty of the
  estimate, autocorrelation, and changes over time that participants
  share.
- **People make errors and disagree.** In a meta-analysis, the average
  agreement between visual analysts was 76% ([Ninci et al.,
  2015](https://doi.org/10.1177/0145445515581327)). Code gives the same
  result each time, and others can check it.

The useful question is therefore not whether to use a visual or a
quantitative analysis, but which quantity to estimate, how well, and
whether others can reproduce it. sced includes a nonoverlap statistic
too: Ruscio’s A is the same as the Nonoverlap of All Pairs, which
[Parker and Vannest (2009)](https://doi.org/10.1016/j.beth.2008.10.006)
showed how to count by hand from a graph. Here, the computer counts, and
adds an interval.

Not all of visual analysis is a calculation. Looking at the data can
reveal what nobody thought to quantify, such as an outlier, a data entry
error, or an unexpected pattern. That is a reason to plot the data in
any analysis, and not a separate method of inference.

### No *p* values for individual participants

Tests for single participants, such as randomization tests, are common
in this field, and guidelines accept them. sced gives each participant’s
change with an interval, but no *p* value.

**Why:** people count them. “Four of six participants had a significant
effect” is vote counting, which is invalid. It mostly reflects how many
scores there were, and not how many participants changed. See [Counting
*p*
values](https://ianhussey.github.io/sced/articles/uses-and-misuses.html#counting-p-values).
[`sced_randomization_test()`](https://ianhussey.github.io/sced/reference/sced_randomization_test.md)
tests the group of participants together.

### The model accounts for time, and does not ask for stable baselines

A common practice is to start the intervention once the baseline is
stable, or to leave out participants with a trend in the baseline. sced
does neither by default. It reports who had an improving baseline, by
the What Works Clearinghouse’s check, keeps everyone, and asks you
whether to include time in the model.

**Why:** whether a baseline looks stable is hard to tell from a few
scores, and starting phase B after seeing them makes a randomization
test invalid. Leaving participants out did not make results more
accurate in [our
simulations](https://ianhussey.github.io/sced/articles/analytic-choices.html#baseline-trends),
and choosing to do so after seeing the data can bias them. The
Clearinghouse does not remove participants either: it gives the study a
lower rating. Staggered, random starts and a model with time deal with
shared changes directly. The limit is that sced assumes **one time trend
for everyone**. If participants have different trends of their own, the
model does not capture these, so their own changes can be wrong.

If you still want to leave out participants who were already improving,
use `exclude_baseline_trend`. Preregister this, and report the results
with everyone too.

### The analysis is chosen in advance, not by fit

Some authors compare models and choose the one that fits best. sced
makes you choose whether to include time, and whether the effect is
immediate or gradual, and does not tell you which model fits better.

**Why:** with so few participants, fit is a poor guide. In our
simulations, the model with the lower AIC was the wrong one in 17-43% of
studies. Choosing on the basis of the results also makes false positives
more likely. This agrees with [Manolov and Moeyaert
(2025)](https://doi.org/10.1007/s10864-025-09593-9), who advise choosing
the main model from theory and reporting others next to it. See [Choose
the model in
advance](https://ianhussey.github.io/sced/articles/multilevel-models.html#choose-the-model-in-advance).

### Analysing each participant first is only the fallback

Calculating an effect size for each participant, and then combining
these, is common. In sced,
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
and
[`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md)
do this, but are secondary to
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md).

**Why:** these effect sizes ignore time and autocorrelation. In
simulations of natural recovery and shared events, the meta-analysis was
significant in 49-67% of studies in which the intervention did nothing.
The multilevel model with time was in 5-6%. See
[`vignette("analytic-choices")`](https://ianhussey.github.io/sced/articles/analytic-choices.md).

### Two standardized changes, and no benchmarks

Standardized changes are often reported without saying what they were
divided by. sced returns two, and names them. One is comparable with
group studies, and one with other SCEDs.

**Why:** they can differ greatly for the same data. The package does not
label effects as small, medium, or large, because what matters depends
on the outcome. See
[`vignette("standardized-effects")`](https://ianhussey.github.io/sced/articles/standardized-effects.md).

### Frequentist estimates only

Kratochwill et al. treat Bayesian and frequentist models alike, and
Bayesian models can suit studies with few participants.

**Why:** [Van den Noortgate and Onghena
(2024)](https://doi.org/10.5334/pb.1307) found no convincing evidence
that they are better in general. Their results depend on priors, most of
all with few participants, and the user would have to choose and justify
these. sced uses restricted maximum likelihood with the correction of
Kenward and Roger, which is made for small samples. brms is a good
choice if you have good prior information. See [Where to go
next](https://ianhussey.github.io/sced/articles/multilevel-models.html#where-to-go-next).

### Design criteria are counted, not rated

[`sced_design()`](https://ianhussey.github.io/sced/reference/sced_design.md)
returns the numbers that the What Works Clearinghouse uses, but gives no
rating.

**Why:** the cutoffs are conventions, some criteria cannot be checked
from the scores, and Kratochwill et al. ask for reasons for the length
of phases instead of a fixed minimum.

## Where guidelines give no clear answer

**Follow-up.** Kratochwill et al. ask authors to report follow-up
assessments and how many participants took part. We found no guideline
that says how to analyse them.
[`sced_followup()`](https://ianhussey.github.io/sced/reference/sced_followup.md)
compares the follow-up with the baseline, because this shows how much of
a change was present at that time. It does not adjust for time by
default. Everyone’s follow-up comes last, so time and follow-up can be
separated only by assuming that a trend from the study continued
unchanged. You can make that assumption with `time = "linear"`.
[`?sced_followup`](https://ianhussey.github.io/sced/reference/sced_followup.md)
has simulations of what happens when it is wrong.

**Autocorrelation.** Guidelines ask whether it was assessed and how, but
there is no agreement on how strong it usually is. sced always estimates
it in the multilevel model, and does not test whether it is there,
because such a test would say little in short phases.

## What is missing

- **Counts and percentages.** Generalized multilevel models are
  recommended for these ([Li et al.,
  2025](https://doi.org/10.1037/met0000607); [Van den Noortgate &
  Onghena, 2024](https://doi.org/10.5334/pb.1307)).
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  assumes normally distributed errors. Its residual standard deviation,
  and so its standardized changes, are not valid for counts ([Li & Luo,
  2025](https://doi.org/10.1080/00273171.2025.2561945)). Consider
  another package, especially if events are rare or scores are close to
  0% or 100%.
- **Comparing models side by side.** You can fit several models and
  report them all, but no function puts them in one table. The app does
  list every model that you looked at.
- **Calendar dates.** `Timepoint` counts measurements and assumes that
  they are evenly spaced.
- **Some designs.** Alternating treatments, changing criterion, and ABAC
  designs are not supported. Trials with a control arm need [other
  code](https://ianhussey.github.io/sced/articles/estimating-efficacy.html),
  because no function of sced compares arms.
- **An estimate of the mean baseline level** in `report`. Kratochwill et
  al. ask for all of the model’s estimates. `summary(model_fit)` has the
  others.

The [development
roadmap](https://github.com/ianhussey/sced/blob/master/ROADMAP.md) has
details about counts and about comparing models.

## References

Fisher, W. W., Kelley, M. E., & Lomas, J. E. (2003). Visual aids and
structured criteria for improving visual inspection and interpretation
of single-case designs. *Journal of Applied Behavior Analysis, 36*(3),
387-406. <https://doi.org/10.1901/jaba.2003.36-387>

Kratochwill, T. R., Ferron, J. M., & Levin, J. R. (2026). *Journal of
School Psychology, 115*, 101528.
<https://doi.org/10.1016/j.jsp.2025.101528>

Li, H., & Luo, W. (2025). Analyzing count data in single case
experimental designs with generalized linear mixed models: Does serial
dependency matter? *Multivariate Behavioral Research, 61*(1), 136-160.
<https://doi.org/10.1080/00273171.2025.2561945>

Li, H., Luo, W., Baek, E., Thompson, C. G., & Lam, K. H. (2025).
Multilevel modeling in single-case studies with count and proportion
data: A demonstration and evaluation. *Psychological Methods, 30*(4),
815-842. <https://doi.org/10.1037/met0000607>

Manolov, R., & Moeyaert, M. (2025). Multilevel model selection applied
to single-case experimental design data. *Journal of Behavioral
Education, 35*(3), 1501-1516.
<https://doi.org/10.1007/s10864-025-09593-9>

Ninci, J., Vannest, K. J., Willson, V., & Zhang, N. (2015). Interrater
agreement between visual analysts of single-case data: A meta-analysis.
*Behavior Modification, 39*(4), 510-541.
<https://doi.org/10.1177/0145445515581327>

Parker, R. I., & Vannest, K. (2009). An improved effect size for
single-case research: Nonoverlap of all pairs. *Behavior Therapy,
40*(4), 357-367. <https://doi.org/10.1016/j.beth.2008.10.006>

Parker, R. I., Vannest, K. J., & Davis, J. L. (2011). Effect size in
single-case research: A review of nine nonoverlap techniques. *Behavior
Modification, 35*(4), 303-322.
<https://doi.org/10.1177/0145445511399147>

Porcino, A. J., et al. (2020). SPIRIT extension and elaboration for
n-of-1 trials: SPENT 2019 checklist. *BMJ, 368*, m122.
<https://doi.org/10.1136/bmj.m122>

Pustejovsky, J. E. (2019). Procedural sensitivities of effect sizes for
single-case designs with directly observed behavioral outcome measures.
*Psychological Methods, 24*(2), 217-235.
<https://doi.org/10.1037/met0000179>

Shamseer, L., et al. (2015). CONSORT extension for reporting N-of-1
trials (CENT) 2015: Explanation and elaboration. *BMJ, 350*, h1793.
<https://doi.org/10.1136/bmj.h1793>

Tate, R. L., et al. (2016). The Single-Case Reporting Guideline In
BEhavioural Interventions (SCRIBE) 2016 statement.
<https://pmc.ncbi.nlm.nih.gov/articles/PMC4873717/>

Tincani, M., Gilroy, S. P., & Travers, J. (2026). Peer review guidance
to address selective reporting in single-case experimental design
research. *Perspectives on Behavior Science*.
<https://doi.org/10.1007/s40614-026-00526-z>

Van den Noortgate, W., & Onghena, P. (2024). Harnessing available
evidence in single-case experimental studies: The use of multilevel
meta-analysis. *Psychologica Belgica, 64*(1), 166-184.
<https://doi.org/10.5334/pb.1307>

Vohra, S., et al. (2015). CONSORT extension for reporting N-of-1 trials
(CENT) 2015 statement. *BMJ, 350*, h1738.
<https://doi.org/10.1136/bmj.h1738>

What Works Clearinghouse. (2022). *What Works Clearinghouse procedures
and standards handbook, version 5.0*. U.S. Department of Education,
Institute of Education Sciences.
<https://ies.ed.gov/ncee/wwc/Docs/referenceresources/Final_WWC-HandbookVer5_0-0-508.pdf>

Wolfe, K., & Ferron, J. M. (2026). Type I error in single-case
experimental designs. *Perspectives on Behavior Science, 49*(4),
839-862. <https://doi.org/10.1007/s40614-026-00522-3>

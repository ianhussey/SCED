# Uses and misuses of SCED

**A single baseline A-B design cannot tell you whether an intervention
works.** It can tell you whether scores changed. It cannot tell you why.
If your question is about the causal effect of an intervention on an
outcome, including its efficacy or effectiveness, this design cannot
answer it, and neither can any analysis in this package.

This package was created because researchers said they needed a way to
analyse A-B designs. It is not an endorsement of the questions that
these designs are used to answer, or of how validly they answer them.
Please read this page before you use it.

## “Each participant acts as their own control”

This is often said of Single Case Experimental Designs (SCEDs). For a
single baseline A-B design, it is not true in the sense that matters.

A control condition shows what would have happened without the
intervention. A participant’s baseline shows what happened *before* the
intervention. The two are the same only if nothing else would have
changed, and an A-B design gives you no way to check that. Many other
things can make phase B differ from phase A:

- **Confounds.** Something else changed at around the same time, such as
  a new medication, a holiday, or a new job.
- **Maturation and natural recovery.** People develop, and many problems
  improve without treatment.
- **Time.** Outcomes can drift, or vary with the season or the school
  term.
- **Regression to the mean.** People often seek help, or are recruited,
  when they are at their worst. Their later scores will tend to be less
  extreme whether or not they are treated ([Barnett et al.,
  2005](https://doi.org/10.1093/ije/dyh299)).
- **Repeated measurement.** Scores can change through practice, fatigue,
  or boredom with the measure.
- **Expectations.** Participants know when the intervention has started,
  and may expect or want to report improvement.

These are classic threats to internal validity ([Shadish et al.,
2002](#references)). Comparing people with themselves does remove stable
differences between people, such as their genes or their history before
the study. It does nothing about anything that changes over time, and
time is exactly what separates phase A from phase B.

The next two examples show how this can go wrong. **In both, the
intervention does nothing at all.**

### Example 1: Natural recovery

Here, six simulated participants’ symptoms improve slowly and steadily,
from the first baseline measurement to the last measurement of phase B.

``` r

library(sced)

set.seed(42)
recovery <- simulate_data(participants = 6, timepoints_a = 10, timepoints_b = 10,
                          cohens_d = 0)  # no effect of the intervention
recovery$Score <- 20 + recovery$Score - 0.15 * recovery$Timepoint  # natural recovery

sced_plot(recovery, level = "median")
```

![](uses-and-misuses_files/figure-html/unnamed-chunk-2-1.png)

``` r

results <- sced_analysis(recovery, improvement = "lower")
meta <- sced_meta_analysis(results)
```

    ## Warning: This meta-analysis is not adjusted for time, so any change over time,
    ## such as natural recovery, is counted as part of the effect. Use
    ## sced_multilevel() with its `time` argument instead if you can. See
    ## ?sced_meta_analysis.

Participants’ Hedges’ g ranges from 1.17 to 2.75, where positive values
are improvements, and the meta-analysis finds a large improvement:

- Meta analysis: N = 6, unstandardized effect size (median
  median-difference) = 1.87, median Ruscio’s A = 0.87, Hedges’ g = 1.62,
  95% CI \[1.01, 2.23\], 95% PI \[0.63, 2.61\], p = .0011, not adjusted
  for time

The statistics are right that scores were better in phase B. It would be
wrong to conclude that the intervention made them better.

Here, the baselines are not stable: the trend is visible before the
intervention starts, so a careful reader might spot the problem. Trends
are hard to detect in short phases, however, and the next example shows
that a stable baseline is not enough either.

### Example 2: Regression to the mean, with stable baselines

Studies of depression recruit people who are currently depressed. That
selection alone is enough to produce an improvement.

Here, 200 simulated people each have a true level of depression at two
times. Nobody is treated, and the average of the population does not
change. The two times correlate at .70, i.e., reasonable test-retest
reliability. We then recruit only the quarter of people with the highest
scores at time 1.

``` r

set.seed(42)
n <- 200
reliability <- .70

time_1 <- rnorm(n)
time_2 <- reliability * time_1 + sqrt(1 - reliability^2) * rnorm(n)

# put scores on a scale with a mean of 20 and SD of 8
depression <- data.frame(time_1 = 20 + 8 * time_1,
                         time_2 = 20 + 8 * time_2)
depression$recruited <- depression$time_1 >= quantile(depression$time_1, .75)
```

![Two panels of lines from time 1 to time 2. The mean of everyone is
flat. The mean of the recruited quarter
falls.](uses-and-misuses_files/figure-html/unnamed-chunk-5-1.png)

The mean of everyone was 19.8 at time 1 and 19.9 at time 2. The mean of
the people we recruited fell from 29.5 to 25.4. Some of them scored
highly at time 1 because they are usually depressed, and others because
it was an unusually bad time for them. The second group tends to return
to normal.

Now suppose that phase A took place at time 1 and phase B at time 2,
with 10 measurements in each. Within a phase, scores vary randomly
around the person’s level at that time, so **there is no trend in the
baselines**.

``` r

recruited <- depression[depression$recruited, ]

selected <- do.call(rbind, lapply(seq_len(nrow(recruited)), function(i) {
  level <- rep(c(recruited$time_1[i], recruited$time_2[i]), each = 10)
  data.frame(Participant = i,
             Timepoint = 1:20,
             Condition = rep(c("A", "B"), each = 10),
             Score = level + rnorm(20, sd = 4))
}))

results_selected <- sced_analysis(selected, improvement = "lower")
meta_selected <- sced_meta_analysis(results_selected)
```

    ## Warning: This meta-analysis is not adjusted for time, so any change over time,
    ## such as natural recovery, is counted as part of the effect. Use
    ## sced_multilevel() with its `time` argument instead if you can. See
    ## ?sced_meta_analysis.

The average baseline trend was close to zero (-0.08), on a scale from -1
to 1. Even so, the meta-analysis of the 50 participants finds an average
improvement:

- Meta analysis: N = 50, unstandardized effect size (median
  median-difference) = 2.55, median Ruscio’s A = 0.67, Hedges’ g = 0.83,
  95% CI \[0.36, 1.30\], 95% PI \[-2.41, 4.07\], p = .0009, not adjusted
  for time

This is caused entirely by who was recruited. A longer baseline helps
only if it lasts long enough for scores to return to their usual level
before phase B starts, and you cannot know how long that is. An RCT
solves the problem, because the control group was recruited in the same
way and regresses to the mean by the same amount on average.

### What does not solve the problem

A stable baseline does not solve it, as example 2 shows. It also cannot
rule out a confound that coincides with the start of the intervention,
because that leaves no trace in the baseline.

More participants, more timepoints, smaller *p* values, larger effect
sizes, and meta-analysis do not solve it either. They give you a more
precise estimate of the change, and no more information about its cause.

## What you need for a causal claim

If you want to know whether an intervention works, choose a design that
can answer that. From weakest to strongest:

1.  **Single baseline A-B.** Not sufficient. The What Works
    Clearinghouse’s standards for single case designs require at least
    three attempts to demonstrate an effect, and an A-B design has only
    one ([Kratochwill et al.,
    2010](https://files.eric.ed.gov/fulltext/ED510743.pdf)).
2.  **Multiple baseline.** This is the minimum. The intervention starts
    at different times for different participants, preferably at random.
    If each participant changes only when their own intervention starts,
    a shared cause such as the season is a less plausible explanation.
3.  **Designs that introduce the intervention more than once, or compare
    interventions**, such as ABAB or ABAC. These are better still. If
    scores follow the intervention each time that it is introduced and
    withdrawn, a coincidence is much less plausible. They are only
    informative when the effects of the intervention are reversible,
    which is often not true of, e.g., psychotherapy or teaching.
4.  **A randomized controlled trial (RCT) with a control condition.**
    This is much better than any of the above. Random allocation means
    that recovery, time, and regression to the mean affect both groups
    alike, so the control group shows what would have happened without
    the intervention. See
    [`vignette("estimating-efficacy")`](https://ianhussey.github.io/sced/articles/estimating-efficacy.md)
    for how to add a control arm to a study with many measurements, and
    how to analyse it.

For a multiple baseline study,
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
and
[`sced_randomization_test()`](https://ianhussey.github.io/sced/reference/sced_randomization_test.md)
use the staggered start, which is the part that supports a causal claim.
See
[`vignette("multilevel-models")`](https://ianhussey.github.io/sced/articles/multilevel-models.md).
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
and
[`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md)
do not use it, so they only describe such data. For ABAB designs,
[`sced_changes()`](https://ianhussey.github.io/sced/reference/sced_changes.md)
shows whether scores follow the intervention. See
[`vignette("abab")`](https://ianhussey.github.io/sced/articles/abab.md).
The package is not suitable for ABAC designs.

## “But I can’t recruit enough people for an RCT”

This is a common reason for choosing a SCED, and a real problem. But
**there is no magic bullet that provides causal inference with fewer
participants.** Having too small a sample for an RCT does not make
another design able to answer the RCT’s question.

Many measurements of a few people tell you more about *those people’s
scores*. They do not replace the missing control condition, and they say
little about whether the intervention would work for others.

If you cannot recruit enough people for an RCT, you could:

- collaborate with other sites to recruit enough people
- use a stronger single case design, and make claims that are no
  stronger than it supports
- ask a different question, that your design can answer
- conclude that you cannot currently answer the question.

## What an A-B design can be used for

- Describing whether, and how much, each person’s scores changed.
- Monitoring someone’s progress in routine practice.
- Testing whether an intervention and its measures are feasible and
  acceptable.
- Generating hypotheses, and deciding whether a study that could test
  them is worth running.

Word your conclusions to match. “Scores were lower after the
intervention began” is supported by the design. “The intervention
reduced symptoms”, “was effective”, or “shows preliminary efficacy” are
not. Adding “further research is needed” does not make a causal claim
valid.

The same applies to “benefit” and “harm”. Both say that the intervention
caused the change. “Improvement” and “deterioration” say only that
scores moved in a better or worse direction, so these are the labels
that
[`sced_plot_brinley()`](https://ianhussey.github.io/sced/reference/sced_plot_brinley.md)
uses. Someone who improved may have done so without the intervention,
and someone who deteriorated may have done so despite it.

## Invalid ways to analyse the data

Even when you only want to describe change, some common analyses give
wrong answers.

### Counting *p* values

It is tempting to summarize a study as “the intervention worked for 4
out of 10 participants, because 4 had significant results”. This is
known as **vote counting**, and it is invalid.

- **A non-significant result does not show that there was no change.**
  Suppose that all participants have the same true change of 0.8
  standard deviations, with 10 timepoints per phase. Each has only about
  a 39% chance of a significant result. You would expect about 4 out of
  10, although the change was identical for everyone.
- **More participants make it worse.** In the same example, the chance
  that most participants are significant is 16% with 10 participants,
  and 5% with 50. The more data you have, the more certain you are to
  reach the wrong conclusion ([Hedges & Olkin,
  1980](https://doi.org/10.1037/0033-2909.88.2.359)).
- **Some significant results are expected by chance.** If there was no
  change for anyone, there would still be up to a 40% chance of at least
  one significant result among 10 participants.
- **It does not identify who responded.** A significant result for one
  person and a non-significant one for another does not show that they
  differ ([Gelman & Stern,
  2006](https://doi.org/10.1198/000313006X152649)).
- **Counting intervals is the same mistake.** A 95% interval that
  excludes zero is the same as a significant result.
- **It ignores what matters**, i.e., how large the changes were, and how
  precisely they were estimated.

The Cochrane Handbook describes vote counting based on statistical
significance as unacceptable ([McKenzie & Brennan,
2024](https://www.cochrane.org/authors/handbooks-and-manuals/handbook/current/chapter-12)).

**This is why
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
does not return *p* values.** It did before version 0.11.0. We advise
against calculating them for each participant in another way, because
once they are in a table, you or your readers are likely to count them.

**To summarize the change across participants, or to generalize beyond
them, analyse them together:**

1.  **Use the multilevel model,
    [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md).**
    It estimates the mean change and how much the change differs between
    participants, and its `time` argument can account for changes over
    time. See
    [`vignette("multilevel-models")`](https://ianhussey.github.io/sced/articles/multilevel-models.md).
2.  **Only if you cannot use that model, fall back on two steps**:
    [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md),
    and then
    [`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md).
    This also combines the size of each participant’s change, and takes
    its precision into account. But **it does not control for time**, so
    natural recovery and anything else that changes scores over time is
    counted as part of the effect, as in example 1.

Report the prediction interval as well as the mean, because it describes
how much the change is likely to vary from person to person.

Classic introductions to meta-analysis are Hedges and Olkin (1985),
Borenstein et al. (2009), and Cooper et al. (2019). All are listed
below.

### Other mistakes

- **Pooling everyone’s data in one test.** Measurements from the same
  person are not independent, so 6 people measured 20 times are not 120
  participants.
- **Reporting only the participants who improved**, or choosing
  exclusions after seeing the results.
- **Comparing effect sizes with those of RCTs.** Here, Hedges’ g is the
  change within a person relative to how much that person’s scores vary.
  In an RCT, it is the difference between groups relative to how much
  people vary. They are not on the same scale, and only the RCT’s is
  adjusted for what would have happened anyway. For similar reasons,
  [Cuijpers et al. (2017)](https://doi.org/10.1017/S2045796016000809)
  argue that pre-post effect sizes should not be used in meta-analyses
  of treatments.
- **Treating the meta-analysis as evidence of efficacy.** Combining
  participants gives a better description of the change, but it inherits
  the limits of the design. The examples above show this.

For the reasoning behind this package’s own methods, and their
weaknesses, see
[`vignette("analytic-choices")`](https://ianhussey.github.io/sced/articles/analytic-choices.md).
For where it departs from guidelines and common practice, see
[`vignette("guidelines")`](https://ianhussey.github.io/sced/articles/guidelines.md).

## References

Barnett, A. G., van der Pols, J. C., & Dobson, A. J. (2005). Regression
to the mean: What it is and how to deal with it. *International Journal
of Epidemiology, 34*(1), 215-220. <https://doi.org/10.1093/ije/dyh299>

Borenstein, M., Hedges, L. V., Higgins, J. P. T., & Rothstein, H. R.
(2009). *Introduction to meta-analysis*. Wiley.
<https://doi.org/10.1002/9780470743386>

Cooper, H., Hedges, L. V., & Valentine, J. C. (Eds.). (2019). *The
handbook of research synthesis and meta-analysis* (3rd ed.). Russell
Sage Foundation. <https://doi.org/10.7758/9781610448864>

Cuijpers, P., Weitz, E., Cristea, I. A., & Twisk, J. (2017). Pre-post
effect sizes should be avoided in meta-analyses. *Epidemiology and
Psychiatric Sciences, 26*(4), 364-368.
<https://doi.org/10.1017/S2045796016000809>

Gelman, A., & Stern, H. (2006). The difference between “significant” and
“not significant” is not itself statistically significant. *The American
Statistician, 60*(4), 328-331.
<https://doi.org/10.1198/000313006X152649>

Hedges, L. V., & Olkin, I. (1980). Vote-counting methods in research
synthesis. *Psychological Bulletin, 88*(2), 359-369.
<https://doi.org/10.1037/0033-2909.88.2.359>

Hedges, L. V., & Olkin, I. (1985). *Statistical methods for
meta-analysis*. Academic Press.

Kratochwill, T. R., Hitchcock, J., Horner, R. H., Levin, J. R., Odom, S.
L., Rindskopf, D. M., & Shadish, W. R. (2010). *Single-case designs
technical documentation*. What Works Clearinghouse.
<https://files.eric.ed.gov/fulltext/ED510743.pdf>

McKenzie, J. E., & Brennan, S. E. (2024). Synthesizing and presenting
findings using other methods. In J. P. T. Higgins et al. (Eds.),
*Cochrane handbook for systematic reviews of interventions* (version
6.5). Cochrane.
<https://www.cochrane.org/authors/handbooks-and-manuals/handbook/current/chapter-12>

Shadish, W. R., Cook, T. D., & Campbell, D. T. (2002). *Experimental and
quasi-experimental designs for generalized causal inference*. Houghton
Mifflin.

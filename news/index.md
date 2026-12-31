# Changelog

## sced 0.25.0

- The app is now opened with
  [`run_app()`](https://ianhussey.github.io/sced/reference/run_app.md),
  as in the packages recalc, strait, and truffle.
  [`sced_app()`](https://ianhussey.github.io/sced/reference/sced_app.md)
  still works, but gives a warning that it is deprecated.
  [`list_apps()`](https://ianhussey.github.io/sced/reference/run_app.md)
  lists the apps in the package. Arguments such as `port` and
  `launch.browser` are passed to
  [`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html).
- The source of the app moved from `inst/app/` to `inst/apps/sced/`. The
  app itself, and its [address on the
  website](https://ianhussey.github.io/sced/app/), are unchanged.

## sced 0.24.5

- [`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md)
  now joins the phase change lines of neighbouring panels into one
  stepped line by default, as is common for multiple baseline designs.
  The app does so too. Use `stepped_phase_change = FALSE` for the
  previous plot, with a separate line in each panel. Results are
  unchanged.

## sced 0.24.4

Preparation for submission to CRAN. Results are unchanged.

- New title and description, which cover what the package does now. The
  citation has the new title too.
- The link to Jake Westfall’s blog post on Cohen’s d now goes to a copy,
  because the blog is no longer online.
- The slowest tests are skipped on CRAN. They still run on GitHub.

## sced 0.24.3

- The documentation now explains [how to read the
  plots](https://ianhussey.github.io/sced/articles/sced.html#read-the-plots):
  which metric answers each of the usual questions of visual analysis,
  such as whether scores were already changing in the baseline, and what
  the plots themselves are for. It is in the worked example,
  [`?sced_plot`](https://ianhussey.github.io/sced/reference/sced_plot.md),
  [`?sced_plot_brinley`](https://ianhussey.github.io/sced/reference/sced_plot_brinley.md),
  the README, and below both plots in the app.

## sced 0.24.2

- [Guidelines and best
  practice](https://ianhussey.github.io/sced/articles/guidelines.html#n-of-1-trials-in-medicine)
  now compares sced with the CENT and SPENT guidelines for N-of-1 trials
  in medicine. The main gap is effects that carry over into the next
  period, which the article on ABAB designs now mentions too.

## sced 0.24.1

- New article, [Guidelines and best
  practice](https://ianhussey.github.io/sced/articles/guidelines.html):
  where sced follows reporting guidelines such as SCRIBE and recent
  recommendations for the analysis, where it departs from them and why,
  what is missing, and what you have to report yourself. The README,
  help pages, other articles, and the app link to it. It also discusses
  how much of visual analysis is quantitative analysis by hand.
- The README, package description, and website mention the other names
  of these designs: single-case, single-subject, and N-of-1.

## sced 0.24.0

- New article, [Estimating efficacy: Adding a control
  arm](https://ianhussey.github.io/sced/articles/estimating-efficacy.html).
  A single baseline A-B design cannot show whether an intervention
  works, but a randomized control arm can. The article covers what to
  call such a study, how many people and timepoints it needs, and how to
  analyse it with a few lines of code.
- All functions that take `data`, and
  [`sced_read()`](https://ianhussey.github.io/sced/reference/sced_read.md),
  now give a warning if a column such as `Arm`, `Group`, or `Treatment`
  puts participants in different groups. The column was always ignored,
  so the results average the groups together, but until now nothing said
  so. Results are unchanged.

## sced 0.23.0

You can now choose what to do about participants whose scores were
already improving in phase A. Results are unchanged unless you ask for
something else.

- New function
  [`sced_baseline_trend()`](https://ianhussey.github.io/sced/reference/sced_baseline_trend.md)
  checks each participant’s baseline with the method of the What Works
  Clearinghouse (2022): a nonoverlap of all pairs above .85 between the
  last three scores and all earlier ones.
- [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  reports the results of this check in `baseline_trend` and in the text
  for an article. It keeps everyone by default, because the
  Clearinghouse gives such studies a lower rating but does not remove
  participants.
- New argument `exclude_baseline_trend` in
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md),
  [`sced_followup()`](https://ianhussey.github.io/sced/reference/sced_followup.md),
  and
  [`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md)
  leaves these participants out. Preregister this choice, and report the
  results with everyone too. It replaces
  `baseline_trend_exclusion_criterion`, which was removed in version
  0.13.0. The plots show who was left out of a model.
- [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
  has a new column, `baseline_nap`.
- The app asks about this too, and lists the results with and without
  these participants if you looked at both.
- [Analytic
  choices](https://ianhussey.github.io/sced/articles/analytic-choices.html#baseline-trends)
  has simulations of how often such checks are wrong, and of what
  leaving participants out does to the results.

## sced 0.22.0

Data can now include a follow-up. Results are unchanged for data without
one.

- Write `"FU"` as the `Condition` of scores from a follow-up, in
  [`sced_read()`](https://ianhussey.github.io/sced/reference/sced_read.md),
  the template, and the app. `"Follow-up"` works too. Until now, such
  data gave an error.
- New function
  [`sced_followup()`](https://ianhussey.github.io/sced/reference/sced_followup.md)
  estimates the mean change from the baseline (phase A) to the
  follow-up, with text for an article. Reporting guidelines do not say
  how to analyse a follow-up. The change is not adjusted for time by
  default. `time = "linear"` adjusts for a straight trend that is
  assumed to continue until the follow-up.
- [`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md)
  draws the follow-up, and
  [`sced_design()`](https://ianhussey.github.io/sced/reference/sced_design.md)
  counts its scores. `summary` in
  [`sced_design()`](https://ianhussey.github.io/sced/reference/sced_design.md)
  has a new column, `participants_with_followup`.
- All other functions leave the follow-up out, with a message.
- The app shows the results of
  [`sced_followup()`](https://ianhussey.github.io/sced/reference/sced_followup.md)
  if the data has a follow-up.
- [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  tries a second optimizer if the first one fails, instead of stopping
  with an error. The returned `code` names the one that was used.

## sced 0.21.0

This version helps you to write up a study. No existing estimates have
changed.

- [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  now returns `report`: text for the method and results sections of an
  article. It says which model was fitted, and asks you to say whether
  you chose it in advance. Edit it before you use it.
- New function
  [`sced_design()`](https://ianhussey.github.io/sced/reference/sced_design.md)
  counts the scores in each participant’s phases, and lists when each
  participant started, including the numbers that the What Works
  Clearinghouse uses to rate multiple baseline studies. It does not rate
  the study.
- New function
  [`sced_plot_residuals()`](https://ianhussey.github.io/sced/reference/sced_plot_residuals.md)
  checks the assumptions of the multilevel model.
- New function
  [`sced_variation()`](https://ianhussey.github.io/sced/reference/sced_variation.md)
  gives 95% confidence intervals for how much participants differ in
  their baseline level and their change, for the standard deviation of
  the errors, and for the autocorrelation. In 240 simulated studies per
  condition, with 4 or 6 participants, they contained the true value in
  92-99% of studies.
- The worked example has new sections on [checking the
  model](https://ianhussey.github.io/sced/articles/sced.html#check-the-model)
  and [writing up the
  study](https://ianhussey.github.io/sced/articles/sced.html#write-up-the-study).
- The app shows all of this too: a check of the model, text for an
  article, a table of the design, and, if you ask for them, the
  intervals of
  [`sced_variation()`](https://ianhussey.github.io/sced/reference/sced_variation.md).
  If you looked at several models, the text includes the results of the
  others.

## sced 0.20.0

- The app now asks whether you expect scores to change at once or
  gradually, and uses `effect = "immediate"` or `effect = "gradual"` in
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md).
  You have to answer before you see the results of the model, as with
  the question about time. The plots, tables, and downloaded R code all
  use the answer.
- If you look at the results of more than one model, the app lists all
  of them, and asks you to report them all and to say which one you had
  planned. The list is also in the downloads.

## sced 0.19.0

Effects that build up gradually can now be analysed. Results are
unchanged unless you use the new options.

- **[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  underestimates effects that build up gradually if time is in the
  model**, because it assumes that they start at once. In simulations of
  an effect that grew over 10 timepoints, with a true mean change of
  0.78 SD, it estimated 0.19-0.21. The documentation now says so. If you
  used it for an intervention whose effect may be gradual, consider the
  new option.
- The new argument `effect = "gradual"` lets the change grow during
  phase B, and estimates its mean over phase B. In the same simulations,
  it estimated 0.81-0.82, and its 95% intervals contained the true
  change in 97% of studies. It is less precise, so `"immediate"` is
  still the default. The growth per timepoint is returned as `slope`.
- The article now has a section on [choosing the model in
  advance](https://ianhussey.github.io/sced/articles/multilevel-models.html#choose-the-model-in-advance),
  with simulations of what happens if people fit both models and pick
  one.
- [`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md)
  and
  [`sced_plot_brinley()`](https://ianhussey.github.io/sced/reference/sced_plot_brinley.md)
  draw such a model if you give it to them as `model`.
- [`simulate_data()`](https://ianhussey.github.io/sced/reference/simulate_data.md)
  and
  [`sced_power()`](https://ianhussey.github.io/sced/reference/sced_power.md)
  have a new argument, `buildup`, to simulate gradual effects.
  [`sced_power()`](https://ianhussey.github.io/sced/reference/sced_power.md)
  also has `effect`, to choose the model.
- See [Effects that build
  up](https://ianhussey.github.io/sced/articles/multilevel-models.html#effects-that-build-up)
  for an example and the simulations.

## sced 0.18.2

- The app now calls the modified Brinley plot by its name, says how to
  read it, and refers to Blampied (2017) and Manolov and Tanious (2022).
  These references are also in the help page, README,
  [`vignette("sced")`](https://ianhussey.github.io/sced/articles/sced.md),
  and downloaded R code.

## sced 0.18.1

- The app of
  [`sced_app()`](https://ianhussey.github.io/sced/reference/sced_app.md)
  is now also [on the website](https://ianhussey.github.io/sced/app/),
  so people can use it without installing R. It runs entirely in the
  browser, and data never leaves the user’s computer.

## sced 0.18.0

- New function
  [`sced_app()`](https://ianhussey.github.io/sced/reference/sced_app.md)
  opens an app for people who would rather not write code. It loads and
  checks a file, plots each participant with
  [`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md),
  and estimates the mean change with
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  and
  [`sced_plot_brinley()`](https://ianhussey.github.io/sced/reference/sced_plot_brinley.md).
  You have to say how to handle changes over time, because this can
  change the conclusion. It also shows each participant’s change. Plots
  can be downloaded as images, and tables as .csv files. A Quarto
  document with the R code for the same results can be downloaded too.
  The app needs the shiny, bslib, and zip packages, which are optional.
  No existing estimates have changed.
- [`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md)
  and
  [`sced_plot_brinley()`](https://ianhussey.github.io/sced/reference/sced_plot_brinley.md)
  now draw phase B means either adjusted for time or not, and never
  both. The default is the multilevel model’s, adjusted as set by
  `time`. Previously, the unadjusted means were added as dashed grey
  lines and hollow points. To see those instead, use
  `sced_plot(level = "mean")` and `sced_plot_brinley(time = "none")`.
- The standardized changes in `sced_multilevel()$standardized` now also
  have a 95% prediction interval (`pi_lwr`, `pi_upr`): where the true
  change of a new participant, divided by the same standard deviation,
  would be expected to be.

## sced 0.17.0

- The `participants` of
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  now include each participant’s standardized change with its 95%
  confidence interval (`standardized`, `standardized_ci_lwr`,
  `standardized_ci_upr`). It is their time-adjusted change divided by
  the within-participant standard deviation from the same model, so it
  is the model’s counterpart of Hedges’ g.
- The README and
  [`vignette("sced")`](https://ianhussey.github.io/sced/articles/sced.md)
  now show the multilevel model’s results both in the units of the
  scores and standardized, for the mean change and for each participant.

## sced 0.16.0

- [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  now also returns the mean change as a standardized effect size, with a
  95% confidence interval, in the new element `standardized`. It is
  given in two versions. `"total"` divides by the standard deviation
  between single scores of different people, and is the counterpart of
  Cohen’s d in a group study, and close to d_rm and d_av. `"within"`
  divides by the standard deviation of one person’s scores, like the
  Hedges’ g of
  [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md).
  All other results are unchanged.
- New article, [Standardized effects from the multilevel
  model](https://ianhussey.github.io/sced/articles/standardized-effects.html),
  explains which one to use, reviews what others have recommended, and
  compares possible denominators and intervals in simulations.

## sced 0.15.0

All plots, and the main table of participants, now show the same
multilevel model by default.

- **[`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md)
  now draws the multilevel model.** It shows each participant’s phase A
  mean, their phase B mean adjusted for time, and the 95% confidence
  interval of their change, as in
  [`sced_plot_brinley()`](https://ianhussey.github.io/sced/reference/sced_plot_brinley.md).
  Previously it drew phase medians and trends, which are not adjusted
  for time. Use `level = "median"` for the previous plot.
  `level = "mean"` and `level = "none"` are new.
- [`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md)
  has a `time` argument, and a `model` argument to draw a saved result
  of
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md).
  As in the other functions, there is a warning if you do not set
  `time`. With fewer than three participants, it draws phase means
  instead, with a warning.
- [`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md)
  has a caption that says which method it shows, and how it accounts for
  time.
- `show_trend` draws the linear trend within each phase, which is off by
  default with the multilevel model.
- The `participants` of
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  now include the means that the plots draw: `mean_A`, `mean_B`, and
  `adjusted_mean_B`.

## sced 0.13.0

The functions now agree on the direction of an improvement, and on how
they treat time and baselines. Results are unchanged, except for the
text of
[`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md).

- [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md),
  [`sced_changes()`](https://ianhussey.github.io/sced/reference/sced_changes.md),
  [`sced_sensitivity()`](https://ianhussey.github.io/sced/reference/sced_sensitivity.md),
  and
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  have a new argument, `improvement`, as
  [`sced_plot_brinley()`](https://ianhussey.github.io/sced/reference/sced_plot_brinley.md)
  already had. With `improvement = "lower"`, positive changes and effect
  sizes mean that scores went down, so that they are improvements.
  Previously,
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  had no such option, and its results could have the opposite sign to
  those of the other functions.
- `invert_effect_sizes = TRUE` still works, but is deprecated. It gives
  a warning to use `improvement = "lower"` instead.
- `sced_plot_brinley(model = )` uses the `improvement` of the model.
- [`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md)
  now gives a warning that it is not adjusted for time, and the text
  that it returns says so too. Use
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  with its `time` argument instead if you can.
- [`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md)
  no longer has the arguments `baseline_trend_exclusion_criterion` and
  `baseline_variance_exclude_outliers`. Leaving out participants because
  of their baseline after seeing the data can bias the result, and the
  multilevel model has no such option.
  [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
  still describes each participant’s baseline trend and variability. If
  you planned an exclusion in advance, remove those participants from
  your data before the analysis, and report the results with everyone
  too.

## sced 0.12.0

Each participant’s change is now adjusted for time, in the same way as
the mean change. The estimates and intervals of the mean change, and the
effect sizes of
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md),
are unchanged.

- [`sced_plot_brinley()`](https://ianhussey.github.io/sced/reference/sced_plot_brinley.md)
  now draws each participant’s point and interval from the multilevel
  model, adjusted for time and autocorrelation. Previously, only the
  diamond was adjusted for time, so it could disagree with the
  participants. Hollow points show the phase B means without the
  adjustment. Points and intervals are not adjusted with
  `summary = "median"`, `show_MAD_interval = TRUE`, or
  `compare = "baseline"`, or if `pooled` is not `"multilevel"`.
- [`sced_plot_brinley()`](https://ianhussey.github.io/sced/reference/sced_plot_brinley.md)
  has a new argument, `model`, to draw a result of
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  that you already have, instead of fitting the model again. The plot
  then always matches the results that you report.
- [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  returns these changes and their 95% intervals in `participants`, as
  `adjusted`, `adjusted_ci_lwr`, and `adjusted_ci_upr`. In simulations
  where scores changed over time, they contained the true change in
  94-97% of cases, and the previous intervals of the plot in 58-70%.
  They are not pulled towards the mean, unlike the existing column
  `multilevel`. See [From SCED to multilevel
  modeling](https://ianhussey.github.io/sced/articles/multilevel-models.html#one-participants-change).
- [`sced_sensitivity()`](https://ianhussey.github.io/sced/reference/sced_sensitivity.md)
  no longer returns *p* values and tipping points, or has the `alpha`
  argument, for the same reason that
  [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
  no longer returns *p* values. It still returns Hedges’ g and its
  interval for each assumed autocorrelation, in `results`.

## sced 0.11.0

[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
no longer returns *p* values for individual participants. Effect sizes,
their default intervals, and the results of
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
and
[`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md)
are unchanged.

- The permutation test and its `p` column were removed from
  [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md).
  **We advise against calculating *p* values for individual participants
  in another way.** They invite people to count how many participants
  had a significant result, and to use the count to judge whether scores
  changed overall. This is vote counting, and it is invalid. See [Uses
  and misuses of
  SCED](https://ianhussey.github.io/sced/articles/uses-and-misuses.html#counting-p-values).
- To summarize the change across participants, or to generalize beyond
  them, use the multilevel model,
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md).
  If you cannot use it, fall back on the two steps of
  [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
  and
  [`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md),
  which do not control for changes over time. The documentation now
  presents them in this order.
- [`sced_plot_brinley()`](https://ianhussey.github.io/sced/reference/sced_plot_brinley.md)
  no longer has the `significance` argument, which marked participants
  by these *p* values.
- The coin package is no longer needed. The bootES package is now
  optional, and is needed only for
  `sced_analysis(interval = "bootstrap")`, which tells you how to
  install it. With that option, the standard error and interval of
  Hedges’ g differ slightly from those of earlier versions, because they
  use different random numbers.
- `n_boots` and `seed` now affect
  [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
  only if `interval = "bootstrap"`.

## sced 0.10.1

- Rounding now uses the roundwork package instead of janitor. Rounded
  results are the same, except that small negative numbers in formatted
  text are now shown as, e.g., “0.00” instead of “-0.00”.

## sced 0.10.0

New functions to plan a study. Results of all analyses are unchanged.

- New function
  [`sced_power()`](https://ianhussey.github.io/sced/reference/sced_power.md)
  simulates a planned study many times, and reports the power, false
  positives, and precision of
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  and
  [`sced_randomization_test()`](https://ianhussey.github.io/sced/reference/sced_randomization_test.md).
- New function
  [`sced_assign_starts()`](https://ianhussey.github.io/sced/reference/sced_assign_starts.md)
  randomly assigns participants to the timepoints at which they start
  the intervention, for multiple baseline designs. It returns the seed,
  so that the assignment can be checked.
- [`simulate_data()`](https://ianhussey.github.io/sced/reference/simulate_data.md)
  can now simulate staggered starts, with one value of `timepoints_a`
  and `timepoints_b` per participant, a `trend` over time, and
  participants who differ in their baseline (`sd_baseline`) and effect
  (`sd_effect`). The same seed still gives the same data as before if
  these are not used.
- New article, [Plan a
  study](https://ianhussey.github.io/sced/articles/plan-a-study.html),
  shows how to use these, with the power of designs with 4 to 10
  participants.

## sced 0.9.0

ABAB designs are now supported, along with others that alternate between
two conditions, such as ABA. Results for A-B designs are unchanged.

- Phases are numbered from the changes in `Condition` over time: A1, B1,
  A2, B2. In your data, still use only “A” and “B”. Such data previously
  gave a warning.
- New function
  [`sced_changes()`](https://ianhussey.github.io/sced/reference/sced_changes.md)
  compares each phase with the one before it, to show whether scores
  follow the intervention.
- [`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md)
  draws every change of phase, and the median and trend of each phase.
  It labels the phases if there are more than two.
- [`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md)
  now always puts the participant labels on the right of the panels, and
  not only with `stepped_phase_change = TRUE`.
- [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
  compares all timepoints in condition A with all those in condition B.
  Its trends are those of the first phase A and phase B. Autocorrelation
  is estimated within phases, here and in
  [`sced_autocorrelation()`](https://ianhussey.github.io/sced/reference/sced_autocorrelation.md).
- [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  and
  [`sced_plot_brinley()`](https://ianhussey.github.io/sced/reference/sced_plot_brinley.md)
  also accept these designs. `sced_plot_brinley(compare = "baseline")`
  uses the first phase A.
- [`simulate_data()`](https://ianhussey.github.io/sced/reference/simulate_data.md)
  has a new argument, `design`, e.g., `design = "ABAB"`.
- There are new warnings if a participant’s data starts with phase B, or
  if there are more than two phases and one has a single timepoint, as
  these can be errors in the data.
- New article, [ABAB
  designs](https://ianhussey.github.io/sced/articles/abab.html), with an
  example and simulations.

## sced 0.8.0

This version changes each participant’s confidence intervals. Report
which version you used.

- [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
  now calculates the standard errors and 95% confidence intervals of
  Ruscio’s A and Hedges’ g with formulas instead of the bootstrap. In
  simulations of short phases, the bootstrapped intervals often missed
  the true effect. With 5 timepoints per phase and a true difference of
  1.5 SD, they contained it 79% of the time for Ruscio’s A and 90% for
  Hedges’ g, and the new ones 96% and 94%. The authors of the
  SingleCaseES package already used formulas for both, and the
  simulations show that they were right to. Use `interval = "bootstrap"`
  for the previous method.
- The interval of Ruscio’s A now has a width when phases do not overlap.
  It was previously \[1, 1\].
- Effect sizes and the default meta-analysis are unchanged. Permutation
  *p* values can differ in their last digits.
- Results have a new column, `interval_method`.
  `sced_meta_analysis(variance = "bootstrap")` now needs results from
  `sced_analysis(interval = "bootstrap")`.
- The interval of Hedges’ g is now the same as that of
  [`sced_sensitivity()`](https://ianhussey.github.io/sced/reference/sced_sensitivity.md)
  for an autocorrelation of 0.
  [`sced_sensitivity()`](https://ianhussey.github.io/sced/reference/sced_sensitivity.md)
  now also returns intervals for extremely large effects, which were
  previously `NA`.
- [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  now also returns a 95% prediction interval, for the change of a new
  participant.
- [`sced_plot_brinley()`](https://ianhussey.github.io/sced/reference/sced_plot_brinley.md)
  now draws this prediction interval, and the 95% confidence interval of
  each participant’s change, by default. Use
  `show_prediction_interval = FALSE` and `show_change_interval = FALSE`
  to leave them out.
- New article, [Intervals for effect
  sizes](https://ianhussey.github.io/sced/articles/effect-size-intervals.html),
  reports the simulations and compares the results with those of
  SingleCaseES. The package’s tests now check that the two agree.

## sced 0.7.0

The first version prepared for CRAN. Results are unchanged.

- New functions to get your data into R.
  [`sced_template()`](https://ianhussey.github.io/sced/reference/sced_template.md)
  saves an Excel or .csv template to fill in.
  [`sced_read()`](https://ianhussey.github.io/sced/reference/sced_read.md)
  loads and checks the file, and says which rows to look at if something
  is wrong. A new article, [Enter your
  data](https://ianhussey.github.io/sced/articles/enter-your-data.html),
  is a guide for people who are new to R.
- New function
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  fits one multilevel model to all participants. It can include a shared
  trend, or a shared level for each timepoint, which makes use of the
  staggered starts of a multiple baseline design. It returns the code of
  the model, so that you can extend it.
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  and
  [`sced_plot_brinley()`](https://ianhussey.github.io/sced/reference/sced_plot_brinley.md)
  warn if you do not choose how to account for time.
- New function
  [`sced_randomization_test()`](https://ianhussey.github.io/sced/reference/sced_randomization_test.md)
  tests for an effect in multiple baseline studies in which participants
  were randomly assigned to their starts. It needs no assumptions about
  trends or autocorrelation.
- New article, [From SCED to multilevel
  modeling](https://ianhussey.github.io/sced/articles/multilevel-models.html),
  introduces multilevel models to users of the two step analysis.
- The documentation now warns that
  [`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md)
  often gives false positives when scores change over time for other
  reasons, and recommends
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
  when participants started the intervention at different timepoints.
- New function
  [`sced_plot_brinley()`](https://ianhussey.github.io/sced/reference/sced_plot_brinley.md)
  draws a modified Brinley plot, which shows every participant’s change
  between phases in one panel. The mean change and its 95% confidence
  interval come from
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md),
  and can be adjusted for time. The plot can also show every score, the
  smallest change that would matter, which side is an improvement, a
  clinical cutoff, and which participants’ changes were significant.
  `compare = "baseline"` plots the two halves of phase A instead, to
  check whether scores were already changing before the intervention.
- [`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md)
  has a new option, `stepped_phase_change = TRUE`, which joins the phase
  change lines of neighbouring panels into one stepped line. This is a
  common way to show the staggered starts of a multiple baseline design.
  The default plot is unchanged.
- New title and description, which are no longer limited to A-B designs.
  The functions still analyse A-B designs only.
- `citation("sced")` now gives the recommended citation.
- The license is now in the format that CRAN requires. It is still the
  MIT license.
- The package now uses withr to restore your session’s random number
  generator.
- The examples of
  [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
  and
  [`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md)
  use fewer resamples, so that they run quickly.

## sced 0.6.0

- [`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md)
  now also pools Ruscio’s A. It returns the mean A across participants,
  with a 95% confidence interval that stays between 0 and 1 and a *p*
  value, in `meta_analysed_ruscios_A` and as text in `meta_ruscios_A`.
  The results for Hedges’ g are unchanged. Participants have equal
  weights by default. Use `ruscios_A_weights = "random_effects"` to
  weight by the number of data points and the variation between
  participants.
- New article, [Pooling Ruscio’s
  A](https://ianhussey.github.io/sced/articles/pooling-ruscios-a.html),
  compares this method with the alternatives in simulations. It is
  linked from the help pages.

## sced 0.5.0

- The package is now called `sced`, in lower case. Use
  [`library(sced)`](https://github.com/ianhussey/sced), and change
  `SCED::` to `sced::` in existing code. The old version stays installed
  under its old name until you run `remove.packages("SCED")`. On
  computers whose file system ignores case, which includes most Macs and
  Windows computers, do this before you install the new version. The
  functions are unchanged.

## sced 0.4.0

- New function
  [`sced_sensitivity()`](https://ianhussey.github.io/sced/reference/sced_sensitivity.md)
  recalculates each participant’s *p* value and Hedges’ g under a range
  of assumed autocorrelations, and returns how strong autocorrelation
  would have to be for the result to no longer be significant.
- New function
  [`sced_autocorrelation()`](https://ianhussey.github.io/sced/reference/sced_autocorrelation.md)
  estimates autocorrelation, pooled across participants.
- [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
  returns a new column, `autocorrelation`, with the estimate for each
  participant. Its other results are unchanged.
- The documentation now covers how to check for autocorrelation, and
  when to use the scdhlm package instead.

## sced 0.3.0

This version changes some results. Report which version you used.

### Changes to results

- [`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md)
  has new defaults. It uses the Knapp-Hartung method for confidence
  intervals and *p* values, and analytic sampling variances evaluated at
  the mean effect. In simulations of short phases, the previous method
  underestimated large effects, and its intervals were too narrow when
  effects differed between participants. Use
  `variance = "bootstrap", test = "z"` for the previous method. See
  [`vignette("analytic-choices")`](https://ianhussey.github.io/sced/articles/analytic-choices.md).
- [`power_meta()`](https://ianhussey.github.io/sced/reference/power_meta.md)
  now treats `tau2` as the variance between participants, as documented.
  It was previously treated as a multiple of the sampling variance, so
  power was wrong if you supplied the tau^2 from a meta-analysis. Use
  the new `heterogeneity_ratio` argument to supply a multiple. Power is
  now for the Knapp-Hartung test by default, which is lower than for the
  z test when there are few participants.
- `sced_analysis(invert_effect_sizes = TRUE)` now also inverts
  `median_difference`. Previously it had the opposite sign to the other
  effect sizes.
- Confidence intervals on trends now use the t distribution. They were
  too narrow, especially in short phases.
- Trends are now calculated in order of `Timepoint`. They previously
  used the order of the rows.
- Permutation *p* values now count the observed data as one of the
  permutations, so they are never exactly zero.
- `assess_deviation_outliers` now compares participants on the log scale
  with a variance suited to median absolute deviations. It flags only
  unusually variable baselines, and no longer unusually stable ones.
- Hedges’ g is now `NA`, with a warning, when scores differ between
  phases but do not vary within them. It was previously reported as 0.
  When all scores are identical it is still 0, but its standard error
  and interval are now `NA`.

### Bug fixes

- `sced_meta_analysis(baseline_variance_exclude_outliers = TRUE)` had no
  effect. It now excludes the flagged participants.
- `sced_analysis(adjust_probability_ceiling = TRUE)` replaced the
  standard error of Hedges’ g with its lower confidence limit. This
  argument is now deprecated and has no effect.
- [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
  no longer drops `deviation_A_likely_outlier` when
  `invert_effect_sizes = TRUE`.
- `format_pval_better(0.0001)` returned “= 1e-04”, and now returns “=
  .0001”.
- [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
  and
  [`ruscios_A_boot()`](https://ianhussey.github.io/sced/reference/ruscios_A_boot.md)
  no longer reset the seed of your R session.

### Other changes

- [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
  returns `p` as a number and not as text. Use
  [`format_pval_better()`](https://ianhussey.github.io/sced/reference/format_pval_better.md)
  to format it. `deviation_A_likely_outlier` is `TRUE` or `FALSE`, or
  `NA` if it was not assessed, and is always included.
- [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
  has a `seed` argument, so all of its results are reproducible.
- [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
  and
  [`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md)
  check the data, and report problems such as missing columns or phases.
- [`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md)
  also returns the median Ruscio’s A across participants.
- [`simulate_data()`](https://ianhussey.github.io/sced/reference/simulate_data.md)
  can simulate autocorrelated data. It no longer uses the simstudy
  package, so a given seed produces different data than before.
- The package no longer depends on broom, finalfit, forcats, purrr,
  simstudy, or stringr. It now requires R 4.1.0 or later.
- New website, vignettes, and tests. Read
  [`vignette("uses-and-misuses")`](https://ianhussey.github.io/sced/articles/uses-and-misuses.md)
  for what A-B designs can and cannot show.

## sced 0.2.2

- Fixed the direction of Ruscio’s A in
  [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
  and
  [`ruscios_A_boot()`](https://ianhussey.github.io/sced/reference/ruscios_A_boot.md).
  Version 0.2 introduced a bug that reported P(A \> B) rather than the
  documented P(B \> A). Results from versions 0.2 and 0.2.1 should be
  re-run. If you set `invert_effect_sizes = TRUE` only to work around
  this, remove it. Hedges’ g was not affected.
- Confidence intervals on Ruscio’s A now match
  [`RProbSup::A()`](https://rdrr.io/pkg/RProbSup/man/A.html) when phase
  B is entered as its first group, and can no longer fall outside 0 to
  1.
- `n_boots` is now also used for Ruscio’s A, and the `variable` and
  `group` arguments of
  [`ruscios_A_boot()`](https://ianhussey.github.io/sced/reference/ruscios_A_boot.md)
  now work.

## sced 0.2

- Removed meta-analysis of Ruscio’s A effect size. There are too many
  ways for this to go wrong, and too many compromises to be made (e.g.,
  linear probability model has prediction problems, zero-one-inflated
  Beta regression is overly complex and probably requires a switch to
  Bayesian, logit transformations have problems with values at 0 or 1 or
  with no variance, etc).
- Removed the adjust_ceiling options from
  [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md),
  as this was an attempted solution to the problem of 0 or 1 values of
  Ruscio’s A.

# sced: Planning and Analysis of Single Case Experimental Designs

Plans, plots, and analyses Single Case Experimental Designs (SCEDs), in
which each participant is measured repeatedly in different phases, e.g.,
before and after the start of an intervention. These are also called
single-case, single-subject, or N-of-1 designs. Supports A-B designs,
multiple baseline designs, designs that withdraw the intervention, such
as ABAB, and follow-ups. Estimates the mean change across participants,
and each participant's change, with a multilevel model that uses the
method of Kenward and Roger (1997)
[doi:10.2307/2533558](https://doi.org/10.2307/2533558) . The model can
account for changes over time, autocorrelation, and effects that build
up gradually. Multiple baseline designs can also be analysed with the
randomization test of Wampold and Worsham (1986). Effect sizes for each
participant are Ruscio's (2008) A
[doi:10.1037/1082-989X.13.1.19](https://doi.org/10.1037/1082-989X.13.1.19)
, also known as the Non-overlap of All Pairs or the probability of
superiority, and Hedges' g, which can be combined in a meta-analysis if
a multilevel model cannot be used. Plots show each participant's scores
over time, or compare all participants in a modified Brinley plot, as
described by Blampied (2017)
[doi:10.1016/j.beth.2016.09.002](https://doi.org/10.1016/j.beth.2016.09.002)
. To plan a study, simulates its power, and randomly assigns when
participants start the intervention. Also checks baselines for trends
and drafts text for an article. Includes a template for data entry, and
a 'shiny' app for people who do not write code. A difference between
phases shows that scores changed, but not by itself that the
intervention caused the change.

## Details

Use
[`sced_template()`](https://ianhussey.github.io/sced/reference/sced_template.md)
to get an Excel template for your data, and
[`sced_read()`](https://ianhussey.github.io/sced/reference/sced_read.md)
to load it. Use
[`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md)
to plot each participant's data,
[`sced_plot_brinley()`](https://ianhussey.github.io/sced/reference/sced_plot_brinley.md)
to compare all participants' changes in one plot,
[`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md)
to analyse all participants together,
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
to describe each participant's change,
[`sced_design()`](https://ianhussey.github.io/sced/reference/sced_design.md)
to describe the design,
[`sced_plot_residuals()`](https://ianhussey.github.io/sced/reference/sced_plot_residuals.md)
to check the model,
[`sced_changes()`](https://ianhussey.github.io/sced/reference/sced_changes.md)
to compare consecutive phases in designs such as ABAB, and
[`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md)
to combine participants if a multilevel model cannot be used. The
included dataset
[simulated_data](https://ianhussey.github.io/sced/reference/simulated_data.md)
shows the format that data must be in. See
[`vignette("sced")`](https://ianhussey.github.io/sced/articles/sced.md)
for a worked example, or use
[`sced_app()`](https://ianhussey.github.io/sced/reference/sced_app.md)
to plot and analyse data without writing code.

## See also

Useful links:

- <https://github.com/ianhussey/sced>

- <https://ianhussey.github.io/sced/>

- Report bugs at <https://github.com/ianhussey/sced/issues>

## Author

**Maintainer**: Ian Hussey <ian.hussey@unibe.ch>
([ORCID](https://orcid.org/0000-0001-8906-7559)) \[copyright holder\]

Authors:

- Ian Hussey <ian.hussey@unibe.ch>
  ([ORCID](https://orcid.org/0000-0001-8906-7559)) \[copyright holder\]

Other contributors:

- John Ruscio (ruscios_A_boot() is adapted from his code) \[contributor,
  copyright holder\]

# sced: Analysis and Meta-Analysis of Single Case Experimental Designs

Plots and statistical tests for Single Case Experimental Designs
(SCEDs), in which each participant is measured repeatedly in different
phases, e.g., before and after the start of an intervention. For each
participant, provides a permutation test, using the method of Phipson
and Smyth (2010)
[doi:10.2202/1544-6115.1585](https://doi.org/10.2202/1544-6115.1585) ,
and two effect sizes. These are Ruscio's (2008) A
[doi:10.1037/1082-989X.13.1.19](https://doi.org/10.1037/1082-989X.13.1.19)
, also known as the Non-overlap of All Pairs or the probability of
superiority, with the confidence interval of Newcombe (2006)
[doi:10.1002/sim.2324](https://doi.org/10.1002/sim.2324) , and Hedges' g
with a noncentral t confidence interval. Estimates autocorrelation, and
how strong it would have to be to change each participant's result.
Combines participants with the mean Ruscio's A, and with a random
effects meta-analysis of Hedges' g that uses the method of Knapp and
Hartung (2003) [doi:10.1002/sim.1482](https://doi.org/10.1002/sim.1482)
. Approximates the power of this meta-analysis, based on Valentine,
Pigott, and Rothstein (2010)
[doi:10.3102/1076998609346961](https://doi.org/10.3102/1076998609346961)
. Analyses multiple baseline designs with a multilevel model that
accounts for changes over time, using the method of Kenward and Roger
(1997) [doi:10.2307/2533558](https://doi.org/10.2307/2533558) , and with
the randomization test of Wampold and Worsham (1986). A difference
between phases shows that scores changed, but not by itself that the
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
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
to analyse each participant,
[`sced_changes()`](https://ianhussey.github.io/sced/reference/sced_changes.md)
to compare consecutive phases in designs such as ABAB, and
[`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md)
to combine participants. The included dataset
[simulated_data](https://ianhussey.github.io/sced/reference/simulated_data.md)
shows the format that data must be in. See
[`vignette("sced")`](https://ianhussey.github.io/sced/articles/sced.md)
for a worked example.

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

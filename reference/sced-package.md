# sced: Visualization, Analysis, and Meta-Analysis of A-B Single Case Experimental Designs

Plot and analyse data from A-B Single Case Experimental Designs.
Provides permutation tests and effect sizes for each participant,
including Ruscio's (2008) A
[doi:10.1037/1082-989X.13.1.19](https://doi.org/10.1037/1082-989X.13.1.19)
, which is also known as the Non-overlap of All Pairs or the probability
of superiority, and Hedges' g. Effects can be combined across
participants with a random effects meta-analysis of Hedges' g, and with
the mean Ruscio's A.

## Details

Use
[`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md)
to plot data,
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
to analyse each participant, and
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

**Maintainer**: Ian Hussey <ian.hussey@icloud.com>

Other contributors:

- John Ruscio (ruscios_A_boot() is adapted from his code) \[contributor,
  copyright holder\]

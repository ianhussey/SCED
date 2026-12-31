# Open the app, to plot and analyse data without writing code

Opens an app in your web browser or RStudio. It loads an Excel or .csv
file, plots each participant, and estimates the mean change across
participants with a multilevel model and a modified Brinley plot. It
covers the package's defaults and the most common options. For anything
else, use the functions directly.

## Usage

``` r
sced_app()
```

## Value

A Shiny app object, which opens the app when it is printed.

## Details

The app has two screens:

- **Data:** download the template, and load your file. This uses
  [`sced_template()`](https://ianhussey.github.io/sced/reference/sced_template.md)
  and
  [`sced_read()`](https://ianhussey.github.io/sced/reference/sced_read.md).
  You also say how to handle changes over time, and whether you expect
  scores to change at once or gradually, because this can change the
  conclusion. Decide before you look at the results. If you look at more
  than one model, the app lists them all.

- **Results:** the mean change and each participant's change, as tables
  and in the plots of
  [`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md)
  and
  [`sced_plot_brinley()`](https://ianhussey.github.io/sced/reference/sced_plot_brinley.md).
  All of these come from one multilevel model, fitted with
  [`sced_multilevel()`](https://ianhussey.github.io/sced/reference/sced_multilevel.md).
  The effect sizes of
  [`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md),
  which are not adjusted for time, are left out unless you ask for them.
  Below these are a check of the model
  ([`sced_plot_residuals()`](https://ianhussey.github.io/sced/reference/sced_plot_residuals.md)),
  text for your article, and a table of the design
  ([`sced_design()`](https://ianhussey.github.io/sced/reference/sced_design.md)).

Plots can be downloaded as images, and tables of results as .csv files,
and the text for your article as a .txt file. You can also download a
Quarto document with the R code for the same results.

The same app is on the [website](https://ianhussey.github.io/sced/app/),
where it runs in your browser and does not need R.

The app runs on your computer, and your data is not sent anywhere. Press
Escape or the stop button in R to close it.

The app needs the shiny, bslib, and zip packages, which are not
installed with sced: `install.packages(c("shiny", "bslib", "zip"))`.

## See also

[`vignette("sced")`](https://ianhussey.github.io/sced/articles/sced.md)
for the same steps in R code.

## Examples

``` r
if (FALSE) { # interactive()
sced_app()
}
```

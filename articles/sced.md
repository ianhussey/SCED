# Analysing A-B Single Case Experimental Designs with sced

This vignette works through an analysis from raw data to a
meta-analysis. Before you start, read
[`vignette("uses-and-misuses")`](https://ianhussey.github.io/sced/articles/uses-and-misuses.md):
a single baseline A-B design cannot tell you whether an intervention
caused a change. For the reasoning behind the methods, and their limits,
see
[`vignette("analytic-choices")`](https://ianhussey.github.io/sced/articles/analytic-choices.md).

``` r

library(sced)
```

## Format your data

Data must have one row per participant per timepoint, with these four
columns:

- `Participant`: an identifier.
- `Timepoint`: a number that orders the measurements within a
  participant.
- `Score`: the dependent variable, as a number.
- `Condition`: “A” before the intervention and “B” after it.

The package includes an example dataset, `simulated_data`.

``` r

head(simulated_data)
```

    ##   Timepoint Score Participant Condition
    ## 1         1  0.36           1         A
    ## 2         2  0.57           1         A
    ## 3         3  3.52           1         A
    ## 4         4  1.26           1         A
    ## 5         5 -0.21           1         A
    ## 6         6 -0.36           1         A

If your data is in a .csv file, load it with
[`read.csv()`](https://rdrr.io/r/utils/read.table.html) and rename its
columns to match.

## Plot each participant

Vertical dotted lines mark the start of the intervention, dashed lines
are the median of each phase, and straight solid lines are the linear
trend within each phase.

``` r

sced_plot(simulated_data)
```

![](sced_files/figure-html/unnamed-chunk-4-1.png)

The plot is a ggplot object, so you can change it further, e.g., with
`sced_plot(simulated_data) + ggplot2::ylab("Symptom severity")`.

## Analyse each participant

``` r

results <- sced_analysis(simulated_data)
```

This returns one row per participant. The main results are the *p* value
of a permutation test, and three effect sizes.

``` r

results[c("Participant", "p", "median_difference",
          "ruscios_A", "ruscios_A_ci_lwr", "ruscios_A_ci_upr",
          "hedges_g", "hedges_g_ci_lwr", "hedges_g_ci_upr")] |>
  transform(p = format_pval_better(p)) |>
  round_df(2) |>
  knitr::kable(col.names = c("Participant", "p", "Median difference",
                             "Ruscio's A", "Lower", "Upper", "Hedges' g", "Lower", "Upper"))
```

| Participant | p | Median difference | Ruscio’s A | Lower | Upper | Hedges’ g | Lower | Upper |
|---:|:---|---:|---:|---:|---:|---:|---:|---:|
| 1 | = .0118 | 1.81 | 0.80 | 0.47 | 0.94 | 1.04 | -0.02 | 2.13 |
| 2 | \< .0001 | 2.42 | 0.89 | 0.49 | 0.98 | 1.89 | 0.67 | 3.22 |
| 3 | \< .0001 | 1.59 | 0.92 | 0.75 | 0.98 | 1.71 | 0.99 | 2.37 |
| 4 | = .0022 | 1.67 | 0.84 | 0.60 | 0.95 | 1.16 | 0.22 | 2.06 |
| 5 | \< .0001 | 2.75 | 0.96 | 0.78 | 1.00 | 2.17 | 1.34 | 2.91 |
| 6 | \< .0001 | 2.15 | 0.95 | 0.80 | 0.99 | 2.17 | 1.24 | 3.20 |

For participant 2, for example, the median score was 2.42 points higher
in phase B than in phase A. There was a 89% chance that a randomly
selected score from phase B was higher than one from phase A. The *p*
value was \< .0001.

If your intervention is meant to decrease scores, use
`sced_analysis(data, invert_effect_sizes = TRUE)`, so that positive
effects mean improvement.

### Check the baselines

Differences between phases are difficult to interpret if scores were
already changing during the baseline. The `trend_A` column is the slope
of the ranked scores on time. Values near 1 or -1 are strong trends.

``` r

results[c("Participant", "trend_A", "trend_A_ci_lwr", "trend_A_ci_upr", "deviation_A")] |>
  round_df(2) |>
  knitr::kable(col.names = c("Participant", "Baseline trend", "Lower", "Upper",
                             "Baseline median absolute deviation"))
```

| Participant | Baseline trend | Lower | Upper | Baseline median absolute deviation |
|------------:|---------------:|------:|------:|-----------------------------------:|
|           1 |          -0.58 | -1.24 |  0.09 |                               0.53 |
|           2 |           0.14 | -0.67 |  0.95 |                               0.86 |
|           3 |           0.36 | -0.20 |  0.92 |                               1.25 |
|           4 |           0.04 | -0.56 |  0.64 |                               0.79 |
|           5 |           0.17 | -0.31 |  0.66 |                               1.68 |
|           6 |           0.05 | -0.44 |  0.54 |                               0.52 |

Intervals on trends are wide when there are few timepoints, so a
baseline without a significant trend is not evidence that there was no
trend.

### Check for autocorrelation

The *p* values and intervals above assume that measurements are
independent of one another. Measurements of one person are often
positively autocorrelated, i.e., more similar the closer together they
are, which makes *p* values too small.

[`sced_autocorrelation()`](https://ianhussey.github.io/sced/reference/sced_autocorrelation.md)
estimates this, pooled across participants. An estimate of 0 means that
adjacent measurements are no more similar than others in the same phase.

``` r

sced_autocorrelation(simulated_data)
```

    ## # A tibble: 1 × 4
    ##   participants autocorrelation autocorrelation_ci_lwr autocorrelation_ci_upr
    ##          <int>           <dbl>                  <dbl>                  <dbl>
    ## 1            6          0.0196                 -0.174                  0.213

Even the pooled estimate is often imprecise.
[`sced_sensitivity()`](https://ianhussey.github.io/sced/reference/sced_sensitivity.md)
therefore shows how strong autocorrelation would have to be for each
participant’s result to no longer be significant.

``` r

sensitivity <- sced_sensitivity(simulated_data)
sensitivity$tipping_points
```

    ## # A tibble: 6 × 2
    ##   Participant tipping_point
    ##         <dbl>         <dbl>
    ## 1           1          0.27
    ## 2           2          0.71
    ## 3           3          0.46
    ## 4           4          0.37
    ## 5           5          0.52
    ## 6           6          0.74

Participant 1’s result would no longer be significant if autocorrelation
were 0.27 or higher, so it is less robust than participant 6’s, for whom
this is 0.74. The *p* values, effect sizes and intervals under each
assumption are in `sensitivity$results`:

``` r

subset(sensitivity$results, Participant == 1) |>
  round_df(2) |>
  knitr::kable(col.names = c("Participant", "Autocorrelation", "p", "Hedges' g", "Lower", "Upper"))
```

| Participant | Autocorrelation |    p | Hedges’ g | Lower | Upper |
|------------:|----------------:|-----:|----------:|------:|------:|
|           1 |             0.0 | 0.01 |      1.04 |  0.25 |  1.86 |
|           1 |             0.2 | 0.03 |      1.01 |  0.09 |  1.96 |
|           1 |             0.4 | 0.11 |      0.86 | -0.20 |  1.95 |
|           1 |             0.6 | 0.32 |      0.59 | -0.58 |  1.78 |

## Meta-analyse across participants

[`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md)
fits a random effects meta-analysis to the Hedges’ g values, and returns
text that reports the results.

``` r

meta <- sced_meta_analysis(results)
```

- Meta analysis: N = 6, unstandardized effect size (median
  median-difference) = 1.98, median Ruscio’s A = 0.90, Hedges’ g = 1.68,
  95% CI \[1.17, 2.20\], 95% PI \[0.90, 2.47\], p = .0004
- Heterogeneity tests: Q(df = 5) = 6.49, p = .2613, tau^2 = 0.05, I^2 =
  22.64, H^2 = 1.29

The mean Ruscio’s A across participants is also returned:

- Meta analysis: N = 6, mean Ruscio’s A = 0.89, 95% CI \[0.81, 0.94\], p
  = .0005

This is the chance that a randomly selected score from phase B is higher
than one from phase A, for the average participant.
[`vignette("pooling-ruscios-a")`](https://ianhussey.github.io/sced/articles/pooling-ruscios-a.md)
explains how it is calculated.

For Hedges’ g, the confidence interval (CI) is for the mean effect
across participants. The prediction interval (PI) is for the true effect
in a new participant, so it is wider when effects differ between
participants.

The fitted model can be passed to metafor’s functions, e.g., to draw a
forest plot.

``` r

metafor::forest(meta$model_fit,
                xlab = "Hedges' g",
                addpred = TRUE,
                header = c("Participant", "Hedges' g [95% CI]"))
```

![](sced_files/figure-html/unnamed-chunk-13-1.png)

The participants’ intervals in the forest plot come from the
meta-analysis’s sampling variances, so they differ somewhat from the
bootstrapped intervals that
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
returns.

### Sensitivity analyses

You can check whether conclusions depend on participants with a baseline
trend:

``` r

sced_meta_analysis(results, baseline_trend_exclusion_criterion = 0.5)$meta_effect_size
```

    ## [1] "Meta analysis: N = 5, unstandardized effect size (median median-difference) = 2.15, median Ruscio's A = 0.92, Hedges' g = 1.81, 95% CI [1.28, 2.33], 95% PI [1.28, 2.33], p = .0007"

Or on participants whose baseline was unusually variable:

``` r

results_outliers <- sced_analysis(simulated_data, assess_deviation_outliers = TRUE)
results_outliers[c("Participant", "deviation_A", "deviation_A_likely_outlier")]
```

    ## # A tibble: 6 × 3
    ##   Participant deviation_A deviation_A_likely_outlier
    ##         <dbl>       <dbl> <lgl>                     
    ## 1           1       0.534 FALSE                     
    ## 2           2       0.860 FALSE                     
    ## 3           3       1.25  FALSE                     
    ## 4           4       0.786 FALSE                     
    ## 5           5       1.68  TRUE                      
    ## 6           6       0.519 FALSE

``` r

sced_meta_analysis(results_outliers, baseline_variance_exclude_outliers = TRUE)$meta_effect_size
```

    ## [1] "Meta analysis: N = 5, unstandardized effect size (median median-difference) = 1.81, median Ruscio's A = 0.89, Hedges' g = 1.59, 95% CI [0.99, 2.19], 95% PI [0.73, 2.45], p = .0018"

Choose exclusion criteria before looking at the results, and report the
analysis with all participants too.

## Plan a study

[`power_meta()`](https://ianhussey.github.io/sced/reference/power_meta.md)
approximates the power of the meta-analysis. `tau2` is the variance of
true effects between participants, on the same scale as the tau² that
[`sced_meta_analysis()`](https://ianhussey.github.io/sced/reference/sced_meta_analysis.md)
reports.

``` r

power_meta(yi = 1,       # mean Hedges' g to detect
           ni = 15,      # data points per phase
           k = 6,        # participants
           tau2 = 0.25)  # variance between participants
```

    ## [1] 0.8677076

If you have no estimate of tau², use `heterogeneity_ratio` for
conventional levels of heterogeneity instead: 0.33 is small, 1 is
moderate, and 3 is large.

[`simulate_data()`](https://ianhussey.github.io/sced/reference/simulate_data.md)
creates data that you can use to try out an analysis before you collect
or look at the real data.

``` r

set.seed(42)
simulate_data(participants = 2, timepoints_a = 10, timepoints_b = 10, cohens_d = 2)
```

    ## # A tibble: 40 × 4
    ##    Timepoint Score Participant Condition
    ##        <int> <dbl>       <int> <chr>    
    ##  1         1  1.37           1 A        
    ##  2         2 -0.56           1 A        
    ##  3         3  0.36           1 A        
    ##  4         4  0.63           1 A        
    ##  5         5  0.4            1 A        
    ##  6         6 -0.11           1 A        
    ##  7         7  1.51           1 A        
    ##  8         8 -0.09           1 A        
    ##  9         9  2.02           1 A        
    ## 10        10 -0.06           1 A        
    ## # ℹ 30 more rows

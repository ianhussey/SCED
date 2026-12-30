# Simulate SCED data

Simulates normally distributed scores with a standard deviation of 1
within each phase, and a mean that is `cohens_d` higher in condition B
than in condition A.

## Usage

``` r
simulate_data(
  participants = 10,
  timepoints_a = 15,
  timepoints_b = 15,
  cohens_d = 1.5,
  autocorrelation = 0,
  design = "AB"
)
```

## Arguments

- participants:

  Number of participants.

- timepoints_a:

  Number of timepoints in each phase A.

- timepoints_b:

  Number of timepoints in each phase B.

- cohens_d:

  The true effect size, which is the same for all participants. The
  default of 1.5 corresponds to a Ruscio's A of about .86.

- autocorrelation:

  Correlation between the errors of adjacent timepoints (first order
  autoregressive), between -1 and 1. The default of 0 means that
  timepoints are independent.

- design:

  The order of the phases, starting with A and alternating, e.g.,
  `"AB"`, `"ABA"`, or `"ABAB"`. The effect is the same in every phase B,
  and wears off at once.

## Value

A tibble with the columns `Timepoint`, `Score`, `Participant`, and
`Condition`, in the format required by
[`sced_analysis()`](https://ianhussey.github.io/sced/reference/sced_analysis.md)
and
[`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md).

## Examples

``` r
set.seed(42)
simulate_data(participants = 2, timepoints_a = 5, timepoints_b = 5, cohens_d = 1.5)
#> # A tibble: 20 × 4
#>    Timepoint Score Participant Condition
#>        <int> <dbl>       <int> <chr>    
#>  1         1  1.37           1 A        
#>  2         2 -0.56           1 A        
#>  3         3  0.36           1 A        
#>  4         4  0.63           1 A        
#>  5         5  0.4            1 A        
#>  6         6  1.39           1 B        
#>  7         7  3.01           1 B        
#>  8         8  1.41           1 B        
#>  9         9  3.52           1 B        
#> 10        10  1.44           1 B        
#> 11         1  1.3            2 A        
#> 12         2  2.29           2 A        
#> 13         3 -1.39           2 A        
#> 14         4 -0.28           2 A        
#> 15         5 -0.13           2 A        
#> 16         6  2.14           2 B        
#> 17         7  1.22           2 B        
#> 18         8 -1.16           2 B        
#> 19         9 -0.94           2 B        
#> 20        10  2.82           2 B        

# the intervention is withdrawn and reintroduced
sced_plot(simulate_data(participants = 2, timepoints_a = 5, timepoints_b = 5, design = "ABAB"))
```

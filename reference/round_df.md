# Round all numeric columns of a data frame

Halves are rounded up, unlike in base R's
[`round()`](https://rdrr.io/r/base/Round.html), and negative halves are
rounded down, e.g., -0.125 to -0.13. Columns that are not numeric are
left as they are.

## Usage

``` r
round_df(df, digits = 3)
```

## Arguments

- df:

  Data frame to be rounded.

- digits:

  Number of decimal places to round to.

## Value

The data frame, with rounded numeric columns.

## Examples

``` r
round_df(data.frame(id = "a", x = 0.125), digits = 2)
#>   id    x
#> 1  a 0.13
```

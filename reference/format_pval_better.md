# Format p values for reporting

Rounds *p* values to at most four decimal places, removes the leading
zero, and adds the (in)equality sign.

## Usage

``` r
format_pval_better(p)
```

## Arguments

- p:

  Numeric vector of p values.

## Value

A character vector.

## Examples

``` r
format_pval_better(c(0.00000001, 0.0001, 0.01, 0.7, 1))
#> [1] "< .0001" "= .0001" "= .01"   "= .70"   "> .9999"
```

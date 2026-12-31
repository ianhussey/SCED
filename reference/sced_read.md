# Load your data from an Excel or .csv file

Reads a file with one row per participant per timepoint, checks it, and
returns it in the format that the rest of the package needs. If
something is wrong, the error says which rows to look at. Use
[`sced_template()`](https://ianhussey.github.io/sced/reference/sced_template.md)
to get an empty file to fill in.

## Usage

``` r
sced_read(file, sheet = 1)
```

## Arguments

- file:

  Name of a file that ends in `.xlsx`, `.xls`, or `.csv`. If it is not
  in your working directory, include its folder, or use
  [`file.choose()`](https://rdrr.io/r/base/file.choose.html) to pick it
  in a window.

- sheet:

  For Excel files, the name or number of the sheet to read.

## Value

A data frame with the columns `Participant`, `Timepoint`, `Score`, and
`Condition`.

## Details

The file needs the columns `Participant`, `Timepoint`, `Score`, and
`Condition`, with their names in the first row. Upper and lower case,
and spaces around names and values, do not matter. Other columns are
ignored, with a warning if one seems to say which arm of a trial each
participant was in. Rows without a score are removed, with a message.

Files saved in countries that use decimal commas are supported,
including .csv files that are separated by semicolons.

## See also

[`sced_template()`](https://ianhussey.github.io/sced/reference/sced_template.md)
for an empty file to fill in, and
[`sced_plot()`](https://ianhussey.github.io/sced/reference/sced_plot.md)
to plot the data.

## Examples

``` r
# an example of a finished file, which is included in the template
template <- system.file("extdata", "sced_template.xlsx", package = "sced")
data <- sced_read(template, sheet = "Example")
#> Read 16 scores from 2 participant(s).
data
#> # A tibble: 16 × 4
#>    Participant Timepoint Score Condition
#>    <chr>           <dbl> <dbl> <chr>    
#>  1 P1                  1    14 A        
#>  2 P1                  2    15 A        
#>  3 P1                  3    13 A        
#>  4 P1                  4    16 A        
#>  5 P1                  5    11 B        
#>  6 P1                  6     9 B        
#>  7 P1                  7    10 B        
#>  8 P1                  8     8 B        
#>  9 P2                  1    20 A        
#> 10 P2                  2    18 A        
#> 11 P2                  3    19 A        
#> 12 P2                  4    21 A        
#> 13 P2                  5    19 A        
#> 14 P2                  6    20 A        
#> 15 P2                  7    15 B        
#> 16 P2                  8    13 B        

# choose your own file in a window. If it is in your working directory, you can
# give its name instead, e.g., sced_read("my_data.xlsx")
if (interactive()) {
  data <- sced_read(file.choose())
}
```

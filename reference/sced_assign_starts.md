# Randomly assign participants to starts of the intervention

For multiple baseline studies. Decides at random which participant
starts phase B at which timepoint. Do this before the study begins, and
keep to it. Random assignment is what makes
[`sced_randomization_test()`](https://ianhussey.github.io/sced/reference/sced_randomization_test.md)
valid, and a stronger design than starting each participant when their
baseline looks stable.

## Usage

``` r
sced_assign_starts(participants, starts, seed = NULL)
```

## Arguments

- participants:

  Names or numbers of the participants, or how many there are.

- starts:

  The timepoints at which phase B can start, i.e., the first timepoint
  of phase B. Choose them so that there are enough timepoints before the
  first start and after the last.

- seed:

  Seed for the random assignment, so that you can show later how it was
  made. If `NULL`, one is chosen at random. Either way it is returned,
  so report it. Do not try several seeds until you like the result.

## Value

A data frame with one row per participant, and the columns
`Participant`, `start` (the first timepoint of phase B), and `seed`.

## Details

If there are fewer starts than participants, several participants share
a start, and each start is used equally often, or as close to that as
possible. The more different starts there are, the more ways there are
to assign participants, and the smaller the *p* values that the
randomization test can produce. There is a warning if it could not reach
.05.

## See also

[`sced_randomization_test()`](https://ianhussey.github.io/sced/reference/sced_randomization_test.md)
to analyse the data, and
[`sced_power()`](https://ianhussey.github.io/sced/reference/sced_power.md)
to check whether the design has enough participants and timepoints.

## Examples

``` r
sced_assign_starts(participants = c("P01", "P02", "P03", "P04", "P05"),
                   starts = c(6, 8, 10, 12, 14), seed = 20)
#>   Participant start seed
#> 1         P01    10   20
#> 2         P02    12   20
#> 3         P03     8   20
#> 4         P04     6   20
#> 5         P05    14   20
```

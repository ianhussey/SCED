# Simulated A-B SCED data

Data simulated with a true Cohen's d of 1.5 for all participants.

## Usage

``` r
simulated_data
```

## Format

A tibble with 180 rows and 4 columns. There are 6 participants with 30
timepoints each, who differ in when phase B starts.

- Timepoint:

  Integer order of the measurements within each participant.

- Score:

  The dependent variable.

- Participant:

  Participant identifier.

- Condition:

  "A" before the intervention and "B" after it.

## Source

Simulated in R.

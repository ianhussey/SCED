# Enter your data

The easiest way to get your data into R is to fill in the package’s
Excel template. You do not need to know how to import or reshape data.

**[Download the Excel
template](https://github.com/ianhussey/sced/raw/master/inst/extdata/sced_template.xlsx)**,
or save a copy from R:

``` r

library(sced)

sced_template("my_data.xlsx")
```

This saves an empty file, and shows you where it is.

## Fill it in

Enter your data in the sheet called Data. Use **one row for each
measurement**: if a participant was measured 20 times, they have 20
rows. The sheet called Example shows what it should look like:

| Participant | Timepoint | Score | Condition |
|:------------|----------:|------:|:----------|
| P1          |         1 |    14 | A         |
| P1          |         2 |    15 | A         |
| P1          |         3 |    13 | A         |
| P1          |         4 |    16 | A         |
| P1          |         5 |    11 | B         |
| P1          |         6 |     9 | B         |
| P1          |         7 |    10 | B         |
| P1          |         8 |     8 | B         |

- **Participant:** a name or number that identifies the participant,
  repeated in every one of their rows. Do not use real names.
- **Timepoint:** a number that gives the order of the measurements, such
  as 1, 2, 3.
- **Score:** the outcome, as a number. Leave it empty if it is missing.
  Do not use a number such as 99 for missing scores, as it would be
  analysed as a real score.
- **Condition:** A before the intervention, and B after it started. If
  it was withdrawn, as in an ABAB design, write A again from then on. If
  you measured participants again some time later, write FU for this
  follow-up.

If your data is already in another file, you can copy and paste it into
these columns.

## Load it

Save the file, and load it:

``` r

my_data <- sced_read("my_data.xlsx")
```

If R cannot find the file, pick it in a window instead:

``` r

my_data <- sced_read(file.choose())
```

[`sced_read()`](https://ianhussey.github.io/sced/reference/sced_read.md)
checks your data. If something is wrong, it tells you which rows of the
file to look at:

    ## Error:
    ## ! Score must be a number, but is something else in row 4: "missing". Leave the score empty if it is missing.

You do not have to use the template.
[`sced_read()`](https://ianhussey.github.io/sced/reference/sced_read.md)
loads any Excel or .csv file that has these four columns, including .csv
files with semicolons and decimal commas.

## Or use the app

You can also load the file, plot it, and analyse it without writing any
code, in [the app](https://ianhussey.github.io/sced/app/). It runs in
your browser, and your data never leaves your computer. To open the same
app from R:

``` r

install.packages(c("shiny", "bslib", "zip"))

sced_app()
```

## Check it

Plot your data, to see that it is what you expect:

``` r

sced_plot(my_data, level = "none")
```

`level = "none"` draws only the scores, without any analysis.

You are now ready to analyse it. Continue with the [worked
example](https://ianhussey.github.io/sced/articles/sced.html), and use
`my_data` wherever it says `simulated_data`.

# Save a template to enter your data in

Saves an empty file with the columns that this package needs. Fill it in
with Excel or another spreadsheet program, and then load it with
[`sced_read()`](https://ianhussey.github.io/sced/reference/sced_read.md).

## Usage

``` r
sced_template(file, overwrite = FALSE)
```

## Arguments

- file:

  Name of the file to save, ending in `.xlsx` or `.csv`. It is saved in
  your working directory, unless you include a folder. The full location
  is shown afterwards.

- overwrite:

  If `TRUE`, replace the file if it already exists. **This deletes any
  data in it.**

## Value

The location of the file, invisibly.

## Details

The Excel version also has a sheet with an example, and one with
instructions. The .csv version only has the names of the columns. Prefer
the Excel version: depending on your computer's language, Excel may not
split .csv files into columns correctly.

If you do not use R to enter data, you can also [download the Excel
template](https://github.com/ianhussey/sced/raw/master/inst/extdata/sced_template.xlsx).

## See also

[`sced_read()`](https://ianhussey.github.io/sced/reference/sced_read.md)
to load the file once you have filled it in.

## Examples

``` r
# save to a temporary folder. Use, e.g., "my_data.xlsx" to save to your working directory
file <- file.path(tempdir(), "my_data.xlsx")
sced_template(file)
#> Saved a template to /tmp/RtmpX9IpdI/my_data.xlsx
#> Fill it in, save it, and load it with sced_read("/tmp/RtmpX9IpdI/my_data.xlsx").
```

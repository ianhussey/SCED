## Submission

This is a new submission.

## Test environments

* Ubuntu 24.04, R 4.6.2 (local)
* Ubuntu, R-devel, R-release, and the previous R release (GitHub Actions)
* macOS and Windows, R-release (GitHub Actions)

## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.
* "Possibly misspelled words in DESCRIPTION". These are spelled correctly: Blampied, Kenward, Ruscio, Wampold, and
  Worsham are cited authors, a Brinley plot is a type of scatter plot, ABAB is a design, and SCEDs is the standard abbreviation of Single
  Case Experimental Designs.

## Notes

ruscios_A_boot() is adapted from code in the CRAN package 'RProbSup' by John Ruscio, under the MIT license. He is listed
as a contributor and copyright holder in Authors@R, and his license notice is in inst/COPYRIGHTS.

The app of sced_app() needs shiny, bslib, and zip, which are in Suggests. It is opened only if the user calls the
function, so its example runs only in interactive sessions. The package passes its check without the packages in Suggests.

Some slower tests, mostly of the app, are skipped on CRAN. They run on GitHub Actions.

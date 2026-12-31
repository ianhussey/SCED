#' Open the app, to plot and analyse data without writing code
#'
#' Opens an app in your web browser or RStudio. It loads an Excel or .csv file, plots each participant, and estimates the
#' mean change across participants with a multilevel model and a modified Brinley plot. It covers the package's defaults
#' and the most common options. For anything else, use the functions directly.
#'
#' The app has two screens:
#'
#' * **Data:** download the template, and load your file. This uses [sced_template()] and [sced_read()]. You also say how
#' to handle changes over time, and whether you expect scores to change at once or gradually, because this can change the
#' conclusion. Decide before you look at the results. If you look at more than one model, the app lists them all.
#' * **Results:** the mean change and each participant's change, as tables and in the plots of [sced_plot()] and
#' [sced_plot_brinley()]. All of these come from one multilevel model, fitted with [sced_multilevel()]. The effect sizes of
#' [sced_analysis()], which are not adjusted for time, are left out unless you ask for them. Below these are a check of the model ([sced_plot_residuals()]), text for your
#' article, and a table of the design ([sced_design()]).
#'
#' Plots can be downloaded as images, and tables of results as .csv files, and the text for your article as a .txt file. You can also download a Quarto document
#' with the R code for the same results.
#'
#' The same app is on the [website](https://ianhussey.github.io/sced/app/), where it runs in your browser and does not need R.
#'
#' The app runs on your computer, and your data is not sent anywhere. Press Escape or the stop button in R to close it.
#'
#' The app needs the shiny, bslib, and zip packages, which are not installed with sced:
#' `install.packages(c("shiny", "bslib", "zip"))`.
#'
#' @param app Name of the app to run. `list_apps()` gives the apps that are available. sced has one, `"sced"`.
#' @param ... Passed to [shiny::runApp()], e.g. `launch.browser` or `port`.
#'
#' @return `run_app()` is called to start the app, and returns what [shiny::runApp()] returns once the app is closed.
#' `list_apps()` returns a character vector of app names.
#' @seealso `vignette("sced")` for the same steps in R code.
#' @export
#' @examples
#' list_apps()
#' if (interactive()) {
#'   run_app()
#' }
run_app <- function(app = "sced", ...) {
  app <- match.arg(app, list_apps())
  needed <- c("shiny", "bslib", "zip")
  absent <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
  if (length(absent) > 0) {
    stop("The app needs more packages. Install them with install.packages(c(",
         paste0("\"", absent, "\"", collapse = ", "), ")), and try again.", call. = FALSE)
  }
  shiny::runApp(system.file("apps", app, package = "sced", mustWork = TRUE), display.mode = "normal", ...)
}

#' @rdname run_app
#' @export
list_apps <- function() {
  list.files(system.file("apps", package = "sced"))
}

#' Open the app (deprecated)
#'
#' `sced_app()` was renamed to [run_app()]. It still opens the app, with a warning.
#'
#' @return See [run_app()].
#' @keywords internal
#' @export
sced_app <- function() {
  .Deprecated("run_app")
  run_app()
}

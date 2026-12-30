#' Open the app, to plot and analyse data without writing code
#'
#' Opens an app in your web browser or RStudio. It loads an Excel or .csv file, plots each participant, and estimates the
#' mean change across participants with a multilevel model and a modified Brinley plot. It covers the package's defaults
#' and the most common options. For anything else, use the functions directly.
#'
#' The app has three screens:
#'
#' * **Data:** download the template, and load your file. This uses [sced_template()] and [sced_read()].
#' * **Plot:** each participant's scores over time, from [sced_plot()].
#' * **Mean change:** the model of [sced_multilevel()] and the plot of [sced_plot_brinley()]. You have to choose how to
#' handle changes over time, because this can change the conclusion.
#'
#' The app runs on your computer, and your data is not sent anywhere. Press Escape or the stop button in R to close it.
#'
#' The app needs the shiny and bslib packages, which are not installed with sced:
#' `install.packages(c("shiny", "bslib"))`.
#'
#' @return A Shiny app object, which opens the app when it is printed.
#' @seealso `vignette("sced")` for the same steps in R code.
#' @export
#' @examplesIf interactive() && requireNamespace("shiny", quietly = TRUE) && requireNamespace("bslib", quietly = TRUE)
#' sced_app()
sced_app <- function() {
  needed <- c("shiny", "bslib")
  absent <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
  if (length(absent) > 0) {
    stop("The app needs more packages. Install them with install.packages(c(",
         paste0("\"", absent, "\"", collapse = ", "), ")), and try again.", call. = FALSE)
  }
  shiny::shinyAppDir(system.file("app", package = "sced", mustWork = TRUE))
}

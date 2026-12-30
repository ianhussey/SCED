#' Save a template to enter your data in
#'
#' Saves an empty file with the columns that this package needs. Fill it in with Excel or another spreadsheet program,
#' and then load it with [sced_read()].
#'
#' The Excel version also has a sheet with an example, and one with instructions. The .csv version only has the names of
#' the columns. Prefer the Excel version: depending on your computer's language, Excel may not split .csv files into
#' columns correctly.
#'
#' If you do not use R to enter data, you can also
#' [download the Excel template](https://github.com/ianhussey/sced/raw/master/inst/extdata/sced_template.xlsx).
#'
#' @param file Name of the file to save, ending in `.xlsx` or `.csv`. It is saved in your working directory, unless you
#' include a folder. The full location is shown afterwards.
#' @param overwrite If `TRUE`, replace the file if it already exists. **This deletes any data in it.**
#' @return The location of the file, invisibly.
#' @seealso [sced_read()] to load the file once you have filled it in.
#' @export
#' @examples
#' # save to a temporary folder. Use, e.g., "my_data.xlsx" to save to your working directory
#' file <- file.path(tempdir(), "my_data.xlsx")
#' sced_template(file)
sced_template <- function(file, overwrite = FALSE) {

  if (missing(file) || !is.character(file) || length(file) != 1 || is.na(file)) {
    stop("Give the name of the file to save, e.g., sced_template(\"my_data.xlsx\").", call. = FALSE)
  }
  type <- tolower(tools::file_ext(file))
  if (!type %in% c("xlsx", "csv")) {
    stop("The name of the file must end in .xlsx or .csv, e.g., \"my_data.xlsx\".", call. = FALSE)
  }
  if (file.exists(file) && !isTRUE(overwrite)) {
    stop("\"", file, "\" already exists. Choose another name, or use `overwrite = TRUE` to replace it and lose its ",
         "contents.", call. = FALSE)
  }
  if (!dir.exists(dirname(file))) {
    stop("The folder \"", dirname(file), "\" does not exist.", call. = FALSE)
  }

  template <- system.file("extdata", paste0("sced_template.", type), package = "sced", mustWork = TRUE)
  if (!file.copy(template, file, overwrite = TRUE)) {
    stop("\"", file, "\" could not be saved. Is it open in another program?", call. = FALSE)
  }
  # the installed template may be read-only, and the copy should not be
  Sys.chmod(file, "644")

  location <- normalizePath(file, winslash = "/")
  message("Saved a template to ", location, "\n",
          "Fill it in, save it, and load it with sced_read(\"", file, "\").")
  invisible(location)
}

#' Load your data from an Excel or .csv file
#'
#' Reads a file with one row per participant per timepoint, checks it, and returns it in the format that the rest of the
#' package needs. If something is wrong, the error says which rows to look at. Use [sced_template()] to get an empty file
#' to fill in.
#'
#' The file needs the columns `Participant`, `Timepoint`, `Score`, and `Condition`, with their names in the first row.
#' Upper and lower case, and spaces around names and values, do not matter. Other columns are ignored, with a
#' warning if one seems to say which arm of a trial each participant was in. Rows without a score are removed, with a
#' message.
#'
#' Files saved in countries that use decimal commas are supported, including .csv files that are separated by semicolons.
#'
#' @param file Name of a file that ends in `.xlsx`, `.xls`, or `.csv`. If it is not in your working directory, include its
#' folder, or use `file.choose()` to pick it in a window.
#' @param sheet For Excel files, the name or number of the sheet to read.
#' @return A data frame with the columns `Participant`, `Timepoint`, `Score`, and `Condition`.
#' @seealso [sced_template()] for an empty file to fill in, and [sced_plot()] to plot the data.
#' @export
#' @examples
#' # an example of a finished file, which is included in the template
#' template <- system.file("extdata", "sced_template.xlsx", package = "sced")
#' data <- sced_read(template, sheet = "Example")
#' data
#'
#' # choose your own file in a window. If it is in your working directory, you can
#' # give its name instead, e.g., sced_read("my_data.xlsx")
#' if (interactive()) {
#'   data <- sced_read(file.choose())
#' }
sced_read <- function(file, sheet = 1) {

  if (missing(file) || !is.character(file) || length(file) != 1 || is.na(file)) {
    stop("Give the name of the file to read, e.g., sced_read(\"my_data.xlsx\"), or use sced_read(file.choose()).",
         call. = FALSE)
  }
  if (!file.exists(file)) {
    stop("\"", file, "\" was not found. R looked in ", normalizePath(dirname(file), winslash = "/", mustWork = FALSE),
         ". Use sced_read(file.choose()) to pick the file in a window.", call. = FALSE)
  }

  decimal_comma <- FALSE
  type <- tolower(tools::file_ext(file))
  if (type %in% c("xlsx", "xls")) {
    # start at the first cell, so that rows have the same numbers as in Excel
    raw <- suppressMessages(as.data.frame(
      readxl::read_excel(file, sheet = sheet, range = readxl::cell_limits(c(1, 1), c(NA, NA)), col_types = "text")))
  } else if (type == "csv") {
    lines <- read_lines_utf8(file)
    header <- if (length(lines) > 0) lines[1] else ""
    separators <- c(",", ";", "\t")
    counts <- vapply(separators, function(x) lengths(regmatches(header, gregexpr(x, header, fixed = TRUE))), integer(1))
    separator <- separators[which.max(counts)]
    decimal_comma <- separator == ";"
    raw <- if (any(nzchar(trimws(lines)))) {
      utils::read.table(text = lines, sep = separator, header = TRUE, quote = "\"", comment.char = "",
                        colClasses = "character", check.names = FALSE, blank.lines.skip = FALSE, fill = TRUE)
    } else {
      data.frame()
    }
  } else {
    stop("The file must be an Excel file (.xlsx or .xls) or a .csv file.", call. = FALSE)
  }

  required <- c("Participant", "Timepoint", "Score", "Condition")
  found <- tolower(trimws(names(raw)))
  missing_columns <- required[!tolower(required) %in% found]
  if (length(missing_columns) > 0) {
    stop("The file has no column called ", paste(missing_columns, collapse = " or "), ". ",
         "Its first row must contain the names Participant, Timepoint, Score, and Condition. ",
         "It contains: ", paste(names(raw), collapse = ", "), ".", call. = FALSE)
  }
  repeated <- required[vapply(tolower(required), function(x) sum(found == x) > 1, logical(1))]
  if (length(repeated) > 0) {
    stop("The file has more than one column called ", paste(repeated, collapse = " and "), ".", call. = FALSE)
  }

  names(raw)[match(tolower(required), found)] <- required
  warn_arm_ignored(raw)
  data <- raw[required]
  data[] <- lapply(data, function(x) {
    x <- trimws(as.character(x))
    x[x %in% c("", "NA", "N/A", "n/a")] <- NA
    x
  })

  # the first row of data is row 2 of the file
  rows <- seq_len(nrow(data)) + 1
  filled <- rowSums(!is.na(data)) > 0
  data <- data[filled, , drop = FALSE]
  rows <- rows[filled]
  if (nrow(data) == 0) {
    stop("The file has no data in it yet. Was it saved after you filled it in?", call. = FALSE)
  }

  for (column in c("Participant", "Timepoint", "Condition")) {
    if (anyNA(data[[column]])) {
      stop(column, " is empty in ", describe_rows(rows[is.na(data[[column]])]), ". It must be filled in on every row.",
           call. = FALSE)
    }
  }

  data$Timepoint <- parse_numbers(data$Timepoint, "Timepoint", rows, decimal_comma)
  data$Score <- parse_numbers(data$Score, "Score", rows, decimal_comma)
  data$Condition <- toupper(recode_followup(data$Condition))
  # so that participant 10 comes after participant 9
  data$Participant <- utils::type.convert(data$Participant, as.is = TRUE)

  unknown <- !data$Condition %in% c("A", "B", "FU")
  if (any(unknown)) {
    stop("Condition must be A or B, or FU for a follow-up, but is something else in ", describe_rows(rows[unknown]), ": ",
         paste0("\"", utils::head(unique(data$Condition[unknown]), 5), "\"", collapse = ", "), ". ",
         "If there were several phases of each, as in an ABAB design, still use only A and B.", call. = FALSE)
  }

  data <- tibble::as_tibble(check_sced_data(data, followup = TRUE)) |>
    dplyr::select(-Phase)
  message("Read ", nrow(data), " scores from ", length(unique(data$Participant)), " participant(s).")
  data
}


# Read the lines of a text file as UTF-8, whichever of the usual encodings Excel saved it in
read_lines_utf8 <- function(file) {
  lines <- readLines(file, warn = FALSE)
  if (!all(validUTF8(lines))) {
    lines <- iconv(lines, from = "latin1", to = "UTF-8")
  }
  Encoding(lines) <- "UTF-8"
  # the mark that Excel puts at the start of UTF-8 files
  sub("^\ufeff", "", lines)
}


# Convert text to numbers, or stop with the rows that are not numbers. A comma is read as a decimal comma, unless it
# could also be a thousands separator, as in "1,234".
parse_numbers <- function(x, column, rows, decimal_comma = FALSE) {
  comma <- grepl("^[-+]?[0-9]*,[0-9]+$", x)
  if (!decimal_comma) {
    comma <- comma & !grepl("^[-+]?[0-9]{1,3},[0-9]{3}$", x)
  }
  numbers <- x
  numbers[comma] <- sub(",", ".", numbers[comma], fixed = TRUE)
  numbers <- suppressWarnings(as.numeric(numbers))

  wrong <- !is.na(x) & !is.finite(numbers)
  if (any(wrong)) {
    stop(column, " must be a number, but is something else in ", describe_rows(rows[wrong]), ": ",
         paste0("\"", utils::head(unique(x[wrong]), 5), "\"", collapse = ", "), ".",
         if (column == "Score") " Leave the score empty if it is missing.", call. = FALSE)
  }
  numbers
}


# "row 4" or "rows 4, 5, 6, and 10 more"
describe_rows <- function(rows) {
  shown <- utils::head(rows, 5)
  paste0(if (length(rows) == 1) "row " else "rows ", paste(shown, collapse = ", "),
         if (length(rows) > length(shown)) paste0(", and ", length(rows) - length(shown), " more"))
}

#' Round all numeric columns of a data frame
#'
#' Halves are rounded up, unlike in base R's [round()]. Columns that are not numeric are left as they are.
#'
#' @param df Data frame to be rounded.
#' @param digits Number of decimal places to round to.
#' @return The data frame, with rounded numeric columns.
#' @export
#' @examples
#' round_df(data.frame(id = "a", x = 0.125), digits = 2)
round_df <- function(df, digits = 3) {
  dplyr::mutate(df, dplyr::across(dplyr::where(is.numeric),
                                  \(x) janitor::round_half_up(x, digits = digits)))
}

#' Round all numeric columns of a data frame
#'
#' Halves are rounded up, unlike in base R's [round()], and negative halves are rounded down, e.g., -0.125 to -0.13. Columns that are not numeric are left as they are.
#'
#' @param df Data frame to be rounded.
#' @param digits Number of decimal places to round to.
#' @return The data frame, with rounded numeric columns.
#' @export
#' @examples
#' round_df(data.frame(id = "a", x = 0.125), digits = 2)
round_df <- function(df, digits = 3) {
  dplyr::mutate(df, dplyr::across(dplyr::where(is.numeric),
                                  \(x) roundwork::round_ties_away(x, digits)))
}

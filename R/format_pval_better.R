#' Format p values for reporting
#'
#' Rounds *p* values to at most four decimal places, removes the leading zero, and adds the (in)equality sign.
#'
#' @param p Numeric vector of p values.
#' @return A character vector.
#' @export
#' @examples
#' format_pval_better(c(0.00000001, 0.0001, 0.01, 0.7, 1))
format_pval_better <- function(p) {

  if (!is.numeric(p) && !all(is.na(p))) {
    stop("`p` must be numeric.", call. = FALSE)
  }

  # four decimal places, without trailing zeros beyond the second place
  digits <- sub("^0", "", sprintf("%.4f", p))
  digits <- sub("0{1,2}$", "", digits)

  dplyr::case_when(is.na(p) ~ NA_character_,
                   p > 0.9999 ~ "> .9999",
                   p < 0.0001 ~ "< .0001",
                   TRUE ~ paste("=", digits))
}

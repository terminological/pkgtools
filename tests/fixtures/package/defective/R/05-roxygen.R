#' Summarise fixture values
#'
#' @param data A data frame with amount and category columns.
#' @return The input data, invisibly.
#' @examples
#' # PKG-EXAMPLE: unqualified dplyr functions and an unresolved ambient limit.
#' data <- data.frame(amount = 1:3, category = c("a", "a", "b"))
#' filter(data, amount > example_limit)
#' # PKG-EXAMPLE-DEP: ggplot2 is missing from Suggests (also used in R code).
#' ggplot(data, aes(amount, category)) + geom_point()
#' # CTRL-EXAMPLE-TEXT: this is an ordinary comment inside executable examples.
#' # filter(data, should_not_be_qualified > 1)
#' @unit
#' # PKG-UNIT: unqualified callback and unresolved expected value.
#' testthat::expect_equal(purrr::map(list(1:3), median), expected_medians)
#' # PKG-UNIT-DEP: testthat is absent from Suggests.
#' testthat::expect_true(TRUE)
documented_values <- function(data) {
  invisible(data)
}

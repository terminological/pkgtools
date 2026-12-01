# PKG-MASK: amount and category are data-mask columns; cutoff is an ambient name.
masked_summary <- function(data) {
  data |>
    dplyr::filter(amount > cutoff) |>
    dplyr::group_by(category) |>
    dplyr::summarise(total = sum(amount))
}

# PKG-PRONOUN: columns in .data and lookup in .env need distinct treatment.
# missing_cutoff is unresolved in the environment of this function.
explicit_mask <- function(data) {
  dplyr::filter(data, .data$amount > .env$missing_cutoff)
}

# CTRL-PRONOUN: .data$amount is a column, cutoff is a declared argument.
# The special .data/.env pronouns must not be treated as ordinary free variables.
valid_explicit_mask <- function(data, cutoff) {
  dplyr::filter(data, .data[["amount"]] > .env$cutoff)
}

# CTRL-INJECTION: column names injected with {{ }} are function arguments.
valid_injection <- function(data, column) {
  dplyr::summarise(data, total = sum({{ column }}, na.rm = TRUE))
}

# PKG-AESTHETICS: amount and total are aesthetics, not ordinary ambient globals.
# plot_title is an ambient unresolved symbol.
plot_summary <- function(data) {
  ggplot2::ggplot(data, ggplot2::aes(amount, total)) +
    ggplot2::geom_point() +
    ggplot2::labs(title = plot_title)
}

# PKG-UNQUALIFIED: Imported packages are not attached by DESCRIPTION.
# filter is ambiguous (dplyr::filter intended); mutate is intended from dplyr.
unqualified_calls <- function(data) {
  filter(data, amount > 0) |>
    mutate(double = amount * 2)
}

# PKG-CALLBACK: bare functions used as values still require resolution.
# Intended providers are stats::median and utils::head.
callbacks <- function(values, fun = median) {
  purrr::map(values, fun)
}
callback_value <- function(values) {
  purrr::map(values, head)
}
# PKG-INDIRECT: a namespaced higher-order function does not qualify its callback.
callback_argument <- function(values) {
  purrr::map(values, as_tibble)
}

# CTRL-NAMESPACE: already-qualified callback and call should stay qualified.
qualified_callbacks <- function(values) {
  purrr::map(values, stats::median)
}

# CTRL-BASE: base functions do not need package imports or qualification.
base_calls <- function(x) lapply(x, length)

# PKG-ATTACH: library() in a function does not declare a package dependency.
attached_read <- function(path) {
  library(readr)
  read_csv(path)
}

# PKG-DYNAMIC: preserve literal lookup semantics; do not rewrite strings as code.
dynamic_calls <- function(values) {
  fun <- get("median", envir = asNamespace("stats"))
  fun(values)
}

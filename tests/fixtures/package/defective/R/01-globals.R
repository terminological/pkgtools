# PKG-GLOBAL: threshold and offset are free names, not data columns.
# PKG-DEFAULT: multiplier in a default argument is also unresolved.
ambient_globals <- function(values, scale = multiplier) {
  adjusted <- values + offset
  adjusted[adjusted > threshold] * scale
}

# CTRL-SCOPE: parameters, locally assigned names, and closure captures resolve.
local_scope <- function(values, threshold) {
  offset <- 2
  transform <- function(x) x + offset
  transform(values[values > threshold])
}

# CTRL-LOCAL-FILTER: this filter is a local function, not dplyr or stats.
local_filter <- function(x) {
  filter <- function(value) value + 1
  filter(x)
}

# CTRL-STRINGS: these contain code-like text, not executable references.
literal_examples <- c(
  "filter(data, unknown_column > threshold)",
  'read_csv("missing.csv")',
  "purrr::map(values, mean)"
)
# filter(data, unknown_column > threshold)

pkgload::load_all(quiet = TRUE)
path <- tempfile(fileext = '.R')
writeLines('f <- function(data) dplyr::mutate(data, result = offset + mean + head)', path)
result <- analyze_r_blocks(read_r_blocks(path))
all_variables <- filter_undefined_globals(result, packages = character())
stopifnot(all(c('offset', 'mean', 'head') %in% all_variables$name))
# The configurable analysis view keeps its old default; the declaration planner
# explicitly selects the no-function-catalog mode.
stopifnot(!'offset' %in% filter_undefined_globals(result)$name)

# Confirm that lexical capture resolves generator parameters, and unresolved
# occurrences can be attributed to their outermost function by node position.
source("R/source-blocks.R")
source("R/source-analysis.R")
source("R/source-analysis-filters.R")
source("R/source-analysis-extractors.R")
local({
  path <- tempfile(fileext = ".R")
  on.exit(unlink(path))
  writeLines("factory <- function(x) return(function(y) x + y + unknown_column)", path)
  result <- analyze_r_blocks(read_r_blocks(path))
  globals <- filter_undefined_globals(result)
  stopifnot(identical(globals$name, "unknown_column"))
  ancestors <- source_function_ancestors(globals$node[[1L]])
  stopifnot(length(ancestors) == 2L,
    utils::tail(ancestors, 1L) < ancestors[[1L]])
})

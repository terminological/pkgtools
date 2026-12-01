# Prototype the buffer -> analysis -> explicit-call changeset -> review path.
source("R/source-blocks.R")
source("R/source-analysis.R")
source("R/source-analysis-filters.R")
source("R/source-analysis-extractors.R")
source("R/source-changes.R")

local({
  snapshot <- c("f <- function(x, rng = rnorm) {", "  median(x)", "}")
  temp <- tempfile(fileext = ".R")
  on.exit(unlink(temp))
  readr::write_lines(snapshot, temp)
  result <- analyze_r_blocks(read_r_blocks(temp), function_packages = character())
  calls <- filter_function_candidates(result)
  changes <- calls[calls$role == "call" & calls$name == "median", ]
  changes$replace <- "stats::median"
  review <- apply_source_changes(changes, code = snapshot)
  stopifnot(identical(review$old, snapshot),
    identical(review$new, c(snapshot[[1]], "  stats::median(x)", "}")))
})

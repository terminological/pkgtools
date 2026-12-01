# Prototype the three views without scoring or data-mask inference.
occurrences <- data.frame(
  name = c("rnorm", "path", "matches", "cutoff"),
  resolved = c(FALSE, FALSE, FALSE, TRUE)
)
catalog <- list(stats = "rnorm", utils = "head", base = "mean")
unresolved <- occurrences[!occurrences$resolved, ]
references <- unresolved[unresolved$name %in% unlist(catalog), ]
globals <- unresolved[!unresolved$name %in% references$name, ]
stopifnot(identical(references$name, "rnorm"),
  identical(globals$name, c("path", "matches")))

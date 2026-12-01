# Prototype: prune excluded parents before inspecting retained directories.
paths <- c("DESCRIPTION", "R", "design", ".git", "README.md")
allowed <- c("DESCRIPTION", "R", "README.md")
ignored <- "^design$"
extra <- paths[!paths %in% allowed & !grepl(ignored, paths, perl = TRUE, ignore.case = TRUE)]
stopifnot(identical(extra, ".git"))
# Production uses escaped, anchored paths and a full fixed top-level allowlist.

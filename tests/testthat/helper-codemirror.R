codemirror_test_project <- function() {
  root <- withr::local_tempdir(.local_envir = parent.frame())
  dir.create(file.path(root, "R"))
  writeLines("Package: codemirrorfixture", file.path(root, "DESCRIPTION"))
  path <- file.path(root, "R", "codemirror5-diff.R")
  code <- deparse(pkgtools::merge_code)
  code[[1L]] <- paste0("merge_code <- ", code[[1L]])
  writeLines(code, path)
  list(root = root, path = path)
}

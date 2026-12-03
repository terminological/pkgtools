qualification_editor_fixture <- function(contents, disk = "disk_only <- TRUE", extension = ".R") {
  root <- withr::local_tempdir(.local_envir = parent.frame())
  dir.create(file.path(root, "R"))
  writeLines(c("Package: editorfixture", "Version: 0.0.1", "Title: Editor fixture",
    "Description: Editor qualification fixture.", "License: MIT", "Imports: stats"),
    file.path(root, "DESCRIPTION"))
  path <- file.path(root, "R", paste0("editor", extension))
  writeLines(disk, path)
  list(root = root, path = path,
    context = list(id = "document-1", path = path, contents = contents, selection = list()))
}

mock_qualification_editor <- function(context) {
  state <- new.env(parent = emptyenv())
  state$context <- context
  state$reads <- list()
  state$writes <- list()
  local_mocked_bindings(
    getSourceEditorContext = function(id = NULL) {
      state$reads <- c(state$reads, list(id))
      state$context
    },
    setDocumentContents = function(text, id = NULL) {
      state$writes <- c(state$writes, list(list(text = text, id = id)))
      invisible(NULL)
    },
    .package = "rstudioapi", .env = parent.frame()
  )
  state
}

mock_qualification_providers <- function() {
  map <- tibble::tibble(
    package = factor(rep("stats", 6), levels = "stats"),
    nsqualifier = "stats::",
    function_name = c("median", "rnorm", "density", "sd", "quantile", "mean")
  )
  local_mocked_bindings(.package_map = function(...) map,
    .package = "pkgtools", .env = parent.frame())
}

test_that("the editor fixer uses buffer calls and excludes lexical and package bindings", {
  code <- c(
    "f <- function(x, quantile, rng = rnorm) {",
    "  density <- function(x) x",
    "  mean(x); median(x); rnorm(1)",
    "  lapply(x, rnorm); quantile(x); density(x); sd(x)",
    "  stats::median(x); x$median()",
    '  "median(x)" # median(x)',
    "}"
  )
  fixture <- qualification_editor_fixture(code, disk = "median <- function(x) x")
  writeLines("sd <- function(x) x", file.path(fixture$root, "R", "helpers.R"))
  state <- mock_qualification_editor(fixture$context)
  mock_qualification_providers()
  withr::local_options(pkgtools.punk_mode = TRUE)
  fix_unqualified_fns()
  expected <- code
  expected[[3]] <- "  mean(x); stats::median(x); stats::rnorm(1)"
  expect_identical(state$writes, list(list(text = paste(expected, collapse = "\n"), id = "document-1")))
  expect_identical(state$reads, list(NULL, "document-1"))
  expect_identical(readLines(fixture$path), "median <- function(x) x")
})

test_that("review receives the buffer-based changes and accepts a merged result", {
  fixture <- qualification_editor_fixture("median(x)")
  state <- mock_qualification_editor(fixture$context)
  mock_qualification_providers()
  withr::local_options(pkgtools.punk_mode = FALSE)
  preview <- NULL
  local_mocked_bindings(merge_code = function(value, new, ...) {
    preview <<- list(old = value, new = new)
    state$context$selection <- list(changed = TRUE)
    # Disk changes do not invalidate an unchanged editor buffer.
    writeLines("disk_changed <- TRUE", fixture$path)
    paste(c(new, "# reviewed"), collapse = "\n")
  }, .package = "pkgtools")
  fix_unqualified_fns()
  expect_identical(preview, list(old = "median(x)", new = "stats::median(x)"))
  expect_identical(state$writes[[1]]$text, "stats::median(x)\n# reviewed")
  expect_identical(readLines(fixture$path), "disk_changed <- TRUE")
})

test_that("review never overwrites editor text changed while the dialog is open", {
  fixture <- qualification_editor_fixture("median(x)")
  state <- mock_qualification_editor(fixture$context)
  mock_qualification_providers()
  withr::local_options(pkgtools.punk_mode = FALSE)
  local_mocked_bindings(merge_code = function(value, new, ...) {
    state$context$contents <- c("median(x)", "# new user edit")
    new
  }, .package = "pkgtools")
  expect_error(fix_unqualified_fns(), "[Ee]ditor.*changed")
  expect_length(state$writes, 0L)
  expect_identical(state$reads[[2]], "document-1")
})

test_that("punk mode verifies the snapshot immediately before setting text", {
  fixture <- qualification_editor_fixture("median(x)")
  state <- mock_qualification_editor(fixture$context)
  withr::local_options(pkgtools.punk_mode = TRUE)
  local_mocked_bindings(.package_map = function(...) {
    state$context$contents <- "median(other_data)"
    tibble::tibble(package = factor("stats"), nsqualifier = "stats::", function_name = "median")
  }, .package = "pkgtools")
  expect_error(fix_unqualified_fns(), "[Ee]ditor.*changed")
  expect_length(state$writes, 0L)
})

test_that("changed document identity or path aborts editor replacement", {
  for (field in c("id", "path")) {
    fixture <- qualification_editor_fixture("median(x)")
    state <- mock_qualification_editor(fixture$context)
    mock_qualification_providers()
    withr::local_options(pkgtools.punk_mode = FALSE)
    local_mocked_bindings(merge_code = function(value, new, ...) {
      state$context[[field]] <- paste0(state$context[[field]], "-changed")
      new
    }, .package = "pkgtools")
    expect_error(fix_unqualified_fns(), "[Ee]ditor.*changed")
    expect_length(state$writes, 0L)
  }
})

test_that("bare function values, cancelled reviews and rejected proposals do not write", {
  fixture <- qualification_editor_fixture("f <- function(x, rng = rnorm) { lapply(x, rnorm); unknown_fn(x) }")
  state <- mock_qualification_editor(fixture$context)
  mock_qualification_providers()
  withr::local_options(pkgtools.punk_mode = FALSE)
  expect_warning(expect_message(fix_unqualified_fns(), "No automatic namespace edits"),
    class = "pkgtools_unresolved_function_warning")
  expect_length(state$writes, 0L)
  expect_length(state$reads, 1L)

  state$context$contents <- "median(x)"
  local_mocked_bindings(merge_code = function(...) stop("Review cancelled"), .package = "pkgtools")
  expect_error(fix_unqualified_fns(), "Review cancelled")
  expect_length(state$writes, 0L)
  local_mocked_bindings(merge_code = function(value, new, ...) value, .package = "pkgtools")
  fix_unqualified_fns()
  expect_length(state$writes, 0L)
})

test_that("qualification handles editor roxygen and R Markdown call blocks", {
  cases <- list(
    list(extension = ".R", code = c("#' @examples", "#' median(x)", "f <- function(x) median(x)"),
      expected = c("#' @examples", "#' stats::median(x)", "f <- function(x) stats::median(x)")),
    list(extension = ".Rmd", code = c("Prose `r median(x)`", "```{r}", "median(x)", "```"),
      expected = c("Prose `r stats::median(x)`", "```{r}", "stats::median(x)", "```"))
  )
  for (case in cases) {
    fixture <- qualification_editor_fixture(case$code, extension = case$extension)
    state <- mock_qualification_editor(fixture$context)
    mock_qualification_providers()
    withr::local_options(pkgtools.punk_mode = TRUE)
    fix_unqualified_fns()
    expect_identical(state$writes[[1]]$text, paste(case$expected, collapse = "\n"))
  }
})

test_that("single-file provider lookup never loads or executes the examined package", {
  fixture <- qualification_editor_fixture("median(x)")
  sentinel <- file.path(fixture$root, "executed")
  writeLines(sprintf("writeLines('executed', %s)", encodeString(sentinel, quote = '"')),
    file.path(fixture$root, "R", "side-effect.R"))
  state <- mock_qualification_editor(fixture$context)
  local_mocked_bindings(load_all = function(...) stop("Target package must not be loaded"), .package = "devtools")
  withr::local_options(pkgtools.punk_mode = TRUE)
  fix_unqualified_fns()
  expect_identical(state$writes[[1]]$text, "stats::median(x)")
  expect_false(file.exists(sentinel))
})

test_that("unsaved paths and untitled buffers can be qualified", {
  for (untitled in c(FALSE, TRUE)) {
    fixture <- qualification_editor_fixture("median(x)")
    unlink(fixture$path)
    withr::local_dir(fixture$root)
    if (untitled) fixture$context$path <- ""
    state <- mock_qualification_editor(fixture$context)
    mock_qualification_providers()
    withr::local_options(pkgtools.punk_mode = TRUE)
    fix_unqualified_fns()
    expect_identical(state$writes[[1]]$text, "stats::median(x)")
    expect_false(file.exists(fixture$path))
  }
})

test_that("invalid editor syntax or an unavailable source document never writes", {
  fixture <- qualification_editor_fixture("f <- function( {")
  state <- mock_qualification_editor(fixture$context)
  mock_qualification_providers()
  expect_error(fix_unqualified_fns(), "[Pp]arse")
  expect_length(state$writes, 0L)
  state$context <- NULL
  expect_error(fix_unqualified_fns(), "source document|editor")
  expect_length(state$writes, 0L)
})

test_that("closing the original document during review prevents replacement", {
  fixture <- qualification_editor_fixture("median(x)")
  state <- mock_qualification_editor(fixture$context)
  mock_qualification_providers()
  withr::local_options(pkgtools.punk_mode = FALSE)
  local_mocked_bindings(merge_code = function(value, new, ...) new, .package = "pkgtools")
  local_mocked_bindings(getSourceEditorContext = function(id = NULL) {
    if (!is.null(id)) stop("Document closed")
    fixture$context
  }, .package = "rstudioapi")
  expect_error(fix_unqualified_fns(), "could not be rechecked")
  expect_length(state$writes, 0L)
})

test_that("a single editor script outside a package needs no package load", {
  root <- withr::local_tempdir()
  path <- file.path(root, "analysis.R")
  state <- mock_qualification_editor(list(id = "script-1", path = path,
    contents = "median(1:3)", selection = list()))
  local_mocked_bindings(load_all = function(...) stop("No package should be loaded"), .package = "devtools")
  withr::local_options(pkgtools.punk_mode = TRUE)
  fix_unqualified_fns()
  expect_identical(state$writes[[1]]$text, "stats::median(1:3)")
  expect_false(file.exists(path))
})

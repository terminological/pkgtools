unresolved_fixture <- function(code, folder = "R", extension = ".R") {
  root <- withr::local_tempdir(.local_envir = parent.frame())
  withr::local_dir(root, .local_envir = parent.frame())
  for (directory in c("R", "tests/testthat", "vignettes")) {
    dir.create(file.path(root, directory), recursive = TRUE)
  }
  writeLines(c("Package: unresolvedfixture", "Version: 0.0.1", "Title: Symbols fixture",
    "Description: Unresolved symbol tests.", "License: MIT", "Imports: stats"),
    file.path(root, "DESCRIPTION"))
  writeLines("export(f)", file.path(root, "NAMESPACE"))
  writeLines("known_constant <- 42", file.path(root, "R", "constants.R"))
  path <- file.path(root, folder, paste0("example", extension))
  writeLines(code, path)
  list(root = root, path = path,
    context = list(id = "unresolved-document", path = path, contents = code, selection = list()))
}

unresolved_editor <- function(context) {
  state <- new.env(parent = emptyenv())
  state$context <- context
  state$writes <- list()
  local_mocked_bindings(getSourceEditorContext = function(id = NULL) state$context,
    setDocumentContents = function(text, id = NULL) {
      state$writes <- c(state$writes, list(text))
      state$context$contents <- readr::read_lines(I(text))
    }, .package = "rstudioapi", .env = parent.frame())
  state
}

unresolved_bulk <- function(answer = TRUE) {
  state <- new.env(parent = emptyenv())
  state$commits <- state$prompts <- 0L
  state$on_prompt <- NULL
  local_mocked_bindings(askYesNo = function(...) {
    state$prompts <- state$prompts + 1L
    if (!is.null(state$on_prompt)) state$on_prompt()
    answer
  }, .package = "utils", .env = parent.frame())
  local_mocked_bindings(.commit_if_needed = function(...) state$commits <- state$commits + 1L,
    .package = "pkgtools", .env = parent.frame())
  state
}

test_that("editor fixes put one NULL chain after leading comments and are idempotent", {
  code <- c("f <- function(data, cutoff) {", "  # Keep this comment", "",
    "  local_value <- 1", "  dplyr::filter(data, column1 > cutoff, column2 > local_value)",
    "  plot_x + plot_y", "}")
  fixture <- unresolved_fixture(code)
  writeLines("saved_version <- TRUE", fixture$path)
  state <- unresolved_editor(fixture$context)
  withr::local_options(pkgtools.punk_mode = TRUE)
  local_mocked_bindings(globalVariables = function(...) stop("No registry should be used"), .package = "utils")
  fix_unresolved_symbols()
  expected <- append(code, "  column1 = column2 = plot_x = plot_y = NULL", after = 3L)
  expect_identical(state$writes[[1]], paste(expected, collapse = "\n"))
  expect_identical(readr::read_lines(fixture$path), "saved_version <- TRUE")
  expect_false(file.exists(file.path(fixture$root, "R", "globals.R")))
  expect_false(grepl(".data$", state$writes[[1]], fixed = TRUE))
  expect_message(fix_unresolved_symbols(), "No unresolved symbols")
  expect_length(state$writes, 1L)
})

test_that("nested globals are declared in their outermost parent without shadowing captures", {
  code <- c("factory <- function(data) return(function(threshold) {",
    "  dplyr::filter(data, column1 > threshold)", "})")
  fixture <- unresolved_fixture(code)
  state <- unresolved_editor(fixture$context)
  withr::local_options(pkgtools.punk_mode = TRUE)
  fix_unresolved_symbols()
  changed <- state$writes[[1]]
  expect_equal(sum(grepl("column1 = NULL", strsplit(changed, "\n", fixed = TRUE)[[1]], fixed = TRUE)), 1L)
  expect_true(grepl("factory <- function(data) {\n  column1 = NULL", changed, fixed = TRUE))
  expect_false(grepl("data =|threshold =", changed))
  before <- new.env(parent = baseenv())
  after <- new.env(parent = baseenv())
  eval(parse(text = code), before)
  eval(parse(text = changed), after)
  data <- data.frame(column1 = c(1, 5))
  expect_identical(after$factory(data)(2), before$factory(data)(2))

  state$context$contents <- "factory <- function(x) return(function(y) x + y)"
  expect_message(fix_unresolved_symbols(), "No unresolved symbols")
  expect_length(state$writes, 1L)
})

test_that("nested helpers aggregate into one outer declaration and distinct roots stay separate", {
  code <- c("f <- function(x) {", "  inner <- function(y) x + y + alpha_column",
    "  inner(x) + beta_column", "}",
    "g <- function(x) x + gamma_column")
  fixture <- unresolved_fixture(code)
  state <- unresolved_editor(fixture$context)
  withr::local_options(pkgtools.punk_mode = TRUE)
  fix_unresolved_symbols()
  expect_match(state$writes[[1]], "f <- function(x) {\n  alpha_column = beta_column = NULL", fixed = TRUE)
  expect_match(state$writes[[1]], "g <- function(x) {\n  gamma_column = NULL", fixed = TRUE)
  expect_equal(length(gregexpr("alpha_column =", state$writes[[1]], fixed = TRUE)[[1]]), 1L)
})

test_that("NULL chains wrap and extend an existing leading declaration", {
  names <- sprintf("column_%02d", seq_len(12L))
  fixture <- unresolved_fixture(c("f <- function() {", "  # columns", paste0("  ", names), "}"))
  state <- unresolved_editor(fixture$context)
  withr::local_options(pkgtools.punk_mode = TRUE)
  fix_unresolved_symbols(width = 44L)
  lines <- strsplit(state$writes[[1]], "\n", fixed = TRUE)[[1]]
  declarations <- lines[grepl("=|NULL", lines)]
  expect_gt(length(declarations), 1L)
  expect_true(all(nchar(declarations, type = "width") <= 44L))
  expect_silent(parse(text = state$writes[[1]]))

  state$context$contents <- c("f <- function() {", "  # init", "  alpha_column = NULL",
    "  alpha_column + beta_column", "}")
  fix_unresolved_symbols()
  expect_identical(state$writes[[2]], paste(c("f <- function() {", "  # init",
    "  alpha_column = beta_column = NULL", "  alpha_column + beta_column", "}"), collapse = "\n"))
})

test_that("inline bodies, unusual names and multiline string values remain valid", {
  fixture <- unresolved_fixture("f <- function(x) { x + `unusual column` }")
  state <- unresolved_editor(fixture$context)
  withr::local_options(pkgtools.punk_mode = TRUE)
  fix_unresolved_symbols()
  expect_identical(state$writes[[1]],
    "f <- function(x) {\n  `unusual column` = NULL\n  x + `unusual column`\n}")
  state$context$contents <- c('f <- function() if (FALSE) unknown_column else "hello', 'world"')
  fix_unresolved_symbols()
  env <- new.env(parent = baseenv())
  eval(parse(text = state$writes[[2]]), env)
  expect_identical(env$f(), "hello\nworld")
})

test_that("actual bindings are excluded but bare callback names remain unresolved", {
  code <- c("f <- function(x) {", "  local_value <- 1", "  lapply(x, rnorm)",
    "  known_constant + local_value + x + only_column", "}", "top_level <- outside_body")
  fixture <- unresolved_fixture(code)
  state <- unresolved_editor(fixture$context)
  withr::local_options(pkgtools.punk_mode = TRUE)
  fix_unresolved_symbols()
  expect_match(state$writes[[1]], "  only_column = rnorm = NULL", fixed = TRUE)
  expect_false(grepl("known_constant =|outside_body =|local_value =", state$writes[[1]]))
})

test_that("declarations suppress ordinary codetools globals and retain mask results", {
  fixture <- unresolved_fixture("f <- function(data) dplyr::filter(data, column1 > 0)")
  state <- unresolved_editor(fixture$context)
  withr::local_options(pkgtools.punk_mode = TRUE)
  fix_unresolved_symbols()
  env <- new.env(parent = baseenv())
  eval(parse(text = state$writes[[1]]), env)
  expect_false("column1" %in% codetools::findGlobals(env$f, merge = FALSE)$variables)
  before <- new.env(parent = baseenv())
  eval(parse(text = fixture$context$contents), before)
  data <- data.frame(column1 = c(-1, 2))
  expect_identical(env$f(data), before$f(data))
})

test_that("vignettes, R Markdown and roxygen example functions are untouched", {
  withr::local_options(pkgtools.punk_mode = TRUE)
  for (case in list(list(folder = "vignettes", extension = ".R"),
    list(folder = "vignettes", extension = ".Rmd"), list(folder = "R", extension = ".Rmd"))) {
    fixture <- unresolved_fixture("invalid <- function( {", folder = case$folder, extension = case$extension)
    state <- unresolved_editor(fixture$context)
    fix_unresolved_symbols()
    expect_length(state$writes, 0L)
  }
  fixture <- unresolved_fixture("invalid <- function( {", folder = "vignettes")
  unlink(file.path(fixture$root, "DESCRIPTION"))
  state <- unresolved_editor(fixture$context)
  fix_unresolved_symbols()
  expect_length(state$writes, 0L)
  code <- c("#' @examples", "#' demo <- function() example_column", "#' @unit",
    "#' test <- function() unit_column", "f <- function(x) x")
  fixture <- unresolved_fixture(code)
  state <- unresolved_editor(fixture$context)
  fix_unresolved_symbols()
  expect_length(state$writes, 0L)
})

test_that("editor review refuses stale contents and cancellation performs no write", {
  fixture <- unresolved_fixture("f <- function() column1")
  state <- unresolved_editor(fixture$context)
  withr::local_options(pkgtools.punk_mode = FALSE)
  local_mocked_bindings(merge_code = function(value, new, ...) {
    state$context$contents <- "f <- function() user_edit"
    new
  }, .package = "pkgtools")
  expect_error(fix_unresolved_symbols(), "[Ee]ditor.*changed")
  expect_length(state$writes, 0L)
  local_mocked_bindings(merge_code = function(...) stop("Review cancelled"), .package = "pkgtools")
  expect_error(fix_unresolved_symbols(), "Review cancelled")
  expect_length(state$writes, 0L)
})

test_that("bulk declares symbols, skips vignettes, preserves metadata and is idempotent", {
  fixture <- unresolved_fixture("f <- function(data) dplyr::filter(data, column1 > 0)")
  vignette <- file.path(fixture$root, "vignettes", "setup.R")
  writeLines("broken <- function( {", vignette)
  example <- file.path(fixture$root, "vignettes", "doc.Rmd")
  writeLines("```{r}\nbroken(\n```", example)
  description <- readr::read_lines(file.path(fixture$root, "DESCRIPTION"))
  state <- unresolved_bulk()
  local_mocked_bindings(globalVariables = function(...) stop("No global registration"), .package = "utils")
  result <- fix_unresolved_symbols_bulk(fixture$root, rDirectories = c("R", "vignettes"))
  expect_match(paste(readr::read_lines(fixture$path), collapse = "\n"), "column1 = NULL", fixed = TRUE)
  expect_false(any(result$path %in% c(vignette, example)))
  expect_identical(readr::read_lines(vignette), "broken <- function( {")
  expect_identical(readr::read_lines(file.path(fixture$root, "DESCRIPTION")), description)
  expect_false(file.exists(file.path(fixture$root, "R", "globals.R")))
  again <- fix_unresolved_symbols_bulk(fixture$root)
  expect_false(any(again$changed))
  expect_identical(state$commits, 1L)
  expect_identical(state$prompts, 1L)
})

test_that("bulk decline, stale files and failed writes never leave partial edits", {
  fixture <- unresolved_fixture("f <- function() column1")
  beta <- file.path(fixture$root, "R", "z.R")
  writeLines("g <- function() column2", beta)
  state <- unresolved_bulk(FALSE)
  fix_unresolved_symbols_bulk(fixture$root)
  expect_identical(readr::read_lines(fixture$path), "f <- function() column1")
  expect_identical(state$commits, 0L)
  state <- unresolved_bulk()
  state$on_prompt <- function() writeLines("concurrent_edit <- TRUE", fixture$path)
  expect_error(fix_unresolved_symbols_bulk(fixture$root), "[Cc]hanged|[Ss]tale")
  expect_identical(readr::read_lines(fixture$path), "concurrent_edit <- TRUE")
  writeLines("f <- function() column1", fixture$path)
  state$on_prompt <- NULL
  local_mocked_bindings(.write_unsafe = function(x, file) {
    if (basename(file) == "z.R") stop("fixture write failure")
    readr::write_lines(x, file)
  }, .package = "pkgtools")
  expect_error(fix_unresolved_symbols_bulk(fixture$root), "fixture write failure")
  expect_identical(readr::read_lines(fixture$path), "f <- function() column1")
  expect_identical(readr::read_lines(beta), "g <- function() column2")
})

test_that("width validation and lifecycle deprecation are explicit", {
  expect_error(fix_unresolved_symbols(width = 0), "width")
  expect_error(fix_unresolved_symbols_bulk(width = NA_real_), "width")
  withr::local_options(lifecycle_verbosity = "warning")
  local_mocked_bindings(as.package = function(...) stop("legacy boundary"), .package = "devtools")
  expect_warning(result <- tryCatch(fix_global_variables(), error = conditionMessage),
    class = "lifecycle_warning_deprecated")
  expect_identical(result, "legacy boundary")
})

test_that("fix_check_bulk uses local declarations without running checks", {
  fixture <- unresolved_fixture("f <- function(x) x")
  calls <- character()
  record <- function(name, result = NULL) function(...) { calls <<- c(calls, name); result }
  local_mocked_bindings(.commit_if_needed = record("commit"),
    fix_unqualified_fns_bulk = record("qualify"), fix_unresolved_symbols_bulk = record("symbols"),
    qcheck = record("check", list()), fix_non_standard_files = record("files"),
    fix_utf8_encoding_bulk = record("encoding"), fix_dependencies = record("deps"),
    fix_global_variables = function(...) stop("Use the replacement"), .package = "pkgtools")
  fix_check_bulk(fixture$root)
  expect_identical(calls, c("commit", "qualify", "symbols", "files", "encoding", "deps"))
})

test_that("an existing globals.R file is never an editing target", {
  fixture <- unresolved_fixture("f <- function() column1")
  path <- file.path(fixture$root, "R", "globals.R")
  original <- "legacy <- function() legacy_column"
  writeLines(original, path)
  unresolved_bulk()
  result <- fix_unresolved_symbols_bulk(fixture$root)
  expect_false(path %in% result$path)
  expect_identical(readr::read_lines(path), original)
  state <- unresolved_editor(list(id = "globals-document", path = path,
    contents = original, selection = list()))
  withr::local_options(pkgtools.punk_mode = TRUE)
  fix_unresolved_symbols()
  expect_length(state$writes, 0L)
})

test_that("implicit generators and top-level callbacks keep their return values", {
  withr::local_options(pkgtools.punk_mode = TRUE)
  for (code in c(
    "factory <- function(data) function(limit) dplyr::filter(data, column1 > limit)",
    "result <- lapply(list(data), function(data) dplyr::filter(data, column1 > 0))"
  )) {
    fixture <- unresolved_fixture(code)
    state <- unresolved_editor(fixture$context)
    fix_unresolved_symbols()
    before <- new.env(parent = baseenv())
    after <- new.env(parent = baseenv())
    before$data <- after$data <- data.frame(column1 = c(-1, 5))
    eval(parse(text = code), before)
    eval(parse(text = state$writes[[1]]), after)
    if (exists("factory", before, inherits = FALSE)) {
      expect_identical(after$factory(after$data)(0), before$factory(before$data)(0))
    } else expect_identical(after$result, before$result)
  }
})

test_that("a callback default can resolve through an otherwise empty parent body", {
  withr::local_options(pkgtools.punk_mode = TRUE)
  for (code in list("f <- function(cb = function() column1) {}",
    c("f <- function(cb = function() column1) {", "  # Keep this comment", "}"))) {
    fixture <- unresolved_fixture(code)
    state <- unresolved_editor(fixture$context)
    fix_unresolved_symbols()
    expect_match(state$writes[[1]], "column1 = NULL", fixed = TRUE)
    if (length(code) > 1L) {
      expect_match(state$writes[[1]], "# Keep this comment\n  column1 = NULL", fixed = TRUE)
    }
    expect_message(fix_unresolved_symbols(), "No unresolved symbols")
    expect_length(state$writes, 1L)
  }
})

test_that('column names matching stats, base and utils functions are declared', {
  code <- c('f <- function(data, bound_parameter) {',
    '  bound_local <- 1',
    '  dplyr::mutate(data, result = offset + mean + head + bound_parameter + bound_local + known_constant + pi)',
    '}')
  fixture <- unresolved_fixture(code)
  state <- unresolved_editor(fixture$context)
  withr::local_options(pkgtools.punk_mode = TRUE)
  fix_unresolved_symbols()
  expect_match(state$writes[[1]], '  head = mean = offset = NULL', fixed = TRUE)
  expect_false(grepl('bound_parameter =|bound_local = NULL|known_constant =|pi =', state$writes[[1]]))
  before <- new.env(parent = baseenv()); after <- new.env(parent = baseenv())
  before$known_constant <- after$known_constant <- 42
  eval(parse(text = code), before)
  eval(parse(text = state$writes[[1]]), after)
  data <- data.frame(offset = c(1, 2), mean = c(3, 4), head = c(5, 6))
  expect_identical(after$f(data, 2), before$f(data, 2))
  expect_message(fix_unresolved_symbols(), 'No unresolved symbols')
  expect_length(state$writes, 1L)
})

test_that('bulk declarations retain function-name collisions without guessing callback intent', {
  fixture <- unresolved_fixture(c('f <- function(x) {',
    '  offset + head + mean', '  lapply(x, rnorm)',
    '  list(stats::offset, stats::rnorm, utils::head, base::mean)',
    '  stats::rnorm(1); mean(x)', '}'))
  unresolved_bulk()
  report <- fix_unresolved_symbols_bulk(fixture$root)
  index <- match(normalizePath(fixture$path, mustWork = TRUE), report$path)
  expect_setequal(report$matches[[index]]$name, c('offset', 'head', 'mean', 'rnorm'))
  expect_match(paste(readr::read_lines(fixture$path), collapse = '\n'),
    'head = mean = offset = rnorm = NULL', fixed = TRUE)
  expect_message(again <- fix_unresolved_symbols_bulk(fixture$root), 'No unresolved symbols')
  expect_false(any(again$changed))
})

test_that('function calls and qualified function values alone do not produce declarations', {
  fixture <- unresolved_fixture(c('f <- function(x, rnorm) {',
    '  list(stats::offset, stats::rnorm, utils::head, base::mean)',
    '  mean(x); rnorm(1)', '}'))
  state <- unresolved_editor(fixture$context)
  withr::local_options(pkgtools.punk_mode = TRUE)
  expect_message(fix_unresolved_symbols(), 'No unresolved symbols')
  expect_length(state$writes, 0L)
})

check_fixture <- function(code, vignette = FALSE) {
  root <- withr::local_tempdir(.local_envir = parent.frame())
  withr::local_dir(root, .local_envir = parent.frame())
  local_mocked_bindings(.commit_if_needed = function(...) stop('Unexpected commit'),
    qcheck = function(...) stop('Unexpected package check'),
    .package = 'pkgtools', .env = parent.frame())
  dir.create(file.path(root, 'R')); dir.create(file.path(root, 'vignettes'))
  writeLines(c('Package: checkfixture', 'Version: 0.0.1', 'Title: Check fixture',
    'Description: Workflow tests.', 'License: MIT', 'Imports: stats', 'Encoding: UTF-8'),
    file.path(root, 'DESCRIPTION'))
  writeLines('export(helper)', file.path(root, 'NAMESPACE'))
  writeLines('helper <- function(x) x', file.path(root, 'R', 'helper.R'))
  path <- file.path(root, if (vignette) 'vignettes/example.Rmd' else 'R/example.R')
  writeLines('saved_version <- TRUE', path)
  list(root = root, path = path, context = list(id = 'check-document', path = path, contents = code))
}

check_editor <- function(context) {
  state <- new.env(parent = emptyenv()); state$context <- context; state$writes <- list()
  local_mocked_bindings(getSourceEditorContext = function(id = NULL) state$context,
    setDocumentContents = function(text, id = NULL) {
      state$writes <- c(state$writes, list(text))
      state$context$contents <- readr::read_lines(I(text))
    }, .package = 'rstudioapi', .env = parent.frame())
  state
}

test_that('fix_check composes all source edits into one review and one editor update', {
  code <- c('f <- function(data) {', '  # Keep this comment',
    '  helper(median(data$x)) + unknown_column', '  "café"', '}')
  fixture <- check_fixture(code)
  state <- check_editor(fixture$context)
  description <- readr::read_lines(file.path(fixture$root, 'DESCRIPTION'))
  withr::local_options(pkgtools.punk_mode = FALSE)
  reviews <- 0L
  local_mocked_bindings(merge_code = function(value, new, ...) {
    reviews <<- reviews + 1L
    expect_identical(value, code)
    expect_match(paste(new, collapse = '\n'), 'stats::median', fixed = TRUE)
    expect_match(paste(new, collapse = '\n'), 'unknown_column = NULL', fixed = TRUE)
    expect_match(paste(new, collapse = '\n'), 'caf\\u00e9', fixed = TRUE)
    new
  }, qcheck = function(...) stop('Must not check'),
    .commit_if_needed = function(...) stop('Must not commit editor changes'),
    fix_non_standard_files = function(...) stop('Must not change project files'),
    fix_dependencies = function(...) stop('Must not change project metadata'), .package = 'pkgtools')
  fix_check()
  expect_identical(reviews, 1L)
  expect_length(state$writes, 1L)
  expect_match(state$context$contents[[3]], 'unknown_column = NULL', fixed = TRUE)
  expect_true(any(grepl('helper(stats::median', state$context$contents, fixed = TRUE)))
  expect_identical(readr::read_lines(fixture$path), 'saved_version <- TRUE')
  expect_identical(readr::read_lines(file.path(fixture$root, 'DESCRIPTION')), description)
  expect_false(file.exists(file.path(fixture$root, '.Rbuildignore')))
  expect_message(fix_check(), 'No source fixes')
  expect_length(state$writes, 1L)
})

test_that('combined editor review can be declined and rejects stale contents', {
  fixture <- check_fixture('f <- function(x) median(x) + unknown_column')
  state <- check_editor(fixture$context)
  withr::local_options(pkgtools.punk_mode = FALSE)
  local_mocked_bindings(merge_code = function(value, new, ...) value, .package = 'pkgtools')
  fix_check()
  expect_length(state$writes, 0L)
  local_mocked_bindings(merge_code = function(value, new, ...) {
    state$context$contents <- 'changed <- TRUE'
    new
  }, .package = 'pkgtools')
  expect_error(fix_check(), 'Editor document changed')
  expect_length(state$writes, 0L)
})

test_that('later planning errors do not apply earlier fixes to the editor', {
  fixture <- check_fixture('f <- function(x) median(x) + unknown_column')
  state <- check_editor(fixture$context)
  withr::local_options(pkgtools.punk_mode = TRUE)
  local_mocked_bindings(.utf8_review = function(...) stop('final planning failed'), .package = 'pkgtools')
  expect_error(fix_check(), 'final planning failed')
  expect_length(state$writes, 0L)
  expect_identical(state$context, fixture$context)
})

test_that('combined vignette fixes qualify package calls and leave prose and globals alone', {
  code <- c('Café prose.', '```{r}', 'f <- function(x) {',
    '  helper(median(x)) + unknown_column', '  "café"', '}', '```')
  fixture <- check_fixture(code, vignette = TRUE)
  state <- check_editor(fixture$context)
  withr::local_options(pkgtools.punk_mode = TRUE)
  fix_check()
  expect_length(state$writes, 1L)
  expect_identical(state$context$contents[[1]], code[[1]])
  expect_match(state$writes[[1]], 'checkfixture::helper(stats::median', fixed = TRUE)
  expect_match(state$writes[[1]], 'caf\\u00e9', fixed = TRUE)
  expect_false(grepl('unknown_column = NULL', state$writes[[1]], fixed = TRUE))
})

test_that('bulk retains package fixes in order with no check or editor access', {
  fixture <- check_fixture('f <- function(x) x')
  calls <- character()
  record <- function(name) function(pkg) {
    expect_identical(pkg, fixture$root)
    calls <<- c(calls, name)
  }
  local_mocked_bindings(.commit_if_needed = function(path, message) {
    expect_identical(normalizePath(path, mustWork = TRUE),
      normalizePath(fixture$root, mustWork = TRUE))
    calls <<- c(calls, 'commit')
  }, fix_unqualified_fns_bulk = record('qualify'), fix_unresolved_symbols_bulk = record('symbols'),
    fix_non_standard_files = record('files'), fix_utf8_encoding_bulk = record('encoding'),
    fix_dependencies = record('deps'), qcheck = function(...) stop('Must not check'),
    .source_editor_fix = function(...) stop('Must not use editor'), .package = 'pkgtools')
  expect_message(fix_check_bulk(fixture$root), 'Fixing package issues complete')
  expect_identical(calls, c('commit', 'qualify', 'symbols', 'files', 'encoding', 'deps'))
})

test_that('the editor fix-check is an exported interactive RStudio addin', {
  expect_length(formals(fix_check), 0L)
  expect_true('fix_check_bulk' %in% getNamespaceExports('pkgtools'))
  addins <- read.dcf(system.file('rstudio', 'addins.dcf', package = 'pkgtools', mustWork = TRUE))
  entry <- addins[addins[, 'Binding'] == 'fix_check', , drop = FALSE]
  expect_equal(nrow(entry), 1L)
  expect_identical(unname(entry[1L, 'Name']), 'Fix current file')
  expect_identical(unname(tolower(entry[1L, 'Interactive'])), 'true')
  expect_true(all(c('run_commented_code', 'switch_standalone_snapshot', 'switch_expect_equals') %in%
    addins[, 'Binding']))
})

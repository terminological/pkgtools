encoding_fixture <- function(code, extension = '.R', folder = 'R') {
  root <- withr::local_tempdir(.local_envir = parent.frame())
  for (dir in c('R', 'tests/testthat', 'vignettes')) dir.create(file.path(root, dir), recursive = TRUE)
  writeLines(c('Package: encodingfixture', 'Version: 0.0.1', 'Title: Encoding fixture',
    'Description: Encoding tests.', 'License: MIT', 'Encoding: UTF-8'), file.path(root, 'DESCRIPTION'))
  path <- file.path(root, folder, paste0('example', extension))
  readr::write_lines(code, path)
  local_mocked_bindings(qcheck = function(...) stop('Must not check the package'),
    .commit_if_needed = function(...) invisible(NULL), .package = 'pkgtools', .env = parent.frame())
  list(root = root, path = path, context = list(id = 'encoding-document', path = path, contents = code))
}

encoding_editor <- function(context) {
  state <- new.env(parent = emptyenv())
  state$context <- context
  state$writes <- list()
  local_mocked_bindings(getSourceEditorContext = function(id = NULL) state$context,
    setDocumentContents = function(text, id = NULL) {
      state$writes <- c(state$writes, list(text))
      state$context$contents <- readr::read_lines(I(text))
    }, .package = 'rstudioapi', .env = parent.frame())
  state
}

test_that('editor escapes literal Unicode in the current buffer, preserving other text', {
  fixture <- encoding_fixture(c('# café', "#' café documentation", '`café` <- "saved"'))
  state <- encoding_editor(fixture$context)
  state$context$contents <- c('# café', "#' café documentation", '`café` <- "café ☃ 😀"')
  withr::local_options(pkgtools.punk_mode = TRUE)
  fix_utf8_encoding()
  expect_identical(state$context$contents, c('# café', "#' café documentation",
    '`café` <- "caf\\u00e9 \\u2603 \\U0001f600"'))
  expect_identical(readr::read_lines(fixture$path), fixture$context$contents)
  expect_message(fix_utf8_encoding(), 'No Unicode strings')
  expect_length(state$writes, 1L)
})

test_that('raw, multiline, escaped and control-containing literals retain their values', {
  code <- c('values <- list("café\\n\\t\\\"\\\\", \'naïve\',',
    '  r"(café\\n\\path)" , r"---[😀"quote]---",',
    '  "\\x01é", "first café', 'second naïve", r"(raw café', 'second 😀)")')
  fixture <- encoding_fixture(code)
  state <- encoding_editor(fixture$context)
  withr::local_options(pkgtools.punk_mode = TRUE)
  fix_utf8_encoding()
  before <- new.env(parent = baseenv()); after <- new.env(parent = baseenv())
  eval(parse(text = code), before)
  eval(parse(text = state$context$contents), after)
  expect_identical(after$values, before$values)
  expect_false(any(grepl('[^\001-\177]', state$context$contents)))
  expect_length(state$context$contents, length(code))
})

test_that('vignette prose, YAML, math, non-R fences and code comments stay Unicode', {
  code <- c('---', 'title: "café"', '---', '', 'Résumé: naïve ≤ 3; $α + β$.',
    '```python', 'x = "café"', '```', '```{r}', '# café comment',
    'x <- "café"', '```', 'Inline `r paste("naïve")` and literal `"café"`.')
  fixture <- encoding_fixture(code, '.Rmd', 'vignettes')
  state <- encoding_editor(fixture$context)
  withr::local_options(pkgtools.punk_mode = TRUE)
  fix_utf8_encoding()
  expected <- code
  expected[[11]] <- 'x <- "caf\\u00e9"'
  expected[[13]] <- 'Inline `r paste("na\\u00efve")` and literal `"café"`.'
  expect_identical(state$context$contents, expected)
})

test_that('roxygen code is escaped without editing documentation or dropping prefixes', {
  code <- c("#' A café example", "#' @examples", "#' x <- \"café", "#' naïve\"",
    "#' y <- r\"(raw café", "#' naïve)\"", "#' @unit", "#' z <- \"😀\"", 'f <- function() "café"')
  fixture <- encoding_fixture(code)
  state <- encoding_editor(fixture$context)
  withr::local_options(pkgtools.punk_mode = TRUE)
  fix_utf8_encoding()
  expect_identical(state$context$contents[[1]], code[[1]])
  expect_true(all(startsWith(state$context$contents[2:8], "#'")))
  expect_false(any(grepl('[^\001-\177]', state$context$contents[-1])))
  old <- read_r_blocks(fixture$path)
  fresh <- tempfile(fileext = '.R'); readr::write_lines(state$context$contents, fresh)
  new <- read_r_blocks(fresh)
  for (kind in c('examples', 'unit')) {
    before <- new.env(parent = baseenv()); after <- new.env(parent = baseenv())
    eval(parse(text = old$code[old$kind == kind]), before)
    eval(parse(text = new$code[new$kind == kind]), after)
    expect_identical(as.list(after), as.list(before))
  }
})

test_that('review cancellation and stale editor contents prevent writes', {
  fixture <- encoding_fixture('x <- "café"')
  state <- encoding_editor(fixture$context)
  withr::local_options(pkgtools.punk_mode = FALSE)
  local_mocked_bindings(merge_code = function(value, new, ...) value, .package = 'pkgtools')
  fix_utf8_encoding()
  expect_length(state$writes, 0L)
  local_mocked_bindings(merge_code = function(value, new, ...) {
    state$context$contents <- 'changed <- TRUE'
    new
  }, .package = 'pkgtools')
  expect_error(fix_utf8_encoding(), 'Editor document changed')
  expect_length(state$writes, 0L)
})

test_that('bulk scans R, tests and vignettes without a check and is idempotent', {
  fixture <- encoding_fixture('x <- "café"')
  vignette <- file.path(fixture$root, 'vignettes', 'example.Rmd')
  test <- file.path(fixture$root, 'tests', 'testthat', 'example.R')
  readr::write_lines(c('Café prose.', '```{r}', 'x <- "naïve"', '```'), vignette)
  readr::write_lines('x <- "😀"', test)
  original_description <- readr::read_lines(file.path(fixture$root, 'DESCRIPTION'))
  local_mocked_bindings(askYesNo = function(...) TRUE, .package = 'utils')
  result <- fix_utf8_encoding_bulk(fixture$root)
  expect_equal(sum(result$changed), 3L)
  expect_match(readr::read_lines(fixture$path), 'caf\\u00e9', fixed = TRUE)
  expect_identical(readr::read_lines(vignette)[[1]], 'Café prose.')
  expect_identical(readr::read_lines(file.path(fixture$root, 'DESCRIPTION')), original_description)
  local_mocked_bindings(.write_unsafe = function(...) stop('No repeat writes'), .package = 'pkgtools')
  expect_message(again <- fix_utf8_encoding_bulk(fixture$root), 'No Unicode strings')
  expect_false(any(again$changed))
})

test_that('bulk decline, malformed code and stale source do not write', {
  fixture <- encoding_fixture('x <- "café"')
  local_mocked_bindings(askYesNo = function(...) FALSE, .package = 'utils')
  result <- fix_utf8_encoding_bulk(fixture$root)
  expect_true(result$changed[[1]])
  expect_identical(readr::read_lines(fixture$path), fixture$context$contents)
  readr::write_lines('x <- "café', fixture$path)
  expect_error(fix_utf8_encoding_bulk(fixture$root), 'parse|syntax')
  readr::write_lines(fixture$context$contents, fixture$path)
  local_mocked_bindings(askYesNo = function(...) {
    readr::write_lines('changed <- TRUE', fixture$path)
    TRUE
  }, .package = 'utils')
  expect_error(fix_utf8_encoding_bulk(fixture$root), 'Source changed')
  expect_identical(readr::read_lines(fixture$path), 'changed <- TRUE')
})

test_that('bulk restores earlier files after a later write failure', {
  fixture <- encoding_fixture('x <- "café"')
  second <- file.path(fixture$root, 'R', 'z.R')
  readr::write_lines('y <- "naïve"', second)
  first_bytes <- readBin(fixture$path, 'raw', file.info(fixture$path)$size)
  local_mocked_bindings(askYesNo = function(...) TRUE, .package = 'utils')
  local_mocked_bindings(.write_unsafe = function(x, file) {
    if (basename(file) == 'z.R') stop('fixture write failure')
    readr::write_lines(x, file)
  }, .package = 'pkgtools')
  expect_error(fix_utf8_encoding_bulk(fixture$root), 'fixture write failure')
  expect_identical(readBin(fixture$path, 'raw', file.info(fixture$path)$size), first_bytes)
  expect_identical(readr::read_lines(second), 'y <- "naïve"')
})

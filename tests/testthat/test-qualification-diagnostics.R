qualification_diagnostic_fixture <- function() {
  root <- withr::local_tempdir(.local_envir = parent.frame())
  withr::local_dir(root, .local_envir = parent.frame())
  for (dir in c('R', 'tests/testthat', 'vignettes')) dir.create(file.path(root, dir), recursive = TRUE)
  writeLines(c('Package: diagnosticsfixture', 'Version: 0.0.1', 'Title: Diagnostics fixture',
    'Description: Qualification diagnostics.', 'License: MIT', 'Imports: stats', 'Suggests: purrr'),
    file.path(root, 'DESCRIPTION'))
  writeLines('export(public)', file.path(root, 'NAMESPACE'))
  writeLines(c('public <- function(x) x', 'private <- function(x) x'), file.path(root, 'R', 'helpers.R'))
  local_mocked_bindings(.commit_if_needed = function(...) stop('Unexpected commit'), .package = 'pkgtools', .env = parent.frame())
  root
}

qualification_diagnostic_editor <- function(path, code) {
  state <- new.env(parent = emptyenv()); state$writes <- list()
  state$context <- list(id = 'diagnostic-editor', path = path, contents = code, selection = list())
  local_mocked_bindings(getSourceEditorContext = function(id = NULL) state$context,
    setDocumentContents = function(text, id = NULL) state$writes <- c(state$writes, list(text)),
    .package = 'rstudioapi', .env = parent.frame())
  state
}

qualification_capture <- function(expr) {
  warnings <- messages <- list()
  value <- withCallingHandlers(expr, pkgtools_qualification_warning = function(w) {
    warnings[[length(warnings) + 1L]] <<- w
    invokeRestart('muffleWarning')
  }, pkgtools_vignette_unmatched_message = function(m) {
    messages[[length(messages) + 1L]] <<- m
    invokeRestart('muffleMessage')
  })
  list(value = value, warnings = warnings, messages = messages)
}

test_that('private vignette calls and existing internal access warn without generating internal namespaces', {
  root <- qualification_diagnostic_fixture()
  path <- file.path(root, 'vignettes', 'public.Rmd')
  code <- c('```{r}', 'public(1); private(1); typpo_missing(1); stats::typpo_missing(1)',
    'diagnosticsfixture:::private(1); diagnosticsfixture::private(1)',
    'lapply(1, private)', 'f <- function(private) private(1)', '```')
  state <- qualification_diagnostic_editor(path, code)
  withr::local_options(pkgtools.punk_mode = TRUE)
  result <- qualification_capture(fix_unqualified_fns())
  expect_length(result$warnings, 1L)
  expect_s3_class(result$warnings[[1]], 'pkgtools_private_function_warning')
  private <- result$warnings[[1]]
  expect_match(conditionMessage(private), 'PRIVATE')
  expect_match(conditionMessage(private), 'private')
  expect_match(conditionMessage(private), 'public.Rmd:2')
  expect_equal(nrow(private$diagnostics), 4L)
  expect_length(result$messages, 1L)
  unresolved <- result$messages[[1]]
  expect_s3_class(unresolved, 'pkgtools_vignette_unmatched_message')
  expect_match(conditionMessage(unresolved), 'typpo_missing')
  expect_equal(nrow(unresolved$diagnostics), 2L)
  expected <- code
  expected[[2]] <- 'diagnosticsfixture::public(1); private(1); typpo_missing(1); stats::typpo_missing(1)'
  expect_identical(state$writes[[1]], paste(expected, collapse = '\n'))
})

test_that('examples warn on private helpers while R, tests and unit blocks retain package scope', {
  root <- qualification_diagnostic_fixture()
  code <- c("#' @examples", "#' public(1); private(1)", "#' @unit", "#' private(1)",
    'f <- function(x) private(x)')
  state <- qualification_diagnostic_editor(file.path(root, 'R', 'caller.R'), code)
  withr::local_options(pkgtools.punk_mode = TRUE)
  result <- qualification_capture(fix_unqualified_fns())
  expect_length(result$warnings, 1L)
  expect_s3_class(result$warnings[[1]], 'pkgtools_private_function_warning')
  expect_identical(result$warnings[[1]]$diagnostics$block_kind, 'examples')
  expect_identical(state$writes[[1]], paste(replace(code, 2, "#' diagnosticsfixture::public(1); private(1)"), collapse = '\n'))
  state$context$path <- file.path(root, 'tests', 'testthat', 'test-private.R')
  state$context$contents <- 'private(1); public(1)'
  expect_message(result <- qualification_capture(fix_unqualified_fns()), 'No unqualified functions')
  expect_length(result$warnings, 0L)
})

test_that('unresolved calls warn even when there are no safe edits', {
  root <- qualification_diagnostic_fixture()
  for (relative in c('R/a.R', 'tests/testthat/a.R', 'vignettes/a.R')) {
    state <- qualification_diagnostic_editor(file.path(root, relative), 'typpo_missing(1)')
    result <- qualification_capture(fix_unqualified_fns())
    if (startsWith(relative, 'vignettes/')) {
      expect_length(result$warnings, 0L)
      expect_length(result$messages, 1L)
      expect_identical(result$messages[[1]]$diagnostics$start_line, 1L)
    } else {
      expect_length(result$warnings, 1L)
      expect_s3_class(result$warnings[[1]], 'pkgtools_unresolved_function_warning')
      expect_match(conditionMessage(result$warnings[[1]]), ':1:')
    }
    expect_length(state$writes, 0L)
  }
  state <- qualification_diagnostic_editor(file.path(root, 'R', 'code.R'),
    c("#' @examples", "#' typpo_missing(1)", "#' @unit", "#' typpo_missing(1)",
      'f <- function(callback) callback(1)', 'obj$method(1)', 'factory()()', 'base::sum(1)'))
  result <- qualification_capture(fix_unqualified_fns())
  expect_equal(nrow(result$warnings[[1]]$diagnostics), 3L)
  expect_setequal(result$warnings[[1]]$diagnostics$name, c('typpo_missing', 'factory'))
  expect_length(state$writes, 0L)
})

test_that('call providers include suggestions and loaded namespaces in every source context', {
  root <- qualification_diagnostic_fixture()
  requireNamespace('splines', quietly = TRUE)
  state <- qualification_diagnostic_editor(file.path(root, 'R', 'caller.R'),
    c("#' @examples", "#' map_dfr(list(), identity)", "#' @unit", "#' map_dfr(list(), identity)",
      'f <- function(x) { map_dfr(x, identity); interpSpline(x, x) }'))
  withr::local_options(pkgtools.punk_mode = TRUE)
  result <- qualification_capture(fix_unqualified_fns())
  expect_length(result$warnings, 0L)
  expect_equal(sum(grepl('purrr::map_dfr', strsplit(state$writes[[1]], '\n', fixed = TRUE)[[1]], fixed = TRUE)), 3L)
  expect_match(state$writes[[1]], 'splines::interpSpline', fixed = TRUE)
  state$context$contents <- 'lapply(x, map_dfr)'
  expect_message(result <- qualification_capture(fix_unqualified_fns()), 'No unqualified functions')
  expect_length(result$warnings, 0L)
})

test_that('bulk aggregates classed warnings and exposes per-file diagnostics before confirmation', {
  root <- qualification_diagnostic_fixture()
  path <- file.path(root, 'vignettes', 'example.Rmd')
  writeLines(c('```{r}', 'private(1); public(1); typpo_missing(1)', '```'), path)
  writeLines('typpo_other(1)', file.path(root, 'R', 'other.R'))
  warned <- character()
  local_mocked_bindings(askYesNo = function(...) {
    expect_length(warned, 2L)
    FALSE
  }, .package = 'utils')
  warnings <- list()
  report <- withCallingHandlers(fix_unqualified_fns_bulk(root), pkgtools_qualification_warning = function(w) {
    warned <<- c(warned, class(w)[1])
    warnings[[length(warnings) + 1L]] <<- w
    invokeRestart('muffleWarning')
  })
  result <- list(value = report, warnings = warnings)
  expect_length(result$warnings, 2L)
  report <- result$value
  expect_true('diagnostics' %in% names(report))
  diagnostics <- dplyr::bind_rows(report$diagnostics)
  expect_equal(nrow(diagnostics), 3L)
  expect_setequal(diagnostics$kind, c('private_function', 'unresolved_function'))
  expect_false(any(grepl(':::', unlist(report$content), fixed = TRUE)))
  expect_identical(readr::read_lines(path), c('```{r}', 'private(1); public(1); typpo_missing(1)', '```'))
})

test_that('private names do not fall back to external exports and warnings-as-errors prevent writes', {
  root <- qualification_diagnostic_fixture()
  write('median <- function(x) x', file.path(root, 'R', 'helpers.R'), append = TRUE)
  state <- qualification_diagnostic_editor(file.path(root, 'vignettes', 'api.R'), 'median(1)')
  withr::local_options(pkgtools.punk_mode = TRUE)
  result <- qualification_capture(fix_check())
  expect_length(result$warnings, 1L)
  expect_s3_class(result$warnings[[1]], 'pkgtools_private_function_warning')
  expect_length(state$writes, 0L)
  withr::local_options(warn = 2)
  expect_error(fix_unqualified_fns(), 'PRIVATE')
  expect_length(state$writes, 0L)
})

test_that('bulk namespace repair never writes dependency declarations', {
  root <- qualification_diagnostic_fixture()
  requireNamespace('splines', quietly = TRUE)
  path <- file.path(root, 'R', 'caller.R')
  writeLines('f <- function(x) { map_dfr(x, identity); interpSpline(x, x) }', path)
  description <- readBin(file.path(root, 'DESCRIPTION'), 'raw', file.info(file.path(root, 'DESCRIPTION'))$size)
  local_mocked_bindings(.commit_if_needed = function(...) invisible(NULL),
    .write_unsafe = function(x, file) {
      if (basename(file) == 'DESCRIPTION') stop('Qualification must not write DESCRIPTION')
      readr::write_lines(x, file)
    }, .package = 'pkgtools')
  local_mocked_bindings(askYesNo = function(...) TRUE, .package = 'utils')
  result <- qualification_capture(fix_unqualified_fns_bulk(root))
  expect_length(result$warnings, 0L)
  expect_match(readr::read_lines(path), 'purrr::map_dfr', fixed = TRUE)
  expect_match(readr::read_lines(path), 'splines::interpSpline', fixed = TRUE)
  expect_identical(readBin(file.path(root, 'DESCRIPTION'), 'raw', length(description)), description)
})

test_that('non-package analysis files warn about unresolved literal calls', {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  state <- qualification_diagnostic_editor(file.path(root, 'analysis.R'),
    'local <- function(x) x; local(1); callback_factory()()')
  result <- qualification_capture(fix_unqualified_fns())
  expect_length(result$warnings, 1L)
  expect_identical(result$warnings[[1]]$diagnostics$name, 'callback_factory')
  expect_length(state$writes, 0L)
})

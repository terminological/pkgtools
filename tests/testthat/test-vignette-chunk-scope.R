vignette_scope_fixture <- function() {
  root <- withr::local_tempdir(.local_envir = parent.frame())
  withr::local_dir(root, .local_envir = parent.frame())
  for (dir in c('R', 'vignettes', 'tests/testthat')) dir.create(file.path(root, dir), recursive = TRUE)
  writeLines(c('Package: chunksfixture', 'Version: 0.0.1', 'Title: Chunks',
    'Description: Vignette scope tests.', 'Imports: stats'), file.path(root, 'DESCRIPTION'))
  writeLines('export(public)', file.path(root, 'NAMESPACE'))
  writeLines(c('private <- function(x) x', 'public <- function(x) x'), file.path(root, 'R', 'helpers.R'))
  local_mocked_bindings(.commit_if_needed = function(...) stop('Unexpected commit'), .package = 'pkgtools', .env = parent.frame())
  root
}

vignette_scope_editor <- function(path, code) {
  state <- new.env(parent = emptyenv()); state$writes <- list()
  state$context <- list(id = 'chunks-document', path = path, contents = code, selection = list())
  local_mocked_bindings(getSourceEditorContext = function(id = NULL) state$context,
    setDocumentContents = function(text, id = NULL) state$writes <- c(state$writes, list(text)),
    .package = 'rstudioapi', .env = parent.frame())
  state
}

vignette_scope_capture <- function(expr) {
  warnings <- messages <- list()
  value <- withCallingHandlers(expr,
    pkgtools_qualification_warning = function(w) { warnings[[length(warnings) + 1L]] <<- w; invokeRestart('muffleWarning') },
    message = function(m) { messages[[length(messages) + 1L]] <<- m; invokeRestart('muffleMessage') })
  list(value = value, warnings = warnings, messages = messages)
}

vignette_scope_summaries <- function(result) {
  Filter(function(m) inherits(m, 'pkgtools_vignette_unmatched_message'), result$messages)
}

test_that('earlier chunk functions resolve calls and references before package providers', {
  root <- vignette_scope_fixture()
  code <- c('```{r setup}', 'local_helper <- function(x) x', 'median <- function(x) x',
    'private <- function(x) x', '```', 'Text `r local_helper(1)`.',
    '```{r use}', 'local_helper(1); median(1); private(1)',
    'lapply(1, median); lapply(1, private)', 'public(1)', '```')
  state <- vignette_scope_editor(file.path(root, 'vignettes', 'example.Rmd'), code)
  withr::local_options(pkgtools.punk_mode = TRUE)
  result <- vignette_scope_capture(fix_unqualified_fns_eager(using = 'stats'))
  expect_length(result$warnings, 0L)
  expect_length(vignette_scope_summaries(result), 0L)
  expect_identical(state$writes[[1]], paste(replace(code, 10, 'chunksfixture::public(1)'), collapse = '\n'))
  state$context$contents <- sub('public\\(1\\)', 'chunksfixture::public(1)', code)
  result <- vignette_scope_capture(fix_check())
  expect_length(result$warnings, 0L)
  expect_length(vignette_scope_summaries(result), 0L)
  expect_length(state$writes, 1L)
})

test_that('later, nested and explicitly skipped definitions do not hide unmatched calls', {
  root <- vignette_scope_fixture()
  code <- c('```{r first}', 'later_helper(1)', '```',
    '```{r skipped, eval = FALSE}', 'skipped_helper <- function(x) x', '```',
    '```{r yaml}', '#| eval: false', 'yaml_skipped <- function(x) x', '```',
    '```{r active, fig.cap = "eval=FALSE"}', 'active_helper <- function(x) x',
    'factory <- function() { nested_helper <- function(x) x; nested_helper }', '```',
    '```{r later}', 'later_helper <- function(x) x',
    'skipped_helper(1); yaml_skipped(1); nested_helper(1); active_helper(1)', '```')
  state <- vignette_scope_editor(file.path(root, 'vignettes', 'execution.Rmd'), code)
  result <- vignette_scope_capture(fix_unqualified_fns())
  expect_length(result$warnings, 0L)
  summary <- vignette_scope_summaries(result)
  expect_length(summary, 1L)
  expect_identical(conditionMessage(summary[[1]]),
    'Unmatched vignette functions: later_helper, nested_helper, skipped_helper, yaml_skipped')
  expect_setequal(summary[[1]]$diagnostics$name,
    c('later_helper', 'nested_helper', 'skipped_helper', 'yaml_skipped'))
  expect_length(state$writes, 0L)
})

test_that('source-created functions remain unmatched without executing source directives', {
  root <- vignette_scope_fixture()
  writeLines(c('stop("Do not execute setup")', 'sourced_helper <- function(x) x'), file.path(root, 'vignettes', 'setup.R'))
  code <- c('```{r}', 'source("setup.R")', 'sourced_helper(1); unknown_z(1); unknown_z(2)', '```')
  state <- vignette_scope_editor(file.path(root, 'vignettes', 'sources.Rmd'), code)
  withr::local_options(warn = 2)
  result <- vignette_scope_capture(fix_check())
  expect_length(result$warnings, 0L)
  expect_length(result$messages, 1L)
  expect_identical(conditionMessage(result$messages[[1]]), 'Unmatched vignette functions: sourced_helper, unknown_z')
  expect_length(state$writes, 0L)
})

test_that('private API and non-vignette unresolved calls retain prominent warnings', {
  root <- vignette_scope_fixture()
  state <- vignette_scope_editor(file.path(root, 'vignettes', 'api.Rmd'),
    c('```{r}', 'private(1); missing_helper(1); chunksfixture:::private(1)', '```'))
  result <- vignette_scope_capture(fix_unqualified_fns())
  expect_length(result$warnings, 1L)
  expect_s3_class(result$warnings[[1]], 'pkgtools_private_function_warning')
  expect_length(vignette_scope_summaries(result), 1L)
  state$context$path <- file.path(root, 'R', 'code.R')
  state$context$contents <- c("#' @examples", "#' missing_helper(1)", 'f <- function() missing_helper(1)')
  result <- vignette_scope_capture(fix_unqualified_fns())
  expect_length(result$warnings, 1L)
  expect_s3_class(result$warnings[[1]], 'pkgtools_unresolved_function_warning')
  expect_length(vignette_scope_summaries(result), 0L)
})

test_that('bulk resolution is file-local and unmatched names are summarized once', {
  root <- vignette_scope_fixture()
  a <- file.path(root, 'vignettes', 'a.Rmd')
  b <- file.path(root, 'vignettes', 'b.Rmd')
  writeLines(c('```{r setup}', 'helper_a <- function(x) x', '```', '```{r}',
    'helper_a(1); unknown_z(1); unknown_z(2)', '```'), a)
  writeLines(c('```{r}', 'helper_a(1); unknown_z(1)', '```'), b)
  writeLines('typo_runtime(1)', file.path(root, 'R', 'caller.R'))
  result <- vignette_scope_capture(fix_unqualified_fns_bulk(root))
  expect_length(result$warnings, 1L)
  expect_identical(result$warnings[[1]]$diagnostics$name, 'typo_runtime')
  summary <- vignette_scope_summaries(result)
  expect_length(summary, 1L)
  expect_identical(conditionMessage(summary[[1]]), 'Unmatched vignette functions: helper_a, unknown_z')
  diagnostics <- dplyr::bind_rows(result$value$diagnostics)
  expect_equal(sum(diagnostics$name == 'helper_a'), 1L)
  expect_equal(diagnostics$file[diagnostics$name == 'helper_a'], normalizePath(b))
  expect_equal(sum(diagnostics$name == 'unknown_z'), 3L)
})

test_that('chunk-local resolution also works outside package directories', {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  state <- vignette_scope_editor(file.path(root, 'analysis.Rmd'),
    c('```{r}', 'helper <- function(x) x', '```', 'Inline `r helper(1)`.'))
  result <- vignette_scope_capture(fix_unqualified_fns())
  expect_length(result$warnings, 0L)
  expect_length(vignette_scope_summaries(result), 0L)
  expect_length(state$writes, 0L)
})

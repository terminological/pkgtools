comment_editor <- function(code, path = 'script.R', start = c(1, 1), end = NULL) {
  if (is.null(end)) end <- c(length(code), nchar(code[[length(code)]]) + 1L)
  state <- new.env(parent = emptyenv())
  state$context <- list(id = 'comment-document', path = path, contents = code,
    selection = list(list(range = rstudioapi::document_range(start, end), text = '')))
  state$writes <- list(); state$ranges <- list(); state$stale <- NULL
  local_mocked_bindings(getSourceEditorContext = function(id = NULL) {
    if (!is.null(id) && !is.null(state$stale)) return(state$stale)
    state$context
  }, modifyRange = function(location, text, id) {
    state$writes <- c(state$writes, list(list(location = location, text = text, id = id)))
    rows <- seq.int(location$start[["row"]], location$end[["row"]])
    changed <- strsplit(text, '\n', fixed = TRUE)[[1L]]
    if (!length(changed)) changed <- ''
    state$context$contents[rows] <- changed
  }, setSelectionRanges = function(ranges, id) {
    state$ranges <- c(state$ranges, list(ranges))
    state$context$selection[[1]]$range <- ranges[[1]]
  }, .package = 'rstudioapi', .env = parent.frame())
  state
}

test_that('R lines cycle through standard and roxygen comments while preserving whitespace', {
  original <- c('  x <- "café"  ', '\ty <- 2', '', '   ')
  state <- comment_editor(original)
  cycle_comments()
  expect_identical(state$context$contents, c('  # x <- "café"  ', '\t# y <- 2', '', '   '))
  cycle_comments()
  expect_identical(state$context$contents, c('  #\' x <- "café"  ', '\t#\' y <- 2', '', '   '))
  cycle_comments()
  expect_identical(state$context$contents, original)
  expect_length(state$writes, 3L)
  expect_identical(state$writes[[1]]$id, 'comment-document')
  expect_length(formals(cycle_comments), 0L)
})

test_that('mixed R comment states cycle independently and strip only one prefix', {
  state <- comment_editor(c('x', '# y', "#' z", '## heading', '#no_space', "#'@param x value"))
  cycle_comments()
  expect_identical(state$context$contents,
    c('# x', "#' y", 'z', "#' # heading", "#' no_space", '@param x value'))
})

test_that('partial selections expand to lines, excluding an end at column one', {
  code <- c('before', '  x <- 1', '  y <- 2', 'after')
  state <- comment_editor(code, start = c(2, 4), end = c(4, 1))
  cycle_comments()
  expect_identical(state$context$contents, c('before', '  # x <- 1', '  # y <- 2', 'after'))
  expect_equal(state$writes[[1]]$location$start[["row"]], 2)
  expect_equal(state$writes[[1]]$location$end[["row"]], 3)
  cycle_comments()
  expect_identical(state$context$contents[2:3], c("  #' x <- 1", "  #' y <- 2"))
})

test_that('a collapsed selection uses the current line and blank-only selections do nothing', {
  state <- comment_editor(c('before', 'x'), start = c(2, 2), end = c(2, 2))
  cycle_comments()
  expect_identical(state$context$contents, c('before', '# x'))
  state <- comment_editor(c('', '  '))
  cycle_comments()
  expect_length(state$writes, 0L)
})

test_that('Markdown prose toggles line by line without touching inline code', {
  for (extension in c('.md', '.Rmd', '.qmd')) {
    original <- c('  Café `r mean(x)`  ', '> Text', '- List item', '', '```literal```')
    state <- comment_editor(original, path = paste0('document', extension))
    cycle_comments()
    expect_identical(state$context$contents,
      c('  <!-- Café `r mean(x)` -->  ', '<!-- > Text -->', '<!-- - List item -->', '',
        '<!-- ```literal``` -->'))
    cycle_comments()
    expect_identical(state$context$contents, original)
  }
})

test_that('R Markdown code chunks cycle R comments while prose uses HTML', {
  code <- c('Prose', '```{r setup}', '  x <- 1', '```', 'More prose')
  state <- comment_editor(code, path = 'vignette.Rmd', start = c(3, 1), end = c(3, 9))
  cycle_comments()
  expect_identical(state$context$contents[[3]], '  # x <- 1')
  cycle_comments()
  expect_identical(state$context$contents[[3]], "  #' x <- 1")
  code <- c('~~~r', 'x <- 1', '~~~')
  state <- comment_editor(code, path = 'README.md', start = c(2, 1), end = c(2, 7))
  cycle_comments()
  expect_identical(state$context$contents[[2]], '# x <- 1')
})

test_that('YAML, fence boundaries, non-R blocks and nested HTML abort without writes', {
  cases <- list(
    list(c('---', 'title: Example', '---', 'Body'), 2),
    list(c('```{r}', 'x <- 1', '```'), 1),
    list(c('```{r}', 'x <- 1', '```'), 3),
    list(c('```python', 'x = 1', '```'), 2),
    list(c('    indented code'), 1),
    list(c('<!-- unfinished'), 1),
    list(c('text --> suffix'), 1))
  for (case in cases) {
    state <- comment_editor(case[[1]], path = 'document.Rmd', start = c(case[[2]], 1),
      end = c(case[[2]], 2))
    expect_error(cycle_comments(), 'YAML|fence|code block|HTML')
    expect_length(state$writes, 0L)
  }
  state <- comment_editor(c('Prose', '```{r}', 'x <- 1', '```'), path = 'document.Rmd')
  expect_error(cycle_comments(), 'fence')
  expect_length(state$writes, 0L)
})

test_that('an unclosed R fence treats its final line as code, not a boundary', {
  state <- comment_editor(c('```{r}', 'x <- 1'), path = 'document.Rmd',
    start = c(2, 1), end = c(2, 7))
  cycle_comments()
  expect_identical(state$context$contents[[2]], '# x <- 1')
})

test_that('stale document text or selection aborts the range replacement', {
  for (field in c('id', 'path', 'contents', 'selection')) {
    state <- comment_editor('x <- 1')
    stale <- state$context
    stale[[field]] <- if (field == 'selection') list() else 'changed'
    state$stale <- stale
    expect_error(cycle_comments(), 'changed')
    expect_length(state$writes, 0L)
  }
})

test_that('cycle_comments is exported and registered as a fast text addin', {
  expect_true('cycle_comments' %in% getNamespaceExports('pkgtools'))
  addins <- read.dcf(system.file('rstudio', 'addins.dcf', package = 'pkgtools', mustWork = TRUE))
  entry <- addins[addins[, 'Binding'] == 'cycle_comments', , drop = FALSE]
  expect_equal(nrow(entry), 1L)
  expect_identical(unname(entry[1L, 'Name']), 'Cycle comments')
  expect_identical(unname(tolower(entry[1L, 'Interactive'])), 'false')
})

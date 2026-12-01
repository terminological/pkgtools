source_change_analysis <- function(lines, extension = ".R", crlf = FALSE) {
  path <- withr::local_tempfile(fileext = extension, .local_envir = parent.frame())
  if (crlf) {
    writeBin(charToRaw(paste0(paste(lines, collapse = "\r\n"), "\r\n")), path)
  } else {
    readr::write_lines(lines, path)
  }
  list(file = path, analysis = analyze_r_blocks(read_r_blocks(path)))
}

test_that("source changes validate and replace unsorted anchors without moving offsets", {
  code <- c("f <- function(x) {", "  mean(x); median(x); rnorm(1)", "}")
  fixture <- source_change_analysis(code)
  changes <- subset(fixture$analysis$functions, name %in% c("mean", "median", "rnorm"))
  changes$replace <- c("base::mean", "stats::median", "stats::rnorm")
  changes <- changes[c(2, 1, 3), ]
  expected <- c("f <- function(x) {", "  base::mean(x); stats::median(x); stats::rnorm(1)", "}")
  original <- changes
  result <- apply_source_changes(changes, file = fixture$file)
  expect_identical(result, list(new = expected, old = code))
  expect_identical(apply_source_changes(changes, fixture$file), result)
  expect_identical(apply_source_changes(changes, code = code), result)
  expect_identical(apply_source_changes(changes, code = paste(code, collapse = "\n")), result)
  expect_identical(readr::read_lines(fixture$file), code)
  expect_identical(changes, original)
})

test_that("multiline anchors support replacement, deletion, and anchored insertion", {
  fixture <- source_change_analysis(c("source(", '  "helpers.R"', ")"))
  changes <- fixture$analysis$sources
  changes$replace <- 'NULL\nmessage("done")\n'
  result <- apply_source_changes(changes, file = fixture$file)
  expect_identical(result$new, c("NULL", 'message("done")', ""))
  changes$replace <- ""
  expect_identical(apply_source_changes(changes, file = fixture$file)$new, character())

  fixture <- source_change_analysis("target <- 1")
  changes <- fixture$analysis$definitions
  changes$replace <- "extra <- NULL\ntarget"
  expect_identical(apply_source_changes(changes, fixture$file)$new,
    c("extra <- NULL", "target <- 1"))
  changes$replace <- "function("
  # This is review text, so incomplete replacement syntax is permitted.
  expect_identical(apply_source_changes(changes, fixture$file)$new, "function( <- 1")
})

test_that("every stale anchor is rejected before edits can be returned", {
  fixture <- source_change_analysis("mean(x); median(x)")
  changes <- fixture$analysis$functions
  changes$replace <- paste0("stats::", changes$name)
  changed <- "mean(x); random(x)"
  expect_error(apply_source_changes(changes, code = changed), "[Rr]ow 2.*match")
  expect_identical(changed, "mean(x); random(x)")
  expect_identical(readr::read_lines(fixture$file), "mean(x); median(x)")
  changes$start_line[1] <- 2L
  expect_error(apply_source_changes(changes, fixture$file), "[Rr]ow 1.*[Ll]ine")
})

test_that("matching text must also be a fresh node at the same range and type", {
  fixture <- source_change_analysis("foo")
  changes <- fixture$analysis$variables
  changes$replace <- "bar"
  # Same text at the same byte range, but now inside a larger string node.
  changes$start_column <- 1L
  changes$end_column <- 4L
  changes$start_byte <- 1L
  changes$end_byte <- 4L
  expect_error(apply_source_changes(changes, code = '"foo"'), "[Rr]ow 1.*node")
})

test_that("Unicode columns use UTF-8 bytes and CRLF offsets remain usable", {
  code <- c("# café", "f <- function() résumé + value")
  fixture <- source_change_analysis(code, crlf = TRUE)
  changes <- fixture$analysis$variables
  changes$replace <- c("résultat", "other")
  expected <- c("# café", "f <- function() résultat + other")
  expect_identical(apply_source_changes(changes, file = fixture$file),
    list(new = expected, old = code))
  expect_identical(apply_source_changes(changes, code = readr::read_lines(fixture$file))$new,
    expected)
  expect_identical(apply_source_changes(changes, code = paste(code, collapse = "\r\n"))$new,
    expected)
  broken <- changes[1, ]
  broken$start_column <- broken$start_column + 2L
  broken$start_byte <- broken$start_byte + 2L
  expect_error(apply_source_changes(broken, code = code), "UTF-8|match")
})

test_that("overlapping or zero-width edits are rejected and adjacent edits work", {
  fixture <- source_change_analysis("mean(x)")
  change <- fixture$analysis$functions
  change$replace <- "base::mean"
  expect_error(apply_source_changes(rbind(change, change), fixture$file), "[Oo]verlap")
  zero <- change
  zero$end_column <- zero$start_column
  zero$end_byte <- zero$start_byte
  expect_error(apply_source_changes(zero, fixture$file), "[Ee]mpty|zero")

  fixture <- source_change_analysis("f(x)")
  block <- fixture$analysis$blocks[1, ]
  nodes <- source_descendants(treesitter::tree_root_node(block$tree[[1]]))
  arguments <- Filter(function(node) treesitter::node_type(node) == "arguments", nodes)[[1]]
  # Function identifier [0,1) and its argument-list node [1,4) are adjacent.
  adjacent <- dplyr::bind_rows(
    fixture$analysis$functions,
    dplyr::as_tibble(c(source_location(arguments, block), list(node = list(arguments))))
  )
  adjacent$replace <- c("g", "(y)")
  expect_identical(apply_source_changes(adjacent, fixture$file)$new, "g(y)")
})

test_that("empty input permits exactly one insertion with all positions zero", {
  positions <- c("start_line", "start_column", "end_line", "end_column", "start_byte", "end_byte")
  changes <- tibble::as_tibble(stats::setNames(rep(list(0L), length(positions)), positions))
  changes$node <- list(NULL)
  changes$replace <- "first <- 1\nsecond <- 2"
  path <- withr::local_tempfile()
  file.create(path)
  expect_identical(apply_source_changes(changes, file = path),
    list(new = c("first <- 1", "second <- 2"), old = character()))
  tree <- treesitter::parser_parse(treesitter::parser(treesitter.r::language()), "")
  changes$node <- list(treesitter::tree_root_node(tree))
  expect_identical(apply_source_changes(changes, code = "")$new,
    c("first <- 1", "second <- 2"))
  expect_error(apply_source_changes(changes, code = "existing"), "[Ee]mpty|zero")
  expect_error(apply_source_changes(changes, code = c("", "")), "[Ee]mpty|zero")
  expect_error(apply_source_changes(rbind(changes, changes), file = path), "[Ss]ingle|[Oo]ne")
  changes$start_line <- 1L
  expect_error(apply_source_changes(changes, file = path), "zero")
})

test_that("schema, coordinate, replacement and input errors are informative", {
  fixture <- source_change_analysis("mean(x)")
  changes <- fixture$analysis$functions
  changes$replace <- "base::mean"
  expect_error(apply_source_changes(changes[, setdiff(names(changes), "node")], fixture$file), "node")
  invalid <- changes
  invalid$replace <- NA_character_
  expect_error(apply_source_changes(invalid, fixture$file), "replace")
  invalid <- changes
  invalid$replace <- list(c("first", "second"))
  expect_error(apply_source_changes(invalid, fixture$file), "replace")
  invalid <- changes
  invalid$start_column <- 0.5
  expect_error(apply_source_changes(invalid, fixture$file), "integer|whole")
  invalid <- changes
  invalid$end_column <- 100L
  expect_error(apply_source_changes(invalid, fixture$file), "[Rr]ow 1.*column")
  invalid <- changes
  invalid$start_byte <- -1L
  expect_error(apply_source_changes(invalid, fixture$file), "negative|nonnegative")
  expect_error(apply_source_changes(changes, code = NA_character_), "code")
  expect_error(apply_source_changes(changes, file = file.path(tempdir(), "missing-source-xyz.R")), "exist")
  expect_error(apply_source_changes(changes, code = "mean(x)", file = fixture$file), "[Oo]ne|both")
})

test_that("no-op changes preserve normalized line vectors and blank lines", {
  code <- c("x <- 1", "", "", "y <- 2", "")
  expect_identical(apply_source_changes(data.frame(), code = code), list(new = code, old = code))
  expect_identical(apply_source_changes(data.frame(), code = c("x\ny", "", "z\n")),
    list(new = c("x", "y", "", "z", ""), old = c("x", "y", "", "z", "")))
  expect_identical(apply_source_changes(data.frame(), code = character()),
    list(new = character(), old = character()))
})

test_that("single-node edits preserve roxygen and Markdown wrappers", {
  fixture <- source_change_analysis(c(
    "#' @examples", "#' median(x)", "f <- function() NULL"
  ))
  changes <- subset(fixture$analysis$functions, block_kind == "examples")
  changes$replace <- "stats::median"
  expect_identical(apply_source_changes(changes, fixture$file)$new,
    c("#' @examples", "#' stats::median(x)", "f <- function() NULL"))

  code <- c("# A vignette", "", "```{r}", "median(x)", "```", "Inline `r mean(x)`.")
  fixture <- source_change_analysis(code, extension = ".Rmd")
  changes <- fixture$analysis$functions
  changes$replace <- paste0("stats::", changes$name)
  expected <- c("# A vignette", "", "```{r}", "stats::median(x)", "```", "Inline `r stats::mean(x)`.")
  expect_identical(apply_source_changes(changes, fixture$file)$new, expected)
  expect_identical(apply_source_changes(changes, code = code)$new, expected)
})

test_that("a large unsorted changeset keeps every original anchor aligned", {
  code <- sprintf("mean(%d)", seq_len(200L))
  fixture <- source_change_analysis(code)
  changes <- fixture$analysis$functions
  changes$replace <- rep("stats::mean", nrow(changes))
  changes <- changes[c(seq.int(2L, 200L, 2L), seq.int(1L, 199L, 2L)), ]
  expect_identical(apply_source_changes(changes, file = fixture$file),
    list(new = sprintf("stats::mean(%d)", seq_len(200L)), old = code))
})

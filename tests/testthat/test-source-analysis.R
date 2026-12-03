fixture_project <- function(name = "package") {
  test_path("..", "fixtures", name, "defective")
}

test_that("function values respect nearest lexical bindings and expose evidence", {
  path <- withr::local_tempfile(fileext = ".R")
  writeLines(c(
    "outer <- function(mode, median) {",
    "  server <- function(x) x",
    "  inner <- function() list(mode, median, server)",
    "  shadow <- function(server) list(server)",
    "  value <- function() { server <- 1; list(server) }",
    "  callback <- function(fn) fn(1)",
    "  list(inner, shadow, value, callback)",
    "}",
    "lapply(1:3, mean)",
    "lapply(1:3, custom_callback)"
  ), path)
  result <- analyze_r_blocks(read_r_blocks(path),
    known_functions = c("custom_callback", "median"))
  refs <- subset(result$functions, role == "reference")
  expect_false(any(refs$name %in% c("mode", "median")))
  expect_identical(subset(refs, name == "server")$function_name, "inner")
  expect_identical(subset(refs, name == "server")$function_evidence, "function_definition")
  expect_identical(subset(refs, name == "mean")$function_evidence, "package_export")
  expect_identical(subset(refs, name == "custom_callback")$function_evidence, "name_catalog")
  expect_identical(subset(result$functions, name == "fn")$function_evidence, "call")
  expect_identical(subset(result$functions, name == "fn")$classification, "lexical_binding")
  expect_true(all(subset(result$variables, name %in% c("mode", "median"))$classification == "bound"))
})

test_that("namespaced nonfunctions stay variables while callable values retain evidence", {
  path <- withr::local_tempfile(fileext = ".R")
  writeLines(c(
    "list(base::letters, base::mean)",
    "base::letters$anything()",
    "base::letters()",
    "list(pkgtools_missing_namespace_xyz::callback)"
  ), path)
  result <- analyze_r_blocks(read_r_blocks(path))
  refs <- subset(result$functions, role == "reference")
  expect_false("letters" %in% refs$name)
  expect_identical(subset(refs, name == "mean")$function_evidence, "package_export")
  expect_identical(subset(refs, name == "callback")$function_evidence, "unverified_namespace")
  expect_equal(nrow(subset(result$variables,
    name == "letters" & classification == "namespaced_nonfunction")), 2L)
  expect_identical(subset(result$functions, name == "letters")$role, "call")
})

test_that("the CodeMirror gadget does not mistake parameters or tags for functions", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  fixture <- codemirror_test_project()
  result <- analyze_r_blocks(read_r_blocks(fixture$path))
  refs <- subset(result$functions, role == "reference")
  expect_false(any(refs$name %in% c("css", "mode", "tags")))
  expect_identical(subset(refs, name == "server")$function_evidence, "function_definition")
  expect_true(any(result$variables$name == "tags" &
    result$variables$classification == "namespaced_nonfunction"))
})

test_that("fixture blocks separate R, roxygen, chunks, and inline code", {
  blocks <- read_r_blocks(fixture_project())
  expect_true(all(c("r", "examples", "unit", "rmd_chunk", "rmd_inline") %in% blocks$kind))
  examples <- blocks[blocks$kind == "examples", ]
  expect_true(any(grepl("example_limit", examples$code, fixed = TRUE)))
  expect_false(any(grepl("CTRL-TEXT-CHUNK", blocks$code[blocks$kind != "r"], fixed = TRUE)))
  inline <- blocks[blocks$kind == "rmd_inline", ]
  expect_identical(inline$code, "round(inline_total)")
  expect_true(all(vapply(blocks$tree, treesitter::is_tree, logical(1))))
})

test_that("functions include qualified nodes and unqualified callback values", {
  blocks <- read_r_blocks(file.path(fixture_project(), "R", "03-functions.R"))
  result <- analyze_r_blocks(blocks, function_packages = c("base", "stats", "utils", "tibble"))
  functions <- result$functions
  expect_true(any(functions$name == "map" & functions$qualification == "::" &
    functions$package == "purrr"))
  expect_true(any(functions$name == "median" & functions$role == "reference" &
    functions$qualification == "unqualified"))
  expect_true(any(functions$name == "as_tibble" & functions$role == "reference"))
  expect_true(all(vapply(functions$node, treesitter::is_node, logical(1))))
  expect_false(any(functions$name %in% c("fake_global", "should_not_be_qualified")))
})

test_that("mask names remain ambiguous while explicit pronouns are distinguished", {
  result <- analyze_r_blocks(read_r_blocks(
    file.path(fixture_project(), "R", "02-data-masking.R")
  ))
  symbols <- result$variables
  expect_true(any(symbols$name == "amount" & symbols$classification == "data_mask_candidate"))
  expect_true(any(symbols$name == "cutoff" & symbols$classification == "data_mask_candidate"))
  expect_true(any(symbols$name == "plot_title" & symbols$classification == "unresolved"))
  expect_true(any(symbols$name == "missing_cutoff" & symbols$classification == "environment_unresolved"))
  expect_true(any(symbols$name == "amount" & symbols$classification == "explicit_data"))
  expect_true(any(symbols$name == "column" & symbols$classification == "injected"))
  expect_false(any(symbols$name %in% c(".data", ".env")))
  expect_false(any(result$definitions$name %in% c("total", "double")))
})

test_that("basic lexical bindings agree with codetools on ordinary fixture functions", {
  path <- file.path(fixture_project(), "R", "01-globals.R")
  result <- analyze_r_blocks(read_r_blocks(path))
  env <- new.env(parent = baseenv())
  # These fixtures only define functions and literals. This is a test oracle.
  sys.source(path, env)
  expected <- codetools::findGlobals(env$ambient_globals, merge = FALSE)$variables
  actual <- subset(result$variables, function_name == "ambient_globals" &
    classification == "unresolved")$name
  expect_setequal(actual, expected)
  expect_false(any(subset(result$variables, function_name == "local_scope")$classification == "unresolved"))
  expect_true(any(result$definitions$name == "threshold" & result$definitions$kind == "parameter"))
})

test_that("source directives are recorded without evaluating analysis files", {
  for (name in c("analysis-bare", "analysis-renv")) {
    result <- analyze_r_blocks(read_r_blocks(fixture_project(name)))
    expect_true(any(result$sources$path == "setup.R"))
    expect_true(any(result$functions$name == ".standalone_test_2"))
    expect_false(file.exists(file.path(fixture_project(name), "vignettes", "setup.R")))
  }
})

test_that("source ranges select the original UTF-8 bytes for extracted nodes", {
  path <- withr::local_tempfile(fileext = ".Rmd")
  text <- c(
    "Unicode café `r stats::median(x)`.",
    "", "```{r}", "résumé <- unresolved", "```"
  )
  writeLines(text, path, useBytes = TRUE)
  blocks <- read_r_blocks(path)
  result <- analyze_r_blocks(blocks)
  original <- readBin(path, "raw", file.info(path)$size)
  for (table in list(result$functions, result$definitions, result$variables)) {
    for (i in seq_len(nrow(table))) {
      selected <- rawToChar(original[seq.int(table$start_byte[i] + 1L, table$end_byte[i])])
      expect_identical(selected, treesitter::node_text(table$node[[i]]))
    }
  }
})

test_that("parse errors are returned and invalid syntax is not treated as safe findings", {
  path <- withr::local_tempfile(fileext = ".R")
  writeLines("broken <- function( { x", path)
  result <- analyze_r_blocks(read_r_blocks(path))
  expect_gt(nrow(result$diagnostics), 0L)
  expect_equal(nrow(result$functions), 0L)
})

test_that("extracted roxygen nodes map to CRLF source bytes without evaluating strings", {
  path <- withr::local_tempfile(fileext = ".R")
  text <- paste0(
    "text <- \"#' @unit fake_call()\"\r\n",
    "#' A function\r\n",
    "#' @examples\r\n",
    "#' stats::median(c(1, 2))\r\n",
    "#' @unit\r\n",
    "#' testthat::expect_true(TRUE)\r\n",
    "f <- function(x) x\r\n"
  )
  writeBin(charToRaw(text), path)
  blocks <- read_r_blocks(path)
  expect_setequal(blocks$kind, c("r", "examples", "unit"))
  findings <- analyze_r_blocks(blocks)$functions
  expect_false("fake_call" %in% findings$name)
  example <- subset(findings, block_kind == "examples" & name == "median")
  expect_equal(example$start_line, 4L)
  expect_equal(example$start_column, 3L)
  bytes <- charToRaw(text)
  expect_identical(
    rawToChar(bytes[seq.int(example$start_byte + 1L, example$end_byte)]),
    "stats::median"
  )
})

test_that("fence lengths, chunk options, YAML and inline literals respect boundaries", {
  path <- withr::local_tempfile(fileext = ".Rmd")
  writeLines(c(
    "---", 'title: "`r fake_yaml()`"', "---",
    "````{r outer, eval=FALSE}", 'x <- "```"', "real_call(x)", "````",
    "~~~{r second}", "other_call()", "~~~",
    "```text", "`r fake_text()`", "```",
    "literal `fake_inline()` and ``r genuine_inline()``."
  ), path)
  blocks <- read_r_blocks(path)
  expect_equal(sum(blocks$kind == "rmd_chunk"), 2L)
  functions <- analyze_r_blocks(blocks)$functions$name
  expect_setequal(functions, c("real_call", "other_call", "genuine_inline"))
})

test_that("lexical scopes, loops, right assignments and superassignments stay distinct", {
  path <- withr::local_tempfile(fileext = ".R")
  writeLines(c(
    "outer <- function(x) {",
    "  fun <- function(y) x + y + absent",
    "  1 -> local_value",
    "  for (i in x) local_value <- local_value + i",
    "  result <<- local_value",
    "  result + fun(local_value)",
    "}",
    "other <- function() local_value"
  ), path)
  result <- analyze_r_blocks(read_r_blocks(path))
  expect_true(all(subset(result$variables, function_name == "fun" &
    name %in% c("x", "y"))$classification == "bound"))
  expect_true(any(result$definitions$name == "i" & result$definitions$kind == "loop"))
  expect_true(any(result$definitions$name == "result" &
    result$definitions$kind == "superassignment"))
  expect_true(any(result$variables$name == "result" & result$variables$classification == "unresolved"))
  expect_true(any(result$variables$name == "local_value" & result$variables$function_name == "other" &
    result$variables$classification == "unresolved"))
})

test_that("source arguments and quoted names are retained without accidental globals", {
  path <- withr::local_tempfile(fileext = ".R")
  writeLines(c(
    'source(local = TRUE, file = "helpers.R")',
    'base::sys.source(file.path("R", "helpers.R"), envir = environment())',
    "f <- function(data) {",
    "  quote(not_global)",
    "  ~ formula_name",
    "  data$column",
    "  dplyr::filter(data, {{ injected_name }} > 0)",
    "}"
  ), path)
  result <- analyze_r_blocks(read_r_blocks(path))
  expect_identical(result$sources$path, c("helpers.R", NA_character_))
  expect_identical(result$sources$kind, c("literal", "dynamic"))
  expect_false("column" %in% result$variables$name)
  expect_identical(subset(result$variables, name == "not_global")$classification, "quoted")
  expect_identical(subset(result$variables, name == "formula_name")$classification, "formula")
  expect_identical(subset(result$variables, name == "injected_name")$classification, "injected")
})

test_that("empty inputs have stable typed tables and hidden startup files are found", {
  root <- withr::local_tempdir()
  writeLines("startup <- 1", file.path(root, ".Rprofile"))
  dir.create(file.path(root, "renv"))
  writeLines("ignored()", file.path(root, "renv", "activate.R"))
  blocks <- read_r_blocks(root)
  expect_identical(basename(blocks$path), ".Rprofile")
  empty <- read_r_blocks(character())
  result <- analyze_r_blocks(empty)
  expect_identical(names(result$functions), names(result$definitions))
  expect_equal(nrow(result$variables), 0L)
})

test_that("analysis never executes project source or restores renv", {
  path <- withr::local_tempfile(fileext = ".R")
  sentinel <- withr::local_tempfile()
  writeLines(c(
    sprintf("writeLines('executed', %s)", encodeString(sentinel, quote = '"')),
    "renv::restore(prompt = FALSE)",
    "local_value <- dynamic_factory()"
  ), path)
  result <- analyze_r_blocks(read_r_blocks(path))
  expect_false(file.exists(sentinel))
  expect_true(any(result$functions$name == "restore" & result$functions$package == "renv"))
  expect_true(any(result$functions$name == "dynamic_factory"))
})

test_that("fixture source metadata uses the renamed standalone repository", {
  root <- test_path("..", "fixtures", "pkgtools-test", "R")
  for (path in list.files(root, full.names = TRUE)) {
    expect_true(any(readLines(path) == "# repo: terminological/pkgtools-test"))
  }
  result <- analyze_r_blocks(read_r_blocks(root))
  expect_true(any(result$definitions$name == ".standalone_test"))
  expect_true(any(result$definitions$name == ".standalone_test_2"))
  expect_true(any(result$functions$name == ".standalone_test"))
})

test_that("dynamic pronoun subscripts are environment references", {
  path <- withr::local_tempfile(fileext = ".R")
  writeLines(c(
    "f <- function(data, column) {",
    "  dplyr::filter(data, .data[[column]] > .env$absent_cutoff)",
    "}",
    "library(dplyr)",
    "library(dynamic_package, character.only = TRUE)"
  ), path)
  result <- analyze_r_blocks(read_r_blocks(path))
  expect_identical(
    subset(result$variables, name == "column")$classification,
    "environment_bound"
  )
  expect_identical(
    subset(result$variables, name == "absent_cutoff")$classification,
    "environment_unresolved"
  )
  expect_false("dplyr" %in% result$variables$name)
  expect_identical(
    subset(result$variables, name == "dynamic_package")$classification,
    "unresolved"
  )
})

test_that("member and computed function calls stay distinct from unqualified names", {
  path <- withr::local_tempfile(fileext = ".R")
  writeLines(c(
    "f <- function(object, values) {",
    "  object$method(values)",
    '  get("callback")(values)',
    "}"
  ), path)
  functions <- analyze_r_blocks(read_r_blocks(path))$functions
  expect_true(any(functions$name == "method" & functions$qualification == "member"))
  expect_true(any(functions$qualification == "computed"))
  expect_true(all(functions$classification[functions$qualification %in%
    c("member", "computed")] == "dynamic_function"))
})

test_that("fixture documentation code has independent globals and node locations", {
  blocks <- read_r_blocks(fixture_project())
  result <- analyze_r_blocks(blocks)
  variables <- result$variables
  expect_true(any(variables$name == "example_limit" &
                    variables$block_kind == "examples" &
                    variables$classification == "data_mask_candidate"))
  expect_true(any(variables$name == "expected_medians" &
                    variables$block_kind == "unit" &
                    variables$classification == "unresolved"))
  expect_true(any(variables$name == "inline_total" &
                    variables$block_kind == "rmd_inline"))
  expect_false(any(variables$name %in% c(
    "should_not_be_qualified", "fake_global", "fake_inline"
  )))
})

analysis_filter_project <- function(root) {
  dir.create(file.path(root, "R"))
  dir.create(file.path(root, "vignettes"))
  writeLines(c("Package: filterfixture", "Version: 0.0.1",
    "Title: Filter fixture", "Description: Static analysis filter fixture.",
    "License: MIT"), file.path(root, "DESCRIPTION"))
  writeLines("export(public)", file.path(root, "NAMESPACE"))
  writeLines(c(
    "#' @examples",
    "#' example_only <- function() NULL",
    "public <- function(x) { nested <- function() NULL; private(x) }",
    "mean <- function(x) x",
    "not_a_function <- 1",
    "(function(x) x) -> right_fn"
  ), file.path(root, "R", "definitions.R"))
  writeLines("private <- function(x) x", file.path(root, "R", "private.R"))
  writeLines(c(
    "run <- function(x) {",
    "  public(x); private(x); mean(x); length(x)",
    "  stats::median(x); lapply(x, median); unknown(x); x$run()",
    "}",
    "shadow <- function(public, length) { public(1); length(1) }"
  ), file.path(root, "R", "calls.R"))
  writeLines(c("```{r}", "vignette_only <- function() NULL", "```"),
    file.path(root, "vignettes", "example.Rmd"))
  writeLines("script_only <- function() NULL", file.path(root, "script.R"))
  root
}

test_that("package function filtering returns only package-level definitions", {
  root <- analysis_filter_project(withr::local_tempdir())
  result <- analyze_r_blocks(read_r_blocks(root))
  definitions <- filter_package_functions(result, root)
  expect_setequal(definitions$name, c("public", "mean", "right_fn", "private", "run", "shadow"))
  expect_true(all(definitions$role == "definition"))
  expect_true(all(definitions$scope == 1L & definitions$block_kind == "r"))
  expect_identical(names(definitions), names(result$definitions))
  expect_true(all(vapply(definitions$node, treesitter::is_node, logical(1))))
  expect_identical(filter_package_functions(result, devtools::as.package(root)), definitions)
  partial <- analyze_r_blocks(read_r_blocks(file.path(root, "R", "calls.R")))
  expect_setequal(filter_package_functions(partial, root)$name, c("run", "shadow"))
})

test_that("unqualified filters independently handle base and cross-file package functions", {
  root <- analysis_filter_project(withr::local_tempdir())
  result <- analyze_r_blocks(read_r_blocks(file.path(root, "R", "calls.R")))
  original <- result
  expected <- list(
    c("median", "unknown"),
    c("length", "lapply", "median", "unknown"),
    c("public", "private", "mean", "median", "unknown"),
    c("public", "private", "mean", "length", "lapply", "median", "unknown")
  )
  flags <- expand.grid(include_base = c(FALSE, TRUE), include_package = c(FALSE, TRUE))
  for (i in seq_len(nrow(flags))) {
    functions <- filter_unqualified_functions(result, root,
      include_base = flags$include_base[i], include_package = flags$include_package[i])
    expect_setequal(subset(functions, function_name == "run")$name, expected[[i]])
    expect_equal(nrow(subset(functions, function_name == "shadow")), 0L)
    expect_true(all(functions$qualification == "unqualified"))
    expect_identical(names(functions), names(result$functions))
    expect_true(all(vapply(functions$node, treesitter::is_node, logical(1))))
    expect_true(!is.unsorted(functions$start_byte))
  }
  expect_identical(result, original)
})

test_that("filters handle empty inputs and analyses without a package", {
  root <- analysis_filter_project(withr::local_tempdir())
  empty <- analyze_r_blocks(read_r_blocks(character()))
  expect_identical(filter_package_functions(empty, root), empty$definitions)
  expect_identical(filter_unqualified_functions(empty, root), empty$functions)
  path <- withr::local_tempfile(fileext = ".R")
  writeLines("f <- function(length) { length(1); mean(1); missing_fn() }", path)
  result <- analyze_r_blocks(read_r_blocks(path))
  functions <- filter_unqualified_functions(result, pkg = NULL)
  expect_identical(functions$name, "missing_fn")
  expect_false("filter_package_functions" %in% getNamespaceExports("pkgtools"))
  expect_false("filter_unqualified_functions" %in% getNamespaceExports("pkgtools"))
})

test_that("local resolution is always excluded without hiding unrelated names", {
  path <- withr::local_tempfile(fileext = ".R")
  writeLines(c(
    "outer <- function(fn) {",
    "  helper <- function(x) x",
    "  inner <- function() { helper(1); fn(1); missing_fn(1) }",
    "  lapply(1, helper); inner()",
    "}",
    "other <- function() helper(1)"
  ), path)
  result <- analyze_r_blocks(read_r_blocks(path))
  flags <- expand.grid(include_base = c(FALSE, TRUE), include_package = c(FALSE, TRUE))
  for (i in seq_len(nrow(flags))) {
    functions <- filter_unqualified_functions(result, pkg = NULL,
      include_base = flags$include_base[i], include_package = flags$include_package[i])
    expected <- if (flags$include_base[i]) c("missing_fn", "lapply", "helper") else
      c("missing_fn", "helper")
    expect_setequal(functions$name, expected)
    expect_identical(subset(functions, name == "helper")$function_name, "other")
    expect_false(any(functions$name %in% c("fn", "inner")))
  }
})

test_that("CodeMirror local helpers never require namespace qualification", {
  result <- analyze_r_blocks(read_r_blocks(test_path("..", "..", "R", "codemirror5-diff.R")))
  flags <- expand.grid(include_base = c(FALSE, TRUE), include_package = c(FALSE, TRUE))
  for (i in seq_len(nrow(flags))) {
    functions <- filter_unqualified_functions(result, pkg = test_path("..", ".."),
      include_base = flags$include_base[i], include_package = flags$include_package[i])
    expect_false(any(functions$name %in% c("inclJs", "inclCss", "server")))
  }
})

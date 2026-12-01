extractor_analysis <- function(code, ...) {
  path <- withr::local_tempfile(fileext = ".R")
  writeLines(code, path)
  analyze_r_blocks(read_r_blocks(path), ...)
}

test_that("function candidates separate definitions and calls from value guesses", {
  result <- extractor_analysis(c(
    "outer <- function(x, fn = median) {",
    "  helper <- function(z) z",
    "  value <- 1",
    "  stats::rnorm(x); lapply(x, median); helper(x); fn(x)",
    "}",
    "(function(x) x) -> right_fn"
  ))
  candidates <- filter_function_candidates(result)
  expect_setequal(subset(candidates, role == "definition")$name,
    c("outer", "helper", "right_fn"))
  expect_setequal(subset(candidates, role == "call")$name,
    c("rnorm", "lapply", "helper", "fn"))
  expect_false(any(candidates$name %in% c("median", "value")))
  expect_identical(subset(candidates, name == "rnorm")$package, "stats")
  expect_identical(subset(candidates, name == "helper" & role == "call")$classification,
    "lexical_binding")
  expect_true(all(vapply(candidates$node, treesitter::is_node, logical(1))))
  expect_identical(names(candidates), names(result$functions))
})

test_that("call candidates match the legacy parse-data call tokens", {
  path <- test_path("..", "fixtures", "package", "defective", "R", "03-functions.R")
  result <- analyze_r_blocks(read_r_blocks(path))
  calls <- subset(filter_function_candidates(result), role == "call" &
    qualification == "unqualified")
  names <- c("filter", "mutate", "lapply", "length", "library", "read_csv", "get", "asNamespace", "fun")
  legacy <- .qualify_with_parse_data(readLines(path), names, "example", references = FALSE)$summary
  actual <- table(calls$name[calls$name %in% names])
  expect_setequal(names(actual), legacy$name)
  expect_equal(as.integer(actual[legacy$name]), legacy$value)
})

test_that("function candidates include literal nonlocal function assignments", {
  result <- extractor_analysis(c(
    "outer <- function() {",
    "  left <<- function(x) x",
    "  (function(x) x) ->> right",
    "}"
  ))
  definitions <- subset(filter_function_candidates(result), role == "definition")
  expect_setequal(definitions$name, c("outer", "left", "right"))
})

test_that("possible function references use only the specified package exports", {
  result <- extractor_analysis(c(
    "f <- function(data, rng = rnorm, mode = NULL) {",
    "  value <- 1",
    "  dplyr::select(data, matches, path)",
    "  custom(data, median, mode, value, head, rnorm, letters)",
    "  median + 1",
    "}"
  ), function_packages = character())
  refs <- filter_function_references(result)
  expect_setequal(refs$name, c("rnorm", "median", "head"))
  expect_equal(sum(refs$name == "rnorm"), 2L)
  expect_equal(sum(refs$name == "median"), 2L)
  expect_true(all(refs$role == "reference" & refs$qualification == "unqualified"))
  expect_true(all(refs$function_evidence == "export_name_match"))
  expect_identical(refs$candidate_packages[[which(refs$name == "head")]], "utils")
  expect_true(all(vapply(refs$node, treesitter::is_node, logical(1))))
  expect_identical(nrow(filter_function_references(result, packages = "base")), 0L)
  expect_error(filter_function_references(result, packages = "pkgtools_missing_package_xyz"),
    "not installed")
})

test_that("globals are complementary to possible references and respect lexical scope", {
  result <- extractor_analysis(c(
    "outer <- function(data, cutoff, rng = rnorm, default = missing_default) {",
    "  local_value <- 1",
    "  inner <- function(x) x + local_value + cutoff + absent_inner",
    "  dplyr::filter(data, amount > cutoff)",
    "  dplyr::select(data, matches, path)",
    "  custom(median, head, letters, .Machine$double.eps)",
    "  quote(quoted_name); ~ formula_name",
    "  .data$column; .env$external",
    "  free + free",
    "}",
    "other <- function() local_value",
    "top_level <- outside_body"
  ))
  refs <- filter_function_references(result)
  globals <- filter_undefined_globals(result)
  expect_setequal(globals$name, c("absent_inner", "amount", "matches", "path", "free", "local_value"))
  expect_equal(sum(globals$name == "free"), 2L)
  expect_identical(subset(globals, name == "local_value")$function_name, "other")
  expect_length(intersect(globals$name, refs$name), 0L)
  expect_false(any(globals$name %in% c("missing_default", "outside_body", "cutoff", "median", "head")))
  expect_true(all(vapply(globals$node, treesitter::is_node, logical(1))))
  expect_true("median" %in% filter_undefined_globals(result, packages = "utils")$name)
})

test_that("fixture globals are partitioned without a masking policy", {
  root <- test_path("..", "fixtures", "package", "defective", "R")
  result <- analyze_r_blocks(read_r_blocks(file.path(root, c("01-globals.R", "02-data-masking.R"))))
  refs <- filter_function_references(result)
  globals <- filter_undefined_globals(result)
  expect_true(any(refs$name == "offset" & refs$function_name == "ambient_globals"))
  expect_identical(subset(globals, function_name == "ambient_globals")$name, "threshold")
  expect_setequal(subset(globals, function_name == "masked_summary")$name,
    c("amount", "cutoff", "category"))
  expect_false(any(globals$function_name %in% c("local_scope", "local_filter", "valid_injection")))
})

test_that("analyzed package files share top-level bindings but unrelated scripts do not", {
  root <- withr::local_tempdir()
  dir.create(file.path(root, "R"))
  writeLines("Package: extractfixture", file.path(root, "DESCRIPTION"))
  writeLines(c("helper <- function(x) x", "constant <- 1"), file.path(root, "R", "helpers.R"))
  writeLines("caller <- function() list(helper, constant, absent)", file.path(root, "R", "caller.R"))
  result <- analyze_r_blocks(read_r_blocks(file.path(root, "R")))
  expect_identical(filter_undefined_globals(result)$name, "absent")
  expect_equal(nrow(filter_function_references(result)), 0L)
  dir.create(file.path(root, "scripts"))
  file.copy(file.path(root, "R", "helpers.R"), file.path(root, "scripts", "helpers.R"))
  file.copy(file.path(root, "R", "caller.R"), file.path(root, "scripts", "caller.R"))
  scripts <- analyze_r_blocks(read_r_blocks(file.path(root, "scripts")))
  expect_setequal(filter_undefined_globals(scripts)$name, c("helper", "constant", "absent"))
})

test_that("the reported column collisions are references only for selected providers", {
  skip_if_not_installed("dplyr")
  skip_if_not_installed("tidyr")
  skip_if_not_installed("fs")
  # Keep the original column-collision pattern after the bulk fixer migrates
  # away from data-masked tables. This regression must not depend on its code.
  result <- extractor_analysis(c(
    "column_name_collisions <- function(files) {",
    "  files |> dplyr::filter(fs::path_ext(path) == 'R') |>",
    "    dplyr::select(path, matches) |> tidyr::unnest(matches)",
    "}"
  ))
  calls <- filter_function_candidates(result)
  expect_false(any(calls$name %in% c("path", "matches") & calls$role == "reference"))
  refs <- filter_function_references(result)
  expect_false(any(refs$name %in% c("path", "matches")))
  globals <- subset(filter_undefined_globals(result), function_name == "column_name_collisions")
  expect_true(all(c("path", "matches") %in% globals$name))
  expanded <- filter_function_references(result, packages = c("fs", "dplyr", "tidyr"))
  expect_true(all(c("path", "matches") %in% expanded$name))
  matches <- subset(expanded, name == "matches")
  expect_true(all(vapply(matches$candidate_packages, identical, logical(1), c("dplyr", "tidyr"))))
})

test_that("all three extractors preserve typed empty outputs", {
  result <- analyze_r_blocks(read_r_blocks(character()))
  expect_identical(filter_function_candidates(result), result$functions)
  expect_identical(filter_undefined_globals(result), result$variables)
  refs <- filter_function_references(result)
  expect_identical(names(refs), c(names(result$variables), "candidate_packages"))
  expect_identical(refs$candidate_packages, list())
})

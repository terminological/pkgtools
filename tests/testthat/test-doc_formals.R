test_that("doc_formals returns correct output for match.arg parameters", {
  test_fn <- function(
    arg = c("option one", "option two", "option three"),
    num = 123,
    ghi
  ) {
    arg <- match.arg(arg)
    return(arg)
  }

  expect_match(.format_formal_default(test_fn, "arg"), "option one")
  expect_match(.format_formal_default(test_fn, "arg"), "allowed:")
  expect_match(.format_formal_default(test_fn, "arg"), "default")
})

test_that("doc_formals returns output for atomic default values", {
  test_fn <- function(num = 123) {
    num
  }
  result <- .format_formal_default(test_fn, "num")
  expect_match(result, "123")
  expect_match(result, "default")
})

test_that("doc_formals returns source for unevaluated defaults", {
  test_fn <- function(ghi = sum(1, 2)) {
    ghi
  }
  result <- .format_formal_default(test_fn, "ghi")
  expect_match(result, "sum")
})

test_that("doc_formals warns and distinguishes absent parameters from NULL", {
  withr::local_options(list(lifecycle_verbosity = "warning"))
  test_fn <- function(x = NULL, y) x
  expect_warning(
    result <- doc_formals(test_fn, nonexistent_param),
    class = "lifecycle_warning_deprecated"
  )
  expect_identical(result, "")

  withr::local_options(list(lifecycle_verbosity = "quiet"))
  expect_identical(doc_formals(test_fn, y), "")
  expect_match(doc_formals(test_fn, x), "[NULL]", fixed = TRUE)
})

test_that("doc_formals handles single-value match.arg correctly", {
  test_fn <- function(arg = "single") {
    arg <- match.arg(arg)
    arg
  }
  result <- .format_formal_default(test_fn, "arg")
  expect_match(result, "single")
})

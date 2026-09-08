# Manual tests for default-value documentation of `@param` tags by the
# `pkgtools_rd` roclet (design/dparam-as-param.md).
#
# These build a minimal fixture package in a tempdir and run
# roxygen2::roxygenise() end-to-end, following the tempdir fixture pattern in
# test-roxygen_unit_roclet.R. The generated man/*.Rd files are asserted
# against.

# Create a minimal load_all-able fixture package containing the given R code.
#
# @param dir fixture package directory
# @param r_code character vector of R source lines for R/fns.R
# @param roclets the Roxygen `roclets` field value. Default registers the
#   pkgtools roclets; the scope test passes plain roxygen2 roclets instead.
.make_param_fixture = function(
  dir,
  r_code,
  roclets = c(
    "collate", "pkgtools::pkgtools_rd",
    "pkgtools::pkgtools_unit", "namespace"
  )
) {
  dir.create(fs::path(dir, "R"), recursive = TRUE)
  writeLines(
    c(
      "Package: fixturepkg",
      "Title: Fixture",
      "Version: 0.0.1",
      "Description: A fixture package for pkgtools_rd param tests.",
      "License: MIT + file LICENSE",
      "Encoding: UTF-8",
      sprintf(
        'Roxygen: list(markdown = TRUE, packages = "pkgtools", roclets = c(%s))',
        paste0('"', roclets, '"', collapse = ", ")
      )
    ),
    file.path(dir, "DESCRIPTION")
  )
  writeLines(
    c("YEAR: 2026", "COPYRIGHT HOLDER: fixturepkg"),
    file.path(dir, "LICENSE")
  )
  writeLines(r_code, file.path(dir, "R", "fns.R"))
  dir
}

# Run roxygenise on the fixture and return the lines of the Rd file for the
# given topic.
.document_fixture_rd = function(fix_dir, topic) {
  roxygen2::roxygenise(fix_dir)
  rd_file = file.path(fix_dir, "man", paste0(topic, ".Rd"))
  readr::read_lines(rd_file)
}

# The fixture directory helper used by every test.
.fresh_fixture_dir = function(tag) {
  file.path(
    tempdir(),
    sprintf("pkgtools-param-fixture-%s-%d", tag, as.integer(runif(1, 0, 1e9)))
  )
}

test_that("@param with a default gets annotated by pkgtools_rd", {
  fix_dir = .fresh_fixture_dir("basic")
  on.exit(unlink(fix_dir, recursive = TRUE), add = TRUE)
  .make_param_fixture(fix_dir, c(
    "#' An example",
    "#'",
    "#' @param x a number",
    "#' @param y no default here",
    "#' @return NULL",
    "f1 = function(x = 5, y) NULL"
  ))

  rd = .document_fixture_rd(fix_dir, "f1")
  # x has a default -> doc_formals annotation appended.
  x_line = rd[grepl("\\item\\{x\\}", rd)]
  expect_true(any(grepl("a number", x_line)))
  expect_true(any(grepl("\\(default", x_line)))
  expect_true(any(grepl("\\[numeric\\]", x_line)))
  # y has no default -> left exactly as written.
  expect_true(any(rd == "\\item{y}{no default here}"))
})

test_that("match.arg vector defaults are annotated with allowed values", {
  fix_dir = .fresh_fixture_dir("matcharg")
  on.exit(unlink(fix_dir, recursive = TRUE), add = TRUE)
  .make_param_fixture(fix_dir, c(
    "#' An example",
    "#'",
    "#' @param arg an option",
    "#' @return NULL",
    "f2 = function(arg = c(\"one\", \"two\")) {",
    "  arg = match.arg(arg)",
    "}"
  ))

  rd = .document_fixture_rd(fix_dir, "f2")
  arg_line = rd[grepl("\\item\\{arg\\}", rd)]
  expect_true(any(grepl("allowed:", arg_line)))
})

test_that("@dparam is still annotated (deprecated alias)", {
  fix_dir = .fresh_fixture_dir("dparam")
  on.exit(unlink(fix_dir, recursive = TRUE), add = TRUE)
  .make_param_fixture(fix_dir, c(
    "#' An example",
    "#'",
    "#' @dparam z this parameter specifies a default",
    "#' @return NULL",
    "f3 = function(z = \"hello\") NULL"
  ))

  rd = .document_fixture_rd(fix_dir, "f3")
  z_line = rd[grepl("\\item\\{z\\}", rd)]
  expect_true(any(grepl("this parameter specifies a default", z_line)))
  expect_true(any(grepl("\\(default", z_line)))
})

test_that("descriptions already containing a default note are not doubled", {
  fix_dir = .fresh_fixture_dir("manual")
  on.exit(unlink(fix_dir, recursive = TRUE), add = TRUE)
  .make_param_fixture(fix_dir, c(
    "#' An example",
    "#'",
    "#' @param x a number (default hand-written note)",
    "#' @return NULL",
    "f4 = function(x = 5) NULL"
  ))

  rd = .document_fixture_rd(fix_dir, "f4")
  x_line = rd[grepl("\\item\\{x\\}", rd)]
  # The hand-written note stands; no doc_formals annotation is appended.
  expect_true(any(grepl("a number \\(default hand-written note\\)", x_line)))
  expect_false(any(grepl("\\[numeric\\]", x_line)))
})

test_that("no annotation when pkgtools_rd is not registered (scope)", {
  fix_dir = .fresh_fixture_dir("scope")
  on.exit(unlink(fix_dir, recursive = TRUE), add = TRUE)
  # pkgtools is in `packages` but the plain roxygen2 rd roclet is used, so
  # the pkgtools_rd process hook never runs.
  .make_param_fixture(
    fix_dir,
    c(
      "#' An example",
      "#'",
      "#' @param x a number",
      "#' @return NULL",
      "f5 = function(x = 5) NULL"
    ),
    roclets = c("collate", "namespace", "rd")
  )

  rd = .document_fixture_rd(fix_dir, "f5")
  expect_true(any(rd == "\\item{x}{a number}"))
})

test_that("data topics are left alone", {
  fix_dir = .fresh_fixture_dir("data")
  on.exit(unlink(fix_dir, recursive = TRUE), add = TRUE)
  .make_param_fixture(fix_dir, c(
    "#' Some data",
    "#'",
    "#' @format An integer vector",
    "my_data = 1:10"
  ))

  rd = .document_fixture_rd(fix_dir, "my_data")
  expect_true(any(grepl("An integer vector", rd)))
  expect_false(any(grepl("\\(default", rd)))
})

test_that("@param ... is left untouched", {
  fix_dir = .fresh_fixture_dir("dots")
  on.exit(unlink(fix_dir, recursive = TRUE), add = TRUE)
  .make_param_fixture(fix_dir, c(
    "#' An example",
    "#'",
    "#' @param ... passed on",
    "#' @return NULL",
    "f6 = function(...) NULL"
  ))

  rd = .document_fixture_rd(fix_dir, "f6")
  expect_true(any(rd == "\\item{...}{passed on}"))
})

test_that("defaults containing % are Rd-escaped", {
  # In Rd files a % starts a comment to end of line; a raw % in the
  # annotation would swallow the closing braces and break the whole file.
  fix_dir = .fresh_fixture_dir("pct")
  on.exit(unlink(fix_dir, recursive = TRUE), add = TRUE)
  .make_param_fixture(fix_dir, c(
    "#' An example",
    "#'",
    "#' @param x a pattern",
    "#' @return NULL",
    "f9 = function(x = \"a%sb\") NULL"
  ))

  rd_file = file.path(fix_dir, "man", "f9.Rd")
  roxygen2::roxygenise(fix_dir)
  rd = readr::read_lines(rd_file)
  x_line = rd[grepl("\\item\\{x\\}", rd)]
  expect_true(any(grepl("\\\\%s", x_line)))
  # The file must still parse with every section intact (an unescaped %
  # swallows the closing braces, so later sections would be dropped).
  parsed = tools::parse_Rd(rd_file)
  tags = sapply(parsed, function(x) attr(x, "Rd_tag"))
  expect_true("\\usage" %in% tags)
  expect_true("\\arguments" %in% tags)
  expect_true("\\description" %in% tags)
})

test_that("multi-object topic with agreeing defaults is annotated once", {
  fix_dir = .fresh_fixture_dir("agree")
  on.exit(unlink(fix_dir, recursive = TRUE), add = TRUE)
  .make_param_fixture(fix_dir, c(
    "#' An S3 generic",
    "#'",
    "#' @param v a value",
    "#' @return NULL",
    "f7 = function(v) UseMethod(\"f7\")",
    "#'",
    "#' @rdname f7",
    "#' @param v a value",
    "#'",
    "f7.numeric = function(v = 1) NULL",
    "#'",
    "#' @rdname f7",
    "#' @param v a value",
    "#'",
    "f7.integer = function(v = 1) NULL"
  ))

  rd = .document_fixture_rd(fix_dir, "f7")
  v_line = rd[grepl("\\item\\{v\\}", rd)]
  # Both methods agree (v = 1) -> documented, exactly once.
  expect_true(any(grepl("\\(default", v_line)))
  expect_equal(sum(grepl("\\(default", v_line)), 1L)
})

test_that("multi-object topic with disagreeing defaults is declined", {
  fix_dir = .fresh_fixture_dir("disagree")
  on.exit(unlink(fix_dir, recursive = TRUE), add = TRUE)
  .make_param_fixture(fix_dir, c(
    "#' An S3 generic",
    "#'",
    "#' @param v a value",
    "#' @return NULL",
    "f8 = function(v) UseMethod(\"f8\")",
    "#'",
    "#' @rdname f8",
    "#' @param v a value",
    "#'",
    "f8.numeric = function(v = 1) NULL",
    "#'",
    "#' @rdname f8",
    "#' @param v a value",
    "#'",
    "f8.integer = function(v = 2L) NULL"
  ))

  rd = .document_fixture_rd(fix_dir, "f8")
  v_line = rd[grepl("\\item\\{v\\}", rd)]
  # 1 and 2L disagree -> the default value is declined, description stands.
  expect_false(any(grepl("\\(default", v_line)))
  expect_true(any(grepl("a value", v_line)))
})

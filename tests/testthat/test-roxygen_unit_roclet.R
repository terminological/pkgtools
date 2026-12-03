# Manual tests for the `pkgtools_unit` roclet (design/implementation_notes.md,
# Option B).
#
# These build a minimal fixture package in a tempdir and run
# roxygen2::roxygenise() end-to-end, following the tempdir fixture pattern in
# test-use_unit_test.R. No git repo is needed because the fixture is created
# from scratch inside tempdir() and removed on exit.

# Create a minimal load_all-able fixture package with one documented function
# carrying an @unit tag.
#
# @param dir fixture package directory
# @param no_rd if TRUE the function is documented with @noRd (and no
#   description-adjacent Rd-generating tags other than title/return)
.make_unit_fixture = function(dir, no_rd = FALSE, extra_fn = FALSE) {
  dir.create(fs::path(dir, "R"), recursive = TRUE)
  writeLines(
    c(
      "Package: fixturepkg",
      "Title: Fixture",
      "Version: 0.0.1",
      "Description: A fixture package for pkgtools_unit roclet tests.",
      "License: MIT + file LICENSE",
      "Encoding: UTF-8",
      'Roxygen: list(markdown = TRUE, packages = "pkgtools", roclets = c("collate", "pkgtools::pkgtools_rd", "pkgtools::pkgtools_unit", "namespace"))'
    ),
    file.path(dir, "DESCRIPTION")
  )
  writeLines(
    c("YEAR: 2026", "COPYRIGHT HOLDER: fixturepkg"),
    file.path(dir, "LICENSE")
  )
  writeLines(
    c(
      "#' A function with unit tests",
      "#'",
      if (no_rd) "#' @noRd" else "#' @return \"one\"",
      "#' @unit",
      "#' testthat::expect_equal(fixture_one(), \"one\")",
      "fixture_one = function() \"one\"",
      if (extra_fn) c(
        "",
        "#' A second function with unit tests",
        "#'",
        "#' @return \"two\"",
        "#' @unit",
        "#' testthat::expect_equal(fixture_two(), \"two\")",
        "fixture_two = function() \"two\""
      ),
      ""
    ),
    file.path(dir, "R", "one.R")
  )
  dir
}

test_that("pkgtools_unit roclet writes test files from @unit tags", {
  # A directory named R above the package must not affect the output path.
  fix_dir = file.path(withr::local_tempdir(), "R", "fixturepkg")
  .make_unit_fixture(fix_dir)
  source_file = file.path(fix_dir, "R", "one.R")
  original_source = readLines(source_file)

  roxygen2::roxygenise(fix_dir)
  expect_identical(readLines(source_file), original_source)

  # 1. The generated testthat file exists with the expected fence and code.
  test_file = file.path(fix_dir, "tests", "testthat", "test-unit-one.R")
  expect_true(fs::file_exists(test_file))
  content = readr::read_lines(test_file)
  expect_true(any(grepl("# unit test start: fixture_one ----", content)))
  expect_true(any(grepl("# unit test end: fixture_one ----", content)))
  expect_true(any(grepl(
    "testthat::expect_equal(fixture_one(), \"one\")",
    content,
    fixed = TRUE
  )))

  # 2. The "Unit tests" Rd section is still rendered by the rd roclet.
  rd_file = file.path(fix_dir, "man", "fixture_one.Rd")
  expect_true(fs::file_exists(rd_file))
  expect_true(any(grepl("Unit tests", readr::read_lines(rd_file))))

  # 3. The metadata CSV exists, has the topic, and stores no absolute paths.
  meta = file.path(fix_dir, "tests", "testthat", "unit-test-metadata.csv")
  expect_true(fs::file_exists(meta))
  meta_df = readr::read_csv(meta, show_col_types = FALSE)
  expect_true(any(meta_df$topic == "fixture_one"))
  expect_false(any(grepl("^/", meta_df$file)))
})

test_that("pkgtools_unit roclet generates tests for @noRd functions", {
  # This is the case the old roxy_tag_rd-based implementation missed:
  # needs_doc() is FALSE for @noRd blocks so block_to_rd() never called the
  # tag method. The roclet iterates parsed blocks directly, so it must work.
  fix_dir = file.path(
    tempdir(),
    sprintf("pkgtools-unit-fixture-nord-%d", as.integer(runif(1, 0, 1e9)))
  )
  on.exit(unlink(fix_dir, recursive = TRUE), add = TRUE)
  .make_unit_fixture(fix_dir, no_rd = TRUE)

  roxygen2::roxygenise(fix_dir)

  # Test file generated...
  test_file = file.path(fix_dir, "tests", "testthat", "test-unit-one.R")
  expect_true(fs::file_exists(test_file))
  expect_true(any(grepl(
    "testthat::expect_equal(fixture_one(), \"one\")",
    readr::read_lines(test_file),
    fixed = TRUE
  )))
  # ...but no Rd file, as @noRd intends.
  expect_false(fs::file_exists(file.path(fix_dir, "man", "fixture_one.Rd")))
})

test_that("pkgtools_unit roclet skips regeneration when source is unchanged", {
  fix_dir = file.path(
    tempdir(),
    sprintf("pkgtools-unit-fixture-idem-%d", as.integer(runif(1, 0, 1e9)))
  )
  on.exit(unlink(fix_dir, recursive = TRUE), add = TRUE)
  .make_unit_fixture(fix_dir)

  roxygen2::roxygenise(fix_dir)
  test_file = file.path(fix_dir, "tests", "testthat", "test-unit-one.R")
  first_mtime = file.info(test_file)$mtime

  # Second run with an unchanged source file must not rewrite the test file.
  roxygen2::roxygenise(fix_dir)
  expect_identical(file.info(test_file)$mtime, first_mtime)
})

test_that("pkgtools_unit roclet removes fences for deleted functions", {
  fix_dir = file.path(
    tempdir(),
    sprintf("pkgtools-unit-fixture-dead-%d", as.integer(runif(1, 0, 1e9)))
  )
  on.exit(unlink(fix_dir, recursive = TRUE), add = TRUE)
  .make_unit_fixture(fix_dir, extra_fn = TRUE)

  roxygen2::roxygenise(fix_dir)
  test_file = file.path(fix_dir, "tests", "testthat", "test-unit-one.R")
  expect_true(any(grepl(
    "# unit test start: fixture_two ----",
    readr::read_lines(test_file)
  )))

  # Delete fixture_two and bump the source mtime so the write decision
  # (metadata updated > source mtime) triggers a regeneration.
  writeLines(
    c(
      "#' A function with unit tests",
      "#'",
      "#' @return \"one\"",
      "#' @unit",
      "#' testthat::expect_equal(fixture_one(), \"one\")",
      "fixture_one = function() \"one\""
    ),
    file.path(fix_dir, "R", "one.R")
  )
  Sys.sleep(1.1)
  Sys.setFileTime(file.path(fix_dir, "R", "one.R"), Sys.time())

  roxygen2::roxygenise(fix_dir)
  content = readr::read_lines(test_file)
  # Dead fence removed, surviving fence intact.
  expect_false(any(grepl("# unit test start: fixture_two ----", content)))
  expect_true(any(grepl("# unit test start: fixture_one ----", content)))
})

test_that("bump_dev_version increments dev version", {
  test_dir <- withr::local_tempdir()
  dir.create(file.path(test_dir, "R"))

  writeLines(c("Package: testpkg", "Title: Test", "Version: 1.0.0.8999"),
    file.path(test_dir, "DESCRIPTION")
  )

  result <- bump_dev_version(test_dir)

  expect_match(result, "^1\\.0\\.0\\.")
  expect_gt(as.integer(sub(".*\\.", "", result)), 8999)

  desc <- readLines(file.path(test_dir, "DESCRIPTION"))
  expect_true(any(grepl(sprintf("Version: %s", result), desc)))
})

test_that("bump_dev_version handles non-dev versions", {
  test_dir <- withr::local_tempdir()
  dir.create(file.path(test_dir, "R"))

  writeLines(c("Package: testpkg", "Title: Test", "Version: 1.0.0"),
    file.path(test_dir, "DESCRIPTION")
  )

  result <- bump_dev_version(test_dir)

  expect_match(result, "^1\\.0\\.0\\.")
})

test_that("bump_dev_version bumps patch version", {
  test_dir <- withr::local_tempdir()
  dir.create(file.path(test_dir, "R"))

  writeLines(c("Package: testpkg", "Title: Test", "Version: 0.1.0.5"),
    file.path(test_dir, "DESCRIPTION")
  )

  result <- bump_dev_version(test_dir)

  expect_equal(result, "0.1.0.6")
})

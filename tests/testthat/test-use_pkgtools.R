test_that("use_pkgtools adds pkgtools to Roxygen packages", {
  test_dir <- withr::local_tempdir()
  dir.create(file.path(test_dir, "R"))

  # Create a minimal DESCRIPTION without pkgtools
  writeLines(
    c("Package: testpkg", "Title: Test", "Version: 0.0.1",
      "Roxygen: list(markdown = TRUE)"),
    file.path(test_dir, "DESCRIPTION")
  )

  pkgtools::use_pkgtools(test_dir)

  desc_content <- readLines(file.path(test_dir, "DESCRIPTION"))
  expect_true(any(grepl("pkgtools", desc_content)))
  expect_true(any(grepl("packages", desc_content, ignore.case = TRUE)))
})

test_that("use_pkgtools does not duplicate pkgtools", {
  test_dir <- withr::local_tempdir()
  dir.create(file.path(test_dir, "R"))

  writeLines(
    c("Package: testpkg", "Title: Test", "Version: 0.0.1",
      'Roxygen: list(markdown = TRUE, packages="pkgtools")'),
    file.path(test_dir, "DESCRIPTION")
  )

  pkgtools::use_pkgtools(test_dir)

  desc_content <- readLines(file.path(test_dir, "DESCRIPTION"))
  pkgtools_count <- sum(grepl('pkgtools"', desc_content))
  expect_equal(pkgtools_count, 1)
})

test_that("use_pkgtools adds Config/Needs/build", {
  test_dir <- withr::local_tempdir()
  dir.create(file.path(test_dir, "R"))

  writeLines(
    c("Package: testpkg", "Title: Test", "Version: 0.0.1"),
    file.path(test_dir, "DESCRIPTION")
  )

  pkgtools::use_pkgtools(test_dir)

  desc_content <- readLines(file.path(test_dir, "DESCRIPTION"))
  expect_true(any(grepl("Config/Needs/build", desc_content)))
})

test_that("use_pkgtools preserves existing Roxygen config", {
  test_dir <- withr::local_tempdir()
  dir.create(file.path(test_dir, "R"))

  writeLines(
    c("Package: testpkg", "Title: Test", "Version: 0.0.1",
      'Roxygen: list(markdown = TRUE, packages="otherpkg")'),
    file.path(test_dir, "DESCRIPTION")
  )

  pkgtools::use_pkgtools(test_dir)

  desc_content <- readLines(file.path(test_dir, "DESCRIPTION"))
  expect_true(any(grepl("otherpkg", desc_content)))
  expect_true(any(grepl("pkgtools", desc_content)))
})

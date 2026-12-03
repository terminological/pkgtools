test_that("remote standalone imports use the resolved filename", {
  project <- withr::local_tempdir()
  file.create(file.path(project, "DESCRIPTION"))
  local_mocked_bindings(here = function() project, .package = "here")
  local_mocked_bindings(
    read_github_file = function(repo_spec, path, ref, host) {
      expect_identical(as.character(path), "R/standalone-example.R")
      c("# ---", "# license: MIT", "# ---", "example <- 1")
    },
    .find_github_standalones = function(...) "standalone-example.R",
    standalone_choose = function(names) names[[1]],
    .package = "pkgtools"
  )

  use_standalone("org/repo", "example", ref = "main")
  imported <- file.path(project, "R", "import-standalone-example.R")
  expect_true(file.exists(imported))
  expect_false(file.exists(file.path(project, "R", "example")))

  unlink(imported)
  use_standalone("org/repo", ref = "main")
  expect_true(file.exists(imported))
})

test_that("documentation cleans up only its own DESCRIPTION on failure", {
  project <- withr::local_tempdir()
  description <- file.path(project, "DESCRIPTION")
  local_mocked_bindings(
    document = function(...) stop("fixture documentation failure"),
    .package = "devtools"
  )

  expect_error(pkgtools::document(project), "fixture documentation failure")
  expect_false(file.exists(description))

  writeLines("Package: fixturepkg", description)
  expect_error(pkgtools::document(project), "fixture documentation failure")
  expect_identical(readLines(description), "Package: fixturepkg")
})

test_that("unstable warns and installs a previously absent package", {
  git_dir <- withr::local_tempdir()
  project <- file.path(git_dir, "pkgtoolsunstablefixture")
  dir.create(project)
  writeLines(
    c("Package: pkgtoolsunstablefixture", "Version: 0.0.1"),
    file.path(project, "DESCRIPTION")
  )
  withr::local_options(list(
    pkgtools.git = git_dir,
    lifecycle_verbosity = "warning"
  ))
  installed_paths <- character()
  local_mocked_bindings(
    install_local = function(path) installed_paths <<- c(installed_paths, path),
    .package = "pkgtools"
  )
  local_mocked_bindings(
    unregister = function(package) {
      expect_identical(package, "pkgtoolsunstablefixture")
    },
    .package = "pkgload"
  )

  expect_warning(
    result <- unstable(project),
    class = "lifecycle_warning_deprecated"
  )
  expect_identical(normalizePath(installed_paths, mustWork = TRUE),
    normalizePath(project, mustWork = TRUE))
  expect_identical(result$package, "pkgtoolsunstablefixture")
  expect_identical(result$version, "0.0.1")
})

test_that("UTF-8 escaping preserves ordinary text and supplementary escapes", {
  expect_identical(
    .escape_utf8(c("caf\u00e9\t\U0001f600", "a\\u00e9 @UTF00e9UTF@", NA)),
    c("caf\\u00e9\t\\U0001f600", "a\\u00e9 @UTF00e9UTF@", NA)
  )
})

test_that("help lookup resolves only existing topics", {
  expect_true(has_topic("head", "utils"))
  expect_false(has_topic("pkgtools_missing_topic_fixture", "utils"))
})

test_that("standalone imports accept empty YAML sequences", {
  project <- withr::local_tempdir()
  dir.create(file.path(project, "R"))
  empty <- file.path(project, "R", "import-standalone-empty.R")
  populated <- file.path(project, "R", "import-standalone-populated.R")
  writeLines(c("# ---", "# imports: []", "# ---"), empty)
  writeLines(c("# ---", "# imports: [rlang]", "# ---"), populated)

  expect_identical(standalone_imports(project)$pkg, "rlang")

  writeLines(c("# ---", "# imports: {package: rlang}", "# ---"), empty)
  expect_error(standalone_imports(project), "Invalid dependencies specification")
})

test_that("inherited help uses the text fallback for lifecycle badges", {
  connection <- textConnection(c(
    "\\arguments{",
    paste0(
      "\\item{cleanup}{",
      lifecycle::badge("deprecated"),
      " See \\code{check_dir} for details.}"
    ),
    "}"
  ))
  on.exit(close(connection), add = TRUE)
  inherited <- topic_params(tools::parse_Rd(connection))
  expect_identical(
    unname(inherited[["cleanup"]]),
    "[Deprecated] See check_dir for details."
  )
})

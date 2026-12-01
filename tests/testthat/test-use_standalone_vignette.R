.vignette_project <- function(package = FALSE) {
  root <- withr::local_tempdir(.local_envir = parent.frame())
  dir.create(file.path(root, "R"))
  if (package) {
    writeLines(
      c("Package: vignettefixture", "Version: 0.0.1", "Imports: stats"),
      file.path(root, "DESCRIPTION")
    )
  }
  local_mocked_bindings(here = function() root, .package = "here",
                        .env = parent.frame())
  root
}

.standalone_fixture <- function(code, dependencies = character(),
                                imports = character(), suggests = character()) {
  c(
    "# ---",
    if (length(dependencies)) paste("# dependencies:", paste0(
      "[", paste(dependencies, collapse = ", "), "]"
    )),
    if (length(imports)) paste("# imports:", paste0(
      "[", paste(sprintf("'%s'", imports), collapse = ", "), "]"
    )),
    if (length(suggests)) paste("# suggests:", paste0(
      "[", paste(sprintf("'%s'", suggests), collapse = ", "), "]"
    )),
    "# ---",
    code
  )
}

.mock_standalone_downloads <- function(files) {
  local_mocked_bindings(
    read_github_file = function(repo_spec, path, ref, host) {
      response <- files[[basename(path)]]
      if (is.null(response)) stop("fixture file missing")
      response
    },
    .package = "pkgtools",
    .env = parent.frame()
  )
}

test_that("R standalone metadata routes suggested dependencies to Suggests", {
  root <- .vignette_project(package = TRUE)
  usethis::local_project(root, quiet = TRUE)
  .mock_standalone_downloads(list(
    "standalone-example.R" = .standalone_fixture(
      "example_value <- function() 42", dependencies = "child", imports = "utils",
      suggests = c("rlang (>= 1.0.0)", "stats", "cli (>= 1.0.0)")
    ),
    "standalone-child.R" = .standalone_fixture(
      "child_value <- function() 42", imports = "rlang (>= 1.0.1)",
      suggests = "glue"
    )
  ))
  use_standalone("org/repo", "example", ref = "main")
  deps <- desc::desc_get_deps(file = file.path(root, "DESCRIPTION"))
  expect_setequal(deps$package[deps$type == "Imports"], c("stats", "utils", "rlang"))
  expect_setequal(deps$package[deps$type == "Suggests"], c("cli", "glue"))
  expect_identical(deps$version[deps$package == "rlang"], ">= 1.0.1")
  expect_identical(deps$version[deps$package == "cli"], ">= 1.0.0")
  first <- readLines(file.path(root, "DESCRIPTION"))
  use_standalone("org/repo", "example", ref = "main")
  expect_identical(readLines(file.path(root, "DESCRIPTION")), first)
})

test_that("vignette suggests metadata joins imports in Suggests and setup checks", {
  root <- .vignette_project(package = TRUE)
  .mock_standalone_downloads(list(
    "standalone-example.R" = .standalone_fixture("value <- 42",
      dependencies = "child", imports = "utils", suggests = "rlang (>= 1.0.0)"),
    "standalone-child.R" = .standalone_fixture("child <- 1", suggests = "cli")
  ))
  use_standalone_vignette("org/repo", "example", ref = "main")
  deps <- desc::desc_get_deps(file = file.path(root, "DESCRIPTION"))
  expect_setequal(deps$package[deps$type == "Suggests"], c("utils", "rlang", "cli"))
  expect_identical(deps$version[deps$package == "rlang"], ">= 1.0.0")
  setup <- file.path(root, "vignettes", "setup.R")
  env <- new.env()
  source(setup, local = env, chdir = TRUE)
  expect_identical(env$value, 42)
  .mock_standalone_downloads(list("standalone-example.R" = .standalone_fixture(
    "value <- 42", suggests = "rlang (>= 9999.0.0)"
  )))
  use_standalone_vignette("org/repo", "example", ref = "main")
  expect_error(source(setup, local = new.env(), chdir = TRUE), "require package rlang")
})

test_that("analysis R standalones check suggests alongside imports", {
  root <- .vignette_project()
  withr::local_dir(root)
  .mock_standalone_downloads(list("standalone-example.R" = .standalone_fixture(
    ".pkgtools_suggests_fixture <- 42", suggests = "rlang (>= 1.0.0)"
  )))
  rlang::local_bindings(.pkgtools_suggests_fixture = NULL, .env = globalenv())
  use_standalone("org/repo", "example", ref = "main")
  profile <- readLines(file.path(root, ".Rprofile"))
  expect_true(any(grepl('requireNamespace("rlang"', profile, fixed = TRUE)))
  expect_identical(get(".pkgtools_suggests_fixture", envir = globalenv()), 42)
})

test_that("renv analysis projects install suggests using the existing dependency workflow", {
  root <- .vignette_project()
  writeLines("{}", file.path(root, "renv.lock"))
  .mock_standalone_downloads(list("standalone-example.R" = .standalone_fixture(
    "value <- 42", suggests = "rlang (>= 9999.0.0)"
  )))
  installed <- character()
  snapshots <- 0L
  local_mocked_bindings(check_dep_version = function(...) FALSE, .package = "pkgload")
  local_mocked_bindings(
    install = function(packages, ...) installed <<- c(installed, packages),
    snapshot = function(...) snapshots <<- snapshots + 1L,
    .package = "renv"
  )
  use_standalone("org/repo", "example", ref = "main")
  expect_identical(installed, "rlang@9999.0.0")
  expect_identical(snapshots, 1L)
  expect_false(file.exists(file.path(root, ".Rprofile")))
})

test_that("invalid suggests metadata fails before imported files are written", {
  root <- .vignette_project(package = TRUE)
  .mock_standalone_downloads(list("standalone-invalid.R" = c(
    "# ---", "# suggests:", "#   invalid: true", "# ---", "x <- 1"
  )))
  expect_error(use_standalone("org/repo", "invalid", ref = "main"),
    "Invalid dependencies specification")
  expect_false(file.exists(file.path(root, "R", "import-standalone-invalid.R")))
})

test_that("vignette imports add Suggests and keep user setup code", {
  root <- .vignette_project(package = TRUE)
  dir.create(file.path(root, "vignettes"))
  setup <- file.path(root, "vignettes", "setup.R")
  writeLines("user_setup <- TRUE", setup)
  .mock_standalone_downloads(list(
    "standalone-example.R" = .standalone_fixture(
      "example_value <- function() child_value()",
      dependencies = "child",
      imports = c("rlang (>= 1.0.0)", "stats")
    ),
    "standalone-child.R" = .standalone_fixture(
      "child_value <- function() 42", imports = "utils"
    )
  ))

  use_standalone_vignette("org/repo", "example", ref = "main")
  first_setup <- readLines(setup)
  use_standalone_vignette("org/repo", "example", ref = "main")
  expect_identical(readLines(setup), first_setup)

  files <- list.files(file.path(root, "vignettes"))
  expect_setequal(files, c(
    "setup.R", "import-standalone-example.R", "import-standalone-child.R"
  ))
  expect_length(list.files(file.path(root, "R")), 0L)
  expect_false(file.exists(file.path(root, ".Rprofile")))
  deps <- desc::desc_get_deps(file = file.path(root, "DESCRIPTION"))
  expect_setequal(deps$package[deps$type == "Suggests"], c("rlang", "utils"))
  expect_identical(deps$version[deps$package == "rlang"], ">= 1.0.0")
  expect_identical(deps$type[deps$package == "stats"], "Imports")

  env <- new.env()
  source(setup, local = env, chdir = TRUE)
  expect_true(env$user_setup)
  expect_identical(env$example_value(), 42)
})

test_that("an analysis vignette can reuse a local R standalone", {
  root <- .vignette_project()
  master <- withr::local_tempdir()
  dir.create(file.path(master, "R"))
  rfile <- file.path(root, "R", "import-standalone-shared.R")
  writeLines(c(
    standalone_header("org/repo", "R/standalone-shared.R"),
    .standalone_fixture("shared_value <- function() 42")
  ), rfile)
  writeLines(
    .standalone_fixture(
      "vignette_value <- function() shared_value()", dependencies = "shared"
    ),
    file.path(master, "R", "standalone-vignette.R")
  )
  local_mocked_bindings(
    .find_local_repo = function(...) list(local = master),
    read_github_file = function(...) stop("no download expected"),
    .package = "pkgtools"
  )

  use_standalone_vignette("org/repo", "vignette")
  expect_identical(list.files(file.path(root, "R")), basename(rfile))
  expect_false(file.exists(file.path(root, ".Rprofile")))
  expect_false(file.exists(file.path(root, "DESCRIPTION")))
  env <- new.env()
  source(file.path(root, "vignettes", "setup.R"), local = env, chdir = TRUE)
  expect_identical(env$vignette_value(), 42)
})

test_that("a dependency on a vignette file from R fails before any writes", {
  root <- .vignette_project(package = TRUE)
  .mock_standalone_downloads(list(
    "standalone-viz.R" = .standalone_fixture("v <- 1"),
    "standalone-package.R" = .standalone_fixture(
      "p <- v", dependencies = "viz"
    )
  ))
  use_standalone_vignette("org/repo", "viz", ref = "main")
  expect_error(
    use_standalone("org/repo", "package", ref = "main"),
    "R/.*package.*cannot depend on.*vignettes/.*viz"
  )
  expect_length(list.files(file.path(root, "R")), 0L)
  expect_error(
    use_standalone("org/repo", "viz", ref = "main"),
    "already.*vignettes/"
  )
})

test_that("missing, cyclic and conflicting imports fail without writes", {
  root <- .vignette_project(package = TRUE)
  desc_path <- file.path(root, "DESCRIPTION")
  original <- readLines(desc_path)
  .mock_standalone_downloads(list(
    "standalone-missing.R" = .standalone_fixture("x <- 1", dependencies = "absent"),
    "standalone-loop.R" = .standalone_fixture("x <- 1", dependencies = "loop"),
    "standalone-versions.R" = .standalone_fixture(
      "x <- 1", imports = c("rlang (>= 2)", "rlang (< 2)")
    )
  ))

  expect_error(
    use_standalone_vignette("org/repo", "missing", ref = "main"),
    "absent.*fixture file missing"
  )
  expect_error(
    use_standalone_vignette("org/repo", "loop", ref = "main"),
    "[Cc]ycle.*loop"
  )
  expect_error(
    use_standalone_vignette("org/repo", "versions", ref = "main"),
    "[Cc]onflict.*rlang"
  )
  expect_identical(readLines(desc_path), original)
  expect_false(dir.exists(file.path(root, "vignettes")))
})

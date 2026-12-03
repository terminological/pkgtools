qualification_modes_project <- function() {
  root <- withr::local_tempdir(.local_envir = parent.frame())
  withr::local_dir(root, .local_envir = parent.frame())
  for (directory in c("R", "vignettes", "tests/testthat")) {
    dir.create(file.path(root, directory), recursive = TRUE)
  }
  writeLines(c("Package: eagerfixture", "Version: 0.0.1", "Title: Qualification fixture",
    "Description: Shared qualification tests.", "License: MIT", "Imports: stats"),
    file.path(root, "DESCRIPTION"))
  writeLines("export(public)", file.path(root, "NAMESPACE"))
  writeLines(c("public <- function(x) x", "private <- function(x) x"),
    file.path(root, "R", "helpers.R"))
  root
}

qualification_modes_editor <- function(path, code) {
  state <- new.env(parent = emptyenv())
  state$context <- list(id = "modes-document", path = path, contents = code, selection = list())
  state$writes <- list()
  local_mocked_bindings(
    getSourceEditorContext = function(id = NULL) state$context,
    setDocumentContents = function(text, id = NULL) {
      state$writes <- c(state$writes, list(list(text = text, id = id)))
    }, .package = "rstudioapi", .env = parent.frame()
  )
  state
}

qualification_modes_bulk <- function(answer = TRUE) {
  state <- new.env(parent = emptyenv())
  state$answer <- answer
  state$prompts <- 0L
  state$commits <- 0L
  state$on_prompt <- NULL
  state$on_commit <- NULL
  local_mocked_bindings(askYesNo = function(...) {
    state$prompts <- state$prompts + 1L
    if (!is.null(state$on_prompt)) state$on_prompt()
    state$answer
  }, .package = "utils", .env = parent.frame())
  local_mocked_bindings(.commit_if_needed = function(...) {
    state$commits <- state$commits + 1L
    if (!is.null(state$on_commit)) state$on_commit()
  }, .package = "pkgtools", .env = parent.frame())
  state
}

test_that("vignettes qualify exports and warn about private calls while retaining scope", {
  root <- qualification_modes_project()
  write('stop("NAMESPACE must not execute")', file.path(root, "NAMESPACE"), append = TRUE)
  path <- file.path(root, "vignettes", "example.Rmd")
  code <- c("Prose `r public(1)`.", "```{r}",
    "public(1); private(1); sum(1); head(1)",
    "local_fn <- function(x) x", "local_fn(1)", "```")
  state <- qualification_modes_editor(path, code)
  withr::local_options(pkgtools.punk_mode = TRUE)
  expect_warning(fix_unqualified_fns(), class = "pkgtools_private_function_warning")
  expected <- c("Prose `r eagerfixture::public(1)`.", "```{r}",
    "eagerfixture::public(1); private(1); sum(1); utils::head(1)",
    "local_fn <- function(x) x", "local_fn(1)", "```")
  expect_identical(state$writes[[1]]$text, paste(expected, collapse = "\n"))
  expect_false(file.exists(path))
})

test_that("current-package base-name overrides in vignettes use the package namespace", {
  root <- qualification_modes_project()
  write("mean <- function(x) x", file.path(root, "R", "helpers.R"), append = TRUE)
  write('exportPattern("^(public|mean)$")', file.path(root, "NAMESPACE"), append = TRUE)
  state <- qualification_modes_editor(file.path(root, "vignettes", "setup.R"), "mean(1); sum(1)")
  withr::local_options(pkgtools.punk_mode = TRUE)
  fix_unqualified_fns()
  expect_identical(state$writes[[1]]$text, "eagerfixture::mean(1); sum(1)")
})

test_that("eager editor mode qualifies only selected exported-function references", {
  root <- qualification_modes_project()
  code <- c("f <- function(x, density, rng = rnorm) {",
    "  list(rnorm, head, density, public, mean)", "  median(x)", "}")
  state <- qualification_modes_editor(file.path(root, "R", "new.R"), code)
  withr::local_options(pkgtools.punk_mode = TRUE)
  fix_unqualified_fns_eager(using = "stats")
  expected <- c("f <- function(x, density, rng = stats::rnorm) {",
    "  list(stats::rnorm, head, density, public, mean)", "  stats::median(x)", "}")
  expect_identical(state$writes[[1]]$text, paste(expected, collapse = "\n"))
  fix_unqualified_fns_eager()
  expect_match(state$writes[[2]]$text, "utils::head", fixed = TRUE)
  fix_unqualified_fns_eager(using = character())
  expect_identical(state$writes[[3]]$text,
    paste(c(code[1:2], "  stats::median(x)", "}"), collapse = "\n"))
  fix_unqualified_fns_eager(using = c("base", "stats"))
  expect_false(grepl("base::", state$writes[[4]]$text, fixed = TRUE))
  expect_true("fix_unqualified_fns_eager" %in% getNamespaceExports("pkgtools"))
})

test_that("eager references resolve within using rather than call-provider preferences", {
  root <- qualification_modes_project()
  desc::desc_set_dep("dplyr", file = file.path(root, "DESCRIPTION"))
  state <- qualification_modes_editor(file.path(root, "R", "new.R"), "f <- function(x) list(filter, filter(x))")
  withr::local_options(pkgtools.punk_mode = TRUE)
  fix_unqualified_fns_eager(using = "stats")
  expect_identical(state$writes[[1]]$text, "f <- function(x) list(stats::filter, dplyr::filter(x))")
  fix_unqualified_fns_eager(using = c("dplyr", "stats"))
  expect_identical(state$writes[[2]]$text, "f <- function(x) list(dplyr::filter, dplyr::filter(x))")
  state$context$contents <- "f <- function() list(abort, abort('message'))"
  fix_unqualified_fns_eager(using = "rlang")
  expect_identical(state$writes[[3]]$text, "f <- function() list(rlang::abort, rlang::abort('message'))")
})

test_that("eager vignette matches prefer current-package bindings and keep scope protection", {
  root <- qualification_modes_project()
  write("rnorm <- function(x) x", file.path(root, "R", "helpers.R"), append = TRUE)
  write("export(rnorm)", file.path(root, "NAMESPACE"), append = TRUE)
  code <- c("```{r}", "list(rnorm); rnorm(1); public(1)", "```")
  state <- qualification_modes_editor(file.path(root, "vignettes", "example.Rmd"), code)
  withr::local_options(pkgtools.punk_mode = TRUE)
  fix_unqualified_fns_eager()
  expect_identical(state$writes[[1]]$text,
    paste(c("```{r}", "list(eagerfixture::rnorm); eagerfixture::rnorm(1); eagerfixture::public(1)", "```"), collapse = "\n"))
  withr::local_options(pkgtools.punk_mode = FALSE)
  local_mocked_bindings(merge_code = function(value, new, ...) {
    state$context$contents <- c(code, "new user text")
    new
  }, .package = "pkgtools")
  expect_error(fix_unqualified_fns_eager(), "[Ee]ditor.*changed")
  expect_length(state$writes, 1L)
})

test_that("bulk planning fixes calls and references and reports dependencies without source evaluation", {
  root <- qualification_modes_project()
  code <- c("f <- function(x, quantile, rng = rnorm) {",
    "  density <- function(x) x",
    "  public(x); private(x); density(x); quantile(x); sum(x)",
    "  lapply(x, head); median(x)", '  "median(x)" # median(x)', "}")
  path <- file.path(root, "R", "caller.R")
  writeLines(code, path)
  vignette <- file.path(root, "vignettes", "example.Rmd")
  writeLines(c("```{r}", "public(1); private(1); head(1)", "```"), vignette)
  test_file <- file.path(root, "tests", "testthat", "test-public.R")
  writeLines("test <- function(x) public(x)", test_file)
  state <- qualification_modes_bulk()
  state$on_commit <- function() expect_identical(readr::read_lines(path), code)
  local_mocked_bindings(load_all = function(...) stop("Do not evaluate the target package"), .package = "devtools")
  expect_warning(result <- fix_unqualified_fns_bulk(pkg = root,
    rDirectories = c("R", "vignettes", "tests/testthat")), class = "pkgtools_private_function_warning")
  expected <- code
  expected[[1]] <- "f <- function(x, quantile, rng = stats::rnorm) {"
  expected[[4]] <- "  lapply(x, utils::head); stats::median(x)"
  expect_identical(readr::read_lines(path), expected)
  expect_identical(readr::read_lines(vignette), c("```{r}",
    "eagerfixture::public(1); private(1); utils::head(1)", "```"))
  expect_identical(readr::read_lines(test_file), "test <- function(x) public(x)")
  expect_true(all(c("path", "content.old", "content", "matches", "changed") %in% names(result)))
  matches <- result$matches[[match(normalizePath(path, mustWork = TRUE), result$path)]]
  expect_setequal(matches$name, c("rnorm", "head", "median"))
  deps <- desc::desc_get_deps(file = file.path(root, "DESCRIPTION"))
  expect_setequal(deps$package[deps$type == "Imports"], "stats")
  expect_false(any(deps$package %in% c("eagerfixture", "base")))
  expect_identical(state$commits, 1L)
  expect_warning(again <- fix_unqualified_fns_bulk(pkg = root, rDirectories = c("R", "vignettes", "tests/testthat")),
    class = "pkgtools_private_function_warning")
  expect_false(any(again$changed))
  expect_identical(state$prompts, 1L)
  expect_identical(state$commits, 1L)
})

test_that("bulk using can disable references and defaults are relative to pkg", {
  root <- qualification_modes_project()
  path <- file.path(root, "R", "caller.R")
  writeLines("f <- function(x, rng = rnorm) median(x)", path)
  vignette <- file.path(root, "vignettes", "example.Rmd")
  writeLines(c("```{r}", "public(1)", "```"), vignette)
  qualification_modes_bulk()
  result <- fix_unqualified_fns_bulk(pkg = root, using = character())
  expect_identical(readr::read_lines(path), "f <- function(x, rng = rnorm) stats::median(x)")
  expect_true(normalizePath(vignette, mustWork = TRUE) %in% result$path)
  expect_identical(readr::read_lines(vignette), c("```{r}", "eagerfixture::public(1)", "```"))
})

test_that("bulk cancellation leaves sources and DESCRIPTION untouched", {
  for (answer in c(FALSE, NA)) {
    root <- qualification_modes_project()
    path <- file.path(root, "R", "caller.R")
    writeLines("f <- function(x) head(x)", path)
    original <- readr::read_lines(file.path(root, "DESCRIPTION"))
    state <- qualification_modes_bulk(answer)
    result <- fix_unqualified_fns_bulk(root, rDirectories = "R", using = character())
    expect_identical(readr::read_lines(path), "f <- function(x) head(x)")
    expect_identical(readr::read_lines(file.path(root, "DESCRIPTION")), original)
    expect_true(any(result$changed))
    expect_identical(state$commits, 0L)
  }
})

test_that("bulk detects stale files and parse failures before writing", {
  root <- qualification_modes_project()
  path <- file.path(root, "R", "caller.R")
  writeLines("median(1)", path)
  state <- qualification_modes_bulk()
  state$on_prompt <- function() writeLines("concurrent_edit <- TRUE", path)
  expect_error(fix_unqualified_fns_bulk(root, rDirectories = "R"), "[Cc]hanged|[Ss]tale")
  expect_identical(readr::read_lines(path), "concurrent_edit <- TRUE")
  expect_identical(state$commits, 0L)
  state$on_prompt <- NULL
  writeLines("median(1)", path)
  writeLines("broken <- function( {", file.path(root, "R", "broken.R"))
  expect_error(fix_unqualified_fns_bulk(root, rDirectories = "R"), "[Pp]arse")
  expect_identical(readr::read_lines(path), "median(1)")
  expect_identical(state$commits, 0L)
})

test_that("bulk restores source writes and preserves DESCRIPTION if a write fails", {
  for (failure in c("alpha.R", "beta.R")) {
    root <- qualification_modes_project()
    alpha <- file.path(root, "R", "alpha.R")
    beta <- file.path(root, "R", "beta.R")
    writeLines("head(1)", alpha)
    writeLines("median(2)", beta)
    description <- file.path(root, "DESCRIPTION")
    original <- readr::read_lines(description)
    state <- qualification_modes_bulk()
    local_mocked_bindings(.write_unsafe = function(x, file) {
      if (basename(file) == failure) stop("fixture write failure")
      if (inherits(x, "description")) x$write(file = file) else readr::write_lines(x, file)
      unname(file)
    }, .package = "pkgtools")
    expect_error(fix_unqualified_fns_bulk(root, rDirectories = "R"), "fixture write failure")
    expect_identical(readr::read_lines(alpha), "head(1)")
    expect_identical(readr::read_lines(beta), "median(2)")
    expect_identical(readr::read_lines(description), original)
    expect_identical(state$commits, 1L)
  }
})

test_that("invalid using and empty directories do not commit or write", {
  root <- qualification_modes_project()
  state <- qualification_modes_bulk()
  expect_error(fix_unqualified_fns_bulk(root, rDirectories = "R",
    using = "pkgtools_missing_package_xyz"), "not installed")
  empty <- fix_unqualified_fns_bulk(root, rDirectories = "missing-directory")
  expect_equal(nrow(empty), 0L)
  expect_identical(state$commits, 0L)
  expect_identical(state$prompts, 0L)
})

test_that("bulk rechecks all snapshots after the safety commit", {
  root <- qualification_modes_project()
  alpha <- file.path(root, "R", "alpha.R")
  beta <- file.path(root, "R", "beta.R")
  writeLines("median(1)", alpha)
  writeLines("median(2)", beta)
  state <- qualification_modes_bulk()
  state$on_commit <- function() writeLines("concurrent_edit <- TRUE", beta)
  expect_error(fix_unqualified_fns_bulk(root, rDirectories = "R"), "[Cc]hanged|[Ss]tale")
  expect_identical(readr::read_lines(alpha), "median(1)")
  expect_identical(readr::read_lines(beta), "concurrent_edit <- TRUE")
})

test_that("editor source paths retain identity through a symlinked package directory", {
  root <- qualification_modes_project()
  alias <- tempfile()
  skip_if_not(file.symlink(root, alias), "Directory symlinks are unavailable")
  withr::defer(fs::link_delete(alias))
  path <- file.path(root, "vignettes", "example.Rmd")
  writeLines("saved prose", path)
  state <- qualification_modes_editor(file.path(alias, "vignettes", "example.Rmd"),
    c("```{r}", "public(1)", "```"))
  withr::local_options(pkgtools.punk_mode = TRUE)
  fix_unqualified_fns()
  expect_identical(state$writes[[1]]$text, "```{r}\neagerfixture::public(1)\n```")
})

suggested_provider_fixture <- function(root) {
  desc::desc_set_dep('purrr', type = 'Suggests', version = '>= 1.0.0', file = file.path(root, 'DESCRIPTION'))
  # Emulate an unavailable optional vignette dependency without installing it.
  desc::desc_set_dep('pkgtoolsUnavailableFixture', type = 'Suggests', file = file.path(root, 'DESCRIPTION'))
  c('We check quantile/CDF inversion.', '```{r roundtrip}',
    'map_dfr(c("gamma4", "lnorm4", "norm4"), function(f) {',
    '  q <- rlang::as_function(sprintf("q%s", f))(0.9, 2, 0.5)',
    '  dplyr::tibble(family = f, q90 = q,',
    '    recovered_p = rlang::as_function(sprintf("p%s", f))(q, 2, 0.5))',
    '})', '```',
    'Reference `r round(sqrt(2 * pi) / 8 / sqrt(2000), 4)`.',
    '```{r sanity}', 'map_dfr(c(0.3, 0.6, 1.0), function(k) {',
    '  public(k) |> dplyr::mutate(kappa = k)',
    '}) |> dplyr::transmute(kappa, B_pit, U_pit, D_pit)', '```')
}

test_that('vignette calls resolve installed Suggests without attaching packages', {
  root <- qualification_modes_project()
  code <- suggested_provider_fixture(root)
  path <- file.path(root, 'vignettes', 'example.Rmd')
  state <- qualification_modes_editor(path, code)
  withr::local_options(pkgtools.punk_mode = TRUE)
  # Catalog visibility should not depend on whether purrr is attached by a user.
  packages <- .packages
  local_mocked_bindings(.packages = function(...) setdiff(packages(...), 'purrr'),
    .package = 'base')
  local_mocked_bindings(load_all = function(...) stop('Do not load examined package'), .package = 'devtools')
  before <- .packages()
  fix_unqualified_fns()
  expected <- sub('^map_dfr', 'purrr::map_dfr', code)
  expected <- sub('  public\\(k\\)', '  eagerfixture::public(k)', expected)
  expect_identical(state$writes[[1]]$text, paste(expected, collapse = '\n'))
  expect_identical(.packages(), before)
  fix_unqualified_fns_eager(using = character())
  expect_identical(state$writes[[2]]$text, paste(expected, collapse = '\n'))
})

test_that('bulk vignette fixes preserve optional dependency declarations', {
  root <- qualification_modes_project()
  code <- suggested_provider_fixture(root)
  path <- file.path(root, 'vignettes', 'example.Rmd')
  writeLines(code, path)
  qualification_modes_bulk()
  packages <- .packages
  local_mocked_bindings(.packages = function(...) setdiff(packages(...), 'purrr'), .package = 'base')
  report <- fix_unqualified_fns_bulk(root, using = character())
  expect_equal(sum(grepl('purrr::map_dfr', readr::read_lines(path), fixed = TRUE)), 2L)
  index <- match(normalizePath(path, mustWork = TRUE), report$path)
  expect_true(report$changed[[index]])
  matches <- report$matches[[index]]
  expect_equal(matches$value[matches$name == 'map_dfr' & matches$pkg == 'purrr'], 2L)
  deps <- desc::desc_get_deps(file = file.path(root, 'DESCRIPTION'))
  expect_identical(deps$type[deps$package == 'purrr'], 'Suggests')
  expect_identical(deps$version[deps$package == 'purrr'], '>= 1.0.0')
})

test_that('suggested providers keep local binding and bare-reference safeguards', {
  root <- qualification_modes_project()
  suggested_provider_fixture(root)
  code <- c('```{r}', 'list(map_dfr)',
    'f <- function(map_dfr) map_dfr(1)',
    'g <- function() { map_dfr <- function(x) x; map_dfr(1) }',
    'purrr::map_dfr(list(), identity)', '```')
  state <- qualification_modes_editor(file.path(root, 'vignettes', 'scope.Rmd'), code)
  withr::local_options(pkgtools.punk_mode = TRUE)
  expect_message(fix_unqualified_fns(), 'No unqualified functions')
  expect_length(state$writes, 0L)
  # Existing Imports providers must win a collision with a suggested provider.
  desc::desc_set_dep('stats', type = 'Suggests', file = file.path(root, 'DESCRIPTION'))
  desc::desc_set_dep('dplyr', type = 'Imports', file = file.path(root, 'DESCRIPTION'))
  state$context$contents <- c('```{r}', 'filter(x)', '```')
  fix_unqualified_fns()
  expect_identical(state$writes[[1]]$text, '```{r}\ndplyr::filter(x)\n```')
})

test_that('suggested providers also resolve runtime R-file calls', {
  root <- qualification_modes_project()
  suggested_provider_fixture(root)
  writeLines(c('```{r}', 'map_dfr(list(), identity)', '```'), file.path(root, 'vignettes', 'example.Rmd'))
  path <- file.path(root, 'R', 'caller.R')
  code <- 'f <- function(x) map_dfr(x, identity)'
  writeLines(code, path)
  qualification_modes_bulk()
  packages <- .packages
  local_mocked_bindings(.packages = function(...) setdiff(packages(...), 'purrr'), .package = 'base')
  report <- fix_unqualified_fns_bulk(root, using = character())
  expect_identical(readr::read_lines(path), 'f <- function(x) purrr::map_dfr(x, identity)')
  expect_true(report$changed[match(normalizePath(path, mustWork = TRUE), report$path)])
})

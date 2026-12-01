test_that("fix_non_standard_files function exists", {
  expect_true(is.function(pkgtools::fix_non_standard_files))
})

test_that("fix_non_standard_files has expected parameters", {
  args <- formals(pkgtools::fix_non_standard_files)
  expect_true("pkg" %in% names(args))
  expect_true("check" %in% names(args))
})

nonstandard_fixture <- function() {
  root <- withr::local_tempdir(.local_envir = parent.frame())
  writeLines(c("Package: filesfixture", "Version: 0.0.1", "Title: Files fixture",
    "Description: Package files fixture.", "License: MIT"), file.path(root, "DESCRIPTION"))
  local_mocked_bindings(qcheck = function(...) stop("Must not check the package"),
    .commit_if_needed = function(...) invisible(NULL), .package = "pkgtools", .env = parent.frame())
  root
}

test_that("a fixed allowlist preserves standard package names and resources", {
  root <- nonstandard_fixture()
  files <- c("NAMESPACE", "INDEX", "LICENSE", "LICENCE", "LICENSE.note", "LICENCE.note",
    "MD5", "NEWS", "NEWS.md", "README", "README.md", "PORTING", "COPYING", "COPYING.LIB",
    "GPL-2", "GPL-3", "BUGS", "Bugs", "ChangeLog", "Changelog", "CHANGELOG", "CHANGES",
    "Changes", "INSTALL", "THANKS", "TODO", "ToDo", "SHA256", "SHA256.sig", "INSTALL.windows",
    "configure", "configure.win", "cleanup", "cleanup.win", "configure.ucrt", "cleanup.ucrt",
    "configure.ac", "configure.in", "datafiles", ".Rinstignore")
  file.create(file.path(root, files))
  dirs <- c("R", "data", "demo", "exec", "inst", "man", "po", "src", "tests", "vignettes",
    "build", ".aspell", "upstream", "java", "tools", "noweb")
  for (dir in dirs) {
    dir.create(file.path(root, dir))
    writeLines("resource", file.path(root, dir, "ordinary-resource.txt"))
  }
  file.create(file.path(root, "vignettes", ".install_extras"))
  expect_message(fix_non_standard_files(root), "no non standard files")
  expect_false(file.exists(file.path(root, ".Rbuildignore")))
})

test_that("extras get literal anchored rules without running or evaluating a check", {
  root <- nonstandard_fixture()
  extras <- c("notes [draft]+(1).txt", "pkg.Rproj", "résumé.md", ".Rprofile", "README.Rmd")
  file.create(file.path(root, extras))
  dir.create(file.path(root, "design"))
  writeLines("keep on disk", file.path(root, "design", "notes.md"))
  fix_non_standard_files(root, check = stop("Do not evaluate legacy check"))
  rules <- readr::read_lines(file.path(root, ".Rbuildignore"))
  for (path in c(extras, "design")) {
    expect_true(any(vapply(rules, grepl, logical(1), x = path, perl = TRUE)))
  }
  expect_length(rules, length(extras) + 1L)
  expect_false(any(vapply(rules, grepl, logical(1), x = "notes Xdraft11.txt", perl = TRUE)))
  expect_true(file.exists(file.path(root, "design", "notes.md")))
})

test_that("hidden entries inside standard directories are excluded without excluding resources", {
  root <- nonstandard_fixture()
  dir.create(file.path(root, "inst"))
  dir.create(file.path(root, "inst", "extdata"))
  dir.create(file.path(root, "inst", "extdata", ".cache"))
  writeLines("hidden", file.path(root, "inst", "extdata", ".cache", "stuff"))
  file.create(file.path(root, "inst", "extdata", ".metadata"))
  writeLines("data", file.path(root, "inst", "extdata", "data.csv"))
  dir.create(file.path(root, ".git"))
  writeLines("do not traverse", file.path(root, ".git", ".hidden"))
  fix_non_standard_files(root)
  expect_setequal(readr::read_lines(file.path(root, ".Rbuildignore")),
    c("^inst/extdata/\\.cache$", "^inst/extdata/\\.metadata$", "^\\.git$"))
})

test_that("existing regexes are respected case-insensitively and repeats do not write", {
  root <- nonstandard_fixture()
  ignore <- file.path(root, ".Rbuildignore")
  original <- c("", "^notes", "^DESIGN$", "^inst/excluded$", "^notes")
  writeLines(original, ignore)
  file.create(file.path(root, "notes.txt"))
  dir.create(file.path(root, "design"))
  dir.create(file.path(root, "inst"))
  dir.create(file.path(root, "inst", "excluded"))
  file.create(file.path(root, "inst", "excluded", ".secret"))
  file.create(file.path(root, "extra.txt"))
  fix_non_standard_files(root)
  expect_identical(readr::read_lines(ignore), c(original, "^extra\\.txt$"))
  local_mocked_bindings(.write_safe = function(...) stop("Do not rewrite no-op files"))
  expect_message(fix_non_standard_files(root), "no non standard files")
})

test_that("directory symlinks are not followed", {
  skip_on_os("windows")
  root <- nonstandard_fixture()
  outside <- withr::local_tempdir()
  file.create(file.path(outside, ".secret"))
  dir.create(file.path(root, "inst"))
  expect_true(file.symlink(outside, file.path(root, "inst", "linked")))
  expect_message(fix_non_standard_files(root), "no non standard files")
  expect_false(file.exists(file.path(root, ".Rbuildignore")))
})

test_that("invalid existing patterns abort before changing .Rbuildignore", {
  root <- nonstandard_fixture()
  ignore <- file.path(root, ".Rbuildignore")
  writeLines("[", ignore)
  file.create(file.path(root, "extra.txt"))
  expect_error(suppressWarnings(fix_non_standard_files(root)), "Rbuildignore.*pattern|pattern.*Rbuildignore")
  expect_identical(readLines(ignore), "[")
})

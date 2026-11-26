test_that("install_cli emits a lifecycle warning and stays callable", {
  withr::local_options(list(lifecycle_verbosity = "warning"))
  local_mocked_bindings(
    dir_ls = function(...) character(),
    dir_create = function(...) NULL,
    .package = "fs"
  )

  expect_warning(
    result <- pkgtools::install_cli(),
    class = "lifecycle_warning_deprecated"
  )
  expect_null(result)
})

test_that("migrate_to_pins warns before starting migration", {
  withr::local_options(list(lifecycle_verbosity = "warning"))
  local_mocked_bindings(
    as.package = function(...) stop("fixture reached"),
    .package = "devtools"
  )

  expect_warning(
    result <- tryCatch(pkgtools::migrate_to_pins(), error = conditionMessage),
    class = "lifecycle_warning_deprecated"
  )
  expect_identical(result, "fixture reached")
})

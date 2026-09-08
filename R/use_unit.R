#' Set up a package for pkgtools roxygen tags
#'
#' This function amends `DESCRIPTION` to register pkgtools as a build-time
#' dependency, adds `pkgtools` to the Roxygen `packages` field, and registers
#' the `pkgtools_rd` and `pkgtools_unit` roclets. Call it once when setting
#' up a new package that will use the `@unit` tag, automatic default-value
#' annotations for `@param` tags, or the `@inheritDotParams` extension.
#'
#' The roclets are required for the generated features to work:
#' `pkgtools_unit` writes the `testthat` files generated from `@unit` tags
#' (including for `@noRd` functions), and `pkgtools_rd` extends Rd rendering
#' with the `@inheritDotParams` extension and the `@param` default-value
#' annotations.
#'
#' @param path character path to the package
#' @concept usethis
#'
#' @return Nothing: called for file system side effects.
#' @export
#' @examples
#' if (FALSE) {
#'   use_pkgtools("/path/to/my/package")
#' }
use_pkgtools = function(path = ".") {
  rlang::check_installed("desc")

  cli::cli_alert_info("Registering pkgtools usage in DESCRIPTION")

  current_roxy = desc::desc_get("Roxygen", file = path)[[1]]
  # The roclets pkgtools registers. pkgtools_unit must be listed for @unit
  # test file generation to happen at all (it replaced the old side effect
  # in roxy_tag_rd.roxy_tag_unit); pkgtools_rd provides @inheritDotParams.
  # Qualified pkgtools:: names are used because roxygen2 resolves roclet
  # names by eval() against the search path: roxygenise() only does
  # loadNamespace("pkgtools") (via the packages field below), which loads
  # the namespace without attaching it, so unqualified names only resolve
  # when pkgtools happens to be attached (e.g. an IDE load_all session).
  pkgtools_roclets = c("collate", "pkgtools::pkgtools_rd", "pkgtools::pkgtools_unit", "namespace")
  if (is.na(current_roxy)) {
    desc::desc_set(
      "Roxygen",
      'list(markdown = TRUE, roclets = c("collate", "pkgtools::pkgtools_rd", "pkgtools::pkgtools_unit", "namespace"), packages = "pkgtools")',
      file = path
    )
  } else {
    current = eval(parse(text = current_roxy))
    new = current
    new[["packages"]] = union(
      current[["packages"]],
      "pkgtools"
    )
    new[["roclets"]] = unique(union(
      pkgtools_roclets,
      current[["roclets"]]
    ))

    new_string = paste(deparse(new), collapse = "")
    desc::desc_set("Roxygen", new_string, file = path)
  }

  cli::cli_alert_info(
    "Registering pkgtools build-time dependency in DESCRIPTION"
  )
  desc::desc_set(
    "Config/Needs/build",
    .paste_desc(
      desc::desc_get("Config/Needs/build", file = path),
      "terminological/pkgtools"
    ),
    file = path
  )
}

#' Append value if needed
#'
#' @param x Existing DESCRIPTION field value
#' @param y Value to append
#' @noRd
#'
#' @return A character string
.paste_desc = function(x, y) {
  if (is.na(x)) {
    return(y)
  }

  # ensure this is idempotent
  toString(unique(c(x, y)))
}

#' Document default formal parameters in a function
#'
#' **Deprecated since pkgtools 1.1.3.** Register the `pkgtools_rd` roclet
#' with [use_pkgtools()] and document parameters with plain `@param` tags.
#' The roclet adds each default automatically during documentation.
#'
#' @param fn a function in the current package
#' @param param an unquoted parameter name
#' @param dname the parameter name as a string, derived from `param` by default
#'
#' @return An Rd annotation, or an empty string for a missing parameter or a
#'   parameter with no default. A declared `NULL` default is documented.
#' @concept code
#' @keywords internal
#' @export
doc_formals = function(
  fn,
  param = NULL,
  dname = deparse(substitute(param))
) {
  lifecycle::deprecate_warn(
    "1.1.3",
    "doc_formals()",
    details = "Use plain @param tags with the pkgtools_rd roclet."
  )
  .format_formal_default(fn, dname)
}

.format_formal_default = function(fn, dname) {
  one_of = as.character(body(fn)) %>%
    stringr::str_detect(stringr::fixed(sprintf("match.arg(%s)", dname))) %>%
    any()

  params = formals(fn)
  if (!dname %in% names(params)) {
    return("")
  }
  .call_x = params[[dname]]
  if (missing(.call_x)) {
    return("")
  }
  # format() wraps long calls at 80 columns; collapse to a single line so
  # the returned annotation is always a single string.
  src = paste(format(.call_x), collapse = " ")
  x = try(eval(.call_x, rlang::fn_env(fn)), silent = TRUE)
  if (inherits(x, "try-error")) {
    # couldnt evaluate x - just return the formatted call
    return(sprintf("(default \\code{`%s`})", src))
  } else if (is.atomic(x) && one_of) {
    # We are expecting a vector.
    x = paste0("`", format(x), "`")
    return(sprintf(
      "(default \\code{%s}; allowed: \\code{%s})",
      x[[1]],
      paste0(x, collapse = ",")
    ))
  } else {
    # maybe a single atomic maybe something else
    # we can't risk returning the value, but we do know the type.
    return(sprintf("(default \\code{`%s`} [%s])", src, class(x)[[1]]))
  }
}

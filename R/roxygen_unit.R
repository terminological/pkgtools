#' Parser for `@unit` tags
#'
#' The `@unit` tag can be used in `roxygen2` documentation
#' of a function to define unit testing code. This code will be written to a
#' testthat file.
#'
#' @inheritParams roxygen2::roxy_tag_parse
#' @concept roxy
#'
#' @importFrom roxygen2 roxy_tag_parse
#' @return a `roxy_tag` object with the `val` field set to the parsed value
#' @export
#' @examples
#' # This provides support to `roxygen2` and only gets executed in the context
#' # of `devtools::document()`. There is no interactive use of this function.
roxy_tag_parse.roxy_tag_unit = function(x) {
  roxygen2::tag_examples(x)
}

#' Support for `@unit` tags
#'
#' The `@unit` tag can be used in `roxygen2` documentation
#' of a function to define unit testing code. This code is written to a
#' testthat file by the `pkgtools_unit` roclet (see [pkgtools_unit()]), and
#' is rendered into the `.Rd` file as a "Unit tests" section by this method.
#'
#' This method is intentionally pure: it only builds the Rd section.
#' Writing the testthat file used to happen here as a side effect of Rd
#' rendering, which meant (a) it had to walk roxygen2's call stack with
#' `.search_call_stack()` to recover the roxy block it came from, and
#' (b) `@noRd` blocks never reached it at all, because roxygen2's
#' `block_to_rd()` returns early for `@noRd` before any tag method runs.
#' The roclet receives the block directly, so both problems are gone (see
#' design/implementation_notes.md).
#'
#' @inheritParams roxygen2::roxy_tag_rd
#'
#' @importFrom roxygen2 roxy_tag_rd
#' @concept roxy
#' @return an `roxygen2::rd_section` (see `roxygen2` documentation)
#' @export
#'
#' @examples
#' # An example function definition:
#' fn_definition = "
#' #' This is a title
#' #'
#' #' This is the description.
#' #'
#' #' @md
#' #' @unit
#' #' # unit testing code here:
#' #' testthat::expect_equal(f(), \"test\")
#' #' @export
#' f <- function() {
#'   return(\"test\")
#' }
#' "
#'
#' # For this example we manually parse the function specification in `fn_definition`
#' # creating a .Rd block - normally this is done by `roxygen2` which then
#' # writes this to an .Rd file. This function is not intended to be used
#' # outside of a call to `devtools::document`.
#'
#' fn_definition = gsub("@", "@", fn_definition)
#' tmp = roxygen2::parse_text(fn_definition)
#' print(tmp[[1]])
#' @unit
#' # for testing
#' warning("should be suppressed")
roxy_tag_rd.roxy_tag_unit = function(x, base_path, env) {
  # Pure rendering only: emit the @unit body as the "Unit tests" Rd section.
  #
  # x is the parsed roxy_tag (roxy_tag_parse.roxy_tag_unit ran first); x$raw
  # is the tag body, i.e. the user's test code. `base_path` and `env` are
  # unused now that the file writing has moved to the pkgtools_unit roclet
  # (R/roxygen_unit_roclet.R) - they are kept in the signature because
  # roxygen2's block_to_rd() calls roxy_tag_rd(tag, env, base_path).
  roxygen2::rd_section(
    "unit",
    list(
      code =
        stringr::str_replace_all(
          format(x$raw),
          # escape % characters in Rd
          "(?<!\\\\)%",
          "\\\\%"
        )
    )
  )
}

#' @export
format.rd_section_unit = function(x, ...) {
  whisker::whisker.render(unit_test_section, x$value)
}

# Unit testing whisker templates ----

unit_test_section = "
{{#code}}
\\section{Unit tests}{
\\if{html}{\\out{<div class=\"sourceCode\">}}\\preformatted{
{{{.}}}
}\\if{html}{\\out{</div>}}
}
{{/code}}
"

# The remaining @unit whisker templates (unit_test_skeleton, unit_test_call,
# no_test_code_wrapper) have moved to R/roxygen_unit_roclet.R next to the
# .write_unit_tests() code that renders them.

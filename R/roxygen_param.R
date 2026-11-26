#' Parser for `@dparam` tags (deprecated alias of `@param`)
#'
#' `@dparam` is a deprecated alias of `@param`: since pkgtools 1.1.0 the
#' default-value annotation is applied to plain `@param` tags by the
#' `pkgtools_rd` roclet (see design/dparam-as-param.md). This parser exists
#' only for backward compatibility and is identical to the built-in `@param`
#' parse; the tag will be removed in pkgtools 2.0.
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
roxy_tag_parse.roxy_tag_dparam = function(x) {
  roxygen2::tag_two_part(
    x,
    "an argument name",
    "a description",
    multiline = TRUE
  )
}

#' Support for `@dparam` tags (deprecated alias of `@param`)
#'
#' `@dparam` is a deprecated alias of `@param`, kept for backward
#' compatibility and to be removed in pkgtools 2.0. It renders exactly like
#' a `@param` tag (a param section, description as-is); the default-value
#' annotation is added later by `add_param_defaults()` in the `pkgtools_rd`
#' roclet's process phase, so both tags behave identically.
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
#' #' @dparam x this parameter specifies a default
#' #'
#' f <- function(x = c(\"hello\",\"world\")) {
#'   return(\"test\")
#' }
#' "
#'
#' # For this example we manually parse the function specification in `fn_definition`
#' # creating a .Rd block - normally this is done by `roxygen2` which then
#' # writes this to an .Rd file. This function is not intended to be used
#' # outside of a call to `devtools::document`.
#'
#' tmp = roxygen2::parse_text(fn_definition)
#' print(tmp[[1]])
#'
roxy_tag_rd.roxy_tag_dparam = function(x, base_path, env) {
  # Pass-through render, identical to roxygen2's built-in @param render.
  # The default-value annotation is added by add_param_defaults() in the
  # pkgtools_rd roclet's process phase, which has access to both the blocks
  # (hence the function to run doc_formals() on) and the rendered topics -
  # a tag method does not. The previous implementation found the enclosing
  # block by walking the call stack, which is retired.
  roxygen2::rd_section("param", stats::setNames(x$val$description, x$val$name))
}

# The Rd topic name a block contributes to.
#
# roxygen2 merges blocks into a topic via @rdname (and @name); the block's
# own object$topic field holds the object name ("f7.numeric"), not the
# merged topic ("f7"), so the mapping is derived from the tags:
#   1. the @rdname tag value (namespace prefix, if any, stripped);
#   2. else the @name tag value;
#   3. else the object's own topic name.
# @noRd
.block_rd_topic = function(b) {
  rdname = Filter(function(t) t$tag == "rdname", b$tags)
  if (length(rdname) > 0) {
    v = rdname[[1]]$val
    if (is_namespaced(v)) {
      return(strsplit(v, "::")[[1]][[2]])
    }
    return(v)
  }
  named = Filter(function(t) t$tag == "name", b$tags)
  if (length(named) > 0) {
    return(named[[1]]$val)
  }
  b$object$topic
}

# Append default-value annotations to documented parameters -------------
#
# Called from roclet_process.roclet_pkgtools_rd() after NextMethod() (and
# after the @inheritDotParams loop). This stage is chosen deliberately:
#
#   * param section values are already-converted Rd by now (markdown was
#     applied during tag rendering), and doc_formals() also returns Rd text,
#     so the appended annotation is textually consistent; appending earlier
#     (parse/preprocess) would push Rd through markdown conversion.
#   * both `blocks` (which give us the function each block documents) and
#     `topics` (which hold the rendered param sections) are in scope, so no
#     call-stack walking is needed.
#
# A parameter is annotated only when ALL of the following hold:
#   * its tag is `param`, or the deprecated alias `dparam` (rendered
#     identically - see roxy_tag_rd.roxy_tag_dparam); the deprecated tag
#     exists for backward compatibility and is removed in 2.0;
#   * the documented name is not `...` - that entry is owned by the
#     @inheritDotParams extension;
#   * the parameter has a default, i.e. doc_formals() returns a non-empty
#     annotation (parameters without defaults are left byte-identical);
#   * every function object of the topic that contributes an annotation for
#     this parameter produces the SAME annotation. When objects disagree
#     (e.g. S3 methods with different defaults) the annotation is declined
#     (user decision, design/dparam-as-param.md Q4).
#   * the description does not already contain "(default" - the distinctive
#     prefix of every doc_formals() output - so a hand-written note (or an
#     earlier run's output) is never doubled.
#
# @param blocks the parsed roxygen blocks (as passed to roclet_process).
# @param topics the named list of RoxyTopic objects returned by the
#   inherited rd roclet's process step.
# @return `topics` with the param sections amended in place.
# @noRd
add_param_defaults = function(blocks, topics) {
  # annotations[[key]] is a character vector of the non-empty annotations
  # produced by each contributing object of the topic, where
  # key = paste(topic, full param tag name, sep = "\r").
  annotations = list()

  for (b in blocks) {
    # Skip blocks without a documented object (orphan comment blocks) and
    # non-function objects (data, S4 classes, ...) - doc_formals() only
    # makes sense for functions.
    if (is.null(b$object) || is.null(b$object$topic)) next
    fn = b$object$value
    if (!is.function(fn)) next

    # The Rd topic this block belongs to. For @rdname topics the block's
    # object$topic is the object's OWN name (e.g. "f7.numeric"), not the
    # merged topic name ("f7"), so derive it from the tags instead.
    topic_name = .block_rd_topic(b)

    tags = Filter(
      function(t) t$tag %in% c("param", "dparam"),
      b$tags
    )
    if (length(tags) == 0) next

    for (t in tags) {
      # A param tag can document several names at once ("x, y"); the first
      # name governs the annotation, which is then attached to the whole
      # tag's entry in the param section.
      nm = strsplit(t$val$name, ",")[[1]]
      nm = stringr::str_trim(nm)
      if (nm[[1]] == "...") next

      # The formatter returns "" when the parameter has no default, which
      # is exactly the "leave untouched" case.
      d = .format_formal_default(fn, nm[[1]])
      if (d == "") next

      key = paste(topic_name, t$val$name, sep = "\r")
      annotations[[key]] = c(annotations[[key]], d)
    }
  }

  if (length(annotations) == 0) {
    return(topics)
  }

  # `topics` is keyed by Rd file name (e.g. "f1.Rd"); the annotation keys
  # use the plain topic name ("f1"), so match via get_name().
  for (key in names(topics)) {
    tn = topics[[key]]$get_name()
    sec = topics[[key]]$sections$param
    if (is.null(sec) || is.null(sec$value)) next
    val = sec$value

    for (full_name in names(val)) {
      d = annotations[[paste(tn, full_name, sep = "\r")]]
      # No object annotated this param, or the objects disagree about the
      # annotation -> decline.
      if (is.null(d) || length(unique(d)) != 1) next
      d = d[[1]]

      cur = val[[full_name]]
      # A hand-written default note stands; never double the annotation.
      if (any(grepl("(default", cur, fixed = TRUE))) next

      # In Rd files a % starts a comment to end of line; the annotation
      # (a formatted R call or value) can legitimately contain % (e.g.
      # sprintf patterns), so escape it. The annotation bypasses roxygen2's
      # markdown->Rd conversion, which would otherwise have done this.
      d = gsub("%", "\\%", d, fixed = TRUE)

      # Multi-line descriptions are character vectors; append the
      # annotation as its own line so Rd renders it as a new paragraph.
      val[[full_name]] = if (length(cur) == 1) {
        paste0(cur, " ", d)
      } else {
        c(cur, d)
      }
    }

    topics[[key]]$sections$param$value = val
  }

  topics
}

# The `pkgtools_unit` roclet -------------------------------------------------
#
# This file implements the `pkgtools_unit` roclet, which writes the testthat
# files generated from `@unit` roxygen tags (design/implementation_notes.md,
# Option B).
#
# Why a roclet at all?
#
#   The original implementation hid the file writing inside
#   `roxy_tag_rd.roxy_tag_unit` (R/roxygen_unit.R) - an S3 method that
#   roxygen2's built-in `rd` roclet calls while rendering each Rd topic.
#   That avoided needing a roclet, but had two costs:
#
#   1. Side effects during Rd rendering. The tag method's job is to return an
#      rd_section; writing files there was only possible because roxygen2
#      happens to call tag methods from within the rd roclet's process phase.
#
#   2. No access to the roxy_block. The tag method only receives the tag, so
#      it had to walk roxygen2's call stack (`.search_call_stack`) to recover
#      the block it came from - a fragile convention (design/queries.md #3).
#      It also meant `@unit` tags on `@noRd` blocks were silently dropped:
#      roxygen2's `block_to_rd()` returns early for `@noRd` blocks, before
#      any tag method is called.
#
#   A roclet fixes both: `roclet_process()` receives every parsed block
#   directly (including `@noRd` ones - noRd filtering only happens inside the
#   rd roclet's `block_to_rd()`), and file writing belongs in the output
#   phase, which is roxygen2's contract for "write files".
#
# Lifecycle facts (verified against roxygen2 8.1.0 source, see
# design/implementation_notes.md for details):
#
#   roxygenise()
#     |
#     +-> roclet_find()      name string -> roclet object
#     +-> roclet_preprocess() all roclets (default returns x unchanged)
#     +-> roclet_process()   ALL roclets, each receiving the full parsed
#     |                      `blocks`, the loaded package `env`, `base_path`
#     +-> roclet_output()    ALL roclets, each receiving its OWN process
#                            result (roxygenise pairs them with map2)
#
# Consequences used by this design:
#
#   * The specs (what to write and where) are built in `roclet_process` and
#     returned as that roclet's "results"; they are then handed verbatim to
#     this roclet's own `roclet_output`. No global state is needed - which
#     matters because `roxygen2::roxy_meta_set()` (the alternative channel)
#     is not exported.
#
#   * `roclet_output` runs on every `document()` call, even when nothing
#     changed, so `.write_unit_tests()` keeps the metadata-vs-source-mtime
#     skip decision to stay idempotent.

#' Roclet for `@unit` testthat file generation
#'
#' The `pkgtools_unit` roclet writes the `tests/testthat/test-unit-*.R` files
#' (and their `unit-test-metadata.csv`) generated from `@unit` roxygen tags.
#' It is the replacement for the file-writing side effect that used to live
#' in `roxy_tag_rd.roxy_tag_unit`, and unlike that approach it also generates
#' tests for `@noRd` functions.
#'
#' Register it in `DESCRIPTION` (call [use_pkgtools()] to do this
#' automatically):
#'
#' ```
#' Roxygen: list(markdown = TRUE, packages = "pkgtools",
#'   roclets = c("collate", "pkgtools::pkgtools_rd", "pkgtools::pkgtools_unit",
#'   "namespace"))
#' ```
#'
#' The "Unit tests" `.Rd` section is unaffected: it is still rendered by the
#' `rd` roclet via the (now pure) `roxy_tag_rd.roxy_tag_unit` method. For
#' `@noRd` blocks no `.Rd` file exists, so there is no section - only the
#' generated test file.
#'
#' @importFrom roxygen2 roclet
#' @concept roxy
#' @export
#'
#' @examples
#' fn_definition = "
#'
#' #' A function with a unit test
#' #'
#' #' @return 1
#' #' @unit
#' #' testthat::expect_equal(unit_example_fn(), 1)
#' unit_example_fn = function() 1
#' "
#'
#' # roc_proc_text() runs the preprocess + process phases. For this roclet
#' # the process phase returns one spec per @unit tag: the topic name, the
#' # source file/line, and the raw test code. The output phase (not run by
#' # roc_proc_text) is what actually writes the testthat files.
#' roxygen2::roc_proc_text(pkgtools_unit(), fn_definition)
pkgtools_unit = function() {
  # Class vector: c("roclet_pkgtools_unit", "roclet").
  # Deliberately does NOT inherit "rd": this roclet produces no Rd output
  # and must not run the rd roclet's Rd-writing output a second time.
  roxygen2::roclet("pkgtools_unit")
}

#' @importFrom roxygen2 roclet_process
#' @concept roxy
#' @export
roclet_process.roclet_pkgtools_unit = function(x, blocks, env, base_path) {
  # `blocks` is every roxy_block parsed from the package's R/ files.
  # `@noRd` blocks are still present here - roxygen2 only filters them out
  # inside block_to_rd() during Rd rendering - which is exactly why this
  # approach generates tests for @noRd functions while the old tag-based
  # approach could not.
  #
  # `env` (the loaded package namespace) and `base_path` are not needed in
  # this phase; the output phase fetches them from roxygen2's meta env.

  # A block can in principle carry more than one @unit tag; each tag gets
  # its own spec. In practice the later fence overwrites the earlier one in
  # the test file (same topic name), matching the old behaviour.
  specs = lapply(blocks, function(block) {
    unit_tags = Filter(function(t) t$tag == "unit", block$tags)
    purrr::map(unit_tags, function(tag) .unit_spec(block, tag))
  })
  specs = unlist(specs, recursive = FALSE)
  # .unit_spec() returns NULL (with a warning) when the topic cannot be
  # determined; drop those.
  purrr::keep(specs, Negate(is.null))
}

#' @importFrom roxygen2 roclet_output
#' @concept roxy
#' @export
roclet_output.roclet_pkgtools_unit = function(x, results, base_path, ...) {
  # `results` is the list of specs returned by THIS roclet's process phase
  # (roxygenise pairs each roclet with its own process result), so no
  # cross-roclet state channel is needed.
  if (length(results) == 0) {
    return(invisible(NULL))
  }

  # The loaded package namespace, stashed by roxygenise() via
  # local_roxy_meta_set("env", env). It provides the package name and is the
  # environment the dead-function check evals against.
  env = roxygen2::roxy_meta_get("env")

  .write_unit_tests(results, env = env, base_path = base_path)
  invisible(NULL)
}

#' @importFrom roxygen2 roclet_clean
#' @concept roxy
#' @export
roclet_clean.roclet_pkgtools_unit = function(x, base_path) {
  # `devtools::document()` / `roxygenise(clean = TRUE)` walks
  # roclet_clean() over all roclets before regenerating. Remove everything
  # this roclet generates so a clean run rebuilds the test files from
  # scratch (mirrors roclet_clean.roclet_rd deleting stale man/*.Rd files).
  test_dir = fs::path(base_path, "tests", "testthat")
  if (fs::dir_exists(test_dir)) {
    fs::file_delete(fs::dir_ls(test_dir, regexp = "^test-unit-.*\\.R$"))
    fs::file_delete(fs::path(test_dir, "unit-test-metadata.csv"))
  }
  invisible(NULL)
}

# Spec extraction ------------------------------------------------------------

# Collapse one @unit tag + its block into a flat list of everything the
# output phase needs to write the fenced test block.
#
# Doing this in the process phase (rather than the old roxy_tag_rd side
# effect) is the whole point: `block` is available directly, so no
# .search_call_stack() call-stack walking is required to learn the file
# path, source line, or topic name.
#
# @return a list, or NULL (with a roxygen warning) when no topic name can
#   be determined.
.unit_spec = function(block, tag) {
  topic = .topic_of_block(block)
  if (is.null(topic)) {
    roxygen2::warn_roxy_tag(
      tag,
      "Could not determine topic for unit tests use an `@name` tag to set."
    )
    return(NULL)
  }

  source_file = fs::path(block$file)
  list(
    # Fence name = the topic being documented.
    topic = topic,
    # Only function topics get the "navigate to topic with <F2>" comment in
    # the generated test.
    is_fn = !is.null(block$object) && !is.null(block$object$topic),
    # Absolute source file path, e.g. "/abs/path/pkg/R/foo.R".
    file = source_file,
    # Package-relative path ("R/foo.R") used for the srcref source link in
    # the generated failure message.
    relpath = fs::path("R", fs::path_file(source_file)),
    # Line of the @unit tag in the source file (for the same link).
    line = tag$line,
    # The raw @unit body - the user's test code.
    code = tag$raw
  )
}

# Determine the topic (fence) name for a block.
#
# Mirrors the fallback chain the old roxy_tag_rd.roxy_tag_unit used, but
# computed from block fields instead of recovered off the call stack:
#   1. the documented object's name (functions, data sets, ...). This is
#      also set for @noRd blocks - object resolution happens at parse time,
#      independent of noRd.
#   2. an explicit @name tag (blocks documenting something roxygen cannot
#      resolve to an object).
#   3. the deparse of the documented call (rare; e.g. S3 methods assigned
#      via <-, where object$topic may be the method name already).
#
# @return a string, or NULL if no name could be determined.
.topic_of_block = function(block) {
  if (!is.null(block$object) && !is.null(block$object$topic)) {
    return(block$object$topic)
  }

  name_tags = Filter(function(t) t$tag == "name", block$tags)
  if (length(name_tags) > 0) {
    return(name_tags[[1]]$val)
  }

  # block$call for a `foo <- function() {}` block is the assignment call,
  # so [[2]] is the assigned name; [[1]] is the fallback the old code used
  # when [[2]] is absent (bare expressions).
  topic = tryCatch(deparse(block$call[[2]]), error = function(e) NULL)
  if (is.null(topic)) {
    topic = tryCatch(deparse(block$call[[1]]), error = function(e) NULL)
  }
  if (length(topic) == 1 && identical(topic, "NULL")) {
    return(NULL)
  }
  topic
}

# Test file writing ----------------------------------------------------------

# Write/update the testthat files for a list of unit specs.
#
# This is the file-writing branch of the former roxy_tag_rd.roxy_tag_unit,
# extracted so it runs in the roclet output phase (roxygen2's "write files"
# phase) instead of as a side effect of Rd section rendering. Behaviour is
# deliberately identical to the old code, spec for spec:
#
#   * one test file per source file: R/foo.R -> tests/testthat/test-unit-foo.R
#   * one fenced block per topic, between "# unit test start: {name} ----"
#     and "# unit test end: {name} ----" fences
#   * fences for functions that no longer exist are deleted
#   * @unit bodies without expect_*() are wrapped so they still count as a
#     test (code must run without error; warnings are surfaced as messages)
#
# @param specs list of specs from roclet_process.roclet_pkgtools_unit
# @param env the loaded namespace of the package being documented
# @param base_path the package root directory
.write_unit_tests = function(specs, env, base_path) {
  pkg = unname(getNamespaceName(env))
  test_dir = fs::path(base_path, "tests", "testthat")
  test_meta = fs::path(test_dir, "unit-test-metadata.csv")
  metadata = .read_unit_metadata(test_meta)
  wrote = FALSE

  for (spec in specs) {
    # R/foo.R -> tests/testthat/test-unit-foo.R
    test_path = fs::path(test_dir, paste0("test-unit-", fs::path_file(spec$file)))
    # The metadata CSV stores home-relative paths so it stays portable
    # across machines (see design/active-issues.md #1).
    test_path_rel = fs::path_rel(path = test_path, start = fs::path_home())

    # Idempotency decision, ported unchanged: skip when this topic's tests
    # were last generated AFTER the source file was last modified. Needed
    # because roxygenise() runs process + output on every document() call
    # even when nothing changed, and without the skip every document()
    # would rewrite (and bump the mtime of) every test-unit-*.R file.
    last_updated = suppressWarnings(max(
      metadata %>%
        dplyr::filter(
          .data$topic == spec$topic,
          .data$file == test_path_rel
        ) %>%
        dplyr::pull(updated)
    ))
    if (fs::file_exists(test_path) &&
      length(last_updated) > 0 &&
      last_updated > fs::file_info(spec$file)$modification_time) {
      next
    }

    # Create the file skeleton when the test file does not exist yet.
    if (!fs::file_exists(test_path)) {
      fs::dir_create(fs::path_dir(test_path))
      readr::write_lines(
        .create_skeleton(
          unit_test_skeleton,
          pkg = pkg,
          .insert_before = "# end of unit tests ----"
        ),
        test_path
      )
    }

    file_lines = readr::read_lines(spec$file)
    # All @name tag values in the source file. Used as a pre-filter for
    # dead-fence detection below (the namespace check is the real guard).
    at_names = .glue_recover_pieces("#' @name {name}", file_lines)

    test_lines = readr::read_lines(test_path)

    # Delete fenced blocks whose function has been removed from the
    # package. Fence names not matching an @name tag are candidates; a
    # candidate is only deleted if it no longer resolves to a function in
    # the documented namespace. (Functions documented without @name are
    # candidates too, but survive the namespace check.)
    start_glue = "# unit test start: {name} ----"
    end_glue = "# unit test end: {name} ----"
    test_block_lines = test_lines[.glue_detect_output(start_glue, test_lines)]
    test_block_data = .glue_recover_pieces(start_glue, test_block_lines)
    unit_test_names = setdiff(test_block_data$name, at_names$name)
    for (name in unit_test_names) {
      tmp = try(eval(parse(text = name), env), silent = TRUE)
      if (inherits(tmp, "try-error") || !is.function(tmp)) {
        # TODO: handle nested environments (functions inside functions)
        # These won't get documentation in the current implementation
        test_lines = .delete_fenced_block(
          test_lines,
          name = name,
          .start_glue = start_glue,
          .end_glue = end_glue
        )
      }
    }

    # If the @unit body contains no expect_*() call, wrap it so the block
    # still counts as a test: the code must run without error, with
    # warnings muffled and re-emitted as messages.
    raw_code = spec$code
    if (!stringr::str_detect(raw_code, "expect_.*?\\(")) {
      raw_code = whisker::whisker.render(
        no_test_code_wrapper,
        data = list(code = raw_code)
      )
    }

    # Format the generated code with the pkgtools styler.
    raw_code = paste0("  ", as.character(style_text(raw_code)), collapse = "\n")

    # Replace the existing fence for this topic, or append a new one before
    # the "# end of unit tests ----" marker.
    test_lines = .update_fenced_block(
      test_lines,
      .template = unit_test_call,
      # whisker data:
      name = spec$topic,
      is_fn = spec$is_fn,
      path = spec$relpath,
      fullpath = spec$file,
      pkg = pkg,
      line = spec$line,
      code = raw_code,
      # fences:
      .start_glue = start_glue,
      .end_glue = end_glue,
      .insert_before = "# end of unit tests ----"
    )

    readr::write_lines(test_lines, test_path)
    # Record this generation. Duplicate (file, topic) rows are collapsed to
    # the most recent, so the CSV does not grow unbounded across runs.
    metadata = dplyr::bind_rows(
      metadata,
      dplyr::tibble(
        file = test_path_rel,
        topic = spec$topic,
        updated = Sys.time()
      )
    ) %>%
      dplyr::group_by(.data$file, .data$topic) %>%
      dplyr::filter(updated == max(updated)) %>%
      dplyr::ungroup()
    wrote = TRUE
    cli::cli_inform(sprintf("Updated unit tests for `%s`.", spec$topic))
  }

  # Only touch the metadata file when at least one test file was written.
  if (wrote) {
    # readr::write_csv() formats POSIXct at whole-second precision, which
    # would silently break the mtime comparison above: a truncated
    # timestamp reads back as *older* than a source file written in the
    # same second, so every document() would rewrite all test files. Store
    # millisecond precision explicitly (readr parses it back to POSIXct).
    metadata$updated = format(metadata$updated, "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC")
    readr::write_csv(metadata, test_meta)
  }
}

# Read the unit-test metadata CSV, or return an empty template when absent.
# @param test_meta absolute path to unit-test-metadata.csv
# @return a tibble with columns file (character), topic (character),
#   updated (POSIXct)
.read_unit_metadata = function(test_meta) {
  if (fs::file_exists(test_meta)) {
    metadata = readr::read_csv(test_meta, show_col_types = FALSE)
    # Coerce the timestamp: readr usually parses the ISO 8601 values
    # (whole-second legacy rows as well as millisecond rows) to POSIXct
    # already; this keeps the comparison in .write_unit_tests() working
    # regardless of readr's guess.
    metadata$updated = as.POSIXct(metadata$updated)
    return(metadata)
  }
  dplyr::tibble(
    file = character(),
    topic = character(),
    updated = as.POSIXct(NULL)
  )
}

# Whisker templates ----------------------------------------------------------
#
# Moved from R/roxygen_unit.R: these are only used by .write_unit_tests().
# (unit_test_section stays in R/roxygen_unit.R - it renders the Rd section.)

# Skeleton for a new test-unit-*.R file. {{{pkg}}} is replaced by the
# package name; everything up to .insert_before is kept on later updates.
unit_test_skeleton = "# Standalone file: do not edit by hand
# Generated by: pkgtools from @unit tags
# ----------------------------------------------------------------------
library({{{pkg}}})
"

# Template for one fenced test block. The trailing testthat::expect()
# converts "the block ended without a passing expectation" into a failure
# whose srcref points at the @unit tag line in the source file.
unit_test_call = "
test_that(\"{{{name}}} unit test\", {

  # Automatically generated test case from roxygen @unit tag
  # Do not edit here - follow the link to the source file.
{{#is_fn}}
  # or navigate to topic with <F2>
  F2 = {{{name}}}
{{/is_fn}}


{{{code}}}

  # generates a failure if the overall test is failing with a link to the
  # source of the unit test:
  testthat::expect(rlang::caller_env(n = 2)$ok,
    failure_message = \"Source link for failing @unit test.\",
    srcref = srcref(srcfile(\"../../{{{path}}}\"), c({{{line}}}, 1, {{{line}}}+1, 1))
  )
})
"

# Wraps @unit bodies that contain no expect_*() call so they still register
# as tests: the code must execute without error; warnings are muffled but
# re-emitted as messages so they remain visible.
no_test_code_wrapper = "
testthat::expect_no_error(withCallingHandlers({

{{{code}}}

}, warning = function(e) {
  message(\"Warning issued: \",e$message)
  invokeRestart(\"muffleWarning\")
}))"

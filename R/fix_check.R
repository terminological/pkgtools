#' Fix common source issues in the active editor
#'
#' Combines explicit function-call qualification, function-local unresolved-symbol
#' declarations and Unicode string escaping into one merge review and one editor
#' update. Uses unsaved buffer contents; the document identity, path and text are
#' rechecked before replacing it. Planning errors or cancelled reviews leave the
#' buffer untouched. The normal punk-mode option skips review but retains the
#' final snapshot guard.
#'
#' Each pass retains its individual rules: local/base functions remain
#' unqualified, package exports are qualified in vignettes/examples, and unresolved
#' symbols are not declared in vignettes. Unicode changes target R strings,
#' preserving prose and comments. Bare possible function references are not
#' eagerly qualified. Package R files may be read for lexical context. Private
#' API use in public documentation and unresolved calls outside vignettes warn
#' before review. Unmatched vignette calls use one informational summary, after
#' resolving functions defined in earlier runnable chunks. Problematic expressions
#' are unchanged. No internal namespaces are inserted.
#'
#' Available as the RStudio **Fix current file** addin, which can be assigned a
#' keyboard shortcut. Does not save the file, create commits or update package
#' metadata. Use [fix_check_bulk()] for package-wide fixes, including dependencies
#' and `.Rbuildignore`. Neither workflow runs R CMD check.
#'
#' @concept rstudio
#' @return Invisible NULL, called for editor effects.
#' @seealso [fix_unqualified_fns()], [fix_unresolved_symbols()], [fix_utf8_encoding()]
#' @md
#' @export
fix_check = function() {
  .source_editor_fix(.fix_check_snapshot, "No source fixes needed.")
}

.fix_check_snapshot = function(context) {
  qualified = .qualify_editor_snapshot(context)
  context$contents = qualified$new
  width = .get_width()
  .unresolved_width(width)
  declared = .unresolved_editor_snapshot(context, width)
  context$contents = declared$new
  path = if (nzchar(context$path)) context$path else ".pkgtools-untitled.R"
  encoded = .utf8_review(context$contents, path)
  list(
    old = qualified$old,
    new = encoded$new,
    message = qualified$message
  )
}

#' Fix common source and package metadata issues in bulk
#'
#' Records a Git safety point, then runs namespace qualification, function-local
#' unresolved-symbol declarations, non-standard-file exclusions, Unicode string
#' escaping and dependency updates in that order. Uses the existing bulk fixers'
#' default source directories and review/confirmation rules. No R CMD check is
#' run and no check output is needed. Individual stages retain their own write
#' safeguards; this is not a transaction across the entire pipeline.
#'
#' This replaces the former package-wide `fix_check(pkg)` call. Use [fix_check()]
#' for one combined review of the active editor buffer.
#'
#' @param pkg The package to fix.
#' @concept usethis
#' @return Invisible NULL, called for package file effects.
#' @md
#' @export
fix_check_bulk = function(pkg = ".") {
  path = devtools::as.package(pkg)$path
  .commit_if_needed(path, "pre automated fixes")
  fix_unqualified_fns_bulk(pkg)
  fix_unresolved_symbols_bulk(pkg)
  fix_non_standard_files(pkg)
  fix_utf8_encoding_bulk(pkg)
  fix_dependencies(pkg)
  message("Fixing package issues complete.")
  invisible(NULL)
}

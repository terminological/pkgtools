#' Add non-standard and hidden package files to .Rbuildignore
#'
#' Scans the package directly using a fixed list of standard top-level R package
#' files and directories. Other top-level entries and hidden entries inside
#' standard directories are added as escaped, anchored paths to `.Rbuildignore`.
#' Standard hidden entries (`.Rbuildignore`, `.Rinstignore`, `.aspell` and
#' `vignettes/.install_extras`) are retained. Ordinary nested resources are
#' retained; directory symlinks are not followed.
#'
#' Existing ignore lines are preserved. Paths already covered by their
#' case-insensitive Perl regular expressions are skipped, as are descendants of
#' excluded directories. Repeated calls make no changes unless new files appear.
#' No package build or check is run. Uses the existing Git safety-point writer.
#'
#' @param pkg The package location, accepted by [devtools::as.package()].
#' @param check Ignored compatibility argument. No check result is needed and
#'   this argument is not evaluated.
#' @concept usethis
#' @return Invisible NULL, called for its effect on `.Rbuildignore`.
#' @md
#' @export
fix_non_standard_files = function(pkg = ".", check) {
  pkg = devtools::as.package(pkg)
  buildignore_path = fs::path(pkg$path, ".Rbuildignore")
  existing = if (file.exists(buildignore_path)) readr::read_lines(buildignore_path) else character()
  patterns = existing[nzchar(existing)]
  for (pattern in patterns) {
    tryCatch(grepl(pattern, "", perl = TRUE, ignore.case = TRUE),
      error = function(err) cli::cli_abort(
        "Invalid .Rbuildignore pattern {.val {pattern}}.", parent = err))
  }
  paths = .nonstandard_package_paths(pkg$path, patterns)
  if (length(paths)) {
    .write_safe(c(existing, sprintf("^%s$", .escape(paths))), buildignore_path)
  } else {
    message("Complete: no non standard files to fix.")
  }
  invisible(NULL)
}

# Fixed top-level names accepted by R's package checks, plus build controls.
# See Writing R Extensions, Package structure; tools/R/check.R (R 4.6.2).
.nonstandard_package_allowed = function() {
  c("DESCRIPTION", "INDEX", "LICENCE", "LICENSE", "LICENCE.note", "LICENSE.note",
    "MD5", "NAMESPACE", "NEWS", "PORTING", "COPYING", "COPYING.LIB", "GPL-2", "GPL-3",
    "BUGS", "Bugs", "ChangeLog", "Changelog", "CHANGELOG", "CHANGES", "Changes",
    "INSTALL", "README", "THANKS", "TODO", "ToDo", "SHA256", "SHA256.sig",
    "INSTALL.windows", "README.md", "NEWS.md", "configure", "configure.win", "cleanup",
    "cleanup.win", "configure.ucrt", "cleanup.ucrt", "configure.ac", "configure.in",
    "datafiles", "R", "data", "demo", "exec", "inst", "man", "po", "src", "tests",
    "vignettes", "build", ".aspell", "upstream", "java", "tools", "noweb",
    ".Rbuildignore", ".Rinstignore")
}

.nonstandard_package_paths = function(root, patterns) {
  allowed = .nonstandard_package_allowed()
  extra = character()
  pending = root
  while (length(pending)) {
    directory = pending[[1L]]
    pending = pending[-1L]
    entries = fs::dir_ls(directory, all = TRUE, recurse = FALSE, type = "any")
    for (entry in entries) {
      path = as.character(fs::path_rel(entry, root))
      ignored = any(vapply(patterns, function(pattern) {
        grepl(pattern, path, perl = TRUE, ignore.case = TRUE)
      }, logical(1)))
      if (ignored) next
      top_level = identical(directory, root)
      hidden = startsWith(basename(path), ".")
      keep = if (top_level) path %in% allowed else
        !hidden || path == "vignettes/.install_extras"
      if (!keep) {
        extra = c(extra, path)
      } else if (fs::dir_exists(entry) && !fs::is_link(entry)) {
        pending = c(pending, entry)
      }
    }
  }
  sort(unique(extra), method = "radix")
}

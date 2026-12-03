#' Fix unqualified functions in active source pane
#'
#' Interactively find and replace unqualified, e.g. `mutate(...)` calls with
#' fully qualified `dplyr::mutate(...)` calls. This version operates on the
#' currently open file in the RStudio and allows for interactive review of the
#' proposed changes.
#'
#' The editor buffer is analyzed using Tree-sitter, including executable R
#' blocks in R Markdown and roxygen examples/unit tags. Only explicit calls
#' are qualified; bare values passed as callbacks or defaults are left alone.
#' Local and base bindings remain unqualified. Package functions remain
#' unqualified in runtime R code, tests and unit blocks. Public documentation
#' (vignettes, R Markdown and examples) qualifies known package exports with
#' `::`; private helpers are left unchanged with prominent warnings.
#'
#' Providers are discovered from installed Depends, Imports and Suggests plus
#' loaded package namespaces, regardless of source context. The examined project
#' is read statically and never loaded. Dependency placement is repaired
#' separately with [fix_dependencies()]. No internal namespace operator is added.
#'
#' Top-level functions defined in earlier runnable chunks of the same R Markdown
#' document are treated as document-local, including for later inline R. Chunks
#' explicitly disabled with `eval = FALSE` or `#| eval: false` do not supply
#' bindings. Nested/later definitions and recursively sourced files are not
#' inferred. Conditional execution and dynamic options remain best effort.
#'
#' Unmatched vignette calls produce one informational message per invocation,
#' listing distinct names. Other unresolved literal calls and private API use
#' in public documentation retain classed warnings with source locations.
#' Detailed occurrences remain in diagnostics. Problematic expressions are
#' unchanged; safe edits can still be reviewed. Warnings converted to errors
#' prevent editor updates, while vignette informational messages do not.
#' Computed/member calls and arbitrary unknown bare values are not diagnosed as
#' unresolved function names.
#'
#' Unsaved editor text may differ from the file on disk. Immediately before
#' replacing the buffer, the original document is fetched by ID and its path
#' and contents must still match the starting snapshot. A changed or unavailable
#' document aborts the update. This check also applies in punk mode. The source
#' file on disk is not modified.
#'
#' @concept usethis
#' @md
#'
#' @return nothing - called for side effects
#' @export
#' @examples
#' if (FALSE) {
#'   # From within RStudio with a file open:
#'   fix_unqualified_fns()
#' }
fix_unqualified_fns = function() {
  .fix_unqualified_editor()
}

#' Qualify calls and possible function references in the editor
#'
#' Uses the same discovery, warnings, review and editor-snapshot protection as
#' [fix_unqualified_fns()], and also qualifies unresolved bare symbols matching
#' function exports from `using`. Reference matching follows that package order
#' and does not infer whether a matching symbol is a column or a callback.
#' Local and base bindings remain unqualified. Package exports in public
#' documentation use `::`; private helper use warns and is not rewritten.
#'
#' @param using Installed packages whose exported function names should also be
#'   matched against unresolved references. Use `character()` for calls only.
#' @return Invisible NULL. Called for editor effects.
#' @seealso [fix_unqualified_fns()], [fix_unqualified_fns_bulk()]
#' @concept usethis
#' @md
#' @export
fix_unqualified_fns_eager = function(using = c("stats", "utils")) {
  .fix_unqualified_editor(using = using)
}

.fix_unqualified_editor = function(using = character()) {
  .source_editor_fix(function(context) .qualify_editor_snapshot(context, using = using),
    "No unqualified functions found.")
}

# Build an edit plan from editor text; the on-disk target is never parsed.
.qualify_editor_snapshot = function(context, using = character()) {
  path = if (nzchar(context$path)) .qualification_path(context$path) else NULL
  directory = if (is.null(path)) getwd() else dirname(path)
  root = tryCatch(rprojroot::find_root(rprojroot::is_r_package, path = directory),
    error = function(err) NULL)
  pkg = if (is.null(root)) NULL else devtools::as.package(root)

  if (is.null(path)) path = .qualification_path(".pkgtools-untitled.R")
  blocks = .qualification_blocks(context$contents, path)
  result = .qualification_context(blocks, pkg)
  settings = .qualification_settings(result, pkg, path, using)
  changes = .qualification_changes(result, path, pkg, settings)
  diagnostics = attr(changes, "diagnostics")
  .qualification_warn(diagnostics, pkg)
  review = apply_source_changes(changes, code = context$contents)
  if (nrow(diagnostics)) review$message = if (.qualification_has_warnings(diagnostics, pkg))
    "No automatic namespace edits available; resolve the qualification warnings." else FALSE
  review
}


#' Qualify function calls and selected references across package files
#'
#' Plans namespace edits using Tree-sitter calls and possible function references
#' from `using`. Call providers include installed dependency packages and loaded
#' namespaces in every source context. Bare references remain restricted to
#' `using`. No examined source is evaluated.
#'
#' Local/base bindings remain unqualified. Package functions remain unqualified
#' in runtime R files, tests and unit blocks. In public documentation, only known
#' package exports are qualified with `::`. Private API use and unresolved calls
#' produce diagnostics before confirmation, including when no automatic edits
#' are available. Private API use and non-vignette unresolved calls warn;
#' unmatched vignette calls produce one informational summary. Earlier runnable
#' chunks supply document-local functions, as in [fix_unqualified_fns()].
#' Problematic source expressions remain unchanged.
#' Internal namespace operators are never inserted.
#'
#' All changes are validated before confirmation. After confirmation, a Git
#' revert point is recorded before writing. Changed snapshots abort the operation;
#' a later write failure restores files already written. DESCRIPTION is never
#' modified: use [fix_dependencies()] afterward to repair Imports/Suggests.
#'
#' @concept usethis
#'
#' @param pkg the package
#' @param rDirectories Directories to scan recursively, relative to `pkg` or
#'   absolute. Defaults to `R`, `tests/testthat` and `vignettes`.
#' @param prioritise Package preferences for explicit calls, passed to the
#'   existing provider lookup.
#' @param using Installed packages whose exported function names should also be
#'   matched against unresolved references, in order. Use `character()` for calls
#'   only. This has the same reference semantics as [fix_unqualified_fns_eager()].
#' @md
#'
#' @return A per-file tibble with `path`, `content.old`, planned `content`,
#'   `matches`, and `changed`. Each matches table has `name`, `pkg`, and `value`
#'   occurrence counts. A declined operation returns the plan without writing it;
#'   an empty selection returns an empty typed report. `diagnostics` contains
#'   per-file tables with kind, function name, package, file, block kind and
#'   analysis source positions (zero-based UTF-8 byte columns). Warnings have
#'   class `pkgtools_private_function_warning` or
#'   `pkgtools_unresolved_function_warning`, both inheriting from
#'   `pkgtools_qualification_warning`, and carry their table in `$diagnostics`.
#'   The vignette summary has class `pkgtools_vignette_unmatched_message` and
#'   also carries the detailed table.
#' @export
#' @examples
#' if (FALSE) {
#'   # Fix all unqualified function calls in a package:
#'   fix_unqualified_fns_bulk()
#'
#'   # Restrict to specific directories:
#'   fix_unqualified_fns_bulk(rDirectories = here::here("R"))
#' }
fix_unqualified_fns_bulk = function(
  pkg = ".",
  rDirectories = c("R", "tests/testthat", "vignettes"),
  prioritise = c(
    "dplyr", "rlang", "stringr", "forcats", "ggplot2", "purrr", "tidyr",
    "readr", "stats", "utils"
  ),
  using = c("stats", "utils")
) {
  name = NULL
  pkg = devtools::as.package(pkg)
  # Validate using before returning an empty report, without loading this package.
  source_selected_function_exports(setdiff(using, pkg$package))
  paths = .qualification_files(rDirectories, pkg$path)
  files = tibble::tibble(path = paths, content.old = vector("list", length(paths)),
    content = vector("list", length(paths)), matches = vector("list", length(paths)),
    diagnostics = vector("list", length(paths)),
    changed = rep(FALSE, length(paths)))
  if (!length(paths)) return(files)

  snapshots = lapply(paths, .qualification_snapshot)
  blocks = dplyr::bind_rows(lapply(seq_along(paths), function(i) {
    .qualification_blocks(snapshots[[i]]$lines, paths[[i]])
  }))
  result = .qualification_context(blocks, pkg)
  settings = .qualification_settings(result, pkg, paths, using, prioritise)
  for (i in seq_along(paths)) {
    changes = .qualification_changes(result, paths[[i]], pkg, settings)
    files$diagnostics[[i]] = attr(changes, "diagnostics")
    review = apply_source_changes(changes, code = snapshots[[i]]$lines)
    files$content.old[[i]] = review$old
    files$content[[i]] = review$new
    files$changed[[i]] = !identical(review$new, review$old)
    files$matches[[i]] = if (nrow(changes)) {
      dplyr::count(tibble::tibble(name = changes$name, pkg = changes$package),
        name, pkg, name = "value")
    } else tibble::tibble(name = character(), pkg = character(), value = integer())
  }
  diagnostics = dplyr::bind_rows(.qualification_diagnostic_template(), files$diagnostics)
  .qualification_warn(diagnostics, pkg)
  if (!any(files$changed)) {
    if (!nrow(diagnostics) || .qualification_has_warnings(diagnostics, pkg)) {
      message(if (nrow(diagnostics)) "No automatic namespace edits available; resolve the qualification warnings." else "No unqualified functions found.")
    }
    return(files)
  }

  description_path = file.path(pkg$path, "DESCRIPTION")
  description_snapshot = .qualification_snapshot(description_path)
  message(sum(vapply(files$matches, function(matches) sum(matches$value), 0)),
    " unqualified function calls or references found in ", sum(files$changed), " files.")
  if (!isTRUE(utils::askYesNo("Would you like me to fix these?"))) return(files)
  .qualification_write_bulk(files, snapshots, NULL, description_path, description_snapshot)
  message("Done. Previous versions are in your commit history.")
  files
}


## Utilities ----

# .package_map(getwd())
# .package_map(".")
# .package_map(rstudioapi::getSourceEditorContext()$path)
.package_map = function(
  pkg = ".",
  prioritise = c(
    "dplyr",
    "rlang",
    "stringr",
    "forcats",
    "ggplot2",
    "purrr",
    "tidyr",
    "readr"
  ),
  all = FALSE,
  load = TRUE
) {
  package = function_name = NULL
  pkg = if (is.null(pkg)) NULL else .find_package(pkg)
  if (!is.null(pkg)) {
    # get the dev version
    if (load) suppressWarnings(devtools::load_all(path = pkg$path, quiet = TRUE))
    # the stated imports of the current project
    imports = pkgload::parse_deps(pkg$imports)$name
    cur_package = pkg$package
  } else {
    imports = c()
    cur_package = NULL
  }
  # the currently loaded packages which will include utils, base
  loaded = (.packages())
  packages = unique(c(imports, loaded))
  if (!load) packages = setdiff(packages, cur_package)

  # sort the packages first up being unqualified next being this package, and
  # base, then tidyverse if installed. The tidyverse package order. all of
  # tidyselect seems to be imported into dplyr
  tmp = unique(c(prioritise, .imports("tidyverse")))
  packages = forcats::as_factor(unique(c(
    if (load) cur_package else NULL,
    "base",
    "utils",
    dplyr::intersect(packages, tmp),
    packages
  )))
  nsqualifier = ifelse(
    packages %in% c(cur_package, "base"),
    "",
    sprintf("%s::", packages)
  )
  # exclude the current ones
  # packages = packages[!packages %in% c(cur_package,"base")]

  packageMap = dplyr::tibble(
    package = packages,
    nsqualifier = nsqualifier
  ) %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      function_name = list(
        if (!load && !requireNamespace(as.character(package), quietly = TRUE)) character()
        else getNamespaceExports(as.character(package))
      )
    ) %>%
    tidyr::unnest(function_name)

  # functions from base or this package - these don't need qualification
  packageMap2 = packageMap %>%
    dplyr::group_by(function_name) %>%
    # Previously: tried to prefer generics over non-generics. Now handled
    # by the prioritise parameter, so this was removed.
    dplyr::arrange(package) %>%
    dplyr::filter(dplyr::row_number() == 1) %>%
    dplyr::ungroup()

  if (all) {
    return(packageMap2)
  }

  packageMap2 = packageMap2 %>%
    # restrict functions to be matched by excluding base or current package
    dplyr::filter(!package %in% c(cur_package, "base")) %>%
    # functions like the magrittr pipe need different treatment
    dplyr::filter(stringr::str_starts(function_name, "[a-zA-Z]")) %>%
    dplyr::filter(!is.na(function_name))

  return(packageMap2)
}

# .find_package(getwd())
# .find_package(".")
# .find_package(rstudioapi::getSourceEditorContext()$path)
# .find_package(.find_package("."))
.find_package = function(path) {
  if (inherits(path, "package")) {
    return(path)
  }
  path = fs::path_abs(fs::path_expand(path))
  if (path == fs::path_home()) {
    warning(
      "No desription file found. Are you in a project?",
      call. = FALSE
    )
    return(NULL)
  }
  if (fs::file_exists(fs::path(path, "DESCRIPTION"))) {
    return(devtools::as.package(path))
  }
  .find_package(fs::path_dir(path))
}

# content = rstudioapi::getSourceEditorContext()$content
# path = rstudioapi::getSourceEditorContext()$path
# package_map = .package_map(path)
# tmp = .process_content(content, package_map)
# functionNames <- c("read_csv", "filter", "mutate")
# content <- c("data <- read_csv('file.csv')",
#              "filtered <- filter(data, x > 5)",
#              "result <- dplyr::mutate(data, y = x * 2)",
#              "# result filter (data, y = x * 2)",
#              "result <- dplyr::mutate(data, y = x * 2)")
# package_name <- "dplyr"

.process_content = function(content, package_map) {
  packages = levels(package_map$package)

  matches = dplyr::tibble()
  old_content = content
  for (packge in packages) {
    functions = package_map %>%
      dplyr::filter(package == packge) %>%
      dplyr::pull(function_name)

    nsqualifier = sprintf("%s::", packge)

    if (length(functions) > 0) {
      # functionNames = paste0(lapply(functions, .escape),collapse = "|")
      # # match a function as the start of line or a non alphanumeric, underscore or dot
      # # spaces are allowed between function name and bracket (who knew)
      # # but this creates a lot of false positives.
      # # functionNames = "testfn
      # # stringr::str_detect(c("testfn(sdf)","testfn(sdf)","+testfn(sdf)","+testfn (sdf)"), functionRegex)
      # # stringr::str_detect(c("no_testfn(sdf)","another_testfn(sdf)","old.testfn(sdf)","any # commented out testfn(sdf)"), functionRegex)
      # functionRegex = paste0("(?<![:a-zA-Z0-9\\._\\\\])(",functionNames,")\\(")
      # replacement = paste0(packge,"::\\2(")
      # # c = files$content.old[[1]]
      # content = content %>% stringr::str_replace_all(functionRegex, replacement)
      #
      # # content = content %>%
      # #   lapply(stringr::str_split_1,"#") %>%
      # #   lapply(\(x) x[[1]] = x[[1]] %>% stringr::str_replace_all(functionRegex, replacement) ) %>%
      # #   lapply(paste0,collapse="#")
      #
      # # which function matched we need to know which one was matched
      # tmp = stringr::str_match_all(content,functionRegex) %>% purrr::map(~ .x[,3]) %>%
      #     unlist()
      # if (is.null(tmp)) tmp = character()
      #
      # # count the number of matched in a file
      # tmp = dplyr::tibble(name=tmp) %>% dplyr::group_by(name) %>%
      #   dplyr::summarise(value = dplyr::n()) %>% dplyr::mutate(pkg = packge)

      tmp = .qualify_with_parse_data(
        content,
        functions,
        packge,
        references = FALSE
      )

      content = tmp$modified_content
      matches = matches %>% dplyr::bind_rows(tmp$summary)
    }
  }

  return(list(
    new_content = content,
    changed = !identical(content, old_content),
    matches = matches
  ))
}

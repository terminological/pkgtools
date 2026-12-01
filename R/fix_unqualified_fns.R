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
#' Locally resolved functions are excluded. Package functions remain unqualified
#' in R code; files under the package's `vignettes/` directory qualify them too,
#' using `::` for known exports and `:::` for private helpers. Other package R
#' files are read on demand for scope, without loading the examined package.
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
#' Uses the same review and editor-snapshot protection as [fix_unqualified_fns()],
#' and also qualifies unresolved bare symbols matching function exports from
#' `using`. Reference matching follows that package order and does not infer
#' whether a matching symbol is a column or a callback. Locally resolved and
#' base functions remain unqualified. In vignettes, known current-package calls
#' are qualified with `::` for exported functions and `:::` for private helpers.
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
  apply_source_changes(changes, code = context$contents)
}


#' Fix unqualified namespaced functions.
#'
#' Plans namespace edits using Tree-sitter calls and possible function references
#' from `using`. Local and base bindings are left alone. Current-package functions
#' remain unqualified in package R code; vignette files qualify known exports
#' with `::` and private helpers with `:::`. No examined source is evaluated.
#'
#' All changes are validated before confirmation. After confirmation, a Git
#' revert point is recorded before writing. Changed snapshots abort the operation;
#' a later write failure restores files already written. Missing external package
#' dependencies are added to Imports, preserving existing Depends, Imports and
#' Suggests declarations. The current package is never added as its own dependency.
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
#'   an empty selection returns an empty typed report.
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
    review = apply_source_changes(changes, code = snapshots[[i]]$lines)
    files$content.old[[i]] = review$old
    files$content[[i]] = review$new
    files$changed[[i]] = !identical(review$new, review$old)
    files$matches[[i]] = if (nrow(changes)) {
      dplyr::count(tibble::tibble(name = changes$name, pkg = changes$package),
        name, pkg, name = "value")
    } else tibble::tibble(name = character(), pkg = character(), value = integer())
  }
  if (!any(files$changed)) {
    message("No unqualified functions found.")
    return(files)
  }

  description_path = file.path(pkg$path, "DESCRIPTION")
  description_snapshot = .qualification_snapshot(description_path)
  description = desc::desc(file = description_path)
  declared = description$get_deps()
  needed = unique(unlist(lapply(files$matches, function(matches) matches$pkg), use.names = FALSE))
  needed = setdiff(needed, c("base", pkg$package,
    declared$package[declared$type %in% c("Depends", "Imports", "Suggests")]))
  if (length(needed)) {
    for (package in needed) description$set_dep(package, type = "Imports")
  } else description = NULL

  message(sum(vapply(files$matches, function(matches) sum(matches$value), 0)),
    " unqualified function calls or references found in ", sum(files$changed), " files.")
  if (!isTRUE(utils::askYesNo("Would you like me to fix these?"))) return(files)
  .qualification_write_bulk(files, snapshots, description, description_path, description_snapshot)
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

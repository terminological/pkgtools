# Match the block reader's canonical file identities, including unsaved files
# whose parent directory may itself be a symlink.
.qualification_path <- function(path) {
  path <- fs::path_abs(path)
  if (file.exists(path)) return(normalizePath(path, mustWork = TRUE))
  file.path(normalizePath(dirname(path), mustWork = FALSE), basename(path))
}

# Parse a source snapshot, retaining its logical path for package-scope lookup.
.qualification_blocks <- function(code, path) {
  extension <- if (tolower(tools::file_ext(path)) == "rmd") ".Rmd" else ".R"
  temporary <- withr::local_tempfile(fileext = extension)
  readr::write_lines(code, temporary)
  blocks <- read_r_blocks(temporary)
  blocks$path <- rep(.qualification_path(path), nrow(blocks))
  blocks
}

.qualification_context <- function(blocks, pkg, r_only = FALSE) {
  if (!is.null(pkg)) {
    missing <- setdiff(source_package_r_files(pkg), blocks$path[blocks$kind == "r"])
    if (length(missing)) blocks <- dplyr::bind_rows(blocks, read_r_blocks(missing))
  }
  if (r_only) blocks <- blocks[blocks$kind == "r", ]
  blocks$block_id <- seq_len(nrow(blocks))
  result <- analyze_r_blocks(blocks, function_packages = character())
  if (nrow(result$diagnostics)) {
    problems <- unique(paste0(result$diagnostics$file, ":", result$diagnostics$start_line))
    rlang::abort(paste("Cannot qualify source with parse errors at", paste(problems, collapse = ", ")))
  }
  result
}

.qualification_is_vignette <- function(path, pkg) {
  !is.null(pkg) && startsWith(fs::path_abs(.qualification_path(path)),
    paste0(fs::path_abs(.qualification_path(pkg$path)), "/vignettes/"))
}

# Only inspect literal export directives. Unknown exports are treated as
# private; never grant access by generating an internal namespace operator.
.qualification_current_map <- function(result, pkg) {
  empty <- tibble::tibble(package = character(), nsqualifier = character(), function_name = character(), exported = logical())
  if (is.null(pkg)) return(empty)
  functions <- unique(filter_package_functions(result, pkg)$name)
  exports <- patterns <- character()
  namespace <- file.path(pkg$path, "NAMESPACE")
  if (file.exists(namespace)) {
    for (directive in parse(file = namespace, keep.source = FALSE)) {
      if (!is.call(directive) || !is.symbol(directive[[1L]])) next
      kind <- as.character(directive[[1L]])
      arguments <- as.list(directive)[-1L]
      if (kind == "export") {
        for (argument in arguments) {
          if (is.symbol(argument) || (is.character(argument) && length(argument) == 1L)) {
            exports <- c(exports, as.character(argument))
          }
        }
      } else if (kind == "exportPattern") {
        for (argument in arguments) {
          if (is.character(argument) && length(argument) == 1L) patterns <- c(patterns, argument)
        }
      }
    }
  }
  for (pattern in patterns) exports <- union(exports, functions[grepl(pattern, functions)])
  tibble::tibble(package = rep(pkg$package, length(functions)),
    nsqualifier = ifelse(functions %in% exports, paste0(pkg$package, "::"), NA_character_),
    function_name = functions, exported = functions %in% exports)
}

.qualification_available_map <- function(pkg) {
  declared <- if (is.null(pkg)) character() else unique(unlist(lapply(
    c("depends", "imports", "suggests"), function(field) {
      value <- pkg[[field]]
      if (!length(value) || !nzchar(value)) character() else pkgload::parse_deps(value)$name
    }), use.names = FALSE))
  own <- if (is.null(pkg)) character() else pkg$package
  declared <- setdiff(declared, c("R", "base", own))
  invisible(vapply(declared, requireNamespace, logical(1), quietly = TRUE))
  packages <- setdiff(unique(c(declared, loadedNamespaces())), c("R", own))
  packages <- packages[vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
  exports <- source_selected_function_exports(packages)
  empty <- tibble::tibble(package = character(), nsqualifier = character(), function_name = character())
  dplyr::bind_rows(empty, lapply(names(exports), function(provider) {
    functions <- exports[[provider]]
    tibble::tibble(package = rep(provider, length(functions)),
      nsqualifier = rep(paste0(provider, "::"), length(functions)), function_name = functions)
  }))
}

.qualification_settings <- function(result, pkg, paths, using = character(), prioritise = NULL) {
  own_using <- !is.null(pkg) && pkg$package %in% using
  external_using <- if (is.null(pkg)) using else setdiff(using, pkg$package)
  exports <- source_selected_function_exports(external_using)
  current <- .qualification_current_map(result, pkg)
  if (own_using) {
    exports[[pkg$package]] <- current$function_name[current$exported]
    exports <- exports[unique(using)]
  }
  providers <- if (is.null(prioritise)) .package_map(pkg, load = FALSE) else
    .package_map(pkg, prioritise = prioritise, load = FALSE)
  extra <- dplyr::bind_rows(lapply(names(exports), function(provider) {
    symbols <- exports[[provider]]
    tibble::tibble(package = rep(provider, length(symbols)),
      nsqualifier = rep(paste0(provider, "::"), length(symbols)), function_name = symbols)
  }))
  available <- .qualification_available_map(pkg)
  # Existing preferences retain precedence, but nonfunction exports are not
  # providers for syntactic calls. Availability ignores deployment field types.
  keys <- paste(available$package, available$function_name, sep = "::")
  providers <- providers[paste(providers$package, providers$function_name, sep = "::") %in% keys, ]
  providers <- dplyr::bind_rows(providers, extra, available)
  providers <- providers[!providers$package %in% c("base", if (!is.null(pkg)) pkg$package), ]
  providers <- providers[!duplicated(providers$function_name), ]
  calls <- filter_function_candidates(result)
  list(exports = exports, providers = providers, current = current, available = available,
    document = .qualification_document_bindings(result), calls = calls[calls$role == "call", ])
}

.qualification_changes <- function(result, path, pkg, settings) {
  view <- result
  calls <- settings$calls[settings$calls$file == path, ]
  calls <- calls[!.qualification_document_bound(calls, settings$document), ]
  view$variables <- result$variables[result$variables$file == path, ]
  view$variables <- view$variables[!.qualification_document_bound(view$variables, settings$document), ]
  references <- source_function_references(view, settings$exports)
  references <- references[, names(result$functions)]
  view$functions <- dplyr::bind_rows(calls, references)
  changes <- filter_unqualified_functions(view, pkg = pkg, include_package = TRUE)
  public <- .qualification_public(changes, pkg)
  own_index <- match(changes$name, settings$current$function_name)
  own <- !is.na(own_index)
  exported <- rep(FALSE, nrow(changes))
  exported[own] <- settings$current$exported[own_index[own]]
  indices <- match(changes$name, settings$providers$function_name)
  package <- as.character(settings$providers$package[indices])
  qualifier <- settings$providers$nsqualifier[indices]
  package[own] <- settings$current$package[own_index[own]]
  qualifier[own] <- NA_character_
  safe_own <- own & public & exported
  qualifier[safe_own] <- paste0(package[safe_own], "::")
  # References remain restricted to using; preserve its namespace order.
  for (i in which(changes$role == "reference" & !own)) {
    candidates <- names(settings$exports)[vapply(settings$exports,
      function(exports) changes$name[[i]] %in% exports, logical(1))]
    if (length(candidates)) {
      package[[i]] <- candidates[[1L]]
      qualifier[[i]] <- paste0(candidates[[1L]], "::")
    }
  }
  private <- changes[own & public & !exported, ]
  if (nrow(private)) private$package <- rep(pkg$package, nrow(private))
  unresolved <- changes[!own & changes$role == "call" & is.na(indices), ]
  diagnostics <- .qualification_issues(result, path, pkg, settings, private, unresolved)
  found <- which(!is.na(package) & !is.na(qualifier) & !grepl(":::", qualifier, fixed = TRUE))
  changes <- changes[found, ]
  changes$package <- package[found]
  changes$replace <- paste0(qualifier[found], vapply(changes$node, treesitter::node_text, ""))
  changes <- changes[order(changes$start_byte), ]
  attr(changes, "diagnostics") <- diagnostics
  changes
}

.qualification_files <- function(directories, root) {
  paths <- unlist(lapply(directories, function(directory) {
    directory <- fs::path_expand(directory)
    if (!fs::is_absolute_path(directory)) directory <- file.path(root, directory)
    if (!dir.exists(directory)) return(character())
    files <- list.files(directory, recursive = TRUE, full.names = TRUE,
      pattern = "[.](R|r|Rmd|rmd)$")
    relative <- substring(files, nchar(directory) + 2L)
    files[!grepl("(^|/)(renv|packrat)/", relative)]
  }), use.names = FALSE)
  sort(unique(normalizePath(as.character(paths), mustWork = TRUE)))
}

.qualification_snapshot <- function(path) {
  bytes <- readBin(path, "raw", file.info(path)$size)
  list(bytes = bytes, lines = readr::read_lines(I(rawToChar(bytes)), progress = FALSE))
}

.qualification_check_snapshot <- function(path, snapshot) {
  if (!file.exists(path) || !identical(readBin(path, "raw", file.info(path)$size), snapshot$bytes)) {
    cli::cli_abort("Source changed since these edits were planned: {path}. Run again; no further files were written.")
  }
}

.qualification_write_bulk <- function(files, snapshots, description, description_path, description_snapshot) {
  .source_write_bulk(files, snapshots, description, description_path, description_snapshot,
    "unqualified function replacement")
}

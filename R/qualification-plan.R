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

# Only inspect literal export directives. Conditional or computed directives
# conservatively use :::, which also works for exported namespace bindings.
.qualification_current_map <- function(result, pkg) {
  empty <- tibble::tibble(package = character(), nsqualifier = character(), function_name = character())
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
    nsqualifier = paste0(pkg$package, ifelse(functions %in% exports, "::", ":::")),
    function_name = functions)
}

.qualification_settings <- function(result, pkg, paths, using = character(), prioritise = NULL) {
  # Validate even an empty selection. Inspect the current package statically.
  own_using <- !is.null(pkg) && pkg$package %in% using
  external_using <- if (is.null(pkg)) using else setdiff(using, pkg$package)
  exports <- source_selected_function_exports(external_using)
  current <- if (own_using || any(vapply(paths, .qualification_is_vignette, logical(1), pkg))) {
    .qualification_current_map(result, pkg)
  } else tibble::tibble(package = character(), nsqualifier = character(), function_name = character())
  if (own_using) {
    exports[[pkg$package]] <- current$function_name[current$nsqualifier == paste0(pkg$package, "::")]
    exports <- exports[unique(using)]
  }
  providers <- if (is.null(prioritise)) .package_map(pkg, load = FALSE) else
    .package_map(pkg, prioritise = prioritise, load = FALSE)
  extra <- dplyr::bind_rows(lapply(names(exports), function(provider) {
    symbols <- exports[[provider]]
    tibble::tibble(package = rep(provider, length(symbols)),
      nsqualifier = rep(paste0(provider, "::"), length(symbols)),
      function_name = symbols)
  }))
  providers <- dplyr::bind_rows(providers, extra)
  providers <- providers[!providers$package %in% c("base", if (!is.null(pkg)) pkg$package), ]
  providers <- providers[!duplicated(providers$function_name), ]
  calls <- filter_function_candidates(result)
  list(exports = exports, providers = providers, current = current,
    calls = calls[calls$role == "call", ])
}

.qualification_changes <- function(result, path, pkg, settings) {
  view <- result
  calls <- settings$calls[settings$calls$file == path, ]
  view$variables <- result$variables[result$variables$file == path, ]
  references <- source_function_references(view, settings$exports)
  references <- references[, names(result$functions)]
  view$functions <- dplyr::bind_rows(calls, references)
  vignette <- .qualification_is_vignette(path, pkg)
  changes <- filter_unqualified_functions(view, pkg = pkg, include_package = vignette)
  providers <- if (vignette) dplyr::bind_rows(settings$current, settings$providers) else settings$providers
  indices <- match(changes$name, providers$function_name)
  package <- as.character(providers$package[indices])
  qualifier <- providers$nsqualifier[indices]
  # Reference intent is restricted to using; call-provider preferences do not
  # override the explicitly selected reference providers.
  for (i in which(changes$role == "reference")) {
    own <- if (vignette) match(changes$name[[i]], settings$current$function_name) else NA_integer_
    if (!is.na(own)) {
      package[[i]] <- settings$current$package[[own]]
      qualifier[[i]] <- settings$current$nsqualifier[[own]]
    } else {
      candidates <- names(settings$exports)[vapply(settings$exports,
        function(exports) changes$name[[i]] %in% exports, logical(1))]
      if (length(candidates)) {
        package[[i]] <- candidates[[1L]]
        qualifier[[i]] <- paste0(candidates[[1L]], "::")
      }
    }
  }
  found <- which(!is.na(package) & !is.na(qualifier))
  changes <- changes[found, ]
  changes$package <- package[found]
  changes$replace <- paste0(qualifier[found], vapply(changes$node, treesitter::node_text, ""))
  changes[order(changes$start_byte), ]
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

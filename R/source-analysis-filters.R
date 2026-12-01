#' Filter analyzed package function definitions
#'
#' Returns definition rows for top-level literal function assignments in the
#' package R directory, including private functions. Only definitions present
#' in `result` are returned; nested functions and embedded examples are omitted.
#' Nodes identify the assignment target, as in `result$definitions`.
#'
#' @param result A result from [analyze_r_blocks()].
#' @param pkg A package path or object accepted by [devtools::as.package()].
#' @return A tibble retaining the original definition columns, nodes and order.
#' @md
#' @keywords internal
filter_package_functions <- function(result, pkg = ".") {
  definitions <- result$definitions
  if (!nrow(definitions)) return(definitions)
  paths <- source_package_r_files(pkg)
  keep <- definitions$file %in% paths & definitions$block_kind == "r" &
    definitions$scope == 1L & definitions$kind == "assignment"
  candidates <- which(keep)
  keep[candidates] <- vapply(definitions$node[candidates], source_is_function_assignment, logical(1))
  definitions[keep, ]
}

#' Filter analyzed unqualified functions
#'
#' Selects unqualified calls and function references. Base means functions in
#' the base namespace, excluding other default packages such as stats. Package
#' definitions take precedence over base names. Locally resolved bindings are
#' always excluded, including local functions and callback parameters, regardless
#' of the inclusion flags. Definitions in missing package R files
#' are read on demand when needed; no project code is evaluated.
#'
#' @param result A result from [analyze_r_blocks()].
#' @param pkg A package path or object accepted by [devtools::as.package()], or
#'   `NULL` to omit package context for a non-package analysis.
#' @param include_base Include base functions? Defaults to `FALSE`.
#' @param include_package Include package-defined functions? Defaults to `FALSE`.
#' @return A tibble retaining the original function columns, nodes and order.
#' @md
#' @keywords internal
filter_unqualified_functions <- function(
  result, pkg = ".", include_base = FALSE, include_package = FALSE
) {
  for (flag in list(include_base = include_base, include_package = include_package)) {
    if (!is.logical(flag) || length(flag) != 1L || is.na(flag)) {
      cli::cli_abort("Inclusion flags must each be TRUE or FALSE.")
    }
  }
  functions <- result$functions[result$functions$qualification == "unqualified", ]
  if (!nrow(functions)) return(functions)

  package_names <- character()
  paths <- character()
  if (!is.null(pkg)) {
    paths <- source_package_r_files(pkg)
    if (!include_base || !include_package) {
      package_names <- filter_package_functions(result, pkg)$name
      analyzed <- result$blocks$path[result$blocks$kind == "r"]
      missing <- setdiff(paths, analyzed)
      if (length(missing)) {
        extra <- analyze_r_blocks(read_r_blocks(missing), function_packages = character())
        package_names <- union(package_names, filter_package_functions(extra, pkg)$name)
      }
    }
  }

  keep <- vapply(seq_len(nrow(functions)), function(i) {
    row <- functions[i, ]
    if (source_has_local_binding(row, result$definitions, paths)) return(FALSE)
    if (row$name %in% package_names) return(include_package)
    base_function <- exists(row$name, envir = baseenv(), inherits = FALSE) &&
      is.function(get(row$name, envir = baseenv(), inherits = FALSE))
    include_base || !base_function
  }, logical(1))
  functions[keep, ]
}

source_package_r_files <- function(pkg) {
  root <- devtools::as.package(pkg)$path
  normalizePath(list.files(file.path(root, "R"), pattern = "[.][Rr]$",
    full.names = TRUE), mustWork = TRUE)
}

source_is_function_assignment <- function(node) {
  assignment <- treesitter::node_parent(node)
  if (is.null(assignment) || treesitter::node_type(assignment) != "binary_operator") {
    return(FALSE)
  }
  operator <- source_node_text(source_field(assignment, "operator"))
  value <- source_field(assignment, if (operator %in% c("->", "->>")) "lhs" else "rhs")
  while (!is.null(value) && treesitter::node_type(value) == "parenthesized_expression") {
    value <- treesitter::node_named_children(value)[[1L]]
  }
  !is.null(value) && treesitter::node_type(value) == "function_definition"
}

source_function_ancestors <- function(node) {
  starts <- integer()
  node <- treesitter::node_parent(node)
  while (!is.null(node)) {
    if (treesitter::node_type(node) == "function_definition") {
      starts <- c(starts, treesitter::node_start_byte(node))
    }
    node <- treesitter::node_parent(node)
  }
  starts
}

source_has_local_binding <- function(row, definitions, package_paths) {
  candidates <- definitions[definitions$block_id == row$block_id &
    definitions$name == row$name & definitions$kind != "superassignment", ]
  if (!nrow(candidates)) return(FALSE)
  ancestors <- source_function_ancestors(row$node[[1L]])
  any(vapply(seq_len(nrow(candidates)), function(i) {
    definition <- candidates[i, ]
    if (definition$scope == 1L) {
      return(definition$block_kind != "r" || !definition$file %in% package_paths)
    }
    owner <- source_function_ancestors(definition$node[[1L]])
    length(owner) > 0L && owner[[1L]] %in% ancestors
  }, logical(1)))
}

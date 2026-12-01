#' Extract function definitions and calls
#'
#' Returns named literal function assignments and syntactic calls. Bare values
#' guessed to be function references are excluded. Use `role` to distinguish
#' definitions from calls, and `qualification`, `package`, and `classification`
#' to distinguish explicit namespaces and locally resolved calls.
#'
#' @param result A result from [analyze_r_blocks()].
#' @return A tibble with the original finding columns, locations, and nodes.
#'   Definition nodes identify the assigned name. Repeated occurrences remain.
#' @md
#' @keywords internal
filter_function_candidates <- function(result) {
  definitions <- result$definitions
  keep <- vapply(definitions$node, source_is_function_assignment, logical(1))
  definitions <- definitions[keep, ]
  definitions$function_evidence <- rep("function_definition", nrow(definitions))
  calls <- result$functions[result$functions$role == "call", ]
  out <- dplyr::bind_rows(calls, definitions)
  out[order(out$block_id, out$start_byte), ]
}

#' Extract possible unqualified function references
#'
#' Matches lexically unresolved bare symbols against function exports from only
#' the specified packages. These are possible references, not assertions that
#' the values are functions. Argument position and data-mask heuristics do not
#' determine membership. No target code is evaluated or additional source read.
#'
#' @param result A result from [analyze_r_blocks()].
#' @param packages Installed packages whose function exports should be matched.
#' @return A tibble retaining original locations and nodes, with
#'   `function_evidence = "export_name_match"` and a `candidate_packages` list
#'   column. Each occurrence appears once even when multiple packages match.
#' @md
#' @keywords internal
filter_function_references <- function(result, packages = c("base", "stats", "utils")) {
  source_function_references(result, source_selected_function_exports(packages))
}

# Reuse one validated export catalog across files in a bulk operation.
source_function_references <- function(result, exports) {
  symbols <- source_unresolved_symbols(result)
  matches <- lapply(symbols$name, function(name) {
    names(exports)[vapply(exports, function(values) name %in% values, logical(1))]
  })
  symbols$candidate_packages <- matches
  symbols <- symbols[lengths(matches) > 0L, ]
  symbols$role <- rep("reference", nrow(symbols))
  symbols$qualification <- rep("unqualified", nrow(symbols))
  symbols$classification <- rep("possible_function_reference", nrow(symbols))
  symbols$function_evidence <- rep("export_name_match", nrow(symbols))
  symbols
}

#' Extract remaining undefined function-body globals
#'
#' Returns unresolved bare symbols in function bodies after excluding possible
#' exported-function references from the selected packages. Parameters,
#' assignments and enclosing bindings resolve using the existing static scope
#' model. Quoted/formula syntax, explicit member names, base constants, and
#' defaults outside the function body are excluded. Data masking is irrelevant
#' to selection. This function identifies occurrences; it does not insert NULL
#' assignments or rewrite source.
#'
#' @param result A result from [analyze_r_blocks()].
#' @param packages Installed packages used to exclude possible function
#'   references, as in [filter_function_references()].
#' @return A tibble with original variable finding columns, nodes and locations.
#'   Repeated uses remain; group by block, scope and name to prepare assignments.
#' @md
#' @keywords internal
filter_undefined_globals <- function(result, packages = c("base", "stats", "utils")) {
  symbols <- source_unresolved_symbols(result)
  exports <- source_selected_function_exports(packages)
  names <- unique(unlist(exports, use.names = FALSE))
  keep <- !symbols$name %in% names &
    vapply(symbols$node, source_node_in_function_body, logical(1))
  symbols[keep, ]
}

source_selected_function_exports <- function(packages) {
  if (!is.character(packages) || anyNA(packages) || any(!nzchar(packages))) {
    cli::cli_abort("{.arg packages} must contain package names.")
  }
  packages <- unique(packages)
  stats::setNames(lapply(packages, function(package) {
    if (!requireNamespace(package, quietly = TRUE)) {
      cli::cli_abort("Package {.pkg {package}} is not installed.")
    }
    exports <- getNamespaceExports(package)
    exports[vapply(exports, function(name) {
      is.function(getExportedValue(package, name))
    }, logical(1))]
  }), packages)
}

source_unresolved_symbols <- function(result) {
  symbols <- result$variables
  keep <- !nzchar(symbols$qualification) &
    !symbols$context %in% c("quoted", "formula") &
    vapply(symbols$node, source_node_is_bare_symbol, logical(1))
  symbols <- symbols[keep, ]
  keep <- vapply(seq_len(nrow(symbols)), function(i) {
    row <- symbols[i, ]
    if (source_has_local_binding(row, result$definitions, character())) return(FALSE)
    # Analyzed R files in the same package contribute to one namespace.
    directory <- dirname(row$file)
    if (row$block_kind == "r" && basename(directory) == "R" &&
      file.exists(file.path(dirname(directory), "DESCRIPTION"))) {
      definitions <- result$definitions
      if (any(definitions$name == row$name & definitions$scope == 1L &
        definitions$block_kind == "r" & dirname(definitions$file) == directory &
        definitions$kind != "superassignment")) return(FALSE)
    }
    # Constants such as letters and .Machine are already provided by base.
    !exists(row$name, envir = baseenv(), inherits = FALSE) ||
      is.function(get(row$name, envir = baseenv(), inherits = FALSE))
  }, logical(1))
  symbols[keep, ]
}

source_node_is_bare_symbol <- function(node) {
  if (!treesitter::node_type(node) %in% c("identifier", "dots")) return(FALSE)
  parent <- treesitter::node_parent(node)
  if (!is.null(parent) && treesitter::node_type(parent) == "extract_operator") {
    return(treesitter::node_start_byte(node) !=
      treesitter::node_start_byte(source_field(parent, "rhs")))
  }
  TRUE
}

source_node_in_function_body <- function(node) {
  start <- treesitter::node_start_byte(node)
  end <- treesitter::node_end_byte(node)
  parent <- treesitter::node_parent(node)
  while (!is.null(parent)) {
    if (treesitter::node_type(parent) == "function_definition") {
      body <- source_field(parent, "body")
      return(start >= treesitter::node_start_byte(body) &&
        end <= treesitter::node_end_byte(body))
    }
    parent <- treesitter::node_parent(parent)
  }
  FALSE
}

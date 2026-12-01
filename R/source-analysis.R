#' Analyze R blocks using Tree-sitter nodes
#'
#' Reports function calls and recognizable function values, binding sites,
#' variable uses, source directives, and syntax diagnostics. Trees retain the
#' source text. No analyzed code is evaluated or sourced.
#'
#' Function parameters, assignments, and loop bindings provide a basic lexical
#' model. Binding visibility is approximated across a whole function, without
#' execution order or control-flow analysis. Files and extracted blocks are
#' independent. An unresolved name is a candidate, not proof of a runtime error.
#'
#' Value references respect the nearest lexical binding. A parameter or other
#' binding of unknown type is not a function merely because its name matches
#' a package export. Known namespaced nonfunctions appear in `variables` with
#' classification `namespaced_nonfunction`.
#'
#' Dplyr masking and ggplot aesthetics are reported as candidates. Explicit
#' `.data`, `.env`, and injected expressions are distinguished. A bare masking
#' verb may have a different runtime binding, so its context is marked uncertain.
#' The results do not establish which unqualified variables are data columns.
#' Quoted expressions and formulas are kept out of ordinary globals.
#'
#' @param blocks A tibble produced by [read_r_blocks()].
#' @param function_packages Package exports used to recognize functions passed
#'   as values. Explicit namespaces in the blocks are also consulted when the
#'   package is installed. These are candidate providers, not resolved imports.
#' @param known_functions Additional function names to recognize as values.
#' @return A list of tibbles named `functions`, `definitions`, `variables`,
#'   `sources`, and `diagnostics`, plus the original `blocks`. Finding tables
#'   retain actual Tree-sitter `node` objects and original source ranges.
#'   Byte offsets are zero-based with exclusive ends, and lines are one-based.
#'   Blocks containing syntax errors produce diagnostics only.
#'   `function_evidence` distinguishes `call` syntax, `function_definition`,
#'   `package_export`, `package_internal`, `name_catalog`, and
#'   `unverified_namespace` references. Other findings have empty evidence.
#'   `lexical_binding` describes binding origin, not whether a value is callable.
#' @export
analyze_r_blocks <- function(
  blocks, function_packages = c("base", "stats", "utils"), known_functions = character()
) {
  nodes <- unlist(lapply(blocks$tree, function(tree) {
    source_descendants(treesitter::tree_root_node(tree))
  }), recursive = FALSE)
  namespace_nodes <- Filter(function(node) {
    treesitter::node_type(node) == "namespace_operator"
  }, nodes)
  packages <- unique(c(function_packages, vapply(namespace_nodes, function(node) {
    source_node_text(source_field(node, "lhs"))
  }, "")))
  exports <- unique(c(known_functions, unlist(lapply(packages, function(package) {
    if (!requireNamespace(package, quietly = TRUE)) {
      return(character())
    }
    names <- getNamespaceExports(package)
    names[vapply(names, function(name) {
      is.function(getExportedValue(package, name))
    }, logical(1))]
  }), use.names = FALSE)))
  template <- source_finding_template()
  output <- stats::setNames(
    rep(list(template), 5L),
    c("functions", "definitions", "variables", "sources", "diagnostics")
  )
  for (i in seq_len(nrow(blocks))) {
    result <- analyze_source_tree(blocks[i, ], exports, known_functions)
    for (name in names(output)) output[[name]] <- dplyr::bind_rows(output[[name]], result[[name]])
  }
  output$blocks <- blocks
  output
}

source_finding_template <- function() {
  tibble::tibble(
    block_id = integer(), file = character(), block_kind = character(),
    name = character(), role = character(), kind = character(),
    qualification = character(), package = character(),
    classification = character(), function_evidence = character(),
    context = character(), scope = integer(),
    function_name = character(), start_line = integer(), start_column = integer(),
    end_line = integer(), end_column = integer(), start_byte = integer(),
    end_byte = integer(), node = list(), path = character()
  )
}

source_field <- function(node, field) treesitter::node_child_by_field_name(node, field)
source_node_text <- function(node) {
  if (is.null(node)) "" else treesitter::node_text(node)
}
source_name <- function(node) {
  text <- source_node_text(node)
  if (startsWith(text, "`")) substring(text, 2L, nchar(text) - 1L) else text
}

source_location <- function(node, block) {
  start <- treesitter::node_start_point(node)
  end <- treesitter::node_end_point(node)
  a <- treesitter::point_row(start) + 1L
  b <- treesitter::point_row(end) + 1L
  starts <- block$source_columns[[1L]]
  rows <- block$source_lines[[1L]]
  bytes <- block$line_bytes[[1L]]
  # An end at the following newline is mapped through the preceding line.
  if (b > length(rows)) {
    b <- length(rows)
    end_column <- nchar(utils::tail(strsplit(block$code, "\n", fixed = TRUE)[[1L]], 1L),
      type = "bytes"
    )
  } else {
    end_column <- treesitter::point_column(end)
  }
  list(
    start_line = rows[[a]], start_column = starts[[a]] + treesitter::point_column(start),
    end_line = rows[[b]], end_column = starts[[b]] + end_column,
    start_byte = bytes[[a]] + starts[[a]] + treesitter::point_column(start),
    end_byte = bytes[[b]] + starts[[b]] + end_column
  )
}

analyze_source_tree <- function(block, exports, known_functions = character()) {
  result <- stats::setNames(
    rep(list(list()), 5L),
    c("functions", "definitions", "variables", "sources", "diagnostics")
  )
  parents <- 0L
  scope_names <- "<top-level>"
  definitions <- list(character())
  function_bindings <- list(character())
  other_bindings <- list(character())
  add <- function(table, node, scope, name = source_name(node), role = "",
                  kind = "", qualification = "", package = "", context = "",
                  classification = "", path = NA_character_, function_evidence = "") {
    if (table == "functions" && role == "call") function_evidence <- "call"
    location <- source_location(node, block)
    result[[table]][[length(result[[table]]) + 1L]] <<- tibble::as_tibble(c(
      list(
        block_id = block$block_id, file = block$path, block_kind = block$kind,
        name = name, role = role, kind = kind, qualification = qualification,
        package = package, classification = classification,
        function_evidence = function_evidence, context = context,
        scope = scope, function_name = scope_names[[scope]]
      ),
      location, list(node = list(node), path = path)
    ))
  }
  define <- function(node, scope, kind, function_value = FALSE) {
    if (is.null(node) || !treesitter::node_type(node) %in% c("identifier", "dots")) {
      return()
    }
    name <- source_name(node)
    if (kind != "superassignment") {
      definitions[[scope]] <<- union(definitions[[scope]], name)
      if (function_value) function_bindings[[scope]] <<- union(function_bindings[[scope]], name)
      if (!function_value) other_bindings[[scope]] <<- union(other_bindings[[scope]], name)
    }
    add("definitions", node, scope, kind = kind, role = "definition")
  }
  root <- treesitter::tree_root_node(block$tree[[1L]])
  if (treesitter::node_has_error(root)) {
    bad <- Filter(function(node) {
      treesitter::node_is_error(node) || treesitter::node_is_missing(node)
    }, source_descendants(root))
    if (!length(bad)) bad <- list(root)
    for (node in bad) add("diagnostics", node, 1L, kind = "parse_error")
    return(lapply(result, dplyr::bind_rows))
  }

  walk <- function(node, scope = 1L, context = "", function_name = "") {
    if (is.null(node)) {
      return(invisible(NULL))
    }
    type <- treesitter::node_type(node)
    field <- function(name) source_field(node, name)
    if (type %in% c("comment", "string", "string_content")) {
      return(invisible(NULL))
    }
    if (type == "function_definition") {
      parents <<- c(parents, scope)
      scope_names <<- c(scope_names, if (nzchar(function_name)) function_name else "<anonymous>")
      child_scope <- length(parents)
      definitions[[child_scope]] <<- character()
      function_bindings[[child_scope]] <<- character()
      other_bindings[[child_scope]] <<- character()
      params <- treesitter::node_named_children(field("parameters"))
      for (param in params) {
        if (treesitter::node_type(param) != "parameter") next
        define(source_field(param, "name"), child_scope, "parameter")
        walk(source_field(param, "default"), child_scope)
      }
      walk(field("body"), child_scope)
      return(invisible(NULL))
    }
    if (type == "binary_operator") {
      operator <- source_node_text(field("operator"))
      if (operator %in% c("<-", "=", "<<-", "->", "->>")) {
        target <- if (operator %in% c("->", "->>")) field("rhs") else field("lhs")
        value <- if (operator %in% c("->", "->>")) field("lhs") else field("rhs")
        if (treesitter::node_type(target) == "identifier") {
          define(
            target, scope, if (operator %in% c("<<-", "->>")) "superassignment" else "assignment",
            treesitter::node_type(value) == "function_definition"
          )
        } else {
          walk(target, scope, context)
        }
        walk(value, scope, context, source_name(target))
        return(invisible(NULL))
      }
      if (operator == "~") context <- "formula"
    }
    if (type == "for_statement") {
      define(field("variable"), scope, "loop")
      walk(field("sequence"), scope, context)
      walk(field("body"), scope, context)
      return(invisible(NULL))
    }
    if (type == "call") {
      callee <- field("function")
      callee_type <- treesitter::node_type(callee)
      package <- ""
      qualification <- "unqualified"
      name <- source_name(callee)
      if (callee_type == "namespace_operator") {
        name <- source_name(source_field(callee, "rhs"))
        package <- source_name(source_field(callee, "lhs"))
        qualification <- source_node_text(source_field(callee, "operator"))
      }
      if (callee_type %in% c("identifier", "namespace_operator")) {
        add("functions", callee, scope,
          name = name, role = "call",
          qualification = qualification, package = package, context = context
        )
      } else {
        member <- callee_type == "extract_operator"
        add("functions", callee, scope,
          name = if (member) source_name(source_field(callee, "rhs")) else name,
          role = "call",
          qualification = if (member) "member" else "computed", context = context
        )
        walk(callee, scope, context)
      }
      args <- treesitter::node_named_children(field("arguments"))
      args <- Filter(function(arg) treesitter::node_type(arg) == "argument", args)
      if (name %in% c("source", "sys.source") && package %in% c("", "base")) {
        arg_names <- vapply(args, function(arg) source_node_text(source_field(arg, "name")), "")
        file_arg <- which(arg_names == "file")
        if (!length(file_arg)) file_arg <- which(arg_names == "")
        value <- if (length(file_arg)) {
          source_field(args[[file_arg[[1L]]]], "value")
        } else {
          NULL
        }
        path <- NA_character_
        if (!is.null(value) && treesitter::node_type(value) == "string") {
          # Decode a literal only. Never evaluate an expression or a directive.
          path <- tryCatch(as.character(parse(text = source_node_text(value))[[1L]]),
            error = function(err) NA_character_
          )
        }
        add("sources", node, scope,
          name = name, path = path,
          kind = if (is.na(path)) "dynamic" else "literal"
        )
      }
      if (name %in% c("quote", "expression", "substitute", "alist") &&
        package %in% c("", "base")) {
        context <- "quoted"
      }
      mask <- name %in% c(
        "filter", "mutate", "transmute", "summarise", "summarize",
        "group_by", "arrange", "distinct", "count", "tally",
        "select", "rename", "across", "if_any", "if_all"
      ) &&
        package %in% c("", "dplyr")
      aesthetics <- name %in% c("aes", "aes_string") && package %in% c("", "ggplot2")
      parent <- treesitter::node_parent(node)
      piped <- !is.null(parent) && treesitter::node_type(parent) == "binary_operator" &&
        source_node_text(source_field(parent, "operator")) %in% c("|>", "%>%") &&
        treesitter::node_start_byte(source_field(parent, "rhs")) == treesitter::node_start_byte(node)
      character_only <- any(vapply(args, function(option) {
        source_node_text(source_field(option, "name")) == "character.only" &&
          source_node_text(source_field(option, "value")) == "TRUE"
      }, logical(1)))
      for (i in seq_along(args)) {
        arg <- args[[i]]
        arg_name <- source_node_text(source_field(arg, "name"))
        if (name %in% c("library", "require") && package %in% c("", "base") &&
          i == 1L && !character_only &&
          treesitter::node_type(source_field(arg, "value")) == "identifier") {
          next
        }
        data_arg <- i == 1L && !piped
        arg_context <- context
        if (mask && !data_arg && !arg_name %in% c(".by", ".groups", ".keep", ".before", ".after")) {
          arg_context <- if (nzchar(package)) "data_mask" else "possible_data_mask"
        }
        if (mask && arg_name == ".data") arg_context <- context
        if (aesthetics) arg_context <- "aesthetics"
        walk(source_field(arg, "value"), scope, arg_context)
      }
      return(invisible(NULL))
    }
    if (type == "namespace_operator") {
      name <- source_name(field("rhs"))
      package <- source_name(field("lhs"))
      qualification <- source_node_text(field("operator"))
      callable <- tryCatch({
        if (!requireNamespace(package, quietly = TRUE)) NA else {
          value <- if (qualification == "::") getExportedValue(package, name) else
            get(name, envir = asNamespace(package), inherits = FALSE)
          is.function(value)
        }
      }, error = function(error) NA)
      add(if (isFALSE(callable)) "variables" else "functions", node, scope,
        name = name, role = "reference", qualification = qualification,
        package = package, context = context,
        classification = if (isFALSE(callable)) "namespaced_nonfunction" else "",
        function_evidence = if (is.na(callable)) "unverified_namespace" else
          if (isFALSE(callable)) "" else
            if (qualification == "::") "package_export" else "package_internal"
      )
      return(invisible(NULL))
    }
    if (type %in% c("extract_operator", "subset2")) {
      object <- if (type == "extract_operator") field("lhs") else field("function")
      pronoun <- source_name(object)
      if (pronoun %in% c(".data", ".env")) {
        member <- if (type == "extract_operator") {
          field("rhs")
        } else {
          args <- treesitter::node_named_children(field("arguments"))
          if (length(args)) source_field(args[[1L]], "value") else NULL
        }
        if (!is.null(member)) {
          if (type == "subset2" && treesitter::node_type(member) != "string") {
            walk(member, scope, "explicit_environment")
            return(invisible(NULL))
          }
          name <- source_name(member)
          if (treesitter::node_type(member) == "string") {
            name <- as.character(parse(text = source_node_text(member))[[1L]])
          }
          add("variables", member, scope,
            name = name, role = "reference",
            context = if (pronoun == ".data") "explicit_data" else "explicit_environment"
          )
        }
      } else {
        walk(object, scope, context)
        if (type == "subset2") walk(field("arguments"), scope, context)
      }
      return(invisible(NULL))
    }
    if (type == "braced_expression" && startsWith(trimws(source_node_text(node)), "{{")) {
      context <- "injected"
    }
    if (type == "unary_operator") {
      if (source_node_text(field("operator")) == "~") context <- "formula"
      if (startsWith(source_node_text(node), "!!")) context <- "injected"
    }
    if (type == "identifier" || type == "dots") {
      add("variables", node, scope, context = context, role = "reference")
      return(invisible(NULL))
    }
    if (type %in% c("argument", "parameter")) {
      walk(field(if (type == "argument") "value" else "default"), scope, context)
      return(invisible(NULL))
    }
    for (child in treesitter::node_named_children(node)) walk(child, scope, context)
    invisible(NULL)
  }
  walk(root)

  binding <- function(name, scope, functions = FALSE) {
    repeat {
      if (name %in% definitions[[scope]]) {
        return(!functions || (name %in% function_bindings[[scope]] &&
          !name %in% other_bindings[[scope]]))
      }
      scope <- parents[[scope]]
      if (scope == 0L) {
        return(FALSE)
      }
    }
  }
  result <- lapply(result, dplyr::bind_rows)
  variables <- result$variables
  if (nrow(variables)) {
    for (i in seq_len(nrow(variables))) {
      # Qualified values have already been checked in their own namespace.
      if (nzchar(variables$qualification[[i]])) next
      name <- variables$name[[i]]
      scope <- variables$scope[[i]]
      context <- variables$context[[i]]
      bound <- binding(name, scope)
      parent <- treesitter::node_parent(variables$node[[i]])
      value_position <- !is.null(parent) &&
        treesitter::node_type(parent) %in% c("argument", "parameter")
      local_function <- binding(name, scope, functions = TRUE)
      known <- local_function || (!bound && name %in% exports && value_position)
      classification <- if (context == "explicit_data") {
        "explicit_data"
      } else if (context == "explicit_environment") {
        if (bound || exists(name, baseenv(), inherits = FALSE)) "environment_bound" else "environment_unresolved"
      } else if (context %in% c("data_mask", "possible_data_mask", "aesthetics")) {
        if (known) "function_reference" else "data_mask_candidate"
      } else if (context %in% c("quoted", "formula", "injected")) context else if (bound) "bound" else if (known) "function_reference" else if (exists(name, baseenv(), inherits = FALSE)) "base_binding" else "unresolved"
      variables$classification[[i]] <- classification
      if (known && !context %in% c("quoted", "formula", "injected", "explicit_data", "explicit_environment")) {
        reference <- variables[i, ]
        reference$role <- "reference"
        reference$qualification <- "unqualified"
        reference$function_evidence <- if (local_function) "function_definition" else
          if (name %in% known_functions) "name_catalog" else "package_export"
        result$functions <- dplyr::bind_rows(result$functions, reference)
      }
    }
  }
  result$variables <- variables
  if (nrow(result$functions)) {
    result$functions$classification <- vapply(seq_len(nrow(result$functions)), function(i) {
      row <- result$functions[i, ]
      if (row$qualification %in% c("member", "computed")) {
        return("dynamic_function")
      }
      if (nzchar(row$package)) {
        return("namespaced")
      }
      if (binding(row$name, row$scope)) {
        return("lexical_binding")
      }
      if (row$name %in% exports) "known_function" else "unresolved_function"
    }, "")
  }
  lapply(result, function(table) {
    if (nrow(table)) table[order(table$start_byte), ] else table
  })
}

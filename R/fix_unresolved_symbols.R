#' Declare unresolved symbols locally in the active editor
#'
#' Uses Tree-sitter to identify unresolved function-body symbols and adds a
#' wrapped `a = b = NULL` declaration after leading comments in their outermost
#' parent function. Captured parameters and enclosing assignments remain bound.
#' Expression bodies are wrapped in braces without changing return semantics.
#' A leading uncommented NULL chain is extended when possible.
#'
#' Names are not excluded because they match exported functions: columns such
#' as `offset`, `mean` and `head` remain candidates. Bare callback values such
#' as `rnorm` are also eligible unless bound in the analyzed scope or explicitly
#' qualified. Actual function calls are not variable candidates. Uses
#' [filter_undefined_globals()] with `packages = character()`.
#' R Markdown, vignette files, globals.R,
#' roxygen examples/unit text and top-level expressions are left alone. No globalVariables
#' registration or .data rewriting is performed. Names are static candidates;
#' the normal merge review and editor snapshot checks apply.
#'
#' @param width Maximum display width for declaration lines. A single name too
#'   long to fit is kept intact. Defaults to the R display-width option.
#' @return Invisible NULL, called for editor effects.
#' @seealso [fix_unresolved_symbols_bulk()], [fix_unqualified_fns()]
#' @concept usethis
#' @md
#' @export
fix_unresolved_symbols = function(width = .get_width()) {
  .unresolved_width(width)
  .source_editor_fix(
    function(context) .unresolved_editor_snapshot(context, width),
    "No unresolved symbols found."
  )
}

.get_width = function() {
  fallback = min(c(80, getOption("width", 80L)))
  getOption(
    "pkgtools.width",
    tryCatch(
      rstudioapi::readRStudioPreference(
        "margin_column",
        fallback
      ),
      error = function(e) fallback
    )
  )
}

#' Declare unresolved symbols locally across package R files
#'
#' Plans the same function-local declarations as [fix_unresolved_symbols()] over
#' source directories. Vignettes and R Markdown are always excluded, even when
#' selected explicitly. Plans are validated before confirmation and a Git safety
#' point is recorded before writing. Stale files abort the update; failed writes
#' restore earlier writes. DESCRIPTION and global registries are not modified.
#'
#' @param pkg A package path or object accepted by [devtools::as.package()].
#' @param rDirectories Directories relative to `pkg` or absolute, scanned
#'   recursively. Defaults to `R` and `tests/testthat`.
#' @inheritParams fix_unresolved_symbols
#' @return A per-file tibble with `path`, `content.old`, planned `content`,
#'   `matches` and `changed`. Matches identify each newly declared name and its
#'   outermost function name and starting line. Declined plans are returned
#'   without writing them.
#' @concept usethis
#' @md
#' @export
fix_unresolved_symbols_bulk = function(
  pkg = ".",
  rDirectories = c("R", "tests/testthat"),
  width = .get_width()
) {
  .unresolved_width(width)
  pkg = devtools::as.package(pkg)
  paths = .qualification_files(rDirectories, pkg$path)
  paths = paths[vapply(paths, .unresolved_eligible, logical(1), pkg)]
  files = tibble::tibble(
    path = paths,
    content.old = vector("list", length(paths)),
    content = vector("list", length(paths)),
    matches = vector("list", length(paths)),
    changed = rep(FALSE, length(paths))
  )
  if (!length(paths)) {
    return(files)
  }
  snapshots = lapply(paths, .qualification_snapshot)
  blocks = dplyr::bind_rows(lapply(seq_along(paths), function(i) {
    .qualification_blocks(snapshots[[i]]$lines, paths[[i]])
  }))
  result = .qualification_context(blocks, pkg, r_only = TRUE)
  for (i in seq_along(paths)) {
    plan = .unresolved_changes(result, paths[[i]], width)
    review = apply_source_changes(plan$changes, code = snapshots[[i]]$lines)
    files$content.old[[i]] = review$old
    files$content[[i]] = review$new
    files$matches[[i]] = plan$matches
    files$changed[[i]] = !identical(review$new, review$old)
  }
  if (!any(files$changed)) {
    message("No unresolved symbols found.")
    return(files)
  }
  description_path = file.path(pkg$path, "DESCRIPTION")
  description_snapshot = .qualification_snapshot(description_path)
  message(
    sum(vapply(files$matches, nrow, integer(1))),
    " unresolved names to declare in ",
    sum(files$changed),
    " files."
  )
  if (!isTRUE(utils::askYesNo("Would you like me to add these function-local declarations?"))) {
    return(files)
  }
  .source_write_bulk(
    files,
    snapshots,
    NULL,
    description_path,
    description_snapshot,
    "unresolved symbol declarations"
  )
  files
}

.unresolved_width = function(width) {
  if (!is.numeric(width) || length(width) != 1L || is.na(width) ||
    !is.finite(width) || width < 1 || width != floor(width)) {
    cli::cli_abort("{.arg width} must be a positive whole number.")
  }
  invisible(width)
}

.unresolved_eligible = function(path, pkg) {
  vignette = .qualification_is_vignette(path, pkg) ||
    (is.null(pkg) && grepl("(^|/)vignettes/", fs::path_abs(path)))
  grepl("[.][Rr]$", path) && tolower(basename(path)) != "globals.r" &&
    !vignette
}

.unresolved_editor_snapshot = function(context, width) {
  path = if (nzchar(context$path)) {
    .qualification_path(context$path)
  } else {
    .qualification_path(".pkgtools-untitled.R")
  }
  root = tryCatch(
    rprojroot::find_root(rprojroot::is_r_package, path = dirname(path)),
    error = function(err) NULL
  )
  pkg = if (is.null(root)) NULL else devtools::as.package(root)
  if (!.unresolved_eligible(path, pkg)) {
    review = apply_source_changes(data.frame(), code = context$contents)
    review$message = "Skipping vignette, R Markdown or globals.R source."
    return(review)
  }
  result = .qualification_context(
    .qualification_blocks(context$contents, path),
    pkg,
    r_only = TRUE
  )
  plan = .unresolved_changes(result, path, width)
  apply_source_changes(plan$changes, code = context$contents)
}

.unresolved_outer_function = function(node) {
  outer = NULL
  parent = treesitter::node_parent(node)
  while (!is.null(parent)) {
    if (treesitter::node_type(parent) == "function_definition") outer = parent
    parent = treesitter::node_parent(parent)
  }
  outer
}

.unresolved_symbol_name = function(node) {
  # Parse a symbol literal, never evaluate source. Decode backtick escapes.
  as.character(parse(text = treesitter::node_text(node), keep.source = FALSE)[[1L]])
}

.unresolved_function_name = function(node) {
  parent = treesitter::node_parent(node)
  while (!is.null(parent) && treesitter::node_type(parent) == "parenthesized_expression") {
    parent = treesitter::node_parent(parent)
  }
  if (!is.null(parent) && treesitter::node_type(parent) == "binary_operator") {
    operator = source_node_text(source_field(parent, "operator"))
    if (operator %in% c("<-", "=", "<<-", "->", "->>")) {
      target = source_field(parent, if (operator %in% c("->", "->>")) "rhs" else "lhs")
      if (treesitter::node_type(target) == "identifier") {
        return(.unresolved_symbol_name(target))
      }
    }
  }
  "<anonymous>"
}

.unresolved_changes = function(result, path, width) {
  view = result
  view$variables = result$variables[result$variables$file == path & result$variables$block_kind == "r", ]
  globals = filter_undefined_globals(view, packages = character())
  matches = tibble::tibble(
    name = character(),
    function_name = character(),
    start_line = integer()
  )
  if (!nrow(globals)) {
    return(list(changes = data.frame(), matches = matches))
  }
  roots = lapply(globals$node, .unresolved_outer_function)
  keys = paste(
    globals$block_id,
    vapply(roots, treesitter::node_start_byte, 0),
    sep = ":"
  )
  changes = list()
  for (key in unique(keys)) {
    indices = which(keys == key)
    first = indices[[1L]]
    node = roots[[first]]
    body = source_field(node, "body")
    block = result$blocks[result$blocks$block_id == globals$block_id[[first]], ]
    names = sort(
      unique(vapply(globals$node[indices], .unresolved_symbol_name, "")),
      method = "radix"
    )
    label = .unresolved_function_name(node)
    location = source_location(body, block)
    replacement = .unresolved_body(body, names, block, width)
    changes[[length(changes) + 1L]] = tibble::as_tibble(c(
      location,
      list(node = list(body), replace = replacement)
    ))
    matches = dplyr::bind_rows(matches, tibble::tibble(
      name = names,
      function_name = label,
      start_line = source_location(node, block)$start_line
    ))
  }
  list(changes = dplyr::bind_rows(changes), matches = matches)
}

.unresolved_declaration = function(names, indent, width) {
  names = sort(unique(names), method = "radix")
  quoted = vapply(names, function(name) deparse(as.name(name), backtick = TRUE), "")
  tokens = c(paste0(quoted, " ="), "NULL")
  lines = character()
  current = indent
  for (token in tokens) {
    proposed = paste0(current, if (identical(current, indent)) "" else " ", token)
    if (!identical(current, indent) && nchar(proposed, type = "width") > width) {
      lines = c(lines, current)
      current = paste0(indent, "  ", token)
    } else {
      current = proposed
    }
  }
  c(lines, current)
}

.unresolved_null_chain = function(node) {
  if (any(vapply(source_descendants(node), treesitter::node_type, "") == "comment")) {
    return(NULL)
  }
  if (source_node_text(node) == "NULL") {
    return(character())
  }
  if (treesitter::node_type(node) == "parenthesized_expression") {
    return(.unresolved_null_chain(treesitter::node_named_children(node)[[1L]]))
  }
  if (treesitter::node_type(node) != "binary_operator" ||
    !source_node_text(source_field(node, "operator")) %in% c("=", "<-")) {
    return(NULL)
  }
  target = source_field(node, "lhs")
  if (treesitter::node_type(target) != "identifier") {
    return(NULL)
  }
  remaining = .unresolved_null_chain(source_field(node, "rhs"))
  if (is.null(remaining)) NULL else c(.unresolved_symbol_name(target), remaining)
}

.unresolved_body = function(body, names, block, width) {
  text = treesitter::node_text(body)
  raw = charToRaw(text)
  body_start = treesitter::node_start_byte(body)
  body_row = treesitter::point_row(treesitter::node_start_point(body))
  source_lines = source_change_lines(block$code[[1L]])
  leading = function(line) regmatches(line, regexpr("^[ \t]*", line))
  outer_indent = leading(source_lines[[body_row + 1L]])
  indent = paste0(outer_indent, "  ")
  if (treesitter::node_type(body) != "braced_expression") {
    # Indent only the existing expression. Keep the wrapped declaration's
    # explicit continuation breaks and widths independent of styler.
    styled = as.character(styler::style_text(
      c("{", source_change_lines(text), "}"),
      scope = "indention",
      base_indention = nchar(outer_indent, type = "width"),
      include_roxygen_examples = FALSE
    ))
    styled[[1L]] = sub("^[ \t]*", "", styled[[1L]])
    return(paste(append(
      styled,
      .unresolved_declaration(names, indent, width),
      after = 1L
    ), collapse = "\n"))
  }
  children = Filter(
    function(node) treesitter::node_type(node) != "comment",
    treesitter::node_named_children(body)
  )
  if (!length(children)) {
    declarations = .unresolved_declaration(names, indent, width)
    if (!grepl("\n", text, fixed = TRUE)) {
      return(paste(
        c("{", declarations, paste0(outer_indent, "}")),
        collapse = "\n"
      ))
    }
    closing_row = treesitter::point_row(treesitter::node_end_point(body))
    starts = c(0, cumsum(nchar(source_lines, type = "bytes") + 1L))
    insert = starts[[closing_row + 1L]] - body_start
    return(paste0(
      rawToChar(source_change_slice(raw, 0L, insert)),
      paste(declarations, collapse = "\n"),
      "\n",
      rawToChar(source_change_slice(raw, insert, length(raw)))
    ))
  }
  first = children[[1L]]
  first_row = treesitter::point_row(treesitter::node_start_point(first))
  if (first_row > body_row) indent = leading(source_lines[[first_row + 1L]])
  existing = .unresolved_null_chain(first)
  declarations = .unresolved_declaration(c(existing, names), indent, width)
  if (!grepl("\n", text, fixed = TRUE)) {
    start = if (length(existing)) treesitter::node_end_byte(first) - body_start else 1L
    inside = rawToChar(source_change_slice(raw, start, length(raw) - 1L))
    inside = sub("^[ \t;]*", "", sub("[ \t]*$", "", inside))
    return(paste(c(
      "{",
      declarations,
      if (nzchar(inside)) paste0(indent, inside),
      paste0(outer_indent, "}")
    ), collapse = "\n"))
  }
  if (length(existing)) {
    start = treesitter::node_start_byte(first) - body_start
    end = treesitter::node_end_byte(first) - body_start
    suffix = rawToChar(source_change_slice(raw, end, length(raw)))
    suffix = sub("^[ \t]*;[ \t]*", paste0("\n", indent), suffix)
    if (first_row == body_row) {
      return(paste0("{\n", paste(declarations, collapse = "\n"), suffix))
    }
    declarations[[1L]] = substring(declarations[[1L]], nchar(indent) + 1L)
    return(paste0(
      rawToChar(source_change_slice(raw, 0L, start)),
      paste(declarations, collapse = "\n"),
      suffix
    ))
  }
  if (first_row == body_row) {
    return(paste0(
      "{\n",
      paste(declarations, collapse = "\n"),
      "\n",
      indent,
      sub(
        "^[ \t]*",
        "",
        rawToChar(source_change_slice(raw, 1L, length(raw)))
      )
    ))
  }
  starts = c(0, cumsum(nchar(source_lines, type = "bytes") + 1L))
  insert = starts[[first_row + 1L]] - body_start
  paste0(
    rawToChar(source_change_slice(raw, 0L, insert)),
    paste(declarations, collapse = "\n"),
    "\n",
    rawToChar(source_change_slice(raw, insert, length(raw)))
  )
}

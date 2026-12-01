#' Apply an analyzed changeset to source lines for review
#'
#' Validates all anchors before applying any edits and returns line vectors for
#' [merge_code()]. No files are written. Source is freshly parsed using the R,
#' roxygen and R Markdown extraction infrastructure, without evaluating code.
#'
#' Lines are one-based, columns are zero-based UTF-8 bytes, and ends are
#' exclusive, as in [analyze_r_blocks()]. Original absolute byte positions may
#' include CRLF separators; editing offsets are recomputed from line/column
#' positions after normalizing newlines. Both selected text and parsed node
#' type/range must match. Overlapping changes are rejected.
#'
#' Edits are assembled from last to first using the original positions.
#' `replace = ""` deletes the anchor. To insert beside an anchor, include its
#' text in the replacement. An empty anchor is allowed only for entirely empty
#' input with one changeset row and all six position columns zero; `node` may
#' then be NULL or an empty Tree-sitter node. Replacement syntax is not required
#' to parse: the result is intended for review before writing.
#'
#' @param changeset A data frame with `start_line`, `start_column`, `end_line`,
#'   `end_column`, `start_byte`, `end_byte`, and a `node` list column from analysis,
#'   plus scalar character `replace` values, which may contain newlines.
#' @param code A character vector of source lines, possibly containing embedded
#'   newlines. A single existing file path is also accepted. Supply either
#'   `code` or `file`.
#' @param file An existing source file, read using [readr::read_lines()].
#' @return A list with `new` and `old` character vectors of normalized lines.
#'   Blank lines are retained; entirely empty text is `character()`. A file's
#'   final line terminator follows `read_lines()` semantics. No-op sets return
#'   identical vectors. Multiline extracted nodes that omit original document
#'   wrappers cannot anchor a different original-file slice.
#' @md
#' @keywords internal
apply_source_changes <- function(changeset, code = NULL, file = NULL) {
  if (is.null(code) == is.null(file)) {
    cli::cli_abort("Supply one of {.arg code} or {.arg file}, not both.")
  }
  if (is.null(file) && is.character(code) && length(code) == 1L &&
    !is.na(code) && file.exists(code)) {
    file <- code
    code <- NULL
  }
  if (!is.null(file)) {
    if (!is.character(file) || length(file) != 1L || is.na(file) ||
      !file.exists(file) || dir.exists(file)) {
      cli::cli_abort("{.arg file} must name an existing source file.")
    }
    code <- readr::read_lines(file, progress = FALSE)
  }
  if (!is.character(code) || anyNA(code) || any(!validUTF8(enc2utf8(code)))) {
    cli::cli_abort("{.arg code} must contain valid character source lines without NA.")
  }
  text <- gsub("\r\n", "\n", paste(enc2utf8(code), collapse = "\n"), fixed = TRUE)
  old <- source_change_lines(text)
  if (!is.data.frame(changeset)) cli::cli_abort("{.arg changeset} must be a data frame.")
  if (!nrow(changeset)) return(list(new = old, old = old))

  positions <- c("start_line", "start_column", "end_line", "end_column", "start_byte", "end_byte")
  missing <- setdiff(c(positions, "node", "replace"), names(changeset))
  if (length(missing)) cli::cli_abort("Changeset is missing required columns: {missing}.")
  for (name in positions) {
    values <- changeset[[name]]
    if (!is.numeric(values) || anyNA(values) || any(!is.finite(values)) ||
      any(values < 0) || any(values != floor(values))) {
      cli::cli_abort("Changeset {.field {name}} positions must be nonnegative whole integers.")
    }
  }
  replacements <- lapply(changeset$replace, function(value) {
    if (!is.character(value) || length(value) != 1L || is.na(value) ||
      !validUTF8(enc2utf8(value))) {
      cli::cli_abort("Each {.field replace} value must be one character string without NA.")
    }
    charToRaw(gsub("\r\n", "\n", enc2utf8(value), fixed = TRUE))
  })
  if (!is.list(changeset$node)) cli::cli_abort("Changeset {.field node} must be a list column.")

  if (!nzchar(text)) {
    if (nrow(changeset) != 1L) cli::cli_abort("Empty input permits only one insertion row.")
    if (any(unlist(changeset[positions], use.names = FALSE) != 0)) {
      cli::cli_abort("Empty input requires all position columns to be zero.")
    }
    node <- changeset$node[[1L]]
    if (!is.null(node) && (!treesitter::is_node(node) || nzchar(treesitter::node_text(node)))) {
      cli::cli_abort("Empty input requires NULL or an empty node anchor.")
    }
    return(list(new = source_change_lines(rawToChar(replacements[[1L]])), old = old))
  }

  raw <- charToRaw(text)
  line_lengths <- nchar(old, type = "bytes")
  line_starts <- c(0, cumsum(line_lengths + 1))
  starts <- ends <- numeric(nrow(changeset))
  types <- expected <- character(nrow(changeset))
  for (i in seq_len(nrow(changeset))) {
    change <- changeset[i, , drop = FALSE]
    a <- change$start_line
    b <- change$end_line
    if (a == 0L || b == 0L) {
      cli::cli_abort("Row {i}: zero line positions are allowed only for empty input.")
    }
    if (a < 1L || b < a || b > length(old)) {
      cli::cli_abort("Row {i}: line range is outside the source.")
    }
    if (change$start_column > line_lengths[[a]] || change$end_column > line_lengths[[b]]) {
      cli::cli_abort("Row {i}: column is outside its source line.")
    }
    starts[[i]] <- line_starts[[a]] + change$start_column
    ends[[i]] <- line_starts[[b]] + change$end_column
    if (ends[[i]] <= starts[[i]] || change$end_byte <= change$start_byte) {
      cli::cli_abort("Row {i}: empty or zero-width anchors require entirely empty input.")
    }
    # Each removed CR can shift an absolute byte offset by one per prior line.
    shift_start <- change$start_byte - starts[[i]]
    shift_end <- change$end_byte - ends[[i]]
    if (shift_start < 0 || shift_start > a - 1L || shift_end < shift_start ||
      shift_end > b - 1L || shift_end - shift_start > b - a) {
      cli::cli_abort("Row {i}: byte positions do not match the line/column range, allowing for CRLF.")
    }
    if (!source_change_boundary(raw, starts[[i]]) || !source_change_boundary(raw, ends[[i]])) {
      cli::cli_abort("Row {i}: column splits a UTF-8 character boundary.")
    }
    node <- change$node[[1L]]
    if (!treesitter::is_node(node)) cli::cli_abort("Row {i}: node must be a Tree-sitter node.")
    expected[[i]] <- treesitter::node_text(node)
    types[[i]] <- treesitter::node_type(node)
    if (!nzchar(expected[[i]]) ||
      !identical(rawToChar(source_change_slice(raw, starts[[i]], ends[[i]])), expected[[i]])) {
      cli::cli_abort("Row {i}: source text at the specified positions does not match the changeset node.")
    }
  }
  ascending <- order(starts)
  if (length(ascending) > 1L &&
    any(starts[ascending[-1L]] < ends[utils::head(ascending, -1L)])) {
    cli::cli_abort("Overlapping changes cannot be applied together.")
  }
  parsed <- source_change_parsed_nodes(old, unique(types))
  keys <- source_change_keys(changeset, types)
  for (i in seq_along(keys)) {
    if (!exists(keys[[i]], envir = parsed, inherits = FALSE) ||
      !identical(get(keys[[i]], envir = parsed, inherits = FALSE), expected[[i]])) {
      cli::cli_abort("Row {i}: no matching parsed node at the specified source range and type.")
    }
  }

  # Build segments last-to-first, then join once; offsets always refer to old.
  segments <- vector("list", 2L * nrow(changeset) + 1L)
  cursor <- length(raw)
  descending <- rev(ascending)
  for (j in seq_along(descending)) {
    i <- descending[[j]]
    segments[[2L * j - 1L]] <- source_change_slice(raw, ends[[i]], cursor)
    segments[[2L * j]] <- replacements[[i]]
    cursor <- starts[[i]]
  }
  segments[[length(segments)]] <- source_change_slice(raw, 0L, cursor)
  updated <- rawToChar(unlist(rev(segments), use.names = FALSE))
  list(new = source_change_lines(updated), old = old)
}

source_change_lines <- function(text) {
  if (!nzchar(text)) character() else strsplit(paste0(text, "\n"), "\n", fixed = TRUE)[[1L]]
}

source_change_slice <- function(raw, start, end) {
  if (start == end) raw() else raw[seq.int(start + 1, end)]
}

source_change_boundary <- function(raw, offset) {
  offset == 0 || offset == length(raw) || bitwAnd(as.integer(raw[[offset + 1]]), 192L) != 128L
}

source_change_keys <- function(positions, types) {
  paste(positions$start_line, positions$start_column, positions$end_line,
    positions$end_column, types, sep = ":")
}

source_change_parsed_nodes <- function(lines, types) {
  parser <- treesitter::parser(treesitter.r::language())
  parsed <- new.env(parent = emptyenv())
  starts <- c(0, cumsum(nchar(lines, type = "bytes") + 1))
  add <- function(code, kind, label, rows, columns) {
    if (!length(rows) || !nzchar(code)) return(invisible(NULL))
    tree <- treesitter::parser_parse(parser, code)
    block <- list(code = code, source_lines = list(rows), source_columns = list(columns),
      line_bytes = list(starts[rows]))
    for (node in source_descendants(treesitter::tree_root_node(tree))) {
      type <- treesitter::node_type(node)
      if (!type %in% types) next
      position <- source_location(node, block)
      assign(source_change_keys(position, type), treesitter::node_text(node), envir = parsed)
    }
    invisible(NULL)
  }
  add(paste(lines, collapse = "\n"), "r", "source", seq_along(lines), rep(0L, length(lines)))
  roxygen_r_blocks(lines, parser, add)
  markdown_r_blocks(lines, add)
  parsed
}

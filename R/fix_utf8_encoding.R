#' Escape Unicode string literals in the active editor
#'
#' Parses the current editor buffer and replaces non-ASCII characters in R
#' string literals with portable Unicode escapes. Includes executable R Markdown
#' chunks and inline R, and roxygen examples/unit code. Prose, YAML, non-R fences,
#' comments, roxygen descriptions and identifiers are preserved.
#'
#' Raw strings are converted to ordinary quoted strings when necessary. Parsed
#' string values and physical line counts are preserved; source is never
#' evaluated. This is not an encoding converter or a transliterator, and does not
#' guarantee that an entire file becomes ASCII. Code comments may still need
#' editorial cleanup for portability.
#'
#' Vignette prose should remain UTF-8, with the encoding declared in the package
#' DESCRIPTION or vignette metadata. R Unicode escapes belong in code strings,
#' not prose. See the R manual's sections on
#' [encoding issues](https://cran.r-project.org/doc/manuals/R-exts.html#Encoding-issues)
#' and [vignette encodings](https://cran.r-project.org/doc/manuals/R-exts.html#Encodings-and-vignettes).
#'
#' Uses the normal merge review and rejects editor changes made during review.
#' The buffer may differ from the saved file. Malformed code aborts planning.
#' Previous package-wide callers should use [fix_utf8_encoding_bulk()].
#'
#' @return Invisible NULL, called for editor effects.
#' @concept usethis
#' @md
#' @export
fix_utf8_encoding = function() {
  .source_editor_fix(function(context) {
    path <- if (nzchar(context$path)) context$path else ".pkgtools-untitled.R"
    .utf8_review(context$contents, path)
  }, "No Unicode strings to escape.")
}

#' Escape Unicode string literals across package source files
#'
#' Applies the same syntax-aware changes as [fix_utf8_encoding()] to R and Rmd
#' files in selected source directories. Plans all edits before confirmation,
#' records a Git safety point, rejects stale files and rolls back earlier writes
#' if a later write fails. No build or check is run. DESCRIPTION and vignette
#' encoding declarations are not modified.
#'
#' @param pkg A package location accepted by [devtools::as.package()].
#' @param rDirectories Source directories, relative to `pkg` or absolute.
#' @return A per-file tibble with `path`, `content.old`, planned `content`,
#'   `matches` (validated node changes) and `changed`. Declined plans are returned
#'   without writing files.
#' @concept usethis
#' @md
#' @export
fix_utf8_encoding_bulk = function(pkg = ".", rDirectories = c("R", "tests/testthat", "vignettes")) {
  pkg <- devtools::as.package(pkg)
  paths <- .qualification_files(rDirectories, pkg$path)
  snapshots <- lapply(paths, .qualification_snapshot)
  files <- tibble::tibble(path = paths, content.old = vector("list", length(paths)),
    content = vector("list", length(paths)), matches = vector("list", length(paths)),
    changed = rep(FALSE, length(paths)))
  for (i in seq_along(paths)) {
    review <- .utf8_review(snapshots[[i]]$lines, paths[[i]])
    files$content.old[[i]] <- review$old
    files$content[[i]] <- review$new
    files$matches[[i]] <- review$matches
    files$changed[[i]] <- !identical(review$new, review$old)
  }
  if (!any(files$changed)) {
    message("No Unicode strings to escape.")
    return(files)
  }
  description_path <- file.path(pkg$path, "DESCRIPTION")
  description_snapshot <- .qualification_snapshot(description_path)
  message(sum(vapply(files$matches, nrow, integer(1))), " Unicode string edits in ",
    sum(files$changed), " files.")
  if (!isTRUE(utils::askYesNo("Would you like me to escape these Unicode strings?"))) return(files)
  .source_write_bulk(files, snapshots, NULL, description_path, description_snapshot,
    "Unicode string replacement")
  files
}

.utf8_literal <- function(text) {
  value <- parse(text = text, keep.source = FALSE)[[1L]]
  if (!is.character(value) || length(value) != 1L) cli::cli_abort("Expected one string literal.")
  escaped <- .escape_utf8(text)
  unchanged <- tryCatch(identical(parse(text = escaped, keep.source = FALSE)[[1L]], value),
    error = function(err) FALSE)
  if (unchanged) return(escaped)
  # Raw strings do not interpret escapes; byte/octal escapes cannot be mixed
  # with Unicode escapes. Serialize their value using only compatible escapes.
  if (!validUTF8(enc2utf8(value))) cli::cli_abort("Cannot safely escape a literal with invalid UTF-8 bytes.")
  remaining_lines <- sum(charToRaw(text) == as.raw(10L))
  encoded <- vapply(utf8ToInt(enc2utf8(value)), function(point) {
    if (point == 34L) return('\\"')
    if (point == 92L) return('\\\\')
    if (point == 10L) {
      if (remaining_lines > 0L) {
        remaining_lines <<- remaining_lines - 1L
        return("\n")
      }
      return('\\n')
    }
    if (point == 13L) return('\\r')
    if (point == 9L) return('\\t')
    if (point < 32L || point == 127L || point > 127L) {
      return(sprintf(if (point > 65535L) '\\U%08x' else '\\u%04x', point))
    }
    intToUtf8(point)
  }, "")
  result <- paste0('"', paste0(encoded, collapse = ""), '"')
  if (remaining_lines || !identical(parse(text = result, keep.source = FALSE)[[1L]], value)) {
    cli::cli_abort("Cannot escape a string without changing its value or source line map.")
  }
  result
}

.utf8_block_changes <- function(block) {
  root <- treesitter::tree_root_node(block$tree[[1L]])
  if (treesitter::node_has_error(root)) {
    cli::cli_abort("Cannot escape strings with parse errors in {block$path} ({block$kind}).")
  }
  nodes <- Filter(function(node) treesitter::node_type(node) == "string" &&
    any(utf8ToInt(treesitter::node_text(node)) > 127L), source_descendants(root))
  dplyr::bind_rows(lapply(nodes, function(node) {
    tibble::as_tibble(c(source_location(node, block),
      list(node = list(node), replace = .utf8_literal(treesitter::node_text(node)))))
  }))
}

.utf8_review <- function(code, path) {
  blocks <- .qualification_blocks(code, path)
  changes <- list()
  original <- blocks[blocks$kind == "r", ]
  comments <- if (nrow(original)) Filter(function(node) treesitter::node_type(node) == "comment",
    source_descendants(treesitter::tree_root_node(original$tree[[1L]]))) else list()
  comment_rows <- vapply(comments, function(node) {
    treesitter::point_row(treesitter::node_start_point(node)) + 1L
  }, 0)
  for (i in seq_len(nrow(blocks))) {
    block <- blocks[i, ]
    planned <- .utf8_block_changes(block)
    if (!nrow(planned)) next
    if (!block$kind %in% c("examples", "unit")) {
      changes[[length(changes) + 1L]] <- planned
      next
    }
    # Apply the same node changes to standalone extracted code first. Map edited
    # lines back via real comment nodes, preserving every roxygen prefix.
    local <- planned
    for (j in seq_len(nrow(local))) {
      node <- local$node[[j]]
      start <- treesitter::node_start_point(node)
      end <- treesitter::node_end_point(node)
      local$start_line[[j]] <- treesitter::point_row(start) + 1L
      local$end_line[[j]] <- treesitter::point_row(end) + 1L
      local$start_column[[j]] <- treesitter::point_column(start)
      local$end_column[[j]] <- treesitter::point_column(end)
      local$start_byte[[j]] <- treesitter::node_start_byte(node)
      local$end_byte[[j]] <- treesitter::node_end_byte(node)
    }
    review <- apply_source_changes(local, code = block$code)
    count <- length(block$source_lines[[1L]])
    old <- c(review$old, rep("", count - length(review$old)))
    new <- c(review$new, rep("", count - length(review$new)))
    for (row in which(old != new)) {
      node <- comments[[match(block$source_lines[[1L]][[row]], comment_rows)]]
      location <- source_location(node, original)
      prefix <- block$source_columns[[1L]][[row]] - location$start_column
      text <- charToRaw(treesitter::node_text(node))
      replacement <- paste0(rawToChar(source_change_slice(text, 0L, prefix)), new[[row]])
      changes[[length(changes) + 1L]] <- tibble::as_tibble(c(location,
        list(node = list(node), replace = replacement)))
    }
  }
  changes <- dplyr::bind_rows(changes)
  review <- apply_source_changes(changes, code = code)
  review$matches <- changes
  review
}

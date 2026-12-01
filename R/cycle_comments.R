#' Cycle line comments in the active RStudio editor
#'
#' Expands the primary selection to whole lines and cycles each nonblank R line
#' independently through plain text, `# `, `#' `, and plain text again. With no
#' selection, uses the current line. A selection ending at column one excludes
#' that last row. Indentation, trailing whitespace and blank lines are preserved.
#'
#' In Markdown, R Markdown and Quarto files (`.md`, `.Rmd`, `.qmd`), prose lines
#' instead toggle individual `<!-- text -->` comments. Inline code remains part
#' of prose. R code fences use the R cycle. Selected YAML, fence delimiters,
#' non-R or indented code blocks, and incomplete/nested HTML comment markers
#' produce an informative error before any edits.
#'
#' The transformed lines remain selected for repeated shortcuts. Immediately
#' before editing, the original document ID, path, contents and selection must
#' still match. No code is evaluated and no file is saved. Registered as the
#' non-interactive **Cycle comments** RStudio addin.
#'
#' @concept rstudio
#' @return Invisible NULL, called for editor effects.
#' @md
#' @export
cycle_comments <- function() {
  context <- rstudioapi::getSourceEditorContext()
  if (is.null(context) || !is.character(context$id) || length(context$id) != 1L ||
    !nzchar(context$id) || !is.character(context$path) || length(context$path) != 1L ||
    is.na(context$path) || !is.character(context$contents) || anyNA(context$contents) ||
    !length(context$selection)) cli::cli_abort("No source selection is available in the editor.")
  if (!length(context$contents)) return(invisible(NULL))
  range <- context$selection[[1L]]$range
  rows <- .comment_rows(range, length(context$contents))
  modes <- .comment_modes(context$contents, context$path)[rows]
  if (any(modes == "yaml")) cli::cli_abort("Select Markdown prose or R code, excluding YAML front matter.")
  if (any(modes == "fence")) cli::cli_abort("Select lines inside a code fence, excluding its delimiters.")
  if (any(modes == "unsupported")) cli::cli_abort("Comment cycling is not supported in this code block; select R code or prose.")
  old <- context$contents[rows]
  new <- vapply(seq_along(rows), function(i) .comment_line(old[[i]], modes[[i]]), "")
  if (identical(old, new)) return(invisible(NULL))
  current <- tryCatch(rstudioapi::getSourceEditorContext(id = context$id),
    error = function(err) cli::cli_abort("The editor document could not be rechecked; no comments were changed.", parent = err))
  fields <- c("id", "path", "contents", "selection")
  if (is.null(current) || !all(vapply(fields, function(field) {
    identical(current[[field]], context[[field]])
  }, logical(1)))) cli::cli_abort("Editor document or selection changed; run again. No comments were changed.")
  location <- rstudioapi::document_range(c(rows[[1L]], 1L),
    c(utils::tail(rows, 1L), nchar(utils::tail(old, 1L)) + 1L))
  rstudioapi::modifyRange(location = location, text = paste(new, collapse = "\n"), id = context$id)
  selection <- rstudioapi::document_range(c(rows[[1L]], 1L),
    c(utils::tail(rows, 1L), nchar(utils::tail(new, 1L)) + 1L))
  rstudioapi::setSelectionRanges(list(selection), id = context$id)
  invisible(NULL)
}

.comment_rows <- function(range, count) {
  positions <- unlist(range[c("start", "end")], use.names = FALSE)
  if (!is.numeric(positions) || length(positions) != 4L || anyNA(positions) ||
    any(!is.finite(positions)) || any(positions < 1L | positions != floor(positions))) {
    cli::cli_abort("The source selection has invalid positions.")
  }
  start <- positions[1:2]; end <- positions[3:4]
  if (start[[1L]] > end[[1L]] || (start[[1L]] == end[[1L]] && start[[2L]] > end[[2L]])) {
    tmp <- start; start <- end; end <- tmp
  }
  if (end[[1L]] > count) cli::cli_abort("The source selection is outside the document.")
  last <- end[[1L]] - as.integer(end[[1L]] > start[[1L]] && end[[2L]] == 1L)
  seq.int(start[[1L]], last)
}

.comment_line <- function(line, mode) {
  indent <- regmatches(line, regexpr("^[ \t]*", line))
  body <- substring(line, nchar(indent) + 1L)
  if (!nzchar(body)) return(line)
  if (mode == "r") {
    if (startsWith(body, "#'")) body <- sub("^#' ?", "", body) else
    if (startsWith(body, "#")) body <- paste0("#' ", sub("^# ?", "", body)) else
      body <- paste0("# ", body)
    return(paste0(indent, body))
  }
  trailing <- regmatches(body, regexpr("[ \t]*$", body))
  core <- sub("[ \t]*$", "", body)
  wrapped <- startsWith(core, "<!--") && endsWith(core, "-->")
  if (wrapped) core <- substr(core, 5L, nchar(core) - 3L)
  if (grepl("<!--|-->", core)) cli::cli_abort("Cannot toggle incomplete or nested HTML comments line by line.")
  if (wrapped) {
    core <- sub("^ ?", "", sub(" ?$", "", core))
  } else core <- paste0("<!-- ", core, " -->")
  paste0(indent, core, trailing)
}

.comment_modes <- function(lines, path) {
  if (!tolower(tools::file_ext(path)) %in% c("md", "rmd", "qmd")) return(rep("r", length(lines)))
  modes <- rep("markdown", length(lines))
  markdown <- lines
  if (length(lines) && lines[[1L]] == "---") {
    end <- which(seq_along(lines) > 1L & lines %in% c("---", "..."))
    if (!length(end)) cli::cli_abort("Unclosed YAML front matter.")
    rows <- seq_len(end[[1L]])
    modes[rows] <- "yaml"
    markdown[rows] <- ""
  }
  document <- xml2::read_xml(commonmark::markdown_xml(paste(markdown, collapse = "\n"), sourcepos = TRUE))
  blocks <- xml2::xml_find_all(document, "//*[local-name()='code_block']")
  for (block in blocks) {
    position <- as.integer(strsplit(xml2::xml_attr(block, "sourcepos"), "[:-]")[[1L]])
    first <- position[[1L]]; last <- position[[3L]]
    info <- xml2::xml_attr(block, "info")
    r <- !is.na(info) && grepl("^(\\{r([ ,}]|$)|r($|[ ,]))", info)
    modes[seq.int(first, last)] <- if (r) "r" else "unsupported"
    opening <- substring(lines[[first]], position[[2L]])
    fence <- regmatches(opening, regexpr("^(`{3,}|~{3,})", opening))
    if (length(fence) && nzchar(fence)) {
      modes[[first]] <- "fence"
      closing <- sub("^(?:[ \t]*>[ \t]*)*", "", lines[[last]], perl = TRUE)
      pattern <- paste0("^[ \t]*", fence, substr(fence, 1L, 1L), "*[ \t]*$")
      if (last > first && grepl(pattern, closing)) modes[[last]] <- "fence"
    }
  }
  modes
}

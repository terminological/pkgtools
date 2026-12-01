#' Read R source blocks with their original locations
#'
#' Reads R files, roxygen `@examples` and `@unit` bodies, fenced R Markdown
#' chunks (including `eval = FALSE`), and inline R. Code is parsed, never
#' evaluated. Markdown prose, non-R fences and YAML front matter are excluded.
#'
#' R files yield one whole-file block plus separate roxygen blocks. Whole-file
#' trees retain roxygen as comments, so their identifiers are not counted twice.
#' Each block has its own tree and lexical context. A directory input discovers
#' R and Rmd files recursively, excluding hidden directories, renv, and packrat.
#'
#' @param paths Files or project directories to read.
#' @return A tibble with `block_id`, `path`, `kind`, `label`, `code`,
#'   `source_lines`, `source_columns`, `line_bytes`, and `tree`.
#'   Mapping columns are lists. Lines are one-based. Columns and file offsets
#'   are zero-based UTF-8 bytes. Source ranges use exclusive end positions.
#' @export
read_r_blocks <- function(paths) {
  files <- unlist(lapply(paths, function(path) {
    if (!file.exists(path)) cli::cli_abort("Source path does not exist: {path}.")
    path <- normalizePath(path, mustWork = TRUE)
    if (!dir.exists(path)) {
      return(path)
    }
    candidates <- list.files(path,
      recursive = TRUE, full.names = TRUE,
      all.files = TRUE, no.. = TRUE
    )
    relative <- substring(candidates, nchar(path) + 2L)
    keep <- !grepl("(^|/)([.]|renv/|packrat/)", relative) |
      relative == ".Rprofile"
    candidates[keep & (grepl("[.](R|r|Rmd|rmd)$", candidates) |
      basename(candidates) == ".Rprofile")]
  }), use.names = FALSE)
  files <- unique(normalizePath(as.character(files), mustWork = TRUE))
  parser <- treesitter::parser(treesitter.r::language())
  blocks <- list()
  for (path in files) {
    raw <- readBin(path, "raw", file.info(path)$size)
    text <- rawToChar(raw)
    Encoding(text) <- "UTF-8"
    raw_lines <- strsplit(text, "\n", fixed = TRUE)[[1L]]
    lines <- sub("\r$", "", raw_lines)
    starts <- c(0L, cumsum(nchar(raw_lines, type = "bytes") + 1L))
    add <- function(code, kind, label, rows, columns) {
      if (!length(rows) || !nzchar(trimws(code))) {
        return(invisible(NULL))
      }
      blocks[[length(blocks) + 1L]] <<- tibble::tibble(
        path = path, kind = kind, label = label, code = code,
        source_lines = list(as.integer(rows)),
        source_columns = list(as.integer(columns)),
        line_bytes = list(as.integer(starts[rows])),
        tree = list(treesitter::parser_parse(parser, code))
      )
    }
    if (grepl("[.][Rr]md$", path)) {
      markdown_r_blocks(lines, add)
    } else {
      add(
        paste(lines, collapse = "\n"), "r", basename(path),
        seq_along(lines), rep(0L, length(lines))
      )
      roxygen_r_blocks(lines, parser, add)
    }
  }
  template <- tibble::tibble(
    block_id = integer(), path = character(), kind = character(),
    label = character(), code = character(), source_lines = list(),
    source_columns = list(), line_bytes = list(), tree = list()
  )
  out <- dplyr::bind_rows(template, blocks)
  out$block_id <- seq_len(nrow(out))
  out
}

# Traverse only actual comment nodes, so roxygen-looking strings stay strings.
roxygen_r_blocks <- function(lines, parser, add) {
  tree <- treesitter::parser_parse(parser, paste(lines, collapse = "\n"))
  nodes <- source_descendants(treesitter::tree_root_node(tree))
  comments <- Filter(function(node) treesitter::node_type(node) == "comment", nodes)
  rows <- vapply(comments, function(node) {
    as.integer(treesitter::point_row(treesitter::node_start_point(node))) + 1L
  }, integer(1))
  rows <- rows[grepl("^\\s*#'", lines[rows])]
  active <- NULL
  code <- character()
  map <- integer()
  offsets <- integer()
  flush <- function() {
    if (!is.null(active)) {
      add(paste(code, collapse = "\n"), active, active, map, offsets)
    }
  }
  previous <- -1L
  for (row in rows) {
    line <- lines[[row]]
    prefix <- regmatches(line, regexpr("^\\s*#' ?", line))
    body <- substring(line, nchar(prefix) + 1L)
    tag <- grepl("^@(examples|unit|examplesIf)(\\s|$)", body)
    if (row != previous + 1L || startsWith(body, "@")) {
      flush()
      active <- NULL
      code <- character()
      map <- offsets <- integer()
    }
    if (tag) {
      active <- if (startsWith(body, "@unit")) "unit" else "examples"
      # examplesIf's first line is a condition, not example code.
      if (startsWith(body, "@examplesIf")) {
        previous <- row
        next
      }
      header <- regmatches(body, regexpr("^@[[:alpha:]]+ ?", body))
      prefix <- paste0(prefix, header)
      body <- substring(body, nchar(header) + 1L)
    }
    if (!is.null(active)) {
      code <- c(code, body)
      map <- c(map, row)
      offsets <- c(offsets, nchar(prefix, type = "bytes"))
    }
    previous <- row
  }
  flush()
}

markdown_r_blocks <- function(lines, add) {
  markdown <- lines
  if (length(lines) && lines[[1L]] == "---") {
    end <- which(seq_along(lines) > 1L & lines %in% c("---", "..."))
    if (!length(end)) cli::cli_abort("Unclosed YAML front matter.")
    markdown[seq_len(end[[1L]])] <- ""
  }
  document <- xml2::read_xml(commonmark::markdown_xml(
    paste(markdown, collapse = "\n"),
    sourcepos = TRUE
  ))
  elements <- xml2::xml_find_all(
    document, "//*[local-name()='code_block' or local-name()='code']"
  )
  for (element in elements) {
    position <- as.integer(strsplit(
      xml2::xml_attr(element, "sourcepos"), "[:-]"
    )[[1L]])
    if (xml2::xml_name(element) == "code_block") {
      info <- xml2::xml_attr(element, "info")
      if (is.na(info) || !grepl("^\\{r([ ,}]|$)", info)) next
      content <- xml2::xml_text(element)
      code_lines <- strsplit(sub("\n$", "", content), "\n", fixed = TRUE)[[1L]]
      rows <- position[[1L]] + seq_along(code_lines)
      if (!length(rows)) next
      columns <- nchar(lines[rows], type = "bytes") -
        nchar(code_lines, type = "bytes")
      if (any(columns < 0L)) cli::cli_abort("Cannot map R Markdown chunk: {info}.")
      add(paste(code_lines, collapse = "\n"), "rmd_chunk", info, rows, columns)
    } else {
      # CommonMark inline code positions cover content, excluding backticks.
      rows <- seq.int(position[[1L]], position[[3L]])
      parts <- lines[rows]
      parts[[length(parts)]] <- rawToChar(utils::head(charToRaw(parts[[length(parts)]]), position[[4L]]))
      first <- charToRaw(parts[[1L]])
      parts[[1L]] <- rawToChar(first[seq_along(first) >= position[[2L]]])
      if (!grepl("^r[[:blank:]]+", parts[[1L]])) next
      prefix <- regmatches(parts[[1L]], regexpr("^r[[:blank:]]+", parts[[1L]]))
      parts[[1L]] <- substring(parts[[1L]], nchar(prefix) + 1L)
      columns <- rep(0L, length(rows))
      columns[[1L]] <- position[[2L]] - 1L + nchar(prefix, type = "bytes")
      add(paste(parts, collapse = "\n"), "rmd_inline", "inline", rows, columns)
    }
  }
}

source_descendants <- function(node) {
  c(list(node), unlist(lapply(
    treesitter::node_named_children(node),
    source_descendants
  ), recursive = FALSE))
}

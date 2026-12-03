# Chunk options are inspected as syntax, never evaluated. Only literal disabling
# is inferred; global options, conditional execution and dynamic values are not.
.qualification_chunk_runs <- function(block) {
  header <- sub('^\\{r[[:blank:]]*', '', block$label)
  header <- sub('\\}[[:blank:]]*$', '', header)
  options <- tryCatch(as.list(parse(text = paste0('list(', header, ')'))[[1L]])[-1L],
    error = function(err) list())
  index <- utils::tail(which(names(options) == 'eval'), 1L)
  if (length(index) && identical(options[[index]], FALSE)) return(FALSE)
  root <- treesitter::tree_root_node(block$tree[[1L]])
  for (node in treesitter::node_named_children(root)) {
    if (treesitter::node_type(node) != 'comment') break
    if (grepl('^#[|][[:blank:]]*eval:[[:blank:]]*false[[:blank:]]*(#.*)?$',
      treesitter::node_text(node), ignore.case = TRUE)) return(FALSE)
  }
  TRUE
}

.qualification_document_bindings <- function(result) {
  blocks <- result$blocks[result$blocks$kind == 'rmd_chunk', ]
  enabled <- vapply(seq_len(nrow(blocks)), function(i) .qualification_chunk_runs(blocks[i, ]), logical(1))
  definitions <- result$definitions[result$definitions$block_kind == 'rmd_chunk' &
    result$definitions$scope == 1L & result$definitions$kind == 'assignment' &
    result$definitions$block_id %in% blocks$block_id[enabled], ]
  keep <- vapply(definitions$node, source_is_function_assignment, logical(1))
  definitions[keep, ]
}

.qualification_document_bound <- function(rows, bindings) {
  vapply(seq_len(nrow(rows)), function(i) {
    row <- rows[i, ]
    if (!row$block_kind %in% c('rmd_chunk', 'rmd_inline') ||
      !row$qualification %in% c('', 'unqualified')) return(FALSE)
    any(bindings$file == row$file & bindings$name == row$name &
      bindings$block_id != row$block_id & bindings$start_byte < row$start_byte)
  }, logical(1))
}

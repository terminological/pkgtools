# Assemble replacements in descending source order without repeatedly copying
# the whole input. Each segment is in forward byte order; reverse the segment
# list once at the end.
prototype_source_segments <- function(text, starts, ends, replacements) {
  original <- charToRaw(text)
  slice <- function(start, end) {
    if (start == end) raw() else original[seq.int(start + 1L, end)]
  }
  segments <- list()
  cursor <- length(original)
  for (i in order(starts, decreasing = TRUE)) {
    segments <- c(segments, list(slice(ends[[i]], cursor)),
      list(charToRaw(replacements[[i]])))
    cursor <- starts[[i]]
  }
  segments <- c(segments, list(slice(0L, cursor)))
  rawToChar(unlist(rev(segments), use.names = FALSE))
}

stopifnot(identical(
  prototype_source_segments("abcdef", c(1L, 4L), c(2L, 5L), c("B\n", "")),
  "aB\ncdf"
))

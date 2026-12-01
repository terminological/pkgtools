# PKG-UTF8-TEXT: non-ASCII in literal R strings, separate from comments.
welcome <- function() "café, naïve, £, 😀"
# PKG-UTF8-NAME: a non-ASCII symbol, with an actual binding.
unicode_name <- function() {
  résumé <- 1
  résumé
}
# CTRL-UTF8-COMMENT: café and 😀 in a comment should retain their text.
# CTRL-ESCAPED: these are ASCII source escapes, not literal Unicode characters.
escaped_welcome <- function() "caf\u00e9 \U0001f600"

# Prefixes belong after indentation; preserve the rest of the line verbatim.
lines <- c('  x', '  # x', "  #' x")
indent <- regmatches(lines, regexpr('^[ \t]*', lines))
body <- substring(lines, nchar(indent) + 1L)
stopifnot(identical(body, c('x', '# x', "#' x")))
# CommonMark reports code-block source ranges separately from inline code.
doc <- xml2::read_xml(commonmark::markdown_xml('Text\n\n```{r}\nx\n```', sourcepos=TRUE))
block <- xml2::xml_find_all(doc, "//*[local-name()='code_block']")
stopifnot(identical(xml2::xml_attr(block, 'sourcepos'), '3:1-5:3'))

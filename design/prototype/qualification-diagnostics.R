# Context is attached to each source block, not just to its containing file.
kinds <- c('r', 'examples', 'unit', 'rmd_chunk', 'rmd_inline')
public <- kinds %in% c('examples', 'rmd_chunk', 'rmd_inline')
stopifnot(identical(public, c(FALSE, TRUE, FALSE, TRUE, TRUE)))
# A known private package function is never substituted with a same-named
# external export. Its use in public documentation becomes a diagnostic.
private <- c(TRUE, TRUE, TRUE, TRUE, TRUE)
stopifnot(identical(which(private & public), c(2L, 4L, 5L)))

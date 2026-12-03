# Parse literal chunk options as language objects, never execute them.
header <- 'setup, fig.cap = "eval=FALSE", eval = FALSE'
options <- as.list(parse(text = paste0('list(', header, ')'))[[1L]])[-1L]
stopifnot(identical(options[['eval']], FALSE), identical(options[['fig.cap']], 'eval=FALSE'))
# A source-ordered document binding applies only in the same file and later block.
definitions <- data.frame(file = 'a.Rmd', name = 'helper', block = 1L, byte = 12L)
uses <- data.frame(file = c('a.Rmd', 'b.Rmd', 'a.Rmd'), block = c(2L, 2L, 0L), byte = c(50L, 50L, 1L))
resolved <- with(uses, file == definitions$file & block != definitions$block & byte > definitions$byte)
stopifnot(identical(resolved, c(TRUE, FALSE, FALSE)))

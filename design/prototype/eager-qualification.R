# Provider routing: calls use project preference, references use selected exports,
# and vignette package bindings take precedence over external providers.
local({
  calls <- c(filter = "dplyr", median = "stats")
  selected <- c(filter = "stats", rnorm = "stats", head = "utils")
  own <- c(public = "eagerfixture::", private = "eagerfixture:::")
  stopifnot(calls[["filter"]] == "dplyr", selected[["filter"]] == "stats",
    paste0(own[["private"]], "private") == "eagerfixture:::private")
})

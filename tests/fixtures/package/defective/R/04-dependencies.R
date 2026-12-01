# PKG-IMPORTS: tibble and rlang are used by package code but absent from Imports.
make_rows <- function(x) {
  tibble::tibble(value = x)
}
announce_rows <- function(x) {
  rlang::inform("Rows created")
  x
}

# PKG-UNUSED: forcats appears in Imports but nowhere in runnable package code,
# examples, unit tags, or vignette R chunks.
# A comment containing forcats::fct_drop is not a use.

# CTRL-PACKAGE-NAME: mentions of packages in string data are not dependencies.
dependency_text <- "lubridate::ymd and forcats::fct_drop are prose here"

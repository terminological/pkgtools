# Escape Unicode string literals across package source files

Applies the same syntax-aware changes as
[`fix_utf8_encoding()`](https://terminological.github.io/pkgtools/reference/fix_utf8_encoding.md)
to R and Rmd files in selected source directories. Plans all edits
before confirmation, records a Git safety point, rejects stale files and
rolls back earlier writes if a later write fails. No build or check is
run. DESCRIPTION and vignette encoding declarations are not modified.

## Usage

``` r
fix_utf8_encoding_bulk(
  pkg = ".",
  rDirectories = c("R", "tests/testthat", "vignettes")
)
```

## Arguments

- pkg:

  A package location accepted by
  [`devtools::as.package()`](https://devtools.r-lib.org/reference/as.package.html).
  (default `` `.` `` \[character\])

- rDirectories:

  Source directories, relative to `pkg` or absolute. (default
  `` `c("R", "tests/testthat", "vignettes")` `` \[character\])

## Value

A per-file tibble with `path`, `content.old`, planned `content`,
`matches` (validated node changes) and `changed`. Declined plans are
returned without writing files.

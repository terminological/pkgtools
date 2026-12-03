# Declare unresolved symbols locally across package R files

Plans the same function-local declarations as
[`fix_unresolved_symbols()`](https://terminological.github.io/pkgtools/reference/fix_unresolved_symbols.md)
over source directories. Vignettes and R Markdown are always excluded,
even when selected explicitly. Plans are validated before confirmation
and a Git safety point is recorded before writing. Stale files abort the
update; failed writes restore earlier writes. DESCRIPTION and global
registries are not modified.

## Usage

``` r
fix_unresolved_symbols_bulk(
  pkg = ".",
  rDirectories = c("R", "tests/testthat"),
  width = .get_width()
)
```

## Arguments

- pkg:

  A package path or object accepted by
  [`devtools::as.package()`](https://devtools.r-lib.org/reference/as.package.html).
  (default `` `.` `` \[character\])

- rDirectories:

  Directories relative to `pkg` or absolute, scanned recursively.
  Defaults to `R` and `tests/testthat`. (default
  `` `c("R", "tests/testthat")` `` \[character\])

- width:

  Maximum display width for declaration lines. A single name too long to
  fit is kept intact. Defaults to the R display-width option.

## Value

A per-file tibble with `path`, `content.old`, planned `content`,
`matches` and `changed`. Matches identify each newly declared name and
its outermost function name and starting line. Declined plans are
returned without writing them.

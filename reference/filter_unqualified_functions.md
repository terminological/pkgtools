# Filter analyzed unqualified functions

Selects unqualified calls and function references. Base means functions
in the base namespace, excluding other default packages such as stats.
Package definitions take precedence over base names. Locally resolved
bindings are always excluded, including local functions and callback
parameters, regardless of the inclusion flags. Definitions in missing
package R files are read on demand when needed; no project code is
evaluated.

## Usage

``` r
filter_unqualified_functions(
  result,
  pkg = ".",
  include_base = FALSE,
  include_package = FALSE
)
```

## Arguments

- result:

  A result from
  [`analyze_r_blocks()`](https://terminological.github.io/pkgtools/reference/analyze_r_blocks.md).

- pkg:

  A package path or object accepted by
  [`devtools::as.package()`](https://devtools.r-lib.org/reference/as.package.html),
  or `NULL` to omit package context for a non-package analysis. (default
  `` `.` `` \[character\])

- include_base:

  Include base functions? Defaults to `FALSE`. (default `` `FALSE` ``
  \[logical\])

- include_package:

  Include package-defined functions? Defaults to `FALSE`. (default
  `` `FALSE` `` \[logical\])

## Value

A tibble retaining the original function columns, nodes and order.

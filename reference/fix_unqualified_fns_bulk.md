# Qualify function calls and selected references across package files

Plans namespace edits using Tree-sitter calls and possible function
references from `using`. Call providers include installed dependency
packages and loaded namespaces in every source context. Bare references
remain restricted to `using`. No examined source is evaluated.

## Usage

``` r
fix_unqualified_fns_bulk(
  pkg = ".",
  rDirectories = c("R", "tests/testthat", "vignettes"),
  prioritise = c("dplyr", "rlang", "stringr", "forcats", "ggplot2", "purrr", "tidyr",
    "readr", "stats", "utils"),
  using = c("stats", "utils")
)
```

## Arguments

- pkg:

  the package (default `` `.` `` \[character\])

- rDirectories:

  Directories to scan recursively, relative to `pkg` or absolute.
  Defaults to `R`, `tests/testthat` and `vignettes`. (default
  `` `c("R", "tests/testthat", "vignettes")` `` \[character\])

- prioritise:

  Package preferences for explicit calls, passed to the existing
  provider lookup. (default
  `` `c("dplyr", "rlang", "stringr", "forcats", "ggplot2", "purrr", "tidyr", "readr", "stats", "utils")` ``
  \[character\])

- using:

  Installed packages whose exported function names should also be
  matched against unresolved references, in order. Use
  [`character()`](https://rdrr.io/r/base/character.html) for calls only.
  This has the same reference semantics as
  [`fix_unqualified_fns_eager()`](https://terminological.github.io/pkgtools/reference/fix_unqualified_fns_eager.md).
  (default `` `c("stats", "utils")` `` \[character\])

## Value

A per-file tibble with `path`, `content.old`, planned `content`,
`matches`, and `changed`. Each matches table has `name`, `pkg`, and
`value` occurrence counts. A declined operation returns the plan without
writing it; an empty selection returns an empty typed report.
`diagnostics` contains per-file tables with kind, function name,
package, file, block kind and analysis source positions (zero-based
UTF-8 byte columns). Warnings have class
`pkgtools_private_function_warning` or
`pkgtools_unresolved_function_warning`, both inheriting from
`pkgtools_qualification_warning`, and carry their table in
`$diagnostics`. The vignette summary has class
`pkgtools_vignette_unmatched_message` and also carries the detailed
table.

## Details

Local/base bindings remain unqualified. Package functions remain
unqualified in runtime R files, tests and unit blocks. In public
documentation, only known package exports are qualified with `::`.
Private API use and unresolved calls produce diagnostics before
confirmation, including when no automatic edits are available. Private
API use and non-vignette unresolved calls warn; unmatched vignette calls
produce one informational summary. Earlier runnable chunks supply
document-local functions, as in
[`fix_unqualified_fns()`](https://terminological.github.io/pkgtools/reference/fix_unqualified_fns.md).
Problematic source expressions remain unchanged. Internal namespace
operators are never inserted.

All changes are validated before confirmation. After confirmation, a Git
revert point is recorded before writing. Changed snapshots abort the
operation; a later write failure restores files already written.
DESCRIPTION is never modified: use
[`fix_dependencies()`](https://terminological.github.io/pkgtools/reference/fix_dependencies.md)
afterward to repair Imports/Suggests.

## Examples

``` r
if (FALSE) {
  # Fix all unqualified function calls in a package:
  fix_unqualified_fns_bulk()

  # Restrict to specific directories:
  fix_unqualified_fns_bulk(rDirectories = here::here("R"))
}
```

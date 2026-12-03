# Extract remaining undefined function-body globals

Returns unresolved bare symbols in function bodies after excluding
possible exported-function references from the selected packages.
Parameters, assignments and enclosing bindings resolve using the
existing static scope model. Quoted/formula syntax, explicit member
names, base constants, and defaults outside the function body are
excluded. Data masking is irrelevant to selection. This function
identifies occurrences; it does not insert NULL assignments or rewrite
source.

## Usage

``` r
filter_undefined_globals(result, packages = c("base", "stats", "utils"))
```

## Arguments

- result:

  A result from
  [`analyze_r_blocks()`](https://terminological.github.io/pkgtools/reference/analyze_r_blocks.md).

- packages:

  Installed packages used to exclude possible function references, as in
  [`filter_function_references()`](https://terminological.github.io/pkgtools/reference/filter_function_references.md).
  (default `` `c("base", "stats", "utils")` `` \[character\])

## Value

A tibble with original variable finding columns, nodes and locations.
Repeated uses remain; group by block, scope and name to prepare
assignments.

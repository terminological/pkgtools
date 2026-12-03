# Extract possible unqualified function references

Matches lexically unresolved bare symbols against function exports from
only the specified packages. These are possible references, not
assertions that the values are functions. Argument position and
data-mask heuristics do not determine membership. No target code is
evaluated or additional source read.

## Usage

``` r
filter_function_references(result, packages = c("base", "stats", "utils"))
```

## Arguments

- result:

  A result from
  [`analyze_r_blocks()`](https://terminological.github.io/pkgtools/reference/analyze_r_blocks.md).

- packages:

  Installed packages whose function exports should be matched. (default
  `` `c("base", "stats", "utils")` `` \[character\])

## Value

A tibble retaining original locations and nodes, with
`function_evidence = "export_name_match"` and a `candidate_packages`
list column. Each occurrence appears once even when multiple packages
match.

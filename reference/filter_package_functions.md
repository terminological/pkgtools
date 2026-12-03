# Filter analyzed package function definitions

Returns definition rows for top-level literal function assignments in
the package R directory, including private functions. Only definitions
present in `result` are returned; nested functions and embedded examples
are omitted. Nodes identify the assignment target, as in
`result$definitions`.

## Usage

``` r
filter_package_functions(result, pkg = ".")
```

## Arguments

- result:

  A result from
  [`analyze_r_blocks()`](https://terminological.github.io/pkgtools/reference/analyze_r_blocks.md).

- pkg:

  A package path or object accepted by
  [`devtools::as.package()`](https://devtools.r-lib.org/reference/as.package.html).
  (default `` `.` `` \[character\])

## Value

A tibble retaining the original definition columns, nodes and order.

# Extract function definitions and calls

Returns named literal function assignments and syntactic calls. Bare
values guessed to be function references are excluded. Use `role` to
distinguish definitions from calls, and `qualification`, `package`, and
`classification` to distinguish explicit namespaces and locally resolved
calls.

## Usage

``` r
filter_function_candidates(result)
```

## Arguments

- result:

  A result from
  [`analyze_r_blocks()`](https://terminological.github.io/pkgtools/reference/analyze_r_blocks.md).

## Value

A tibble with the original finding columns, locations, and nodes.
Definition nodes identify the assigned name. Repeated occurrences
remain.

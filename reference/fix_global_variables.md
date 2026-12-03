# Adds global variables identified at `R CMD check` to a `globals.R` file

**Deprecated since pkgtools 1.1.5.** Use
[`fix_unresolved_symbols_bulk()`](https://terminological.github.io/pkgtools/reference/fix_unresolved_symbols_bulk.md)
for function-local declarations or
[`fix_unresolved_symbols()`](https://terminological.github.io/pkgtools/reference/fix_unresolved_symbols.md)
for the editor. The legacy function retains its check-output-based
globals.R behaviour.

## Usage

``` r
fix_global_variables(pkg = ".", check)
```

## Arguments

- pkg:

  the package location (default `` `.` `` \[character\])

- check:

  the results of a
  [`devtools::check`](https://devtools.r-lib.org/reference/check.html)
  command (will check automatically if not provided)

## Value

nothing

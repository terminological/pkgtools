# Fix common source and package metadata issues in bulk

Records a Git safety point, then runs namespace qualification,
function-local unresolved-symbol declarations, non-standard-file
exclusions, Unicode string escaping and dependency updates in that
order. Uses the existing bulk fixers' default source directories and
review/confirmation rules. No R CMD check is run and no check output is
needed. Individual stages retain their own write safeguards; this is not
a transaction across the entire pipeline.

## Usage

``` r
fix_check_bulk(pkg = ".")
```

## Arguments

- pkg:

  The package to fix. (default `` `.` `` \[character\])

## Value

Invisible NULL, called for package file effects.

## Details

This replaces the former package-wide `fix_check(pkg)` call. Use
[`fix_check()`](https://terminological.github.io/pkgtools/reference/fix_check.md)
for one combined review of the active editor buffer.

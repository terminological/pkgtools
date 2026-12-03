# Qualify calls and possible function references in the editor

Uses the same discovery, warnings, review and editor-snapshot protection
as
[`fix_unqualified_fns()`](https://terminological.github.io/pkgtools/reference/fix_unqualified_fns.md),
and also qualifies unresolved bare symbols matching function exports
from `using`. Reference matching follows that package order and does not
infer whether a matching symbol is a column or a callback. Local and
base bindings remain unqualified. Package exports in public
documentation use `::`; private helper use warns and is not rewritten.

## Usage

``` r
fix_unqualified_fns_eager(using = c("stats", "utils"))
```

## Arguments

- using:

  Installed packages whose exported function names should also be
  matched against unresolved references. Use
  [`character()`](https://rdrr.io/r/base/character.html) for calls only.
  (default `` `c("stats", "utils")` `` \[character\])

## Value

Invisible NULL. Called for editor effects.

## See also

[`fix_unqualified_fns()`](https://terminological.github.io/pkgtools/reference/fix_unqualified_fns.md),
[`fix_unqualified_fns_bulk()`](https://terminological.github.io/pkgtools/reference/fix_unqualified_fns_bulk.md)

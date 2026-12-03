# Declare unresolved symbols locally in the active editor

Uses Tree-sitter to identify unresolved function-body symbols and adds a
wrapped `a = b = NULL` declaration after leading comments in their
outermost parent function. Captured parameters and enclosing assignments
remain bound. Expression bodies are wrapped in braces without changing
return semantics. A leading uncommented NULL chain is extended when
possible.

## Usage

``` r
fix_unresolved_symbols(width = .get_width())
```

## Arguments

- width:

  Maximum display width for declaration lines. A single name too long to
  fit is kept intact. Defaults to the R display-width option. (default
  `` `.get_width()` `` \[integer\])

## Value

Invisible NULL, called for editor effects.

## Details

Names are not excluded because they match exported functions: columns
such as `offset`, `mean` and `head` remain candidates. Bare callback
values such as `rnorm` are also eligible unless bound in the analyzed
scope or explicitly qualified. Actual function calls are not variable
candidates. Uses
[`filter_undefined_globals()`](https://terminological.github.io/pkgtools/reference/filter_undefined_globals.md)
with `packages = character()`. R Markdown, vignette files, globals.R,
roxygen examples/unit text and top-level expressions are left alone. No
globalVariables registration or .data rewriting is performed. Names are
static candidates; the normal merge review and editor snapshot checks
apply.

## See also

[`fix_unresolved_symbols_bulk()`](https://terminological.github.io/pkgtools/reference/fix_unresolved_symbols_bulk.md),
[`fix_unqualified_fns()`](https://terminological.github.io/pkgtools/reference/fix_unqualified_fns.md)

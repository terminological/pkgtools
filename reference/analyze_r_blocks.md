# Analyze R blocks using Tree-sitter nodes

Reports function calls and recognizable function values, binding sites,
variable uses, source directives, and syntax diagnostics. Trees retain
the source text. No analyzed code is evaluated or sourced.

## Usage

``` r
analyze_r_blocks(
  blocks,
  function_packages = c("base", "stats", "utils"),
  known_functions = character()
)
```

## Arguments

- blocks:

  A tibble produced by
  [`read_r_blocks()`](https://terminological.github.io/pkgtools/reference/read_r_blocks.md).

- function_packages:

  Package exports used to recognize functions passed as values. Explicit
  namespaces in the blocks are also consulted when the package is
  installed. These are candidate providers, not resolved imports.
  (default `` `c("base", "stats", "utils")` `` \[character\])

- known_functions:

  Additional function names to recognize as values. (default
  `` `character()` `` \[character\])

## Value

A list of tibbles named `functions`, `definitions`, `variables`,
`sources`, and `diagnostics`, plus the original `blocks`. Finding tables
retain actual Tree-sitter `node` objects and original source ranges.
Byte offsets are zero-based with exclusive ends, and lines are
one-based. Blocks containing syntax errors produce diagnostics only.
`function_evidence` distinguishes `call` syntax, `function_definition`,
`package_export`, `package_internal`, `name_catalog`, and
`unverified_namespace` references. Other findings have empty evidence.
`lexical_binding` describes binding origin, not whether a value is
callable.

## Details

Function parameters, assignments, and loop bindings provide a basic
lexical model. Binding visibility is approximated across a whole
function, without execution order or control-flow analysis. Files and
extracted blocks are independent. An unresolved name is a candidate, not
proof of a runtime error.

Value references respect the nearest lexical binding. A parameter or
other binding of unknown type is not a function merely because its name
matches a package export. Known namespaced nonfunctions appear in
`variables` with classification `namespaced_nonfunction`.

Dplyr masking and ggplot aesthetics are reported as candidates. Explicit
`.data`, `.env`, and injected expressions are distinguished. A bare
masking verb may have a different runtime binding, so its context is
marked uncertain. The results do not establish which unqualified
variables are data columns. Quoted expressions and formulas are kept out
of ordinary globals.

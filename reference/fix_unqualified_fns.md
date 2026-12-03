# Fix unqualified functions in active source pane

Interactively find and replace unqualified, e.g. `mutate(...)` calls
with fully qualified `dplyr::mutate(...)` calls. This version operates
on the currently open file in the RStudio and allows for interactive
review of the proposed changes.

## Usage

``` r
fix_unqualified_fns()
```

## Value

nothing - called for side effects

## Details

The editor buffer is analyzed using Tree-sitter, including executable R
blocks in R Markdown and roxygen examples/unit tags. Only explicit calls
are qualified; bare values passed as callbacks or defaults are left
alone. Local and base bindings remain unqualified. Package functions
remain unqualified in runtime R code, tests and unit blocks. Public
documentation (vignettes, R Markdown and examples) qualifies known
package exports with `::`; private helpers are left unchanged with
prominent warnings.

Providers are discovered from installed Depends, Imports and Suggests
plus loaded package namespaces, regardless of source context. The
examined project is read statically and never loaded. Dependency
placement is repaired separately with
[`fix_dependencies()`](https://terminological.github.io/pkgtools/reference/fix_dependencies.md).
No internal namespace operator is added.

Top-level functions defined in earlier runnable chunks of the same R
Markdown document are treated as document-local, including for later
inline R. Chunks explicitly disabled with `eval = FALSE` or
`#| eval: false` do not supply bindings. Nested/later definitions and
recursively sourced files are not inferred. Conditional execution and
dynamic options remain best effort.

Unmatched vignette calls produce one informational message per
invocation, listing distinct names. Other unresolved literal calls and
private API use in public documentation retain classed warnings with
source locations. Detailed occurrences remain in diagnostics.
Problematic expressions are unchanged; safe edits can still be reviewed.
Warnings converted to errors prevent editor updates, while vignette
informational messages do not. Computed/member calls and arbitrary
unknown bare values are not diagnosed as unresolved function names.

Unsaved editor text may differ from the file on disk. Immediately before
replacing the buffer, the original document is fetched by ID and its
path and contents must still match the starting snapshot. A changed or
unavailable document aborts the update. This check also applies in punk
mode. The source file on disk is not modified.

## Examples

``` r
if (FALSE) {
  # From within RStudio with a file open:
  fix_unqualified_fns()
}
```

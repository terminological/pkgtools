# Cycle line comments in the active RStudio editor

Expands the primary selection to whole lines and cycles each nonblank R
line independently through plain text, `# `, `#' `, and plain text
again. With no selection, uses the current line. A selection ending at
column one excludes that last row. Indentation, trailing whitespace and
blank lines are preserved.

## Usage

``` r
cycle_comments()
```

## Value

Invisible NULL, called for editor effects.

## Details

In Markdown, R Markdown and Quarto files (`.md`, `.Rmd`, `.qmd`), prose
lines instead toggle individual `<!-- text -->` comments. Inline code
remains part of prose. R code fences use the R cycle. Selected YAML,
fence delimiters, non-R or indented code blocks, and incomplete/nested
HTML comment markers produce an informative error before any edits.

The transformed lines remain selected for repeated shortcuts.
Immediately before editing, the original document ID, path, contents and
selection must still match. No code is evaluated and no file is saved.
Registered as the non-interactive **Cycle comments** RStudio addin.

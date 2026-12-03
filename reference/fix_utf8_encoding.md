# Escape Unicode string literals in the active editor

Parses the current editor buffer and replaces non-ASCII characters in R
string literals with portable Unicode escapes. Includes executable R
Markdown chunks and inline R, and roxygen examples/unit code. Prose,
YAML, non-R fences, comments, roxygen descriptions and identifiers are
preserved.

## Usage

``` r
fix_utf8_encoding()
```

## Value

Invisible NULL, called for editor effects.

## Details

Raw strings are converted to ordinary quoted strings when necessary.
Parsed string values and physical line counts are preserved; source is
never evaluated. This is not an encoding converter or a transliterator,
and does not guarantee that an entire file becomes ASCII. Code comments
may still need editorial cleanup for portability.

Vignette prose should remain UTF-8, with the encoding declared in the
package DESCRIPTION or vignette metadata. R Unicode escapes belong in
code strings, not prose. See the R manual's sections on [encoding
issues](https://cran.r-project.org/doc/manuals/R-exts.html#Encoding-issues)
and [vignette
encodings](https://cran.r-project.org/doc/manuals/R-exts.html#Encodings-and-vignettes).

Uses the normal merge review and rejects editor changes made during
review. The buffer may differ from the saved file. Malformed code aborts
planning. Previous package-wide callers should use
[`fix_utf8_encoding_bulk()`](https://terminological.github.io/pkgtools/reference/fix_utf8_encoding_bulk.md).

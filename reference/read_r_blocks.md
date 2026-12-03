# Read R source blocks with their original locations

Reads R files, roxygen `@examples` and `@unit` bodies, fenced R Markdown
chunks (including `eval = FALSE`), and inline R. Code is parsed, never
evaluated. Markdown prose, non-R fences and YAML front matter are
excluded.

## Usage

``` r
read_r_blocks(paths)
```

## Arguments

- paths:

  Files or project directories to read.

## Value

A tibble with `block_id`, `path`, `kind`, `label`, `code`,
`source_lines`, `source_columns`, `line_bytes`, and `tree`. Mapping
columns are lists. Lines are one-based. Columns and file offsets are
zero-based UTF-8 bytes. Source ranges use exclusive end positions.

## Details

R files yield one whole-file block plus separate roxygen blocks.
Whole-file trees retain roxygen as comments, so their identifiers are
not counted twice. Each block has its own tree and lexical context. A
directory input discovers R and Rmd files recursively, excluding hidden
directories, renv, and packrat.

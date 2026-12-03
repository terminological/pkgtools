# Apply an analyzed changeset to source lines for review

Validates all anchors before applying any edits and returns line vectors
for
[`merge_code()`](https://terminological.github.io/pkgtools/reference/merge_code.md).
No files are written. Source is freshly parsed using the R, roxygen and
R Markdown extraction infrastructure, without evaluating code.

## Usage

``` r
apply_source_changes(changeset, code = NULL, file = NULL)
```

## Arguments

- changeset:

  A data frame with `start_line`, `start_column`, `end_line`,
  `end_column`, `start_byte`, `end_byte`, and a `node` list column from
  analysis, plus scalar character `replace` values, which may contain
  newlines.

- code:

  A character vector of source lines, possibly containing embedded
  newlines. A single existing file path is also accepted. Supply either
  `code` or `file`. (default `` `NULL` `` \[NULL\])

- file:

  An existing source file, read using
  [`readr::read_lines()`](https://readr.tidyverse.org/reference/read_lines.html).
  (default `` `NULL` `` \[NULL\])

## Value

A list with `new` and `old` character vectors of normalized lines. Blank
lines are retained; entirely empty text is
[`character()`](https://rdrr.io/r/base/character.html). A file's final
line terminator follows `read_lines()` semantics. No-op sets return
identical vectors. Multiline extracted nodes that omit original document
wrappers cannot anchor a different original-file slice.

## Details

Lines are one-based, columns are zero-based UTF-8 bytes, and ends are
exclusive, as in
[`analyze_r_blocks()`](https://terminological.github.io/pkgtools/reference/analyze_r_blocks.md).
Original absolute byte positions may include CRLF separators; editing
offsets are recomputed from line/column positions after normalizing
newlines. Both selected text and parsed node type/range must match.
Overlapping changes are rejected.

Edits are assembled from last to first using the original positions.
`replace = ""` deletes the anchor. To insert beside an anchor, include
its text in the replacement. An empty anchor is allowed only for
entirely empty input with one changeset row and all six position columns
zero; `node` may then be NULL or an empty Tree-sitter node. Replacement
syntax is not required to parse: the result is intended for review
before writing.

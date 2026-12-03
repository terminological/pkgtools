# Bulk Fixes for Package Development

Running `R CMD check` on a package often reveals the same categories of
issues: unqualified function calls, missing namespace imports,
undeclared global variables, non-ASCII characters, and non-standard
files. `pkgtools` provides automated fixes for these common problems.

This vignette explains the fix functions, how they work, and best
practices for using them in your development workflow.

## The Automated Fix Pipeline

[`pkgtools::fix_check_bulk()`](https://terminological.github.io/pkgtools/reference/fix_check_bulk.md)
is a convenience function that runs all fixes in sequence:

``` r

pkgtools::fix_check_bulk()
```

This calls, in order:

1.  [`fix_unqualified_fns_bulk()`](https://terminological.github.io/pkgtools/reference/fix_unqualified_fns_bulk.md)
    — add safe namespace prefixes and warn about unresolved/private API
    use
2.  [`fix_unresolved_symbols_bulk()`](https://terminological.github.io/pkgtools/reference/fix_unresolved_symbols_bulk.md)
    — declare unresolved names inside functions
3.  [`fix_non_standard_files()`](https://terminological.github.io/pkgtools/reference/fix_non_standard_files.md)
    — update `.Rbuildignore`
4.  [`fix_utf8_encoding_bulk()`](https://terminological.github.io/pkgtools/reference/fix_utf8_encoding_bulk.md)
    — escape Unicode in R string literals
5.  [`fix_dependencies()`](https://terminological.github.io/pkgtools/reference/fix_dependencies.md)
    — fix Imports/Suggests in `DESCRIPTION`

Qualification leaves DESCRIPTION untouched; dependency placement is
repaired by the final dependency pass. Private API calls in
documentation and unmatched calls outside vignettes warn with locations.
Vignettes resolve earlier chunk functions and summarize remaining
unmatched names once per invocation. Problematic expressions remain
unchanged; no internal namespaces are inserted.

All passes inspect source or package files directly; the pipeline does
not run `R CMD check`. Run
[`qcheck()`](https://terminological.github.io/pkgtools/reference/qcheck.md)
separately when you want to validate the results. The individual stages
retain their own review and write safeguards; the pipeline is not one
transaction across all stages.

## Safety First: Git Backups

All bulk fix functions follow the same safety pattern:

1.  **Commit** any pending changes before modifying files
2.  **Record** the commit hash in an internal undo stack
3.  **Ask** for confirmation before making changes (in interactive mode)

This means you can always undo a bulk fix operation.

``` r

# Roll back to the state before the last pkgtools operation:
pkgtools::undo()

# To redo the changes:
gert::git_stash_pop()
```

## Fix Unqualified Function Names

### The Problem

R package development requires fully qualified function calls when
referencing functions from imported packages. Without the prefix,
`R CMD check` reports “no visible binding for global variable” warnings.

``` r

# Problem: unqualified
filter(data, x > 1)
mutate(data, y = x * 2)

# Fix: qualified
dplyr::filter(data, x > 1)
dplyr::mutate(data, y = x * 2)
```

### The Fix

``` r

pkgtools::fix_unqualified_fns_bulk(
  pkg = ".",
  rDirectories = c("R", "tests/testthat", "vignettes"),
  prioritise = c("dplyr", "rlang", "stringr", "forcats", "ggplot2",
                 "purrr", "tidyr", "readr", "stats", "utils"),
  using = c("stats", "utils")
)
```

This function:

1.  **Parses** source blocks using Tree-sitter and finds explicit calls
    plus possible exported-function references from `using`.
2.  **Resolves** call providers from installed dependency packages and
    loaded namespaces, while reference providers follow the order in
    `using`.
3.  **Plans and validates** node replacements before confirmation, then
    records a Git safety point and checks file snapshots before writing.
4.  **Reports** each file’s original/planned contents, matching
    occurrences and structured diagnostics for unresolved calls or
    private API use.

Local and base functions remain unqualified. Package functions remain
unqualified in runtime R code, tests and unit blocks. Public
documentation uses `pkg::function()` for known exports; private helpers
remain unchanged with prominent warnings. Internal namespace operators
are never inserted. Unresolved calls outside vignettes warn; unmatched
vignette names use one informational summary after resolving earlier
chunk functions. DESCRIPTION is unchanged; run
[`fix_dependencies()`](https://terminological.github.io/pkgtools/reference/fix_dependencies.md)
afterward. Use `using = character()` to disable reference matching. The
editor equivalents are
[`fix_unqualified_fns()`](https://terminological.github.io/pkgtools/reference/fix_unqualified_fns.md)
for calls only and
[`fix_unqualified_fns_eager()`](https://terminological.github.io/pkgtools/reference/fix_unqualified_fns_eager.md)
for selected references too.

### Handling Priorities

When a function name exists in multiple packages (e.g.,
[`lag()`](https://rdrr.io/r/stats/lag.html) is in both `stats` and
`dplyr`), explicit calls use the existing provider lookup over installed
dependencies and loaded namespaces. Base bindings are excluded, and
current-package bindings are handled before external providers. The
lookup prefers utils and the preferred package group over remaining
providers; within the preferred group, its legacy ordering currently
follows discovery order. Utils functions can receive a namespace prefix.

Reference candidates are independent of that lookup: they use exactly
the packages in `using`, in the supplied order.

### Interactive vs Bulk Mode

The interactive version,
[`fix_unqualified_fns()`](https://terminological.github.io/pkgtools/reference/fix_unqualified_fns.md),
operates on the currently open file in RStudio and uses the
[`merge_code()`](https://terminological.github.io/pkgtools/reference/merge_code.md)
gadget for visual review of changes. The bulk version modifies files
directly (after confirmation).

## Fixing Dependencies

### The Problem

`R CMD check` reports:

- “imports not declared from: `package`” — a package is used but not
  listed in `Imports` or `Suggests`
- “not imported from: `package`” — a package is listed but not used

### The Fix

``` r

# Run with automatic check:
pkgtools::fix_dependencies()

# Or with existing check output:
check <- qcheck()
pkgtools::fix_dependencies(check = check)
```

This function:

1.  **Parses** the check output for import-related messages
2.  **Extracts** the package names from warning/note text
3.  **Removes** unnecessary packages from `DESCRIPTION`
4.  **Adds** missing packages to `Imports`
5.  **Writes** the updated `DESCRIPTION` file

### Unicode in Check Output

The function handles the curly quotes (`` `package` ``) that appear in
`R CMD check` output by using Unicode-aware regex patterns.

## Fixing Global Variables

### The Problem

`R CMD check` reports:

    for global variable 'myvar'

A symbol is used in a function without a known parameter, local
assignment, or enclosing binding. Data-mask column names are a common
source.

### The Fix

``` r

# Review declarations in the current editor buffer:
pkgtools::fix_unresolved_symbols(width = 80)

# Or plan declarations across package R files and tests:
pkgtools::fix_unresolved_symbols_bulk(width = 80)
```

The fixers add a declaration inside the outermost function, after any
leading comments. For example:

``` r

subset_rows <- function(data) {
  # Names supplied by the data mask:
  myvar = other_var = NULL
  dplyr::filter(data, myvar > other_var)
}
```

Long assignment chains wrap to the chosen width. Nested functions share
a single declaration in their outermost parent, while captured
parameters and existing local assignments are excluded.
Expression-bodied functions gain braces when needed. Repeated runs are
no-ops; a leading uncommented NULL chain can be extended with new names.

Vignettes and R Markdown are skipped even when their directories are
selected. Roxygen example/unit text, top-level expressions and globals.R
are also left alone. No global registry or `.data` pronoun rewriting is
used. Names matching exported functions are not excluded: columns such
as `offset`, `head` and `mean` are included when unresolved. Bare
callback values such as `rnorm` are also eligible unless locally/package
bound or explicitly qualified; actual function calls and qualified
values such as [`stats::rnorm`](https://rdrr.io/r/stats/Normal.html) are
not variable candidates. Review the edits and use tests to assess any
names resolved dynamically.

[`fix_global_variables()`](https://terminological.github.io/pkgtools/reference/fix_global_variables.md)
is deprecated. It retains its legacy check-output and globals.R
behaviour for existing callers; new workflows use the local fixers.

## Fixing Non-Standard Files

### The Problem

`R CMD check` reports:

    found at top level: `mydir`
    hidden files and directories: `.svn`

These are files or directories that `R CMD build` would try to include
in the package but shouldn’t be.

### The Fix

``` r

pkgtools::fix_non_standard_files()
```

This function:

1.  **Scans** the package using a fixed allowlist of standard top-level
    files and directories, without running a build or check.
2.  **Finds** other top-level entries and hidden entries inside standard
    directories. Ordinary nested resources and standard hidden controls
    are kept.
3.  **Adds** escaped, anchored paths to `.Rbuildignore`, preserving
    existing entries and respecting their case-insensitive Perl regular
    expressions.
4.  **Skips** already excluded directories and directory symlinks.
    Repeated calls leave `.Rbuildignore` untouched unless new exclusions
    are needed.

The old `check` argument is accepted for compatibility and ignored.

Example `.Rbuildignore`:

    ^mydir$
    ^\.svn$
    ^\.git$

## Fixing UTF-8 Encoding

### The Problem

`R CMD check` reports:

    non-ASCII characters: 'file.R'

This means the file contains characters outside the ASCII range, which
can cause portability issues.

### The Fix

``` r

pkgtools::fix_utf8_encoding()       # current editor buffer, with merge review
pkgtools::fix_utf8_encoding_bulk()  # R, tests/testthat and vignettes
```

Both functions parse source on demand and escape non-ASCII characters
only inside R string literals, using `\uXXXX` or `\UXXXXXXXX`. They do
not run `R CMD check`. Raw strings are converted to ordinary quoted
strings when needed, with the same parsed value. R Markdown chunks and
inline R, plus roxygen examples and unit blocks, are included.

Vignette prose, YAML metadata, non-R code fences, code comments and
roxygen prose are preserved. Keep prose in UTF-8 and declare
`Encoding: UTF-8` in DESCRIPTION or `%\VignetteEncoding{UTF-8}` in
vignette metadata. R Unicode escapes are for character strings, not
documentation text. For PDF output, the LaTeX engine and fonts must
support the characters used. R recommends avoiding non-ASCII code
comments; those require editorial cleanup rather than string escaping.
Non-ASCII identifiers are also left alone.

See [Writing R Extensions: encoding
issues](https://cran.r-project.org/doc/manuals/R-exts.html#Encoding-issues)
and [vignette
encodings](https://cran.r-project.org/doc/manuals/R-exts.html#Encodings-and-vignettes).

The editor version uses unsaved contents and rejects changes to the
buffer made during review. Bulk mode returns a per-file plan, asks
before writing, records a Git safety point, and rejects stale source. If
a write fails, earlier writes are restored. It does not modify
DESCRIPTION or vignette metadata. Existing package-wide calls must use
`fix_utf8_encoding_bulk(pkg)` rather than passing `pkg` or check results
to the editor action.

## Interactive Fixing

### Per-File Fixing

For one combined review of the current editor buffer, run:

``` r

pkgtools::fix_check()
```

It qualifies explicit calls, adds function-local NULL declarations where
eligible, and escapes Unicode strings. Each pass sees the preceding
pass’s proposed text, then one merge review presents the complete result
against the original buffer. Cancel to keep the original; if the editor
changes during review, the update aborts. Unsaved buffers are supported.
This action changes only editor text: saving, `.Rbuildignore`,
dependencies and Git commits belong to separate workflows. Vignettes
retain prose and skip NULL declarations.

The same action is available as the **Fix current file** RStudio addin.
Previous package-wide `fix_check(pkg)` calls should become
`fix_check_bulk(pkg)`.

For individual files, use the interactive version:

``` r

pkgtools::fix_unqualified_fns()
```

This function:

1.  **Reads** the current file from the RStudio source editor
2.  **Proposes** changes (adding namespace prefixes)
3.  **Launches** the
    [`merge_code()`](https://terminological.github.io/pkgtools/reference/merge_code.md)
    gadget for visual review
4.  **Applies** the merged result back to the editor

### Merge Code Gadget

The
[`merge_code()`](https://terminological.github.io/pkgtools/reference/merge_code.md)
function provides an interactive three-panel diff viewer:

- **Left panel**: the original code
- **Right panel**: the suggested changes
- **Middle panel**: the merged result

Buttons: - **Save**: accept the current middle-panel content - **Accept
all**: accept the right-panel content - **Cancel**: revert to the
original

This is used by several pkgtools functions: -
[`fix_unqualified_fns()`](https://terminological.github.io/pkgtools/reference/fix_unqualified_fns.md) -
[`merge_code()`](https://terminological.github.io/pkgtools/reference/merge_code.md)
(directly) -
[`what_has_changed()`](https://terminological.github.io/pkgtools/reference/what_has_changed.md) -
[`use_template()`](https://terminological.github.io/pkgtools/reference/use_template.md)
(when overwriting existing files)

### Customising the Gadget

``` r

merged <- pkgtools::merge_code(
  old = "original code",
  new = "suggested code",
  old = "original code",
  value = "current content",
  lhs = "Original",
  rhs = "Suggested",
  accept = "Save",
  rhs_accept = "Accept all",
  mode = "r"  # or "markdown", "yaml"
)
```

## Quick Check Without Running Code

[`qcheck()`](https://terminological.github.io/pkgtools/reference/qcheck.md)
runs `R CMD check` with `--no-examples --no-tests --ignore-vignettes`,
which catches structural issues without executing code:

``` r

check <- pkgtools::qcheck()
```

This is useful for:

- **Fast feedback** during development (no test execution)
- **CI pipelines** where tests are run separately
- **Debugging** import/namespace issues before running tests

The function also optionally runs:

- [`spelling::spell_check_package()`](https://docs.ropensci.org/spelling/reference/spell_check_package.html)
  (if spelling is installed)
- [`urlchecker::url_check()`](https://urlchecker.r-lib.org/reference/url_check.html)
  (if urlchecker is installed)

## Workflow Example

A typical fix workflow might look like:

``` r

# 1. Make some changes to your package
# 2. Run automated fixes
pkgtools::fix_check_bulk()

# 3. If something went wrong, undo
pkgtools::undo()
gert::git_stash_pop()

# 4. Or continue with targeted fixes
pkgtools::fix_unqualified_fns_bulk()
pkgtools::fix_dependencies()
pkgtools::fix_unresolved_symbols_bulk()

# 5. Verify with qcheck
pkgtools::qcheck()

# 6. If all good, commit and push
gert::git_add(".")
gert::git_commit("fix package linting issues")
```

## Comparing with `devtools::document()`

[`devtools::document()`](https://devtools.r-lib.org/reference/document.html)
handles roxygen2-based documentation but does **not** fix code-level
issues. `pkgtools`’s fix functions are complementary:

| Tool | Fixes | Documentation |
|----|----|----|
| [`devtools::document()`](https://devtools.r-lib.org/reference/document.html) | No | Yes (Rd files) |
| [`pkgtools::fix_check_bulk()`](https://terminological.github.io/pkgtools/reference/fix_check_bulk.md) | Yes | No |
| [`pkgtools::fix_unqualified_fns_bulk()`](https://terminological.github.io/pkgtools/reference/fix_unqualified_fns_bulk.md) | Yes | No |

Use both in your workflow:

``` r

pkgtools::fix_check_bulk()    # fix code issues
devtools::document()     # regenerate documentation
```

## Common Pitfalls

### Multiple Packages with Same Function Name

If [`lag()`](https://rdrr.io/r/stats/lag.html) exists in both `stats`
and `dplyr`, the `prioritise` parameter controls which is used. Adjust
this list for your project’s dependencies:

``` r

pkgtools::fix_unqualified_fns_bulk(
  prioritise = c("dplyr", "tidyr", "purrr", "stats", "utils")
)
```

### Comments and Strings

The unqualified function finder uses regex, not parsing, so it may
occasionally match function names in comments or strings. Review the
proposed changes carefully.

### Non-ASCII in Different Encodings

The UTF-8 fixer assumes files are encoded as UTF-8. If your files use a
different encoding, the escaping may not produce correct results.
Convert files to UTF-8 first.

### Globals in S3 Methods

S3 methods are ordinary function bodies for the local declaration pass.
Dynamic dispatch and externally supplied bindings still need review;
inspect remaining check output and exercise the methods in tests.

## Related Functions

| Function | Purpose |
|----|----|
| [`fix_check_bulk()`](https://terminological.github.io/pkgtools/reference/fix_check_bulk.md) | Run package fixes in sequence |
| [`fix_check()`](https://terminological.github.io/pkgtools/reference/fix_check.md) | Review combined fixes in the active editor |
| [`fix_unqualified_fns_bulk()`](https://terminological.github.io/pkgtools/reference/fix_unqualified_fns_bulk.md) | Add namespace prefixes |
| [`fix_unqualified_fns()`](https://terminological.github.io/pkgtools/reference/fix_unqualified_fns.md) | Interactive per-file fixing |
| [`fix_dependencies()`](https://terminological.github.io/pkgtools/reference/fix_dependencies.md) | Fix Imports/Suggests |
| [`fix_unresolved_symbols()`](https://terminological.github.io/pkgtools/reference/fix_unresolved_symbols.md) | Review local declarations in the editor |
| [`fix_unresolved_symbols_bulk()`](https://terminological.github.io/pkgtools/reference/fix_unresolved_symbols_bulk.md) | Add function-local NULL declarations |
| [`fix_global_variables()`](https://terminological.github.io/pkgtools/reference/fix_global_variables.md) | Deprecated registry-based legacy helper |
| [`fix_utf8_encoding()`](https://terminological.github.io/pkgtools/reference/fix_utf8_encoding.md) | Escape Unicode strings in the current editor |
| [`fix_utf8_encoding_bulk()`](https://terminological.github.io/pkgtools/reference/fix_utf8_encoding_bulk.md) | Escape Unicode strings across source directories |
| [`fix_non_standard_files()`](https://terminological.github.io/pkgtools/reference/fix_non_standard_files.md) | Update .Rbuildignore |
| [`qcheck()`](https://terminological.github.io/pkgtools/reference/qcheck.md) | Quick check without running code |
| [`undo()`](https://terminological.github.io/pkgtools/reference/undo.md) | Roll back last pkgtools operation |

## Funding

The authors gratefully acknowledge the support of the UK Research and
Innovation AI programme of the Engineering and Physical Sciences
Research Council [EPSRC grant
EP/Y028392/1](https://gtr.ukri.org/projects?ref=EP%2FY028392%2F1).

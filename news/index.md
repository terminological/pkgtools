# Changelog

## pkgtools 1.2.1

- Generate `@unit` test files under the package’s `tests/testthat`
  directory on Windows and when the package is nested under a directory
  named `R`.
- Make package checks independent of the runner’s Git identity and
  source checkout layout.

## pkgtools 1.2.0

### Namespace qualification and diagnostics

- Function-call qualification searches installed Depends, Imports and
  Suggests and loaded package namespaces in every source context.
  Dependency type does not restrict provider discovery; eager
  bare-reference matching remains restricted to the packages supplied in
  `using`.
- Public documentation qualifies current-package exports with `::`.
  Private package API use in vignettes and examples produces prominent,
  located warnings and remains unchanged. No internal namespace
  operators are inserted. Private helpers remain valid and unqualified
  in package code, tests and `@unit` blocks.
- Unresolved literal calls outside vignettes produce classed warnings.
  Bulk reports retain structured diagnostics, including when no safe
  edits are available. Editor updates retain snapshot protection in
  normal and punk modes.
- Vignettes resolve top-level functions defined in earlier runnable
  chunks of the same document, including calls from inline R. Explicit
  `eval = FALSE` chunks do not supply bindings. Remaining unmatched
  vignette names produce one deduplicated informational message per
  invocation, retaining all locations in diagnostics. Recursive
  [`source()`](https://rdrr.io/r/base/source.html) resolution remains
  deferred.
- Namespace qualification leaves DESCRIPTION unchanged. Run
  [`fix_dependencies()`](https://terminological.github.io/pkgtools/reference/fix_dependencies.md)
  afterward to repair Imports/Suggests placement;
  [`fix_check_bulk()`](https://terminological.github.io/pkgtools/reference/fix_check_bulk.md)
  runs these passes in sequence without invoking R CMD check.

### Local declarations and formatting

- [`style_text()`](https://terminological.github.io/pkgtools/reference/style_text.md)
  converts local `<-` assignments to `=` by default. Set
  `options(pkgtools.equals_for_assigment = FALSE)` to preserve
  assignment operators. Superassignment (`<<-`) is unchanged.
- Unresolved-symbol fixers no longer exclude variables merely because
  their names match exported base/stats/utils functions. Columns such as
  `offset`, `mean` and `head`, and unresolved bare callback values,
  remain eligible for local NULL declarations. Actual scope bindings,
  function calls and qualified values remain protected; eager
  qualification is unchanged.
- Formatting and declaration wrapping use `pkgtools.width` when set,
  then the RStudio margin preference, with a fallback to the smaller of
  80 and R’s display width. The preference lookup handles unavailable
  editor preferences.
- Standalone dependency-version parsing returns consistent character
  columns for versioned and unversioned dependencies.

### Maintenance and documentation

- Removed the unused testthat namespace import, keeping testthat in
  Suggests. Dependency inference’s general lack of NAMESPACE import
  inspection remains a documented follow-up.
- Removed the unused hidden `.Rbuildignore` from the defective package
  fixture.
- Documented `generate_icon(image_background = ...)`.
- Generated website files in `docs/` are no longer tracked. The standard
  pkgdown GitHub Action builds the site and publishes it to `gh-pages`,
  retaining local builds for previews.
- Declared British English in package metadata and simplified CI to
  current R release checks on macOS/Windows and release/development
  checks on Linux.

## pkgtools 1.1.6

- Magick hex labels now use measured text bounds and rotated
  justification offsets to match ggplot placement. Both generator paths
  use the requested DPI and inner frame radius.
- Hex annotations accept `vertex` (top vertex is 1, then clockwise), and
  [`generate_icon()`](https://terminological.github.io/pkgtools/reference/generate_icon.md)
  accepts `label_vertex`, with text following neighbour chords.

## pkgtools 1.1.5

- Added the
  [`cycle_comments()`](https://terminological.github.io/pkgtools/reference/cycle_comments.md)
  RStudio addin: cycle plain, regular and roxygen comments in R, or
  toggle line-by-line HTML comments in Markdown prose.

- [`fix_check()`](https://terminological.github.io/pkgtools/reference/fix_check.md)
  is now an editor action and RStudio addin, combining source fixes into
  one guarded review. Package-wide callers should use
  `fix_check_bulk(pkg)`, which no longer runs R CMD check.

- Split Unicode fixing into editor
  [`fix_utf8_encoding()`](https://terminological.github.io/pkgtools/reference/fix_utf8_encoding.md)
  and package-wide
  [`fix_utf8_encoding_bulk()`](https://terminological.github.io/pkgtools/reference/fix_utf8_encoding_bulk.md).
  Both parse strings directly without a check, preserve their values
  (including raw strings), and leave vignette prose, documentation and
  comments unchanged.
  [`fix_check_bulk()`](https://terminological.github.io/pkgtools/reference/fix_check_bulk.md)
  uses the bulk action.

- [`fix_non_standard_files()`](https://terminological.github.io/pkgtools/reference/fix_non_standard_files.md)
  now scans against a fixed package-file allowlist and adds extras to
  `.Rbuildignore` without running a package build or check. Existing
  patterns are respected and repeated runs do not rewrite the file.

- Added editor and bulk
  [`fix_unresolved_symbols()`](https://terminological.github.io/pkgtools/reference/fix_unresolved_symbols.md)
  fixers that insert wrapped function-local NULL declarations, including
  nested-function globals. Vignettes, R Markdown and globals.R are
  excluded. Deprecated
  [`fix_global_variables()`](https://terminological.github.io/pkgtools/reference/fix_global_variables.md);
  [`fix_check()`](https://terminological.github.io/pkgtools/reference/fix_check.md)
  now uses the replacement before checking rewritten source.

- Added `fix_unqualified_fns_eager(using = c("stats", "utils"))` for
  selected exported-function references alongside calls. Vignette
  qualification now includes current-package public and private
  functions. Bulk qualification uses the same framework and `using`
  argument, with snapshot checks and rollback.

- Single-file
  [`fix_unqualified_fns()`](https://terminological.github.io/pkgtools/reference/fix_unqualified_fns.md)
  now uses Tree-sitter call candidates and validated changesets against
  the editor buffer. It rechecks the original document before
  replacement and aborts if its text or identity changed.

- Added internal
  [`apply_source_changes()`](https://terminological.github.io/pkgtools/reference/apply_source_changes.md)
  to validate analysis-derived edits and prepare `new`/`old` line
  vectors for merge review without writing files.

- Standalone YAML now accepts `suggests:`. Package R imports place those
  dependencies in Suggests; vignette imports treat both metadata fields
  as Suggests requirements.

- Added Tree-sitter source extraction and analysis with original file
  ranges and node objects for functions, bindings, globals, and source
  directives.

- Function-reference detection now respects nearer lexical bindings,
  keeps known namespaced nonfunctions in variable findings, and reports
  `function_evidence` separately from binding classification.

- Added internal filters for package function definitions and
  unqualified function findings, with independent base and package
  inclusion flags. Locally resolved bindings are always excluded from
  qualification candidates.

- Added separate internal extractors for definitions/calls, possible
  function references matching selected package exports, and remaining
  function-body globals. These do not infer data masks or rewrite
  source.

- Added
  [`use_standalone_vignette()`](https://terminological.github.io/pkgtools/reference/use_standalone_vignette.md)
  to import standalone helpers into `vignettes/` and generate their
  setup script.

- Added
  [`geom_hexagon()`](https://terminological.github.io/pkgtools/reference/geom_hexagon.md)
  and
  [`generate_icon()`](https://terminological.github.io/pkgtools/reference/generate_icon.md)
  for package logos with ggplot or local image artwork, including
  preview controls, README and favicon updates.

## pkgtools 1.1.4

- Deprecated
  [`install_cli()`](https://terminological.github.io/pkgtools/reference/install_cli.md)
  and
  [`migrate_to_pins()`](https://terminological.github.io/pkgtools/reference/migrate_to_pins.md)
  through lifecycle.
- Grouped the three RStudio addins in the function reference.

## pkgtools 1.1.3

- [`set_renv_repos()`](https://terminological.github.io/pkgtools/reference/set_renv_repos.md)
  requires named repository URLs.
- [`style_text()`](https://terminological.github.io/pkgtools/reference/style_text.md)
  preserves assignment operators by default. Set
  `options(pkgtools.equals_for_assigment = TRUE)` to convert `<-` to
  `=`.
- [`standalone_snapshot()`](https://terminological.github.io/pkgtools/reference/standalone_snapshot.md)
  is now internal. Its RStudio addin is still available.
- Deprecated
  [`doc_formals()`](https://terminological.github.io/pkgtools/reference/doc_formals.md)
  in favour of automatic default documentation for `@param`. The
  deprecated helper returns an empty string for absent formals.
- Standalone metadata accepts `imports: []`. Inherited help displays the
  text label for lifecycle badges.

## pkgtools 1.1.2

- Deprecated
  [`unstable()`](https://terminological.github.io/pkgtools/reference/unstable.md)
  through lifecycle. It now detects packages that have never been
  installed.
- Fixed filenames for remote standalone imports and temporary
  DESCRIPTION cleanup after failed documentation.
- Fixed Unicode escaping for supplementary characters, package check
  diagnostics, and the getting-started and standalone guides.

## pkgtools 1.1.0

### New features

- `@param` tags are now automatically annotated with the parameter’s
  default value when the `pkgtools_rd` roclet is registered (e.g. via
  [`use_pkgtools()`](https://terminological.github.io/pkgtools/reference/use_pkgtools.md)).
  Parameters without defaults are left unchanged, so the only
  documentation diff on first regeneration is the added annotations. For
  multi-object topics (e.g. S3 methods) the annotation is only added
  when all objects agree on the default.
- `@dparam` is now a deprecated alias of `@param` (identical behaviour);
  migrate existing `@dparam` tags to `@param`. `@dparam` will be removed
  in pkgtools 2.0.

### Fixed

- [`doc_formals()`](https://terminological.github.io/pkgtools/reference/doc_formals.md)
  could return a multi-line string for long default values
  ([`format()`](https://rdrr.io/r/base/format.html) wraps at 80
  columns); it now returns a single line.

## pkgtools 1.0.0

### Breaking changes

- **`@unit` test file generation now requires the new `pkgtools_unit`
  roclet.** Generation previously happened as a side effect of the rd
  roclet’s `roxy_tag_rd.roxy_tag_unit` tag method; it is now a dedicated
  roclet that runs in roxygen2’s output phase. Register it via
  `Roxygen: list(..., roclets = c("collate", "pkgtools_rd", "pkgtools_unit", "namespace"))`
  in DESCRIPTION, or simply run
  [`use_pkgtools()`](https://terminological.github.io/pkgtools/reference/use_pkgtools.md)
  on your package to update the Roxygen field. Packages that do not
  register the roclet will silently stop regenerating their
  `tests/testthat/test-unit-*.R` files on
  [`document()`](https://terminological.github.io/pkgtools/reference/document.md).
- `use_unit_test()` has been renamed
  [`use_pkgtools()`](https://terminological.github.io/pkgtools/reference/use_pkgtools.md)
  and now also registers the `pkgtools_rd` and `pkgtools_unit` roclets.

### New features

- `@noRd` functions with `@unit` tags now get test files generated. The
  old tag-based approach could not see `@noRd` blocks (roxygen2 skips
  them before tag methods run); the roclet iterates parsed blocks
  directly.
- `pkgtools_unit` implements `roclet_clean()`, so `clean = TRUE`
  document runs remove generated `test-unit-*.R` files and the metadata
  CSV before regenerating.
- `unit-test-metadata.csv` now stores home-relative paths instead of
  absolute ones, so it is portable across machines.

### Fixed

- Malformed `@unit` blocks in the `import-standalone-*.R` files: stray
  source header lines (title + `@noRd`) that had been appended inside
  the `@unit` body made the tag value unparseable R, aborting
  [`document()`](https://terminological.github.io/pkgtools/reference/document.md)
  when the affected topics were (re)generated. The `@noRd` tags were
  moved above the `@unit` tag.

## pkgtools 0.3.0

- Added comprehensive unit test suite (211 tests) covering exported and
  internal functions.
- Added `@design/queries.md` documenting design expectation
  vs. implementation gaps.
- Improved roxygen documentation across all R source files with typos
  fixes, `@concept` tags, `@return` corrections, `@examples`, and
  `@noRd` annotations for internal functions.
- Added vignette article documenting RStudio addins and keyboard
  shortcut bindings: `rstudio-addins.Rmd`
  - Execute commented code (`Ctrl+Enter` by convention)
  - Hash-based snapshot test case generation (`Ctrl+P`)
  - Equality-based test case generation (`Ctrl+O`)
- Added vignette: `getting-started.Rmd` — overview and decision guide
  for pkgtools workflows.
- Added vignette: `standalone-files.Rmd` — standalone file management
  deep-dive.
- Added vignette: `bulk-fixes.Rmd` — bulk linting and fixes deep-dive.
- Grouped all 4 vignettes under a “Guides” section in `_pkgdown.yml`.
- Updated `_pkgdown.yml` with new article navigation and reference
  grouping by `@concept` tags.
- Added hex sticker: `inst/hexsticker/hex-sticker.png` (600×600,
  “Subtle” design).
- Moved templates from `data_documentation.R` to `R/templates-data.R` to
  avoid roxygen2 parsing issues with whisker template strings.
- Added `.env` and `updated` to
  [`utils::globalVariables()`](https://rdrr.io/r/utils/globalVariables.html)
  to suppress “no visible binding” notes.
- Added `.Rprofile` with `jquerylib` patch for
  [`pkgdown::build_site()`](https://pkgdown.r-lib.org/reference/build_site.html)
  when `libjs-jquery` is not installed on the system.
- Added `.Rbuildignore` entries for sandbox artifacts and non-standard
  files.
- Moved `knitr` and `ggplot2` from Imports to Suggests (used only in
  vignettes and examples).

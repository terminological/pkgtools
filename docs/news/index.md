# Changelog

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

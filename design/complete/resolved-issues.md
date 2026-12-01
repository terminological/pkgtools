# Resolved Issues

## Function-reference candidates included locally bound nonfunctions

**Resolved in the working tree, 2026-11-30.** Function value detection now
stops at the nearest lexical binding before considering export-name or
caller-supplied candidates. A nearer unknown parameter or nonfunction no
longer inherits an enclosing function's identity. Mixed function/nonfunction
definitions in the same scope are conservatively treated as unknown.

Known namespaced nonfunctions are recorded in `variables`, while namespace
references that cannot be checked retain explicit uncertainty. Actual call
positions remain function findings regardless of whether they would succeed
at runtime. The new `function_evidence` column distinguishes call syntax,
function definitions, package functions, name catalogs, and unverified
namespace references independently of binding classification.

Regression tests reproduced the failures before implementation and now pass.
In `R/codemirror5-diff.R`, `css` and `mode` remain bound variables,
`shiny::tags` is a namespaced nonfunction, and `server` retains a function
reference supported by `function_definition` evidence.

## 1. `doc_formals()` returns a multi-line string for long defaults (fixed 2026-09-08)

**Status: fixed** (one-line fix, flagged for user awareness — pre-existing bug
surfaced by the @param default-annotation feature).

`doc_formals()` computed `src = format(.call_x)`; `format()` wraps long calls
at 80 columns, so a long default value (e.g. a multi-line call in
`R/use_template.R`) made `doc_formals()` return a **character vector** instead
of a single string. The new `add_param_defaults()` hook assumed a scalar and
aborted `document()` with `the condition has length > 1`.

**Fix applied:** `src = paste(format(.call_x), collapse = " ")` in
`R/doc_formals.R` (root cause; protects every caller, including the old
manual `r doc_formals(...)` workflow, which would have emitted broken
multi-line Rd the same way).

## 2. Getting-started guide calls a removed setup function

The setup example in `vignettes/getting-started.Rmd` calls
`pkgtools::use_unit_test()`, which is no longer exported. Update the example
to `pkgtools::use_pkgtools()` and describe the two roclets it registers.

**Resolved in 1.1.2.** The source and published getting-started guides now use `use_pkgtools()` and describe both roclets.

## 3. Remote standalone imports use the unnormalised destination name

In `R/use_standalone.R`, the remote branch resolves the source filename
into `remote_file`, but computes the destination from the original `file`
argument. With a mocked GitHub response, passing `file = "example"` with
an explicit ref wrote `R/example`. Omitting `file` failed while constructing
the destination even after a remote file had been selected. Derive the
destination from the resolved source filename in both branches.

**Resolved in 1.1.2.** The resolved source filename is used for the download and the destination. Regression tests cover a short name and a selected name.

## 4. Failed documentation leaves a temporary DESCRIPTION behind

The non-package branch of `document()` removes its temporary
`DESCRIPTION` only after `devtools::document()` returns. A scratch analysis
project with a syntax error retained that file after the call failed,
so the next run would treat the project as a package. Register cleanup
with `on.exit()` after writing the temporary file.

**Resolved in 1.1.2.** Temporary DESCRIPTION cleanup is registered with `on.exit()`. A separately supplied DESCRIPTION remains in place.

## 5. `unstable()` skips packages that have never been installed

In `R/unstable.R`, `isinstalled = !is.na(path)` tests the input path
instead of the joined `ondiskpath` column. A scratch package absent from
the library reported `no packages to update`. Use `ondiskpath` to detect
missing installations.

**Resolved in 1.1.2.** `unstable()` now checks the installed library path. Version 1.1.2 deprecates the function through lifecycle. Installation of a previously absent package was verified in a temporary library.

## 6. `.escape_utf8()` leaves supplementary Unicode characters unescaped

The existing tests cover basic multilingual plane characters such as
`é`, which the helper correctly escapes. A scratch run with
`"\U0001f600"` returned the literal emoji. The marker pattern only
protects four-digit `\u` escapes, so the subsequent unescape step
restores eight-digit `\U` escapes.

Extend the helper to preserve supplementary Unicode escapes and cover
both forms in a regression test.

**Code** `R/utils.R:97`

**Resolved in 1.1.2.** Unicode escapes are kept intact while ordinary escapes are decoded. Regression coverage includes supplementary characters and literal marker text.

## 7. Standalone vignette gives incorrect guidance about package features

The suitability list in `vignettes/standalone-files.Rmd` suggests using
standalones for formal namespace exports or package deployment. Those
requirements call for an R package.

**Resolved in 1.1.2.** The source and published standalone guides now describe when to use a package.

## 8. Package checks report undefined names and an invalid Rd tag

On R 4.6.2, both `main` and the feature branch report unresolved `exec` and
`global_env` in `has_topic()`, and flag two uses of `\donttest` in
`man/qcheck.Rd`. The existing feature commits also add check notes for
`setNames` in the deprecated tag renderer and `topic` in the unit roclet's
metadata filter. Qualify the function calls, use an explicit data-mask
reference for the metadata column, and regenerate the affected help page
with valid Rd markup.

**Resolved in 1.1.2.** Help lookup and the tag renderer use qualified function names, metadata uses explicit data-mask references, and the `qcheck()` help renders the optional examples argument without an invalid Rd tag.

## 9. Source packages include repository tooling configuration

`R CMD check` reports `.mcp.json` and `.sandbox/` as hidden configuration
included in the package. Exclude both from source builds.

**Resolved in 1.1.2.** `.Rbuildignore` excludes both paths.

## 10. Standalone YAML rejects an explicitly empty imports list

A fixture with `imports: []` failed with `Invalid dependencies
specification`. The YAML reader returns an empty list for that value.
Omitting `imports` works. Treat an empty list as no imports while
continuing to validate nonempty dependency declarations.

**Resolved in 1.1.3.** An empty YAML sequence contributes no imports. Valid package names are still collected and malformed populated declarations are rejected.

## 11. Inherited documentation flattens lifecycle badges to text

The `cleanup` argument inherited from `devtools::check()` displays the
badge's URL, image name, and attributes inline. The `rd2text()` helper
flattens nested Rd content with `unlist()`. Preserve the meaning of the
badge without emitting its markup attributes as visible text.

**Resolved in 1.1.3.** Inherited HTML conditionals use their text fallback. Regenerated `qcheck()` help shows the lifecycle stage without the image URL or attributes.

## The README references an absent legacy sticker

`README.md` still embeds `inst/hexsticker/hex-sticker.png`, which is absent
from the current checkout. Remove the obsolete image line when switching
the README to the new package logo.

**Resolved.** The README now links to the tracked PNG in its heading.

## The package logo generator cannot read SVG files after the Magick refactor

`generate_icon()` uses `diff(yrng)` to calculate the SVG rasterization height,
but defines `yrng` only in the ggplot branch. A local SVG currently fails
with `object 'yrng' not found`. Compute the canvas range for both input
paths before branching. The SVG regression test exercises the intended
file input and initially failed on this error.

**Resolved.** The canvas range is now set before branching. The local SVG regression test passes.

## The Magick refactor leaves an unused grid import

`DESCRIPTION` still declares `grid` in Imports. The icon code no longer uses it, and `R CMD check` reports an unused import. Remove the stale declaration if no other code needs it.

**Resolved.** The grid declaration has been removed from DESCRIPTION.

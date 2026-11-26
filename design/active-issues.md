# Active Issues

## 2. Getting-started guide calls a removed setup function

The setup example in `vignettes/getting-started.Rmd` calls
`pkgtools::use_unit_test()`, which is no longer exported. Update the example
to `pkgtools::use_pkgtools()` and describe the two roclets it registers.

## 3. Remote standalone imports use the unnormalised destination name

In `R/use_standalone.R`, the remote branch resolves the source filename
into `remote_file`, but computes the destination from the original `file`
argument. With a mocked GitHub response, passing `file = "example"` with
an explicit ref wrote `R/example`. Omitting `file` failed while constructing
the destination even after a remote file had been selected. Derive the
destination from the resolved source filename in both branches.

## 4. Failed documentation leaves a temporary DESCRIPTION behind

The non-package branch of `document()` removes its temporary
`DESCRIPTION` only after `devtools::document()` returns. A scratch analysis
project with a syntax error retained that file after the call failed,
so the next run would treat the project as a package. Register cleanup
with `on.exit()` after writing the temporary file.

## 5. `unstable()` skips packages that have never been installed

In `R/unstable.R`, `isinstalled = !is.na(path)` tests the input path
instead of the joined `ondiskpath` column. A scratch package absent from
the library reported `no packages to update`. Use `ondiskpath` to detect
missing installations.

## 6. `.escape_utf8()` leaves supplementary Unicode characters unescaped

The existing tests cover basic multilingual plane characters such as
`é`, which the helper correctly escapes. A scratch run with
`"\U0001f600"` returned the literal emoji. The marker pattern only
protects four-digit `\u` escapes, so the subsequent unescape step
restores eight-digit `\U` escapes.

Extend the helper to preserve supplementary Unicode escapes and cover
both forms in a regression test.

**Code** `R/utils.R:97`

## 7. Standalone vignette gives incorrect guidance about package features

The suitability list in `vignettes/standalone-files.Rmd` suggests using
standalones for formal namespace exports or package deployment. Those
requirements call for an R package.

## 8. Package checks report undefined names and an invalid Rd tag

On R 4.6.2, both `main` and the feature branch report unresolved `exec` and
`global_env` in `has_topic()`, and flag two uses of `\donttest` in
`man/qcheck.Rd`. The existing feature commits also add check notes for
`setNames` in the deprecated tag renderer and `topic` in the unit roclet's
metadata filter. Qualify the function calls, use an explicit data-mask
reference for the metadata column, and regenerate the affected help page
with valid Rd markup.

## 9. Source packages include repository tooling configuration

`R CMD check` reports `.mcp.json` and `.sandbox/` as hidden configuration
included in the package. Exclude both from source builds.

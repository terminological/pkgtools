# Active Issues

## Rendered edge-label comparison depends on the default font

On Debian 13 with the conda-forge R graphics stack, the `sans` font defaults
produce a 5.5-pixel difference between ggplot and Magick. The test requires
less than 5 pixels. Both renderers stay within 2.5 pixels when configured
to use the same Liberation Sans font. Using a shared font fixture would
make this comparison independent of the runner's font defaults.

## Project startup patch prevents clean CI dependency installation

The root `.Rprofile` unconditionally calls `asNamespace("jquerylib")` and
replaces the private `expand_version()` function. The pkgdown run 47154619560
fails during setup-r-dependencies because jquerylib is not installed yet.
This workaround predates the new workflow (introduced in commit 49862cd).

The patch handles Debian/Ubuntu's system-jQuery version lookup when
`libjs-jquery` is absent; it is not pkgtools functionality. Its fallback assumes
bundled version 3.6.1, whereas the local jquerylib installation contains 3.7.1.
Recommended fix: remove the project-wide startup patch and keep any necessary
distribution-specific workaround in local configuration. Verify clean R startup
and website generation before committing. Left unchanged pending agreement.

## Dependency inference ignores NAMESPACE imports

`fix_dependencies()` classifies analyzed function uses by source context but
never reads NAMESPACE import/importFrom directives or their roxygen tags. It
can therefore move a package to Suggests even while its namespace is imported
unconditionally, making R CMD check require Imports/Depends.

The project-specific testthat conflict has been corrected for 1.2.0: the unused
`@importFrom testthat expect_equal` tag and generated namespace import were
removed, keeping testthat in Suggests. The general inference gap remains:
mandatory namespace imports should influence dependency inference, or stale
imports should be flagged for review instead of contradicting NAMESPACE.

## Legacy call-provider preferences do not preserve prioritise order

`.package_map()` builds its preferred group with
`intersect(packages, tmp)`, where `tmp` starts with `prioritise`. Intersection
retains the discovery order in `packages`, so supplying `c("stats", "dplyr")`
does not necessarily put stats first if dplyr was discovered first. Reorder
the preferred group by the supplied preference list when this behaviour is
reviewed. The new eager reference matching uses `using` order directly and is
independent of this retained call-provider behaviour.

## Legacy package lookup does not terminate at a filesystem root outside home

`.find_package()` stops at the home directory but otherwise recursively visits
parent directories. A path outside home with no DESCRIPTION reaches `/`, whose
parent is also `/`, and continues recursing. Stop at a fixed-point parent and
return NULL or an informative error. The new single-editor path uses bounded
rprojroot discovery instead; legacy callers retain this pre-existing issue.

## Analysis standalone version checking can accept an outdated package

The existing renv branch in `use_standalone()` relies on
`pkgload::check_dep_version()` returning FALSE for an unsatisfied version.
The installed pkgload implementation warns and returns TRUE in that case;
the caller suppresses the warning and skips installation. Test the installed
version against the declared constraint explicitly, while preserving the
missing-package check. The suggests-field tests mock this existing version
gate to exercise dependency installation without changing this separate bug.

## Updating standalone metadata can reset an existing license

`.merge_standalone()` tests `licence` rather than its `license` argument.
`licence` resolves to the base function, so the condition is always true and
an omitted argument overwrites a saved license with NULL before the default
unlicense URL is applied. A header with `license: https://example.com/license`
is reset when updated without an explicit license. Check the actual argument
and preserve the existing header value when it is NULL.

## Export-name candidates can mistake data-mask and selection columns for functions

The three new analysis extractors avoid this ambiguity by separating actual
calls, selected-package export-name candidates, and remaining globals. The
legacy raw `$functions` classification and older discovery filter still have
the limitation below; their name matches must not be treated as proof.

Analyzing `R/fix_unqualified_fns.R` promotes `path` and `matches` in
`fix_unqualified_fns_bulk()` into function references with `package_export`
evidence. The catalog contains `fs::path` and the `matches` function exported
by dplyr and tidyr. This proves only that a matching exported function exists,
not that the reference resolves to it. Here the references are columns:
`path` is used inside a filter, a map nested in mutate, and select; `matches`
is selected and supplied to unnest after being created by mutate.

Export-name matching currently overrides data-mask candidate classification,
and selection contexts including unnest are not modeled fully. Distinguish
data masking and tidy selection from ordinary callback-value arguments;
retain column/lookup uncertainty rather than promoting these names solely
because an exported function shares their spelling. Keep actual function call
positions and genuine higher-order function values separately identifiable.

## Existing standalone help overstates repository URL support

The inherited argument documentation for `use_standalone()` advertises
browser and Git URLs. Its local lookup compares an `OWNER/REPO` string
and the remote reader passes the argument straight to the GitHub
repository endpoint. Normalise repository specifications before lookup
or narrow the help to the supported form.

## Adding a managed block to an existing R profile can drop its last line

The existing `.update_fenced_block()` append path uses the last line as
both the start and end of a replacement when neither markers nor an
insertion point exist. A scratch call replaced the last user line. Keep
all input lines when appending a new block.

## R standalone imports compare minimum versions as text

The existing summary uses `max()` on version strings. For example,
`max(c("1.9", "1.10"))` selects `1.9`. Compare parsed versions when
selecting the minimum requirement.

## The Rd roclet can remove explicit dots documentation

`roclet_process.roclet_pkgtools_rd()` aligns its `inheritDotParams` flags with topics by position, although roxygen does not produce one topic per source block. This can remove an unrelated `@param ...` entry. The earlier `hex_crop()` help omitted `...` despite an explicit tag in the source. Associate the flags with the topic they describe.

## hex_crop computes a square crop but never composites it

`hex_crop()` creates a centred square `crop`, then composites the earlier
`scaled` image instead. The crop is unused (also reported by codetools), so
non-square artwork does not follow that apparent cropping step. Confirm the
intended treatment of non-square artwork, then either composite `crop` or
remove the redundant operation and clarify the help. This predates the label
alignment changes and is left unchanged.

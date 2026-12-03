# Function-reference evidence

## Tests use portable fixtures

Run the same assertions from a checkout and an installed package. Read addin
metadata through package resource lookup, analyze the loaded CodeMirror
function as source, and give each Git fixture its own temporary repository
and identity. Compare canonical paths where the code resolves filesystem
aliases. Build generated unit-test paths from the package root and source
filename so writing tests cannot target the source file.

## Generated site belongs on gh-pages — 2026-12-03

Untrack the generated docs directory and ignore /docs/ in the development
branch, retaining local output for previews. Use usethis::use_pkgdown() and
usethis::use_github_action("pkgdown", ref = "v2") to configure the standard
r-lib pkgdown workflow. It builds pull requests without deploying, and deploys
main/master pushes, releases and manual invocations to the gh-pages branch.
Keep package sources, vignettes, man pages, NEWS and pkgdown config tracked.
Do not call the full GitHub Pages helper here: it creates remote branch content
and changes repository Pages settings, while project pushes belong to the user.
After the first deployed build, Pages must serve gh-pages from its root.
The current repository setting is main /docs and gh-pages does not yet exist;
switch the Pages source after pushing and the first successful deployment.

## Unresolved declarations do not guess function values by name — 2026-12-03

The unresolved-symbol editor/bulk planners call filter_undefined_globals with
packages = character(). Do not exclude a bare variable merely because base,
stats or utils export a function with that name. Columns such as offset must
be eligible for local NULL declarations. Keep actual lexical/package bindings,
base constants, source-context restrictions and explicit namespace/member
references protected. Explicit function calls are not bare variable uses.

A bare callback such as rnorm is also eligible when it has no actual analyzed
binding; explicitly qualified stats::rnorm is protected. Do not implement new
higher-order-function, wildcard or regex heuristics yet. Eager qualification
and the configurable extractor's existing default contract remain unchanged.

## Vignette-local chunk bindings and quiet unmatched diagnostics — 2026-12-02

Qualification supplements block-local analysis with top-level literal function
assignments in earlier runnable R chunks of the same R Markdown document.
Use source positions and file identity; never share bindings across documents
or propagate nested functions. Earlier document bindings shadow package/export
candidates for both calls and references. Inline R may use earlier chunk
bindings. Existing same-chunk lexical resolution remains unchanged.

Exclude definitions in chunks explicitly marked eval = FALSE, whether in a
literal chunk-header option or a #| eval: false directive. Parse literal header
options without evaluation; do not mistake strings containing eval=FALSE for
options. Conditional execution and dynamic options remain best effort. No
function bodies, source() files, setup scripts or standalone imports are run
or recursively inspected. Later chunk definitions do not resolve earlier calls.

Unresolved vignette calls (R Markdown chunks/inline code and R scripts under
vignettes) yield one sorted, deduplicated informational message per invocation:
Unmatched vignette functions: x, y, z. Keep all detailed per-occurrence records
in bulk diagnostics and attach them to the classed message. Private API use
continues to warn prominently in public documentation; unresolved calls in R,
tests, examples and units retain warnings. Mixed bulk runs emit the appropriate
warnings plus one combined vignette summary. Summary-only no-op runs avoid a
second, misleading no-fixes message. The combined editor action follows the
same reporting rules. Recursive source resolution is deferred.

## Qualification availability and prominent diagnostics — 2026-12-02

Vignette reporting and document-local scope are subsequently refined by the
chunk-bindings decision above.

Namespace discovery is independent of deployment dependency type. Supplement
the established provider order with installed Depends/Imports/Suggests and all
loaded package namespaces in every source context. Do not attach packages or
load the examined project. Keep `using` as the exclusive bare-reference catalog.
Qualification never writes DESCRIPTION. Dependency repair remains separate:
runtime R code and examples use Imports;
tests, unit blocks and vignettes may use Suggests. Do not add conditional-gate
inference to this change.

Never generate `:::`. Statically read current-package definitions and NAMESPACE
exports. Qualify current-package exports with `::` in public documentation:
roxygen examples, R Markdown code/inline blocks and vignette R scripts. Keep
private helpers unqualified and warn prominently there, including existing
internal namespace access and lexically unresolved private helper references.
In runtime R files, tests and @unit, package functions remain valid unqualified
bindings, private or exported. Local definitions/parameters always take priority.
A private current-package name must not fall back to another package's export.

Warn prominently for unresolved literal function calls in every context,
including missing namespaced calls. Do not label computed/member calls or
unknown bare values as proven unresolved functions. Warnings include source
file, line, column, block kind and function name, with separate classed groups
for private API exposure and unresolved calls. Leave problematic expressions
unchanged, proceed with other safe edits, and emit warnings before any review,
confirmation or write, even if no automatic edits are available. Warnings
converted to errors must prevent writes.

Store structured diagnostic tables alongside bulk reports and aggregate each
warning category once per invocation. The combined editor action must preserve
these warnings and avoid a misleading no-fixes message. Existing `:::` is never
silently rewritten or removed. Static NAMESPACE export uncertainty is treated
as private/unknown, not permission to expose internals.

Guidance: [R Packages dependency contexts](https://r-pkgs.org/dependencies-in-practice.html#sec-dependencies-in-suggests-in-examples-and-vignettes).

## Suggested-package providers for vignette calls — 2026-12-02 (superseded)

The initial map_dfr regression fix extended provider lookup only in vignettes.
The qualification availability decision above supersedes that restriction:
all source contexts now consult installed dependencies and loaded namespaces.

## Shared hexagon annotation geometry — 2026-12-01

Keep the existing edge numbering and upright text angles. In stage 1, render
Magick annotations unrotated on a transparent, generously sized canvas. Check
for clipping, trim to visible text (including outline/box), and measure actual
pixel width/height. Rotate the offset from the text justification point to its
centre, then rotate/composite that isolated image at the shared geometric
anchor. Do not estimate dimensions from character counts for placement.
Character counts only seed the measurement canvas; grow it if ink touches its
boundary. Empty/transparent text leaves the image unchanged.

Add a radius argument to hex_annotate in inches. Match hex_frame's existing
small rendering margin when converting data units to pixels. Pass the actual
DPI and frame inner radius from generate_icon to both annotation backends.
Use the same geometric helper for ggplot and Magick. Raster font metrics may
differ by a few pixels across rendering engines; tests verify geometric anchors,
rotated justification and comparable rendered positions without requiring
identical antialiasing or glyphs.

Stage 2 adds vertex = NULL to label/annotation geometry and hex_annotate, and
label_vertex = NULL to generate_icon. When supplied, vertex takes precedence
over edge. Vertex 1 is the top, then clockwise; indices wrap every six. Its
text direction follows the chord from the preceding to following vertex. The
anchor is vertex * vjust plus (hjust - .5) times that chord * vjust (reversing
hjust for upright text on the opposite side), so hjust=.5/vjust=1 anchors on
the vertex. Keep the existing edge justification convention, including its
upright flips, and use the same angle/bounds offset for both backends. Existing
edge-only calls and polygon vertex order must remain compatible.

References: [ImageMagick text bounds](https://usage.imagemagick.org/text/#bounds)
and [magick annotation](https://docs.ropensci.org/magick/reference/painting.html).

## Cycling editor comments — 2026-12-01

Export `cycle_comments()` as a non-interactive RStudio text addin, with concept
rstudio. Use the primary selection, expanded to complete touched lines; an end
at column one excludes that last row. A collapsed selection uses the current
line. Preserve indentation, trailing whitespace and blank lines. Cycle each
nonblank R line independently through plain, `# `, `#' `, plain. The user
confirmed the standard roxygen apostrophe prefix, correcting the initial `#.`.

For .md, .Rmd and .qmd documents, use CommonMark source locations to distinguish
prose from fenced/indented code, after masking YAML front matter. Prose toggles
one-line HTML comments, including lines containing inline code. R code fences
use the R cycle. Reject selected YAML, fence delimiters, unsupported language
code blocks and incomplete/nested HTML comment markers before any edits.

Apply one range replacement to the original editor document, then select the
transformed complete lines for repeated shortcuts. Recheck document identity,
path, text and selection before replacement. No code evaluation, file writes,
Git operations or review gadget is needed. Preserve existing addin registrations.

## Editor and bulk fix-check workflows — 2026-12-01

Export `fix_check()` as a zero-argument editor action and move the package-wide
workflow to `fix_check_bulk(pkg = ".")`. Editor mode composes the existing
explicit-call qualification, unresolved-symbol and Unicode planners against
successive in-memory snapshots, then presents one combined merge review. Keep
the original buffer as the review baseline and perform one guarded editor
write. A failure in any planning stage must leave the buffer untouched. Retain
vignette behaviour from each planner, including no NULL declarations there.
Do not write package metadata, files, or commits from editor mode.

Bulk retains the pre-fix Git safety point and runs namespace qualification,
local declarations, non-standard-file exclusions, Unicode fixes and dependency
updates in that order. Remove qcheck and all check-result arguments, as
requested; dependency inference already takes pkg alone. Retain the existing
individual bulk review/confirmation boundaries rather than inventing a
package-wide transaction. This resolves the recorded fix_dependencies caller
mismatch. Explicit checks remain available through qcheck when wanted.

Register `fix_check` as an interactive RStudio addin named “Fix current file”,
with `@concept rstudio` so the function reference includes it under addins.
Document the package API migration and shortcut setup. Do not assign a key
binding on the user's behalf.

## Editor and bulk Unicode string fixes — 2026-12-01

Make `fix_utf8_encoding()` a current-buffer editor action and export
`fix_utf8_encoding_bulk(pkg = ".", rDirectories = c("R", "tests/testthat",
"vignettes"))`. Replace check-output discovery with on-demand Tree-sitter
string-node discovery. Share review/snapshot safeguards and transactional bulk
writes with the other source fixers. The package-wide fix-check pipeline calls
the bulk API; the editor pipeline composes its planner in memory.

Escape only string literals, including extracted R Markdown chunks/inline code
and roxygen examples/unit blocks. Leave prose, YAML, non-R fences, comments,
roxygen descriptions and identifiers untouched. Unicode in prose is meaningful:
keep UTF-8 with package/vignette encoding declarations, not R escapes. No
DESCRIPTION or vignette metadata updates are made automatically. Non-ASCII
code comments still need editorial cleanup for portability; this is not a
transliteration tool or a guarantee that an entire file becomes ASCII.

Preserve ordinary string spelling when escaping literal non-ASCII retains its
parsed value. For raw strings or incompatible byte escapes, serialize the
parsed literal value as an ordinary quoted string with Unicode/control escapes.
Never evaluate source. Preserve physical line counts for extracted roxygen
strings, and map those edits through their actual source-comment nodes so
comment prefixes remain intact. Reject malformed executable code before writes.

References: [R encoding issues](https://cran.r-project.org/doc/manuals/R-exts.html#Encoding-issues)
and [vignette encodings](https://cran.r-project.org/doc/manuals/R-exts.html#Encodings-and-vignettes).

## Static non-standard-file discovery — 2026-12-01

Replace check-output discovery with a fixed copy of R’s accepted top-level
package names plus `.Rbuildignore` and `.Rinstignore`. Scan only top-level
entries for non-standard names; inside allowed directories, ignore hidden
entries except `.aspell` at root and `vignettes/.install_extras`. Preserve
ordinary nested package resources. Prune excluded and already ignored
directories and do not follow directory symlinks.

Preserve existing ignore lines and match their Perl expressions case-insensitively,
as R CMD build does. Append only uncovered, escaped, anchored relative paths,
without duplicate rules; use the existing safe writer and leave no-op files
untouched. Validate existing expressions before writing. Keep the old `check`
argument as an ignored compatibility argument, never force it or run qcheck.

## Function-local unresolved-symbol declarations — 2026-12-01

Export `fix_unresolved_symbols(width = getOption("width", 80L))` for the editor
and `fix_unresolved_symbols_bulk(pkg = ".", rDirectories = c("R",
"tests/testthat"), width = getOption("width", 80L))` for files. Use the existing
undefined-global extractor with packages = character() and lexical/package
context. Name-based function-reference exclusions are superseded by the
2026-12-03 decision above. Do not add an eager variant.

Group unresolved occurrences by their outermost syntactic function ancestor,
using block and node positions rather than names. Deduplicate and sort names,
and insert `a = b = NULL` as the first executable statement after leading
comments/blank lines. Wrap long chains at assignment boundaries; quote
nonsyntactic names. Merge an existing leading, uncommented NULL assignment
chain when possible. Repeated runs must be no-ops.

Make one body-node replacement per outermost function to avoid overlapping
nested edits. Preserve existing braced bodies and comments; expand single-line
bodies and wrap expression bodies in braces. For wrapped expression bodies,
use indentation-only formatting, preserving literals and return semantics.
Closure parameters and enclosing assignments must remain resolved; function
generators are tested by executing controlled fixtures before and after edits.

Only executable R-file function bodies are eligible. Exclude R Markdown and
every file under vignettes, even if explicitly selected. Do not edit roxygen
examples/unit text, existing globals.R files or top-level expressions. No globalVariables(),
or .data rewrites are produced. Global declarations in other analyzed package
R files remain available as context.

Share editor snapshot/review/concurrency checks and bulk snapshot/commit/rollback
machinery with qualification. Bulk does not modify DESCRIPTION. Deprecate
`fix_global_variables()` through lifecycle in favour of the bulk replacement,
retaining its legacy signature and behaviour behind the warning.
Both fix-check workflows invoke local declarations after qualification. Neither
pipeline now runs qcheck; callers can check the rewritten source separately.

## Eager and bulk qualification — 2026-12-01

Share one Tree-sitter changeset planner between editor and bulk workflows.
Normal editor mode selects calls only; exported
`fix_unqualified_fns_eager(using = c("stats", "utils"))` also selects unresolved
function-value candidates matching exports of the specified installed packages.
`using = character()` disables reference matching. Reference providers follow
the supplied package order; calls retain existing provider preferences, with
selected packages available as additional providers. Base and lexical bindings
remain unqualified in every mode.

For files beneath the package's vignettes directory, qualify known current-
package functions too. Read R definitions and NAMESPACE statically: use `::`
for explicit exports/exportPattern matches; warn and leave private uses unchanged. Do not load
the examined package or evaluate NAMESPACE expressions. A current-package name
takes precedence over an external name; local document bindings still win.
Normal calls in R files keep package functions unqualified. Reference matching
remains restricted to `using`, including in vignettes.

Reuse analyzed package R files as shared context. The editor's snapshot replaces
its saved counterpart, preserving the final ID/path/content guard in both editor
modes. Bulk snapshots all selected source, creates and validates every changeset
before confirmation, and rejects parse errors or stale source before writing.
Keep existing confirmation and the pre-write Git revert point, with no pushes.

Bulk gains `using = c("stats", "utils")` after existing arguments. The current
qualification defaults include R, tests/testthat and vignettes, resolved relative
to pkg; absolute paths continue to work. Read subdirectories and de-duplicate selections.
Return a per-file report with old/planned contents, matches and changed status.
Dependency edits are now deferred to fix_dependencies; qualification preserves
DESCRIPTION, as specified by the newer diagnostics decision. Recheck snapshots
after confirmation and commit, and restore any files already written if a later
write fails. No-op, declined and invalid operations perform no source writes.

## Single-editor function qualification — 2026-12-01

Use the initial RStudio source-document snapshot as the authoritative source
for single-file `fix_unqualified_fns()`, regardless of saved-file differences.
Parse a temporary copy of that snapshot using the existing block reader and
remap block paths to the editor path for package-scope lookup. Select only
syntactic calls using `filter_function_candidates()`, then exclude qualified,
base, locally resolved, and package-defined functions with the existing filter.
Possible bare function references never enter the changeset.

Keep provider prioritisation, but add a static option to `.package_map()` that
does not load the examined package. Package definitions come from analyzed
source, including the editor's current definitions and other R files read on
demand. Resolve the project root without requiring the target file on disk.
This initial editor integration preceded the shared bulk implementation
described above.

Apply the resulting `replace` changeset with `apply_source_changes(code =
snapshot$contents)`. Review its old/new lines through `merge_code()` unless
punk mode is enabled. Immediately before setting the document, fetch the
original document by ID and require unchanged ID, path, and exact contents.
Abort on a mismatch or unavailable document. Selection changes are irrelevant;
disk content is never an optimistic-concurrency check. Cancellation and no-op
results perform no editor write. No project-file writes or import updates are added.

## Source changes for merge review — 2026-12-01

Implement internal `apply_source_changes(changeset, code = NULL, file = NULL)`.
Accept a code vector, embedded newlines, or a file read with readr::read_lines;
an existing file path may also be passed as `code` for positional convenience.
Return `list(new = ..., old = ...)` of line vectors without writing a file.

Require analysis line/column/byte positions, node objects, and scalar character
`replace` values. Lines are one-based, UTF-8 byte columns zero-based, and ends
exclusive. Normalize line endings for review, recomputing editing offsets from
line/column coordinates. Supplied absolute bytes describe the original file,
so account for CRLF normalization when validating their consistency.

Validate the complete set before editing: schema, bounds, UTF-8 boundaries,
nonoverlap, exact anchor text, and a fresh parse node at the same source range
and of the same type. Reuse the existing roxygen/Markdown extraction mappings
for embedded code. A multiline extracted node whose text omits document
wrappers cannot anchor a replacement of different original-file text.

Apply changes from last source position to first, assembling raw segments once.
Replacement text can contain newlines, be empty for deletion, or include the
original anchor to insert surrounding code. Empty anchors are rejected except
for a single edit to entirely empty input with all six position fields zero;
that edit may use an empty tree node or NULL. No final parse-validity gate is
imposed on review text. File writes, fingerprints, and multi-file transactions
remain separate future infrastructure.

## Standalone suggested package dependencies

Accept a YAML `suggests:` list using the same package/version syntax as
`imports:`. Parse it for every standalone, including transitive dependencies.
In a package, `use_standalone()` adds these packages to Suggests; an `imports:`
requirement for the same package takes precedence. Preserve existing stronger
DESCRIPTION dependency types through the existing usethis dependency handling.
For vignette imports, both fields remain Suggests requirements and are checked
by setup.R. Non-package analysis projects treat both fields as dependency
requirements through the existing renv/.Rprofile workflows. Do not change
the standalone-file `dependencies:` field, which names other standalone files.

The current decision is the [three-extractor contract](analysis-extractors.md).
It separates syntactic functions, possible exported-function references, and
remaining globals without probability scoring or `.data` rewriting. Existing
analyzer evidence fields remain informational rather than automation policy.

Function calls are identified by syntax. Function values require separate
evidence: a nearest lexical binding explicitly defined as a function, an
installed package function, or an explicit caller-supplied name catalog.
An exported function with the same name must not override a nearer parameter
or nonfunction binding. Unknown callback parameters remain variables unless
they occur as the callee of a call.

Keep binding classification separate from function evidence. Add
`function_evidence` to finding tables so callers can distinguish call syntax,
local function definitions, package exports, caller-supplied names, and
unverified namespace references. A namespaced value known to be a nonfunction
belongs in the variable table, including list objects used in member calls.
Unknown namespace references remain candidates with explicit uncertainty.

This correction retains block-local, order-insensitive analysis. It does not
introduce runtime evaluation of target code or project-level type inference.

## Internal analysis filters

`filter_package_functions(result, pkg = ".")` returns original definition
rows for top-level literal function assignments in the examined package's R
directory. Both exported and private definitions are included, independently
of NAMESPACE. Nested functions, nonfunctions, examples, and vignettes are
excluded. It filters the supplied analysis rather than discovering additional
definitions; analyze the package R files to obtain a complete inventory.

`filter_unqualified_functions(result, pkg = ".", include_base = FALSE,
include_package = FALSE)` returns original function findings whose qualification
is `unqualified`. The flags independently include base-namespace functions and
top-level package functions. Locally resolved bindings are always excluded:
local functions, callback parameters, and bindings in enclosing lexical scopes
already resolve without a namespace. This applies for every combination of
the two flags; there is no `include_local` option. The underlying analyzer
continues to report their syntactic qualification as `unqualified`, while the
filter treats lexical resolution as sufficient qualification. A binding in an
unrelated scope must not suppress an unresolved call with the same name.
Package definitions take precedence over base names. Other default packages
such as stats are not base.

When excluding package functions, reuse analyzed R blocks and read missing
package R files on demand to find definitions in other files. No target code
is executed and no package is installed or loaded. `pkg = NULL` permits filtering
non-package analyses without a package inventory. Preserve finding columns,
nodes, ordering, duplicates, and typed empty results. These utilities remain
unexported and do not change the analyzer's output schema.


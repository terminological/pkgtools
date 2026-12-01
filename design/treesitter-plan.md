# Tree-sitter static analysis roadmap

Status — draft for review

Date — 2026-11-28

## Objective

Move code analysis onto a reusable Tree-sitter foundation that can support
function qualification, dependency reporting, and explicit data-mask references.
The immediate integration target is `fix_unqualified_fns()`. Variable and
data-mask analysis will also support later work on global-variable diagnostics.

The fixtures and initial analysis infrastructure are implemented in the working
tree. The phases below propose how to turn those findings into dependable
project-level analysis and reviewed source edits. Unchecked items are proposals
for agreement.

## Agreed parsing assumptions

Parsing runs on demand when an interactive R function or CLI command needs it.
A task may read just one explicitly selected file; project-wide discovery and
parsing are not prerequisites. When a finding requires context from other
package files or resolvable source directives, load that context as needed and
report any remaining uncertainty. A single-file scan must not imply complete
project-level binding or dependency knowledge.

Reuse the parsed blocks within one invocation. After applying source edits,
parse the affected files afresh and obtain new nodes and ranges. Persistent
tree caches and incremental tree updates are outside the baseline design.
Source fingerprints remain necessary to detect file changes between analysis
and applying an edit, even with on-demand parsing.

Local measurements support this assumption: parsing approximately 10 KB,
100 KB, 1 MB, and 2 MB of representative R code took median times of about
1.2, 14, 135, and 266 ms respectively. The measured range was approximately
linear in input size. For this project's 50 R/vignette files, parsing the
extracted blocks took about 23 ms, while extraction, mapping, and parsing
together took about 603 ms and the subsequent analysis about 3.3 seconds.
These warm-run measurements describe this machine and workload, rather than
latency guarantees. They favor keeping parsing simple and measuring traversal
and finding construction separately as the analysis grows.

## Work completed

### Project fixtures

- [x] Create defective package, renv analysis, and bare analysis projects under
  [tests/fixtures](../tests/fixtures/README.md).
- [x] Record 62 annotated cases in the [fixture manifest](../tests/fixtures/manifest.csv),
  including valid controls that should survive analysis and rewriting.
- [x] Cover function bodies, callbacks and default arguments, roxygen examples
  and unit blocks, vignette chunks, inline R, prose, comments, and strings.
- [x] Include ambiguous data-mask names, explicit pronouns, tidy injection,
  missing and unused dependencies, nonstandard files, and Unicode.
- [x] Provide standalone source files under `tests/fixtures/pkgtools-test/R`,
  using `terminological/pkgtools-test` as their repository. Analysis fixtures
  deliberately omit the first standalone required by the second.
- [x] Reserve a corrected directory for each project.

The corrected directories contain placeholders. Their source files and expected
transformation outputs have yet to be agreed.

### Extraction and source mapping

- [x] Implement [read_r_blocks()](../R/source-blocks.R) for R files,
  `@examples`, `@unit`, R Markdown chunks, and inline R.
- [x] Keep disabled R chunks available to static analysis and exclude YAML,
  prose, non-R fences, ordinary comments, and string contents from executable
  findings.
- [x] Retain a Tree-sitter tree for each block and map node locations back to the
  original UTF-8 file, including roxygen prefixes and Markdown delimiters.
- [x] Test UTF-8 and CRLF byte ranges, fence boundaries, startup files, and
  malformed input.

### Initial node analysis

- [x] Implement [analyze_r_blocks()](../R/source-analysis.R) with tables for
  functions, definitions, variables, source directives, and parse diagnostics.
- [x] Preserve actual Tree-sitter nodes alongside file locations.
- [x] Identify namespace-qualified calls and references, unqualified calls,
  candidate function values, and member or computed calls.
- [x] Integrate explicit-call qualification in the single-editor fixer using
  buffer snapshots, static package context, validated changesets, merge review,
  and a final editor identity/content check (2026-12-01).
- [x] Respect nearest lexical bindings when selecting function values,
  distinguish function evidence from binding origin, and keep known
  namespaced nonfunctions in variable findings (defect correction, 2026-11-30).
- [x] Add internal filters for package-level function definition rows and
  unqualified function findings, with independent base/package inclusion flags
  and on-demand discovery of cross-file package definitions (2026-11-30).
  The unqualified filter always excludes locally resolved bindings, including
  enclosing-function bindings and callback parameters, independently of its
  base/package inclusion flags.
- [x] Identify simple assignments, parameters, loops, and nonlocal assignments.
- [x] Introduce basic lexical binding checks within a block.
- [x] Distinguish potential data-mask names, explicit `.data` and `.env`,
  injection, formulas, and quoted expressions.
- [x] Record literal and computed `source()` and `sys.source()` directives
  without executing them.
- [x] Compare ordinary fixture globals against `codetools::findGlobals()`.
- [x] Document the interfaces in the [source-analysis guide](../vignettes/source-analysis.Rmd).

The initial infrastructure test run passed 438 expectations. Package checking reported
the logo-help mismatch and the intentional fixture build-ignore file described
in [active issues](active-issues.md). This is a baseline result for the current
working tree, not an acceptance result for the proposed phases.

## Current limitations

The agreed immediate analysis views are defined in
[Three source-analysis extractors](analysis-extractors.md): definitions/calls,
possible exported-function references, and remaining undefined function-body
globals. This replaces the earlier scoring proposal. Automatic `.data`
rewriting is outside the current direction; later phases below remain historical
proposals for review where they discuss it.

The API and table schema are provisional. Each extracted block is analyzed
independently. Lexical checks collect bindings across a whole function, without
accounting for execution order, conditional assignment, or cross-file visibility.

Recognizing a function name through package exports gives a possible provider.
It does not establish which function would be called. The current catalog
consults base, stats, utils, explicitly referenced packages, and caller-supplied
names or packages. It can load installed package namespaces, but it does not
evaluate the analyzed project code.

A name inside a data mask can refer to a column or to the surrounding
environment. For example, in `filter(data, amount > cutoff)`, syntax alone
cannot prove that `amount` is a column and `cutoff` is an ambient value.
Bare `filter()` may also resolve to a function other than dplyr's.

Source directives are recorded rather than followed. A block with a syntax
error currently yields diagnostics only. Editor and bulk qualification now use
the shared infrastructure. Eager matching adds selected-package references;
vignette calls also qualify current-package public and private functions.

### Source round-tripping and edits

`treesitter::tree_text()` returns the exact extracted block text held by a
tree. This is source retrieval, not reconstruction by a code formatter.
The current block table does not retain the complete original file bytes:
extraction normalizes line endings, can omit the final newline, and removes
roxygen prefixes or Markdown wrappers from embedded code. Consequently,
concatenating or serializing block text cannot reproduce an original file
byte for byte.

The current nodes are inspected rather than mutated in place. Findings already
provide original-file byte ranges, so qualification can replace the identifier
`filter` with `dplyr::filter` in the original source buffer, leaving everything
outside that range unchanged. Reparse the resulting source to obtain the new
namespace node. The reusable edit planner and writer are still to be built.

A temporary proof of concept verified exact block-text retrieval and mapped
namespace replacements in ordinary R, roxygen examples, and Rmd chunks. The
checks preserved Unicode, CRLF endings, comments, and surrounding document
text, and fresh analysis recognized the qualified calls. These checks establish
feasibility; phase 5 still requires maintained fixture tests and an edit API.

## Proposed change-set infrastructure

The first implemented consumer is `apply_source_changes(changeset, code = NULL,
file = NULL)`, which prepares `new`/`old` line vectors for merge review. It
uses the analysis position and node columns plus `replace`, validates all
anchors against a fresh parse, and never writes a file. The 2026-12-01
[architecture decision](adr.md#source-changes-for-merge-review--2026-12-01)
narrows insertion semantics to nonempty node anchors, with a single all-zero
insertion allowed for entirely empty input. The broader snapshot/writer
proposal below remains future work.

Provide a reusable source-edit layer independent of Tree-sitter. Analysis tools
produce change sets; the edit layer validates and applies them without needing
nodes or knowledge of namespaces. All changes in a set refer to the same
unchanged original-file snapshot. Never adjust later offsets to account for an
earlier change.

### Change-set contract

A source snapshot holds the path, original raw bytes, byte length, and content
fingerprint. A change set identifies that snapshot and contains a table with
these fields:

| Field | Meaning |
| --- | --- |
| `edit_id` | Unique identifier within the change set, used in diagnostics. |
| `start_byte` | Zero-based inclusive offset into the original file. |
| `end_byte` | Zero-based exclusive offset into the original file. |
| `replacement` | UTF-8 text to insert in place of the selected range. |
| `expected` | Optional original text that must match the selected range. |
| `reason` | Explanation for preview and review. |
| `finding_id` | Optional link to the analysis finding that proposed the edit. |

The three operations share one representation:

- Insert: `start_byte == end_byte`, with nonempty replacement text.
- Delete: `start_byte < end_byte`, with an empty replacement.
- Replace: `start_byte < end_byte`, with nonempty replacement text.

An empty insertion is a no-op. An insertion at byte zero prepends text; one at
the original byte length appends it. Replacement text is encoded once as UTF-8;
untouched bytes, including existing line endings, are copied verbatim. The
caller supplies any line endings within inserted text explicitly.

Validate the entire set before constructing output: offsets must be integral
and in bounds, `start_byte <= end_byte`, UTF-8 characters must not be split,
and any expected text must match. Reject intersecting nonempty ranges and
insertions strictly inside another edit's range. Adjacent ranges are allowed.
An insertion at a range's start appears before its replacement; an insertion at
its end appears after it. Reject multiple insertions at the same offset unless
the caller first combines them in the desired order. Report conflicting edit
identifiers and ranges rather than silently choosing a result.

### Execution and file writes

The observable result is equivalent to applying edits from the last byte
position to the first. At a shared start position, apply a nonempty-range
replacement before its insertion. This preserves original indices throughout.

Avoid repeatedly splicing and copying an entire R string for each edit.
Instead, sort and validate the edits, then build output in one pass over the
original buffer: emit each unchanged gap and replacement once, followed by the
remaining suffix. In forward output order, an insertion precedes a replacement
starting at the same offset. Precompute the output byte length and assemble raw
segments once. Expected cost is O(k log k + n + m) for k edits, n original bytes,
and m replacement bytes, with memory proportional to source, output, and edit
metadata. This has the same result as reverse-order mutation without copying
the whole buffer k times.

Keep applying a change set to a snapshot separate from writing files. The pure
operation returns new bytes and an applied-edit report, enabling previews and
tests without disk writes. A writer must verify the current file fingerprint
against the snapshot, stage the result in the same directory, perform required
fresh parsing and validation, and replace the file only on success. Recheck for
stale source immediately before replacement; report failures without accepting
partially applied edits. Preserve file permissions and clean up temporary files.
This per-file operation does not promise a multi-file transaction or a lock
against unrelated writers; multi-file recovery belongs in the calling workflow.

After a successful change, return a new snapshot and freshly parsed blocks as
needed. Old nodes and offsets describe the previous version and must not be
reused. A zero-edit set must return exactly the original bytes.

### Implementation sequence

- [ ] Prototype the contract and segment assembly in `design/prototype` before
  production implementation.
- [ ] Write intended-behavior tests and prove they fail before implementing
  the shared edit layer.
- [ ] Implement snapshot and change-set construction, validation, and pure
  single-pass application, independent of the parser.
- [ ] Implement preview and guarded per-file writing, then integrate fresh
  parsing of affected source blocks.
- [ ] Verify mixed inserts, deletes, and replacements; unsorted input; adjacent
  edits; boundary insertions; duplicate insertion positions; overlapping and
  out-of-bounds edits; stale snapshots; and expected-text mismatches.
- [ ] Verify Unicode boundaries, CRLF, final newlines, empty files, no-op sets,
  permission preservation, failure cleanup, and unchanged files after rejected
  writes. Cover ordinary R, roxygen, Rmd chunks, and inline R mappings.
- [ ] Measure many edits in one file to verify that assembling the output
  avoids repeated whole-file copying.

## Proposed phases

### Phase 1 — Agree the analysis and output contracts

- [ ] Review the fixture manifest and clarify the intended findings, including
  how ambiguous and valid-control cases should be reported.
- [ ] Agree the public interfaces and which details belong in stable outputs.
- [ ] Define explicit file selection and optional context expansion, keeping
  single-file tasks independent of a full-project scan.
- [ ] Define a serializable findings format alongside the in-memory nodes.
  Proposed fields include file, block, range, symbol, role, binding status,
  possible providers, evidence, and uncertainty.
- [ ] Define stable identifiers for blocks and findings across a single run,
  plus a source fingerprint for detecting edits after analysis.
- [ ] Define an original-file source snapshot containing raw bytes and a
  fingerprint, shared by its extracted blocks and retained through edit review.
- [ ] Agree how findings, proposed changes, and actual file writes are exposed.

Acceptance — fixture assertions can compare meaningful findings without
depending on Tree-sitter pointer identity or an unspecified printing format.

### Phase 2 — Track project context and scope

- [ ] Build explicit scope records for files, blocks, functions, parameters,
  local bindings, and enclosing environments.
- [ ] Add package context from DESCRIPTION and NAMESPACE, including imports,
  exports, internal helpers, and dataset bindings.
- [ ] Treat package R files as contributions to a package namespace.
- [ ] Model ordinary vignette chunks in document order and define treatment
  of disabled chunks, child documents, and custom evaluation environments.
- [ ] Resolve literal source paths using the caller's working directory,
  `chdir`, and `local`/environment arguments where statically determinable.
- [ ] Represent source dependencies, repeated sourcing, missing files, cycles,
  and computed paths with explicit uncertainty.
- [ ] Let analysis projects declare entry scripts and optionally supply a
  binding inventory for an existing environment.
- [ ] Extend codetools comparisons and fixture coverage for scope behavior.

Proposal — keep project analysis static by default. Any supplied environment
inventory would be explicit and identified in the results. Dynamic execution
and an unknown analysis-session environment remain unresolved evidence.

Acceptance — a helper made available by a resolvable `source()` is recognized
in its intended scope, with incomplete or dynamic cases reported for review.

### Phase 3 — Resolve functions and dependencies

- [ ] Distinguish local functions, imported bindings, base functions, known
  package providers, ambiguous names, and unresolved names.
- [ ] Handle callback/default references and functions obtained through
  members or dynamic lookup.
- [ ] Record `library()` and `require()` effects where ordering and scope
  permit a useful inference.
- [ ] Separate runtime package requirements from example, test, and vignette
  requirements.
- [ ] Report missing, unnecessary, and conflicting dependency declarations,
  retaining the evidence for each conclusion.
- [ ] Agree how provider preferences and user overrides are supplied.

Acceptance — the qualification and dependency cases in the manifest have
reviewable findings, and locally bound names, comments, and strings remain
valid controls.

### Phase 4 — Refine data-mask diagnostics

- [ ] Define supported dplyr verbs and argument positions, with separate
  treatment of data masking and tidy selection.
- [ ] Track names introduced by mutations, summaries, grouping, renaming,
  and sequential expressions where this is statically possible.
- [ ] Handle nested masks, `across()`, lambdas, formulas, pronouns, and
  tidy injection with dedicated fixture cases.
- [ ] Combine lexical evidence and available schema information to distinguish
  probable columns, environment values, and unresolved ambiguities.
- [ ] Agree whether users may supply known column names or schema hints.
- [ ] Define the evidence required to propose `.data$` or `.env$` edits.

Acceptance — diagnostics explain the ambiguity of each candidate. Any proposed
pronoun change has enough evidence to preserve the intended lookup behavior.

### Phase 5 — Plan edits and integrate function qualification

- [ ] Author corrected fixture projects for the transformations agreed in
  phases 1–4, preserving comments and unrelated source text.
- [ ] Implement the shared change-set infrastructure specified above for
  inserts, deletes, and replacements against original file bytes.
- [ ] Use single-pass segment assembly with reverse-order edit semantics,
  then freshly extract and parse affected files.
- [ ] Apply edits consistently in R, roxygen bodies, Rmd chunks, and inline R.
- [x] Integrate the plan with single-editor `fix_unqualified_fns()`, qualifying
  explicit calls and checking the original document immediately before writing.
- [x] Integrate the plan with the bulk function-qualification entry point,
  including selected-package references, source snapshots, and write rollback.
- [ ] Test rollback/retry behavior when a multi-file operation fails.
- [ ] Test idempotency and parse validity after changes.
- [ ] Test byte-for-byte identity for no-op edits and preservation of comments,
  whitespace, final newlines, CRLF, Unicode, roxygen prefixes, and Markdown
  outside replacement ranges. Discard old nodes and ranges after an edit.

Proposal — integrate qualification first. Introduce automatic pronoun edits
only after the data-mask cases have agreed corrected outputs.

Acceptance — normal fixer entry points produce the agreed corrected projects,
a second run has no further edits, and failures leave a recoverable state.

### Phase 6 — Extend the remaining project tools

- [ ] Reuse dependency findings in dependency and globals workflows.
- [ ] Exercise standalone imports in both R and vignettes, including private
  helpers and the permitted dependency direction between those directories.
- [ ] Exercise renv and bare-project setup using temporary projects and mocked
  installation, snapshot, and GitHub operations.
- [ ] Decide which encoding and nonstandard-file checks belong in the shared
  analysis report.
- [ ] Measure single-file and larger-project latency separately for reading,
  extraction, parsing, context resolution, and analysis. Optimize measured
  bottlenecks while retaining on-demand fresh parsing as the baseline.

Acceptance — each migrated tool has an agreed fixture contract and preserves
the behavior its callers rely on.

## Decisions for review

1. Are `read_r_blocks()` and `analyze_r_blocks()` the intended public entry
   points, or should they sit behind a project-level interface?
2. Should the user-facing result be a single findings table, several typed
   tables, or a report containing both findings and proposed edits?
3. What evidence is sufficient for an automatic qualification or pronoun
   change, and which cases should require a user decision?
4. How should analysis projects specify entry scripts, working directories,
   and any known environment bindings?
5. Should corrected fixtures express one agreed policy, or several outcomes
   for different provider preferences and analysis options?
6. Is qualification the first integration target after project scope, or
   should data-mask diagnostics take priority before automatic edits?

Feedback can be added beside a phase or decision. After review, the agreed
phases can become implementation tasks with tests written before each change.

# Tree-sitter scope

The proposed phases, completed work, acceptance criteria, and review
questions are consolidated in [the Tree-sitter roadmap](treesitter-plan.md).

Status — awaiting review.

## Cross-platform package checks

- [x] Identify the test failures in the Linux, macOS, and Windows CI jobs.
- [x] Make fixture paths and Git setup independent of the runner.
- [x] Verify that unit generation leaves its input source intact and run the package checks on Linux.

## Release 1.2.0 and generated-site workflow

- [x] Update version/release notes and resolve the assignment-default test/help mismatch.
- [x] Configure the standard pkgdown action; untrack and ignore generated docs.
- [x] Validate tests, static checks and workflow, then commit the release.

## Remove guessed function-name exclusions from local declarations

- [x] Add and fail editor/bulk regressions for offset, base/utils collisions,
  actual bindings, explicit calls, qualified references and bare callbacks.
- [x] Prototype the no-function-catalog extractor mode and update the planner.
- [x] Update help/design and pass affected tests, the full suite and static checks.

## Vignette chunk bindings and reporting

- [x] Add and fail tests for earlier chunk resolution, provider/private-name
  shadowing, inline R, eval exclusions, file isolation and summary reporting.
- [x] Prototype static chunk-option parsing and source-ordered bindings.
- [x] Implement document-local resolution and one-message vignette diagnostics.
- [x] Update earlier expectations and help/design; pass full tests and static checks.

## Qualification availability and diagnostics

- [x] Add failing regressions for context-independent providers, no generated
  internal namespaces, private API warnings and unmatched calls in every context.
- [x] Prototype public-context classification and structured diagnostics.
- [x] Implement shared provider discovery, safe edits and aggregated warnings.
- [x] Update earlier expectations/help/design; pass full tests and static checks.

## Suggested-package vignette calls

- [x] Add and fail regressions for the reported map_dfr omission in editor and
  bulk modes, plus scope, provider precedence and unavailable dependencies.
- [x] Prototype supplementing the call-provider catalog with suggested exports.
- [x] Implement a vignette-only fallback shared by all qualification workflows.
- [x] Update help/design and pass affected tests, full tests and static checks.

## Hexagon label alignment

- [x] Stage 1: add failing edge-justification, rendered-metrics and generator
  radius/DPI regression tests; prototype text measurement and rotated offsets.
- [x] Implement measured Magick text placement using shared edge geometry.
- [x] Stage 2: add failing vertex numbering, angles, justification and routing
  tests; prototype neighbour-chord positioning.
- [x] Implement vertex placement in ggplot, Magick and generate_icon.
- [x] Update help/design, verify full tests and static checks, and commit.

## Cycling editor comments

- [x] Add failing tests for the R cycle, whitespace and selections, Markdown
  detection/toggle, unsupported regions, snapshot protection and addin metadata.
- [x] Prototype line classification and comment transformations.
- [x] Implement/export the editor utility and register the addin.
- [x] Update help and shortcut documentation; pass full tests and static checks.

## Editor and bulk fix-check workflows

- [x] Add failing tests for combined editor planning/review, unsaved buffers,
  stale/cancel/error safeguards, vignettes, bulk orchestration and addin metadata.
- [x] Prototype sequential in-memory planning with one original baseline.
- [x] Split the APIs, register the addin and close the dependency-call issue.
- [x] Update help/vignettes and verify affected tests, full tests and static checks.

## Editor and bulk Unicode string fixes

- [x] Add failing tests for editor/bulk APIs, literals and raw strings, embedded
  code versus prose/comments, multiline roxygen and review/write safeguards.
- [x] Prototype syntax-aware literal escaping and source mapping.
- [x] Implement guarded editor/bulk workflows and update fix_check integration.
- [x] Update help, vignettes and design; pass full tests and static checks.

## Static non-standard-file discovery

- [x] Add failing tests for standard names, extras, hidden entries, ignore rules,
  regex escaping, symlinks, no-ops and independence from check.
- [x] Prototype fixed-name discovery and pruning in `design/prototype`.
- [x] Replace check parsing with the static scanner and retain API compatibility.
- [x] Update help and vignettes; pass affected tests, full tests and static checks.

## Function-local unresolved-symbol declarations

- [x] Add failing tests for NULL chains, comments, wrapping, existing declarations,
  nested captures/generators, expression bodies, and vignette exclusions.
- [x] Prototype grouping and declaration formatting in `design/prototype`.
- [x] Implement the planner and editor/bulk fixers using shared guarded workflows.
- [x] Deprecate the legacy API, export and document the replacements.
- [x] Pass affected tests, the full suite, static checks, and design validation.

## Eager and bulk qualification

- [x] Add failing tests for vignette public/private calls, eager selected-package
  references and scope, shared editor protection, and bulk previews/writes.
- [x] Prototype shared call/reference selection and namespace routing.
- [x] Implement shared planning, the eager editor function, and guarded bulk writes.
- [x] Export/document the eager API and updated bulk signature and behaviour.
- [x] Pass affected tests, the full suite, static analysis, and design checks.

## Single-editor function qualification

- [x] Add and fail regression tests for buffer-based explicit calls, local and
  package scope, stale-buffer protection in both modes, cancellation, and no-ops.
- [x] Prototype snapshot parsing and changeset selection in `design/prototype`.
- [x] Integrate the single-file fixer with static provider lookup and guarded
  editor updates while retaining bulk behaviour.
- [x] Update documentation and pass affected tests, the full suite, and static checks.

## Source changes for merge review

- [x] Add and fail tests for files/vectors, multiline replacements/deletions,
  unsorted changes, stale nodes, overlap/bounds, Unicode/CRLF, embedded blocks,
  unchanged inputs, and the empty-file exception.
- [x] Prototype validation and reverse segment assembly in `design/prototype`.
- [x] Implement the internal utility and document its contract.
- [x] Pass affected tests, the full suite, and static checks.

## Standalone suggests metadata

- [x] Add regression tests for package dependency types, transitive requirements,
  vignette setup checks, and analysis projects; prove failure first.
- [x] Prototype metadata separation in `design/prototype`.
- [x] Parse and route suggests metadata through the existing dependency workflows.
- [x] Update documentation and pass affected tests, the full suite, and static checks.

## Three simple analysis views

- [x] Add tests for definitions/calls, package-restricted possible references,
  and complementary function-body globals; prove failure before implementation.
- [x] Prototype the separation in `design/prototype`.
- [x] Implement the three internal utilities with preserved nodes and locations.
- [x] Document the interfaces, validate fixtures and the reported collisions,
  and pass affected tests, the full suite, and static checks.

## Function-reference defect correction

- [x] Add regression tests and verify failures for shadowed export names,
  enclosing parameters, local functions, and namespaced nonfunctions.
- [x] Prototype nearest-binding and namespace-value handling in
  `design/prototype`.
- [x] Correct reference selection and expose function evidence.
- [x] Update interface documentation and close the active issue.
- [x] Pass affected tests and check the original reported file.

## Internal analysis filters

- [x] Write tests for package definitions and both unqualified-function flags,
  including scope collisions, cross-file helpers, and empty results; prove failure.
- [x] Prototype filtering in `design/prototype`.
- [x] Implement and document the unexported utilities.
- [x] Pass affected tests and the full test suite; check static analysis.

## Exclude locally resolved function findings

- [x] Update regression tests for every flag combination, nested and enclosing
  bindings, callback parameters, unrelated scopes, and the CodeMirror gadget;
  prove they fail before implementation.
- [x] Update the prototype and make local resolution unconditional in the filter.
- [x] Update documentation and verify affected tests, the full suite, and
  static analysis.

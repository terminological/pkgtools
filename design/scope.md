# Tree-sitter scope

The proposed phases, completed work, acceptance criteria, and review
questions are consolidated in [the Tree-sitter roadmap](treesitter-plan.md).

Status — awaiting review.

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

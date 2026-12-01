# Three source-analysis extractors

Agreed direction — 2026-11-30. This replaces the evidence-scoring proposal.

Provide three internal utilities over `analyze_r_blocks()` output:

1. `filter_function_candidates(result)` returns named function definitions and
   syntactic calls, using the original finding columns. Definitions are literal
   function assignments, including nested helpers. Calls retain qualification,
   namespace, and lexical-binding information. Bare function-value guesses are
   excluded. This is the call-based foundation for imports and namespace edits;
   unresolved providers still need resolving before an edit.
2. `filter_function_references(result, packages = c("base", "stats", "utils"))`
   returns unqualified, lexically unresolved symbol occurrences matching
   exported functions in the specified packages. It does not require a
   callback argument position or attempt to identify data masking. A
   `candidate_packages` list column records matching providers. These remain
   possible references, not assertions about runtime values.
3. `filter_undefined_globals(result, packages = c("base", "stats", "utils"))`
   returns the remaining unresolved bare symbols in function bodies, excluding
   the candidates in (2). Parameters, assignments, and enclosing bindings are
   resolved using the existing order-insensitive scope model. Defaults outside
   the function body, quoted/formula syntax, explicit pronoun members, and
   known base constants are excluded. Data-mask heuristics do not determine
   membership.

All three preserve occurrence-level locations and nodes. Repeated occurrences
are retained so callers can group by block/scope/name when preparing one NULL
assignment per function. The third utility only identifies names; inserting
`name <- NULL` at the start of a function is future caller behaviour, not an
edit performed by these extractors. No `.data` rewriting is planned.

The utilities use only analyzed source for bindings. Top-level declarations
in analyzed R files belonging to the same package share a namespace; unrelated
scripts do not implicitly share bindings. No source following, method/type
inference, scoring, or additional project parsing is introduced. Missing source
or dynamic bindings retain the existing analysis limitations. The selected
packages must be installed to inspect their exports; target code is never run.

The existing raw analyzer tables and filters remain available. These three
views provide the simpler separation now required. Use `role`, `qualification`,
`package`, and `classification` to distinguish definitions, calls, explicit
namespaces, and locally resolved calls in the first view.

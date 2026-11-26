# Implementation Plan: `@dparam` Behaviour Merged into `@param`

Date: 2026-09-08
Status: **Implemented in pkgtools 1.1.0**. The original plan and decisions are retained below. [Removal of the deprecated alias](../follow-ups.md) is tracked separately.
Branch: `feature/unit-roclet` (follow-on to the 1.0.0 roclet work)

## Motivation

`@dparam` was created to *replace* the behaviour of a normal `@param` tag
(auto-documenting default values via `doc_formals()`), but was shipped as a
separate tag "just in case" and never really got used — it is one more thing
to remember. Now that `pkgtools_rd` demonstrates the shape for overriding
built-in tag behaviour (via the `@inheritDotParams` process hook), the
`@dparam` logic should be merged into `@param` itself, active only when the
`pkgtools_rd` roclet is selected. Plain `@param` tags then get default-value
documentation for free, and `@dparam` becomes a deprecated alias.

## Current state (verified against roxygen2 8.1.0 and pkgtools 1.0.0)

- `@dparam` (`R/roxygen_param.R`):
  - parse: `tag_two_part(x, "an argument name", "a description")` —
    identical to the built-in `@param` parse.
  - render: `roxy_tag_rd.roxy_tag_dparam` renders a `param` section with
    `description + doc_formals(fn, dname)` appended, where the enclosing
    block is found via `.search_call_stack(.class = "roxy_block")` — the
    call-stack-walking hack the roclet work is retiring.
- `doc_formals(fn, param, dname)` (`R/doc_formals.R`) returns **Rd text**:
  - `""` when the parameter has **no default** (the key safety property —
    such parameters are left untouched);
  - `"(default \code{`src`})"` when the default cannot be evaluated;
  - `"(default \code{`v`}; allowed: \code{`a`, `b`})"` for `match.arg()`
    vectors;
  - `"(default \code{`src`} [class])"` otherwise.
- Built-in `@param` render is a trivial pass-through:
  `rd_section("param", setNames(x$val$description, x$val$name))`.
- With `markdown = TRUE` (all real packages), by the time the rd roclet's
  **process phase** (after `NextMethod()`) runs, param section values are
  already-converted Rd (verified: backticks are `\code{}` in
  `topic$sections$param$value`). So appending `doc_formals()` Rd output
  post-render is textually consistent.
- `pkgtools_rd` already post-processes topics in
  `roclet_process.roclet_pkgtools_rd` (the `@inheritDotParams` extension
  mutates `topics` after `NextMethod()`). The same pattern fits here, and
  both `blocks` (with `block$object$value` = the function) and `topics` are
  in scope in that hook.

## Design

### Mechanism: post-render hook in `roclet_process.roclet_pkgtools_rd`

After `NextMethod()` returns the named list of `RoxyTopic`s, and (order
matters) *after* the existing `@inheritDotParams` loop so we don't touch
`...` entries it manages:

```r
add_param_defaults(blocks, topics, env)
```

For each block:

1. Skip if `block$object` is NULL or `block$object$value` is not a function
   (data topics, S4 classes, etc.).
2. For each tag in `block$tags` with `tag == "param"` or `tag == "dparam"`:
   - `names = strsplit(tag$val$name, ",")[[1]]` (multi-name params like
     `@param x, y`); skip `...`.
   - `d = doc_formals(fn, dname = names[[1]])` — the first name governs.
   - If `d == ""` → do nothing (no default; Rd unchanged).
   - Else look up `topics[[.topic_of_block(block)]]$sections$param$value`.
     **Multi-object rule (user decision Q4):** collect the non-empty
     annotation for the same param across *all* function objects of the
     topic — if they all agree, document it once; if they differ, **decline
     to populate** (no annotation, no warning).
   - If the entry exists and does **not** already contain `d` (guard against
     a hand-written `r doc_formals(fn, x)` in the description):
     append `" " + d` (or a new vector element for multi-line
     descriptions).

### `@dparam` becomes a thin alias

`roxy_tag_rd.roxy_tag_dparam` is replaced with the built-in pass-through
render (a `param` section, description as-is) — the hook handles both tag
names identically. This deletes the `.search_call_stack` dependency from the
dparam path. `@dparam` keeps working unchanged for existing packages;
documentation marks it deprecated (remove in 2.0).

### Why this mechanism (and not an S3 override of `roxy_tag_rd.roxy_tag_param`)

- **Scope**: the hook is active only when `pkgtools_rd` is selected, exactly
  as requested. An S3 method shadowing the built-in would be global to every
  package that loads pkgtools at document time, roclet or not.
- **Text stage**: `doc_formals()` returns Rd; post-render values are Rd.
  Appending in a parse/preprocess stage would put Rd text through markdown
  conversion.
- **Data flow**: `blocks` and `topics` are both in scope in the process
  hook; no call-stack walking, consistent with the roclet work.
- **Precedent**: identical pattern to the existing `@inheritDotParams`
  extension.

### Semantics summary

| Case | Behaviour |
|---|---|
| param with default | `(default ...)` annotation appended |
| param without default | Rd unchanged |
| `...` | skipped (owned by `@inheritDotParams`) |
| `@param x, y` multi-name | one annotation, governed by first name |
| non-function object | skipped |
| description already contains the annotation | skipped (idempotent) |
| multi-object topic, annotations agree | documented once |
| multi-object topic, annotations differ | **declined** (no annotation) |
| un-evaluable default | `(default \code{`<call>`})` (doc_formals fallback) |

## TDD plan (tests written and proven to fail first)

New fixture-package tests in `tests/testthat/` (same pattern as
`test-roxygen_unit_roclet.R`):

1. `@param x a number` with `f = function(x = 5)` + `pkgtools_rd` → Rd
   contains `(default \code{`5`}` — fails before implementation.
2. `@param y plain` with no default → Rd value exactly `plain` (no
   annotation, no spurious text).
3. `match.arg()` vector param → `(default ...; allowed: ...)` form.
4. Existing `@dparam` tag → still annotated (regression).
5. Description containing a hand-written `r doc_formals(f, x)` → no
   double annotation.
6. `pkgtools` loaded but `pkgtools_rd` **not** registered (plain rd roclet)
   → no annotation (scope test).
7. Data topic (`my_data <- 1:10` with `@param`-free roxygen) → no error, no
   change.
8. `@param ...` → untouched.
9. Multi-object topic (S3 methods), both objects have the same default for
   the documented param → annotated once.
10. Multi-object topic, objects disagree on the default → no annotation
    (declined).

Then: pkgtools dogfood — `document()` on pkgtools itself; review the Rd
diffs (defaults appear, e.g. `set_renv_repos()$wd`).

## Phases

- [x] **0. Revert point** — commit current HEAD before starting.
- **1. Red tests** — The fixture tests are present in the implementation commit. A separate failing run is unverified.
- [x] **2. Hook** — implement `add_param_defaults()` in
  `R/roxygen_inheritDotParams.R` (or `R/roxygen_param.R`) and call it from
  `roclet_process.roclet_pkgtools_rd` after the inheritance loop. Tests
  green.
- [x] **3. Alias** — shrink `roxy_tag_rd.roxy_tag_dparam` to the pass-through
  render; update its roxygen docs (deprecated); regenerate man pages.
- [x] **4. Docs** — vignette: rework "The `@dparam` Tag" section into
  "`@param` default documentation" with `@dparam` noted as a legacy alias;
  update `use_pkgtools()`/`doc_formals()` roxygen docs; NEWS entry.
- [x] **5. Dogfood + version** — `document()` pkgtools, review Rd diffs,
  bump to 1.1.0 (additive, non-breaking), run full suite.

## Version

Additive behaviour, gated on roclet selection, no API break: **1.1.0**
(minor). `@dparam` deprecation is soft (still works) — not breaking.

## Decisions (confirmed by the user, 2026-09-08)

1. **All** `@param`s with defaults are annotated when `pkgtools_rd` is
   selected. First-regeneration documentation diffs are accepted.
2. **No opt-out** — registering `pkgtools_rd` is the opt-in; nothing else
   needed.
3. `@dparam` is a **deprecated alias** now; removed in 2.0.
4. Multi-object topics: annotations are populated only when all objects
   **agree**; on disagreement the default value is declined.

## Open questions

(none — all resolved above)

## Risks / edge cases

- Multi-line param descriptions (`tag_two_part(..., multiline = "always")`
  can yield vector values) — the append must add a vector element, not
  `paste` across lines. Covered by test 2's sibling fixture if needed.
- `doc_formals()` evaluates the default in `rlang::fn_env(fn)` — only
  reaches into the loaded package namespace; failures are already
  try-guarded inside `doc_formals` (falls back to the formatted call).
- Parameters documented but absent from formals (e.g. re-exported S3
  methods): `doc_formals()` returns `""` for names not in the pairlist —
  no annotation, no error.
- Existing generated Rd files will change on first regeneration (expected,
  documented in NEWS).

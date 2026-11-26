# Resolved Issues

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

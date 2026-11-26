# Resolved Design Queries

## 1. `find_and_replace` scans `tests/` by default

**Expected:** `rDirectories` would cover `R/`, `data-raw/`, and `vignettes/` — but not
`tests/`. Test files contain assertions that shouldn't be subject to bulk find-and-replace.

**Actual:** The default is `c("data-raw", "R", "vignettes", "tests")`. It will modify
test files, and when called from inside a package (during `devtools::test`), it even
scans the pkgtools test files themselves.

**Question:** Is including `tests` intentional? If so, the documentation should warn
users that test code will be modified. If unintentional, it should be removed from
the default.

**Code:** `R/utils-find-replace.R:59-62`

**Resolution.** The parameter documentation explicitly lists `tests` in the default search path.

## 3. `.search_call_stack` requires explicit data flow through all call levels

**Expected:** Calling `.search_call_stack(.class = "data.frame")` from within nested
function calls would walk up the stack and find the first argument that is a data frame.

**Actual:** The function inspects the first parameter *name* of each stack frame and
looks it up in that frame. If a parameter is passed but not forwarded (e.g. `g()` called
from `f(x)` without passing `x`), the lookup finds nothing. The intermediate functions
must explicitly receive and forward the argument:

```r
f <- function(x) { g(x) }  # must pass x through
g <- function(x) { h(x) }  # must pass x through
h <- function(x) {
  df <- .search_call_stack(.class = "data.frame")
  nrow(df)
}
```

**Question:** This is clever but fragile — it depends on the caller's parameter naming.
Should there be a fallback mode that matches by position or by class? Or should this
be documented as a "convention required" function?

**Code:** `R/import-standalone-stack-tools.R:90-118`

**Resolution.** The current helper walks past frames that receive no arguments. A scratch run with `f(x) -> g() -> h()` returned `x`, as does the inline test in `R/import-standalone-stack-tools.R`. The roxygen unit generator also no longer uses this helper.

## 4. `.get_fn_name` returns the binding name, not `"<unknown>"`

**Expected:** Anonymous functions created with `function(x) x` would return
`"<unknown>"` since they have no explicit name.

**Actual:** The function looks up the function object in its calling environment and
returns the variable name it's bound to:

```r
anon <- function(x) x
.get_fn_name(anon)  # returns "anon", NOT "<unknown>"
```

Only a truly unbound anonymous function (e.g. passed directly as an argument) returns
`"<unknown>"`. This is actually more useful than the original expectation.

**Question:** No action needed — this is better behaviour. But should it be documented
explicitly since the `@unit` examples suggest it returns `<unknown>` for anonymous
functions?

**Code:** `R/import-standalone-stack-tools.R:45-59`

**Resolution.** The source documents that the helper looks for a defined name, and its examples and tests cover named and unbound functions.

## 9. `use_unit_test` emits `cli_alert_info()` messages

**Expected:** A setup function called once could run silently.

**Actual:** Always emits:
```
i Registering pktools build-time dependency in DESCRIPTION
i Registering pkgtools usage in DESCRIPTION
```

(Note: **"pktools"** is a typo in the second message.)

**Question:** Two issues:
1. `expect_silent()` is the wrong assertion for a user-facing function — the messages
   are user feedback. Should I use `expect_message()` instead?
2. There is a typo: `"pktools"` should be `"pkgtools"` on the second alert line.

**Code:** `R/use_unit.R:44-48`

**Resolution.** `use_pkgtools()` replaced `use_unit_test()` and still provides progress messages. Both registration messages now spell `pkgtools` correctly.

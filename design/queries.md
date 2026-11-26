# Open Design Queries

## 2. `set_renv_repos` requires *named* arguments

**Expected:** The function accepts repository URLs positionally, like `repos()`:

```r
set_renv_repos("terminological", "https://terminological.r-universe.dev", .wd = test_dir)
```

**Actual:** Positional arguments are silently ignored. The function uses
`rlang::list2(...)` internally, which only captures named arguments.

**Fix:** Must be:
```r
set_renv_repos(terminological = "https://terminological.r-universe.dev", .wd = test_dir)
```

**Question:** Should this use `rlang::list2(..., .named = TRUE)` to produce a clear error
on positional use, or should the docs be much more explicit?

**Code:** `R/set_renv_repos.R:15`

---

## 5. `standalone_snapshot` returns a multi-line character vector

**Expected:** A single-line string suitable for copy-paste into test code.

**Actual:** Returns a 4-element character vector (one element per line), because
`style_text()` wraps long expressions. To get valid R code you need
`paste(result, collapse = "\n")`.

```r
standalone_snapshot(42, .clip = FALSE)
# [1] "testthat::expect_equal("  "  rlang::hash(my_obj),"   "\"hashvalue\""            ")"
```

**Question:** Should the function accept a `multiline = FALSE` option for convenience,
or is the multi-line output intentional (for readability)?

**Code:** `R/roxygen_addins.R:140-167`

---

## 6. `style_text` converts `<-` to `=` unconditionally

**Expected:** Code like `x <- 1` would be formatted but preserve `<-`.

**Actual:** The pkgtools transformer forces `=` assignment:

```r
style_text("x <- 1")  # returns "x = 1"
```

This uses styler's `force_assignment_op` transformer and is a deliberate style
opinion, but it's a significant departure from typical R conventions.

**Question:** Should this be documented prominently as "pkgtools style prefers `=` over
`<-`"? And should there be an option to toggle it?

**Code:** `R/pkgtools-styler.R:64-70`

---

## 7. `.update_fenced_block` replaces content entirely

**Expected:** The function would merge or append new content alongside existing
content between fence markers.

**Actual:** The template completely replaces everything between the start and end
markers. Previous content is discarded:

```r
input <- c("#TEST start", "# old", "#TEST end")
.update_fenced_block(input, "# {{status}}", name = "test", status = "new", ...)
# Result: "#TEST start", "# test new", "#TEST end"  (old is gone)
```

**Question:** Is there value in a "merge" mode that preserves existing content?
The current name "update" might mislead users into thinking the old content
survives.

**Code:** `R/import-standalone-codegen.R:73-162`

---

## 8. `doc_formals` returns `"(default \\code{`NULL`} [NULL])"` for missing parameters

**Expected:** Calling `doc_formals(fn, nonexistent_param)` would return `""`
(empty string), allowing callers to distinguish "no parameter" from "has a default."

**Actual:** Returns `"(default \\code{`NULL`} [NULL])"` — the evaluated default of
`NULL` when the parameter doesn't exist.

```r
doc_formals(test_fn, missing_param)  # "(default \\code{`NULL`} [NULL])"
```

**Question:** Should truly missing parameters return `""` and parameters with
`NULL` as default return a distinct indicator like `"(no default)"`?

**Code:** `R/doc_formals.R:30-55`

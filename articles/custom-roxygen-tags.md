# Custom Roxygen Tags: @unit, @dparam, and @inheritDotParams

This vignette describes the custom `roxygen2` tags provided by
`pkgtools` (`@unit` and `@dparam`), and the `@inheritDotParams`
extension, which integrate unit testing and parameter documentation
directly into your function documentation.

## Setup

To enable pkgtools tags in your package, run once:

``` r

pkgtools::use_pkgtools()
```

This amends your `DESCRIPTION`:

- adds `pkgtools` to the `Roxygen` `packages` field and to
  `Config/Needs/build`;
- registers the `pkgtools_rd` and `pkgtools_unit` roclets in the
  `Roxygen` `roclets` field.

The roclets are required: `pkgtools_unit` writes the testthat files
generated from `@unit` tags, and `pkgtools_rd` provides the
`@inheritDotParams` extension. From pkgtools 1.0.0, packages that do not
register `pkgtools_unit` no longer regenerate their generated test files
on
[`devtools::document()`](https://devtools.r-lib.org/reference/document.html)
— run
[`use_pkgtools()`](https://terminological.github.io/pkgtools/reference/use_pkgtools.md)
to upgrade a package set up with an earlier version.

## The `@unit` Tag

The `@unit` tag lets you write unit test code directly in a function’s
roxygen block. When you run
[`devtools::document()`](https://devtools.r-lib.org/reference/document.html)
(or
[`pkgtools::document()`](https://terminological.github.io/pkgtools/reference/document.md)),
the test code is extracted and written to the corresponding test file
under `tests/testthat/`.

### Basic Usage

``` r

#' My function
#'
#' @param x a number
#' @return the square of x
#' @unit
#' testthat::expect_equal(my_func(2), 4)
#' testthat::expect_equal(my_func(0), 0)
my_func <- function(x) {
  x^2
}
```

After running
[`devtools::document()`](https://devtools.r-lib.org/reference/document.html),
the test is written to `tests/testthat/test-unit-my-file.R` (where
`my-file` corresponds to the R file containing `my_func`).

### How It Works

1.  The `@unit` tag must appear inside a roxygen block.
2.  The code between `@unit` and the next roxygen tag (or end of block)
    is extracted as test code, so it must be valid R — non-R lines (for
    example stray header text appended after the test code) will abort
    [`devtools::document()`](https://devtools.r-lib.org/reference/document.html)
    when the topic is generated.
3.  During
    [`devtools::document()`](https://devtools.r-lib.org/reference/document.html)
    the `pkgtools_unit` roclet collects one spec per `@unit` tag and
    writes the test files in its output phase.
4.  Each test is written as a fenced block
    (`# unit test start: <topic> ----` …
    `# unit test end: <topic> ----`) wrapped in a `test_that()` call,
    with a failure handler that links back to the source location.
5.  A `tests/testthat/unit-test-metadata.csv` file records when each
    topic’s tests were last generated; topics whose source file has not
    changed since are skipped, so repeated
    [`document()`](https://terminological.github.io/pkgtools/reference/document.md)
    runs stay fast. Fences for functions that no longer exist are
    removed automatically.

### Without Explicit Expectations

If no `expect_*` call is found in the `@unit` block, a
[`testthat::expect_no_error`](https://testthat.r-lib.org/reference/expect_no_error.html)
wrapper is used instead:

``` r

#' My function
#' @unit
#' my_func(5)  # will be wrapped in expect_no_error()
my_func <- function(x) x^2
```

### Multiple Functions

Each function can have its own `@unit` block. Tests are grouped by
source file, so `my_func` and another function from the same R file
share one test file.

### `@noRd` Functions

Since pkgtools 1.0.0, `@unit` tests are generated for `@noRd` functions
too. Earlier versions silently skipped them, because generation happened
inside Rd rendering and roxygen2 does not render `@noRd` topics. Such
functions get no “Unit tests” section in the Rd (there is no Rd file) —
only the generated test file.

## Default-value Documentation for `@param`

When the `pkgtools_rd` roclet is registered, plain `@param` tags are
automatically annotated with the parameter’s default value at
documentation time. Use plain `@param` tags in place of inline calls to
the deprecated
[`pkgtools::doc_formals()`](https://terminological.github.io/pkgtools/reference/doc_formals.md).

``` r

#' My function
#'
#' @param arg a categorical variable
#' @param n a sample size
#' @return a vector
#'
my_func <- function(
  arg = c("option one", "option two", "option three"),
  n = 123
) {
  arg = match.arg(arg)
  sample(letters, n, replace = TRUE)
}
```

renders as:

> {arg}{a categorical variable (default `option one`; allowed:
> `option one`, `option two`, `option three`)}
>
> {n}{a sample size (default `123` \[integer\])}

Details:

- Parameters **without** a default are left exactly as written.
- [`match.arg()`](https://rdrr.io/r/base/match.arg.html) vectors are
  documented with both the default and the allowed values; other atomic
  defaults show the value and its class; an unevaluable default shows
  the formatted call.
- If the description already contains a default note (it contains
  “(default”), no annotation is added, so hand-written notes are never
  doubled.
- For topics with multiple objects (e.g. S3 methods via `@rdname`), the
  annotation is only added when all objects agree on the default; on
  disagreement it is declined.
- `...` parameters are not annotated (they are owned by the
  `@inheritDotParams` extension).

### The `@dparam` Tag (deprecated)

`@dparam` is a deprecated alias of `@param` that behaves exactly the
same way. It exists only for backward compatibility and will be removed
in pkgtools 2.0 — migrate existing `@dparam` tags to `@param`.

## The `@inheritDotParams` Extension

`@inheritDotParams` is a standard `roxygen2` tag; the `pkgtools_rd`
roclet extends it so `...` documentation is inherited *transitively* (up
to three levels of wrapping) and, with a `pkg::fn` source, from other
installed packages. Inherited parameters are rendered in the Rd as
“Additional named arguments passed on to …”.

``` r

#' bar function
#'
#' @param bar_inherited documented in bar
#' @inheritDotParams foo
bar <- function(bar_inherited, ...) {}

#' foo function
#'
#' @param foo_inherited documented in foo
#' @inheritDotParams ggplot2::geom_bar
foo <- function(foo_inherited, ...) {}
```

`bar` inherits the dots documentation of `foo`, which in turn inherits
from
[`ggplot2::geom_bar`](https://ggplot2.tidyverse.org/reference/geom_bar.html).
A function can inherit from several sources by repeating the tag, and
individual parameters can be excluded with a `-` prefix:

``` r

#' @inheritDotParams dplyr::mutate -data
```

An unqualified source must be a documented topic of the current package.

## Integration with `@name`

For topics that don’t have an automatic name (e.g., objects, not
functions), use `@name` to set the topic name:

``` r

#' @name my_object
#' @format A data frame
#' @unit
#' testthat::expect_equal(nrow(my_object), 150)
my_object <- datasets::iris
```

## The `merge_code()` Gadget

When tests are generated or templates are applied,
[`merge_code()`](https://terminological.github.io/pkgtools/reference/merge_code.md)
may launch an interactive Shiny gadget to resolve conflicts. This
provides a three-panel diff viewer (original, suggestion, result) for
merging changes.

## Best Practices

1.  **Keep unit tests close to the function** — the `@unit` tag promotes
    colocation of documentation and tests.
2.  **Use `@unit` for small, focused tests** — complex test fixtures are
    still better as standalone `testthat` blocks.
3.  **Run
    [`devtools::document()`](https://devtools.r-lib.org/reference/document.html)
    regularly** — `@unit` tests are only written when documentation is
    regenerated.

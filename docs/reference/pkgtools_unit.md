# Roclet for `@unit` testthat file generation

The `pkgtools_unit` roclet writes the `tests/testthat/test-unit-*.R`
files (and their `unit-test-metadata.csv`) generated from `@unit`
roxygen tags. It is the replacement for the file-writing side effect
that used to live in `roxy_tag_rd.roxy_tag_unit`, and unlike that
approach it also generates tests for `@noRd` functions.

## Usage

``` r
pkgtools_unit()
```

## Details

Register it in `DESCRIPTION` (call
[`use_pkgtools()`](https://terminological.github.io/pkgtools/reference/use_pkgtools.md)
to do this automatically):

    Roxygen: list(markdown = TRUE, packages = "pkgtools",
      roclets = c("collate", "pkgtools::pkgtools_rd", "pkgtools::pkgtools_unit",
      "namespace"))

The "Unit tests" `.Rd` section is unaffected: it is still rendered by
the `rd` roclet via the (now pure) `roxy_tag_rd.roxy_tag_unit` method.
For `@noRd` blocks no `.Rd` file exists, so there is no section - only
the generated test file.

## Examples

``` r
fn_definition = "

#' A function with a unit test
#'
#' @return 1
#' @unit
#' testthat::expect_equal(unit_example_fn(), 1)
unit_example_fn = function() 1
"

# roc_proc_text() runs the preprocess + process phases. For this roclet
# the process phase returns one spec per @unit tag: the topic name, the
# source file/line, and the raw test code. The output phase (not run by
# roc_proc_text) is what actually writes the testthat files.
roxygen2::roc_proc_text(pkgtools_unit(), fn_definition)
#> [[1]]
#> [[1]]$topic
#> [1] "unit_example_fn"
#> 
#> [[1]]$is_fn
#> [1] TRUE
#> 
#> [[1]]$file
#> [1] "<text>"
#> 
#> [[1]]$relpath
#> [1] NA
#> 
#> [[1]]$line
#> [1] 6
#> 
#> [[1]]$code
#> [1] "\ntestthat::expect_equal(unit_example_fn(), 1)"
#> 
#> 
```

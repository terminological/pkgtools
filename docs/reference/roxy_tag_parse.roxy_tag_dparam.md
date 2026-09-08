# Parser for `@dparam` tags (deprecated alias of `@param`)

`@dparam` is a deprecated alias of `@param`: since pkgtools 1.1.0 the
default-value annotation is applied to plain `@param` tags by the
`pkgtools_rd` roclet (see design/dparam-as-param.md). This parser exists
only for backward compatibility and is identical to the built-in
`@param` parse; the tag will be removed in pkgtools 2.0.

## Usage

``` r
# S3 method for class 'roxy_tag_dparam'
roxy_tag_parse(x)
```

## Arguments

- x:

  A tag

## Value

a `roxy_tag` object with the `val` field set to the parsed value

## Examples

``` r
# This provides support to `roxygen2` and only gets executed in the context
# of `devtools::document()`. There is no interactive use of this function.
```

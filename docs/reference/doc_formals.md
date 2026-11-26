# Document default formal parameters in a function

**Deprecated since pkgtools 1.1.3.** Register the `pkgtools_rd` roclet
with
[`use_pkgtools()`](https://terminological.github.io/pkgtools/reference/use_pkgtools.md)
and document parameters with plain `@param` tags. The roclet adds each
default automatically during documentation.

## Usage

``` r
doc_formals(fn, param = NULL, dname = deparse(substitute(param)))
```

## Arguments

- fn:

  a function in the current package

- param:

  an unquoted parameter name (default `` `NULL` `` \[NULL\])

- dname:

  the parameter name as a string, derived from `param` by default
  (default `` `deparse(substitute(param))` `` \[character\])

## Value

An Rd annotation, or an empty string for a missing parameter or a
parameter with no default. A declared `NULL` default is documented.

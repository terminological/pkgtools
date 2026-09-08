# Set up a package for pkgtools roxygen tags

This function amends `DESCRIPTION` to register pkgtools as a build-time
dependency, adds `pkgtools` to the Roxygen `packages` field, and
registers the `pkgtools_rd` and `pkgtools_unit` roclets. Call it once
when setting up a new package that will use the `@unit` tag, automatic
default-value annotations for `@param` tags, or the `@inheritDotParams`
extension.

## Usage

``` r
use_pkgtools(path = ".")
```

## Arguments

- path:

  character path to the package (default `` `.` `` \[character\])

## Value

Nothing: called for file system side effects.

## Details

The roclets are required for the generated features to work:
`pkgtools_unit` writes the `testthat` files generated from `@unit` tags
(including for `@noRd` functions), and `pkgtools_rd` extends Rd
rendering with the `@inheritDotParams` extension and the `@param`
default-value annotations.

## Examples

``` r
if (FALSE) {
  use_pkgtools("/path/to/my/package")
}
```

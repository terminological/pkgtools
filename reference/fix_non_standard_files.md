# Add non-standard and hidden package files to .Rbuildignore

Scans the package directly using a fixed list of standard top-level R
package files and directories. Other top-level entries and hidden
entries inside standard directories are added as escaped, anchored paths
to `.Rbuildignore`. Standard hidden entries (`.Rbuildignore`,
`.Rinstignore`, `.aspell` and `vignettes/.install_extras`) are retained.
Ordinary nested resources are retained; directory symlinks are not
followed.

## Usage

``` r
fix_non_standard_files(pkg = ".", check)
```

## Arguments

- pkg:

  The package location, accepted by
  [`devtools::as.package()`](https://devtools.r-lib.org/reference/as.package.html).
  (default `` `.` `` \[character\])

- check:

  Ignored compatibility argument. No check result is needed and this
  argument is not evaluated.

## Value

Invisible NULL, called for its effect on `.Rbuildignore`.

## Details

Existing ignore lines are preserved. Paths already covered by their
case-insensitive Perl regular expressions are skipped, as are
descendants of excluded directories. Repeated calls make no changes
unless new files appear. No package build or check is run. Uses the
existing Git safety-point writer.

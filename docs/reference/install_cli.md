# Install pkgtools CLI tools

**Deprecated since pkgtools 1.1.4.**

## Usage

``` r
install_cli()
```

## Value

nothing

## Details

Creates symlinks from `system.file("pkgtools", "*.R")` into
`~/.local/bin/`, allowing each exported function to be run as a
command-line script.

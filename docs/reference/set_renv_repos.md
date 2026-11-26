# Adds new repositories to the beginning of an `renv` lockfile

Sets custom repositories (e.g. r-universe repositories) in a `renv`
lockfile to override CRAN repositories. The repository names and URLs
are written to the lockfile.

## Usage

``` r
set_renv_repos(..., .wd = here::here())
```

## Arguments

- ...:

  named repository URLs, with the repository name as the argument name

- .wd:

  the working directory (defaults to
  [`here::here()`](https://here.r-lib.org/reference/here.html))

## Value

nothing

## Examples

``` r
if (FALSE) {
  set_renv_repos(terminological = "https://terminological.r-universe.dev")
}
```

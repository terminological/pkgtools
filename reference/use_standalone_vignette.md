# Import a standalone for use in vignettes

Copies a standalone into `vignettes/` and updates the managed block in
`vignettes/setup.R`. Source the script in a setup chunk with
`source("setup.R", local = TRUE)` to check package requirements and load
the standalones in dependency order. From the project root, use
`source("vignettes/setup.R", local = TRUE, chdir = TRUE)`.

## Usage

``` r
use_standalone_vignette(
  repo_spec,
  file = NULL,
  ref = NULL,
  host = NULL,
  git_dir = fs::path_home("Git")
)
```

## Arguments

- repo_spec:

  GitHub repository in `OWNER/REPO` form.

- file:

  Standalone filename. The `standalone-` prefix and `.R` extension are
  optional. Omit it to select a file interactively. (default
  `` `NULL` `` \[NULL\])

- ref:

  Branch, tag, or commit. Omit it to prefer a matching local checkout
  before reading the repository's default branch on GitHub. (default
  `` `NULL` `` \[NULL\])

- host:

  Optional GitHub API URL, passed to
  [`gh::gh()`](https://gh.r-lib.org/reference/gh.html). (default
  `` `NULL` `` \[NULL\])

- git_dir:

  Directory containing local Git repositories. (default
  `` `fs::path_home("Git")` `` \[fs_path\])

## Value

Invisible NULL. Called for its effects on project files.

## Details

If the project has a DESCRIPTION, package requirements are added to
Suggests unless the package is already a required dependency. In an
analysis project, the setup script checks the packages in the current R
library.

YAML `imports:` and `suggests:` fields both contribute package
requirements, using the same package/version syntax. Both are added to
Suggests and checked by `setup.R`; the distinction only changes
dependency placement for
[`use_standalone()`](https://terminological.github.io/pkgtools/reference/use_standalone.md)
imports into a package's R directory.

Vignette standalones may reuse dependencies already imported into `R/`.
Other dependencies are imported into `vignettes/`. An R standalone
cannot depend on a vignette standalone. Duplicate names, different
sources for the same file, cycles, and unresolved dependencies stop the
import before files are written.

## Examples

``` r
if (FALSE) {
  use_standalone_vignette("terminological/ggrrr", "codegen")
}
```

# Project fixtures

These are deliberately defective text inputs for future static analysis and
standalone import tests. They are fixtures, so their findings are intentional.

| Pair | Input | Corrected output |
|---|---|---|
| Package | package/defective | package/corrected (placeholder) |
| Analysis with renv | analysis-renv/defective | analysis-renv/corrected (placeholder) |
| Bare analysis | analysis-bare/defective | analysis-bare/corrected (placeholder) |

manifest.csv records each annotated case and the intended interpretation.
IDs in source comments connect code to those rows. Some rows describe valid
controls that an analyzer should preserve. These expectations are independent
of the behavior of pkgtools' present analyzers. No corrected projects or
analyzer result format are specified yet.

Copy a defective directory to a temporary workspace before running tools that
modify files. The inputs are valid R, Markdown, DCF, or JSON, with semantic
defects. R files define functions and data without deliberately invoking their
broken examples. R Markdown chunks, @examples, and @unit blocks include code
that fails if executed. Ordinary comments, strings and non-R fenced blocks
also contain lookalikes.

The analysis projects deliberately have no DESCRIPTION. The renv.lock is a
small synthetic lockfile, with a reserved example.invalid repository.
Do not restore it. Startup files contain comments only, with the missing
setup explicitly identified. Future tests can stub renv install/snapshot
operations and GitHub requests.

pkgtools-test/R contains R/standalone-test.R and R/standalone-test-2.R.
It is a local upstream directory, with no nested Git repository. If exercising
local Git discovery, initialize a temporary copy and add a suitable remote.
For remote imports, serve these files through a mocked GitHub reader and as
a sibling directory to the importing project.

standalone-test-2.R declares a dependency on standalone-test.R and on rlang.
The analysis projects contain only the second file, so its private helper
cannot work until the first file and the loading/dependency setup are present.
Tests can assert the private .standalone_test_2() result after importing.

Vignette imports and setup.R cases exercise the two import destinations.
R helpers may serve vignette helpers. The reverse dependency is invalid.

The package fixture declares dplyr and purrr in Imports without attaching them.
The namespace deliberately supplies no import directives. stats and utils
are available in a normal analysis session, but their unqualified callbacks
still need explicit resolution in package code. The manifest identifies the
intended provider when a name such as filter is ambiguous.

Case RENV-LOCK refers to the omitted rlang record in the synthetic lockfile.
Case RENV-STALE refers to its terminological repository URL. These cases are
described here because JSON lockfiles cannot contain explanatory comments.

No fixture is a Git repository. Startup comments and repository metadata are
inputs for test harnesses, and all mutating or installation tests should use
temporary copies and mocked external services.

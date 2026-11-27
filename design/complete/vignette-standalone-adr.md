# Standalone imports for vignettes

Use the existing local and remote source lookup for both import commands.
Plan downloads and validate the combined standalone dependency graph before
writing to the project. A vignette standalone can reuse a dependency already
in R. Missing dependencies are imported into the directory of the requesting
standalone. Cycles, duplicate destinations, mismatched upstream sources, and
R dependencies on vignette standalones abort with file names in the error.

Keep vignette package requirements in Suggests when a stronger declaration
does not already cover them. Generate a managed block in vignettes/setup.R
and preserve user code outside it. The script checks package requirements
and sources standalones in dependency order. When the package source is
unavailable during a build, the script resolves R helpers from the package
namespace. Analysis projects source these helpers from the adjacent R folder.

A fixture with both R and vignette @unit tags verified that regular roxygen
documentation only processes the R file. No roclet change is needed.

# Defective analysis-bare fixture

This analysis project has no DESCRIPTION. The second standalone is present
but its standalone-test.R dependency is missing. Its private helper is
intentionally called in R/run-analysis.R and the vignette. The expected
corrected project will be authored later.

No renv.lock is present. Imports need dependency checks and sourcing in .Rprofile.

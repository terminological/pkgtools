# CLI and pins deprecations and RStudio reference

Retain both functions as exported entry points and emit lifecycle
deprecation warnings. Place the three live addin commands in a dedicated
pkgdown section selected by the `rstudio` concept. The addin registration
and bindings remain the same.

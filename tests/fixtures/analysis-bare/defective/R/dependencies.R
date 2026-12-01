# BARE-DEPS: rlang is required by the imported standalone, but startup has no check.
# A bare analysis project must not gain a DESCRIPTION just to declare its imports.
# BARE-LOCAL: this is a local-install call site for a stubbed package source.
install_development_package <- function() {
  pkgtools::install_local("../local-fixture-package")
}

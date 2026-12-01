# RENV-REPOS: repository names are required; these positional entries are invalid.
configure_repositories <- function() {
  pkgtools::set_renv_repos(
    "terminological", "https://terminological.r-universe.dev"
  )
}
# RENV-LOCAL: exercise local install and snapshot with a stubbed sibling path.
install_development_package <- function() {
  pkgtools::install_local("../local-fixture-package")
}

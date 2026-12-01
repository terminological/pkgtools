# ---
# repo: terminological/pkgtools-test
# file: standalone-test-2.R
# last-updated: '2026-11-27'
# license: https://unlicense.org
# dependencies: standalone-test.R
# imports: rlang
# ---


#' This function is available as an import test
#' it returns true if it and its imports were successful
.standalone_test_2 = function() {
  if (.standalone_test()) {
    rlang::inform("standalone test 2 called")
    return(TRUE)
  }
}

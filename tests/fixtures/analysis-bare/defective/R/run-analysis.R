# ANALYSIS-PRIVATE: the imported private function must be sourced, not exported.
# ANALYSIS-TRANSITIVE: standalone-test.R is missing, so this call cannot finish.
run_analysis <- function() {
  .standalone_test_2()
}

#' Run the local standalone
#' @examples
#' # ANALYSIS-EXAMPLE: needs the imported private helper in the environment.
#' .standalone_test_2()
#' @unit
#' # ANALYSIS-UNIT: needs the complete standalone dependency graph.
#' testthat::expect_true(.standalone_test_2())
analysis_helper <- function() run_analysis()

# ANALYSIS-LOOKALIKE: ordinary comments should not become imports or code.
# .standalone_test() and rlang::inform("text")

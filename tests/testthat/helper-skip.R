# Skip long-running tests unless full tests are requested.
#
# Run everything with:
#   Sys.setenv(INDIATS_FULL_TESTS = "true"); devtools::test()
# Go back to the quick run with:
#   Sys.unsetenv("INDIATS_FULL_TESTS")
# An environment variable (unlike an option) also reaches R CMD check, which
# runs tests in a separate R process.
skip_if_limited <- function() {
  if (!identical(tolower(Sys.getenv("INDIATS_FULL_TESTS")), "true")) {
    testthat::skip("Long-running test: set INDIATS_FULL_TESTS=true to run")
  }
}

if (requireNamespace("testthat", quietly = TRUE)) {
  library(testthat)
  library(sitemix)
  test_check("sitemix")
} else {
  message("testthat is unavailable. Run tests/minimal-smoke.R for the base R checks.")
}

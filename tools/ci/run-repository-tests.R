#!/usr/bin/env Rscript
# Run from the checkout. These checks intentionally depend on repository files.
required <- c(
  "DESCRIPTION", "tools/ci/tests", "inst", ".github/dependabot.yml",
  ".github/workflows/R-CMD-check.yaml", ".github/workflows/pkgdown.yaml"
)
stopifnot(all(file.exists(required)))
if (!requireNamespace("testthat", quietly = TRUE) || !requireNamespace("pkgload", quietly = TRUE)) {
  stop("Full repository verification requires testthat and pkgload.", call. = FALSE)
}
Sys.setenv(NOT_CRAN = "true")
pkgload::load_all(".", quiet = TRUE, helpers = FALSE)
result <- testthat::test_dir(
  "tools/ci/tests", reporter = "summary", load_package = "none",
  stop_on_failure = TRUE, stop_on_warning = TRUE
)
records <- as.data.frame(result)
expected <- c(
  "test-article-examples.R", "test-error-classes.R", "test-public-surface.R",
  "test-test-architecture.R", "test-smoothing-simulation.R"
)
stopifnot(
  nrow(records) > 0L, setequal(records$file, expected), !any(records$skipped),
  all(records$passed > 0L), all(records$failed == 0L), !any(records$error), !any(records$warning > 0L)
)
gate <- new.env(parent = baseenv())
sys.source("tools/ci/audit-test-budget.R", envir = gate)
packages <- vapply(c("dplyr", "ggplot2", "mgcv"), gate$sm_test_arch_package_available, logical(1))
issues <- gate$sm_test_arch_block_issues(".", "repository", records, packages)
if (length(issues)) stop(paste(issues, collapse = "\n"), call. = FALSE)
cat("Repository tests:", nrow(records), "blocks,", sum(records$passed), "expectations passed.\n")
args <- commandArgs(trailingOnly = TRUE)
if (length(args)) {
  utils::write.csv(
    records[c("file", "test", "passed", "failed", "error", "warning", "skipped")],
    args[[1L]], row.names = FALSE
  )
}

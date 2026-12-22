test_that("source and generated docs name only registered condition tokens", {
  package_root <- normalizePath(
    testthat::test_path("..", "..", ".."),
    winslash = "/",
    mustWork = TRUE
  )
  files <- c(
    list.files(file.path(package_root, "R"), pattern = "\\.R$", full.names = TRUE),
    list.files(file.path(package_root, "man"), pattern = "\\.Rd$", full.names = TRUE)
  )
  expect_true(any(endsWith(files, ".R")))
  expect_true(any(endsWith(files, ".Rd")))
  text <- paste(
    unlist(lapply(files, readLines, warn = FALSE), use.names = FALSE),
    collapse = "\n"
  )
  matches <- gregexpr(
    "sitemix_(?:error|warning)(?:_[A-Za-z0-9]+)*",
    text,
    perl = TRUE
  )
  documented <- unique(regmatches(text, matches)[[1L]])
  expect_true("sitemix_error" %in% documented)
  registered <- unique(c(
    "sitemix_error",
    sitemix:::.sm_input_error_classes,
    sitemix:::.sm_argument_error_classes,
    sitemix:::.sm_estimate_error_classes,
    sitemix:::.sm_vcov_error_classes,
    sitemix:::.sm_aggregate_error_classes,
    sitemix:::.sm_warning_classes_known,
    unname(sitemix:::.sm_diagnostic_warning_codes_known)
  ))

  expect_length(setdiff(documented, registered), 0L)
})

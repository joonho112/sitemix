# Enumerate small sets independently of the package's count and pair builders.
indicator_orders <- function(labels) {
  if (length(labels) == 1L) return(list(labels))
  do.call(c, lapply(labels, function(first) {
    lapply(indicator_orders(setdiff(labels, first)), function(rest) c(first, rest))
  }))
}

expect_record_moments <- function(data, labels, vjt) {
  x <- as.matrix(data[labels])
  means <- colMeans(x)
  out <- sm_estimate(
    data, "multivariate", indicators = labels, vst = "none", vjt = vjt
  )
  testthat::expect_identical(out$indicator, labels)
  testthat::expect_equal(out$theta_raw, unname(means), tolerance = 1e-12)
  if (vjt) {
    expected <- crossprod(sweep(x, 2L, means)) / nrow(x)^2
    actual <- as.matrix(out$V[[1L]])
    testthat::expect_identical(dimnames(actual), list(labels, labels))
    testthat::expect_lt(max(abs(actual - expected)), 1e-12)
  }
  invisible(out)
}

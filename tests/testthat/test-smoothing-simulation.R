test_that("fixed counts smooth without consuming randomness or changing the estimates", {
  d <- data.frame(
    site_id = sprintf("S%02d", 1:8), year = 2024L,
    n_jt = 10:17, c_jt_x = c(1L, 3L, 2L, 4L, 7L, 5L, 8L, 6L)
  )
  e <- sm_estimate_from_counts(d, "binomial", "x", vst = "none", vjt = TRUE)
  expected <- d$c_jt_x / d$n_jt
  expect_equal(e$theta_raw, expected)
  expect_equal(e$se_raw, sqrt(expected * (1 - expected) / d$n_jt))

  # Restore both the stream and the generator settings on exit, including errors.
  withr::with_seed(418L, {
    state <- .Random.seed
    kind <- RNGkind()
    s <- sm_smooth_variance(e, scale = "se", min_rows = 5L)
    expect_identical(s$se, e$se)
    expect_identical(s$V, e$V)
    expect_true(all(is.finite(s$se_smoothed)))
    expect_error(
      sm_smooth_variance(e, scale = "se", min_rows = 5L, overwrite = TRUE),
      class = "sitemix_error_smoothing_v_stale"
    )
    expect_identical(RNGkind(), kind)
    expect_identical(.Random.seed, state)
  })
})

# Exercise the installed package even when no suggested packages are present.
library(sitemix)

local({
  students <- data.frame(site_id = "S", year = 2024L, x = c(1L, 0L, 0L, 0L))
  counts <- data.frame(site_id = "S", year = 2024L, n_jt = 4L, c_jt_x = 1L)
  published <- data.frame(site_id = "S", year = 2024L, n_jt = 4L, c_jt = 1L)
  inputs <- list(
    function(N) sm_estimate(students, "binomial", "x", vst = "none", fpc = N),
    function(N) sm_estimate_from_counts(counts, "binomial", "x", vst = "none", fpc = N),
    function(N) sm_estimate_from_aggregates(published, "binomial", "x", vst = "none", fpc = N)
  )
  for (fit in inputs) {
    for (size in list(NULL, 4L)) {
      e <- fit(size)
      expected <- if (is.null(size)) sqrt(0.25 * 0.75 / 4) else 0
      stopifnot(
        nrow(e) == 1L, e$n == 4L, e$theta_raw == 0.25, e$theta_hat == 0.25,
        abs(e$se_raw - expected) < 1e-14, abs(e$se - expected) < 1e-14
      )
      if (!is.null(size)) stopifnot(e$se == 0, e$se_raw == 0)
    }
  }
})

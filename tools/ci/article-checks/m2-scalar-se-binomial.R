# Figure of the three SEs for zero to nine eligible students among nine.
after("three-scales", {
  p <- 1:8 / 9
  drawn <- ggplot2::ggplot_build(ggplot2::last_plot())$data[[1]]
  y <- drawn$y
  panel <- drawn$PANEL
  verify("m2-new-1", isTRUE(all.equal(y[panel == 1][2:9], sqrt(p * (1 - p) / 9))))
  verify("m2-new-2", isTRUE(all.equal(y[panel == 1][c(1, 10)], rep(qnorm(0.975) / (2 * (9 + qnorm(0.975)^2)), 2))))
  verify("m2-new-3", isTRUE(all.equal(y[panel == 2], rep(1 / 6, 10))))
  verify("m2-new-4", isTRUE(all.equal(y[panel == 3], 1 / sqrt(9 * p * (1 - p)))))
  verify("m2-new-5", identical(round(c(y[panel == 1][2:3], y[panel == 3][1:2]), 3), c(0.105, 0.139, 1.061, 0.802)))
  verify("m2-new-6", identical(drawn$shape == 1, drawn$x %in% c(0, 100)))
})

# The exact standard deviation of the transformed proportion, one probability at a time.
after("exact-arcsine", {
  direct <- function(n, p) {
    y <- asin(sqrt(0:n / n))
    w <- dbinom(0:n, n, p)
    sqrt(sum(w * (y - sum(w * y))^2))
  }
  middle <- abs(exact$prob - 0.5) < 0.455
  verify("m2-new-7", isTRUE(all.equal(exact$exact_sd, mapply(direct, exact$n, exact$prob), tolerance = 1e-9)))
  verify("m2-new-8", identical(round(exact$ratio[exact$n == 9][c(50, 12)], 2), c(1.08, 1.30)))
  verify("m2-new-9", identical(round(range(exact$prob[exact$n == 9 & exact$ratio > 1]), 2), c(0.04, 0.96)))
  verify("m2-new-10", all(
    all(abs(exact$ratio[exact$n == 144 & middle] - 1) < 0.05),
    exact$ratio[exact$n == 144][4] > 1.05
  ))
  verify("m2-new-11", identical(round(exact$exact_sd[exact$n == 9][11], 3), 0.215))
})

after("records-and-counts", {
  interior <- which(from_records$theta_raw > 0 & from_records$theta_raw < 1)
  verify("m2-02-1.1", all.equal(
    from_records$theta_hat[interior],
    asin(sqrt(from_records$theta_raw[interior])),
    tolerance = 1e-10
  ))
  verify("m2-02-2.1", all.equal(from_records$se[interior], 1 / (2 * sqrt(from_records$n[interior])), tolerance = 1e-10))
  verify("m2-02-3.1", length(interior) == 50L)
  verify("m2-02-3.2", nrow(from_records) == 50L)
  verify("m2-02-3.3", identical(from_records$site_id, from_counts$site_id))
  verify("m2-02-3.4", identical(from_records$year, from_counts$year))
  verify("m2-02-3.5", identical(from_records$indicator, from_counts$indicator))
  verify("m2-02-3.6", identical(from_records$n, from_counts$n))
  verify("m2-02-4.1", all.equal(from_records$theta_hat, from_counts$theta_hat, tolerance = 1e-10))
  verify("m2-02-5.1", all.equal(from_records$se, from_counts$se, tolerance = 1e-10))
})

after("boundary", {
  z <- qnorm(0.975)
  raw <- sm_estimate_from_counts(ten, family = "binomial", indicator = "y", vst = "none")
  at_a <- vapply(c("none", "wilson_floor", "agresti_coull"), function(m) estimate_y(m)$se_raw[ten$site_id == "A"], 0)
  verify("m2-03-1.1", all.equal(raw$se[raw$site_id == "A"], z / (2 * (10 + z^2)), tolerance = 1e-10))
  verify("m2-03-2.1", raw$var_method[raw$site_id == "A"] == "wilson_boundary_surrogate")
  verify("m2-new-12", identical(unname(round(at_a, 4)), c(0, 0.0708, 0.0929)))
  verify("m2-new-13", isTRUE(all.equal(raw$se[raw$site_id == "B"], sqrt(0.25 / 10))))
  verify("m2-new-14", isTRUE(all.equal(estimate_y("none")$se, rep(1 / (2 * sqrt(10)), nrow(ten)))))
})

after("logit-at-b", {
  b <- ten[ten$site_id == "B", ]
  logit <- sm_estimate_from_counts(b, family = "binomial", indicator = "y", vst = "logit")
  both <- tryCatch(
    sm_estimate_from_counts(ten, family = "binomial", indicator = "y", vst = "logit"),
    error = identity
  )
  verify("m2-03-3.1", abs(logit$theta_hat - log(0.5 / 0.5)) < 1e-10)
  verify("m2-03-3.2", abs(logit$se - 1 / sqrt(10 * 0.5 * 0.5)) < 1e-12)
  verify("m2-03-4.1", inherits(both, "sitemix_error_estimate_var_method"))
})

after("sample-fpc", {
  verify("m2-04-1.1", all.equal(plug_in$se, (1 / (2 * sqrt(8))) * sqrt(12 / 19), tolerance = 1e-12))
  verify("m2-04-2.1", all.equal(plug_in$variance_multiplier_applied, 12 / 19, tolerance = 1e-12))
  verify("m2-04-3.1", all.equal(corrected$se, (1 / (2 * sqrt(7))) * sqrt(12 / 20), tolerance = 1e-12))
  verify("m2-04-4.1", all.equal(corrected$variance_multiplier_applied, 12 / 20, tolerance = 1e-12))
  verify("m2-04-5.1", identical(corrected$n_eff, 8) && identical(plug_in$n_eff, 8))
  verify("m2-new-15", identical(round(c(plug_in$se_raw, corrected$se_raw)^2, 5), c(0.01850, 0.02009)))
})

# The same calls as in the text, with the covariance matrix added.
after("anscombe-census", {
  fit <- sm_estimate_from_counts(
    none_of_ten, family = "binomial", indicator = "y",
    anscombe = TRUE, fpc = c(20, 10), vjt = TRUE
  )
  q <- (fit$population_size - 10) / (fit$population_size - 1)
  verify("m2-05-1.1", identical(fit$theta_raw, c(0, 0)))
  verify("m2-05-1.2", identical(fit$n_eff, c(10.5, 10.5)))
  verify("m2-05-1.3", isTRUE(all.equal(fit$theta_hat, rep(asin(sqrt(0.375 / 10.75)), 2), tolerance = 1e-12)))
  verify("m2-05-1.4", all(abs(fit$se^2 - q / (4 * 10.5)) < 1e-12))
  verify("m2-05-1.5", all(abs(vapply(fit$V, function(v) as.matrix(v)[1, 1], 0) - fit$se^2) < 1e-12))
  verify("m2-new-16", identical(round(fit$se, 5), c(0.11194, 0)) && identical(round(fit$se_raw, 5), c(0.05136, 0)))
})

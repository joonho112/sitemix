after("arcsine-fit", {
  verify("m6-02-1.1", all(is.finite(arcsine_fit$se_smoothed)))
  verify("m6-02-2.1", all(arcsine_fit$se_smoothed >= 0))
  verify("m6-02-3.1", identical(deparse(formula(attr(arcsine_fit, "smoother_fit"))), "log_var ~ log_n"))
  verify("m6-02-5.1", all.equal(arcsine_fit$se, est$se, tolerance = 1e-12))
  verify("m6-02-6.1", identical(arcsine_fit$var_method, est$var_method))
  verify("m6-02-7.1", "var_method_smoothed" %in% names(arcsine_fit))
  # Every point of the figure lies on the line of equality.
  verify("m6-new-1", max(abs(arcsine_fit$se_smoothed - est$se)) < 1e-10)
  verify("m6-new-2", attr(arcsine_fit, "smoothing")$n_eligible == 50L)
})

after("raw-fit", {
  verify("m6-02-4.1", identical(
    deparse(formula(attr(with_rate, "smoother_fit"))), "log_var ~ log_n + offset(p_offset)"
  ))
  with_offset <- unname(coef(attr(with_rate, "smoother_fit")))
  on_arcsine <- unname(coef(attr(arcsine_fit, "smoother_fit")))
  verify("m6-new-3", max(abs(with_offset - c(0, -1))) < 1e-8)
  verify("m6-new-4", max(abs(on_arcsine - c(-log(4), -1))) < 1e-8)
  verify("m6-new-5", max(abs(with_rate$se_raw_smoothed - est$se_raw)) < 1e-10)
  two <- match(c("S001", "S003"), est$site_id)
  verify("m6-new-6", identical(est$n[two], c(9L, 8L)) && identical(round(100 * est$theta_raw[two], 1), c(11.1, 50)))
  verify("m6-new-7", identical(round(100 * est$se_raw[two], 1), c(10.5, 17.7)))
  verify("m6-new-8", identical(round(100 * without_rate$se_raw_smoothed[two], 1), c(15.1, 16.0)))
  # Without the offset, the number of students decides the fitted SE.
  spread <- tapply(without_rate$se_raw_smoothed, est$n, function(v) diff(range(v)))
  verify("m6-new-9", max(spread) < 1e-12)
  # S001 is the farthest point above the line.
  above <- without_rate$se_raw_smoothed - est$se_raw
  verify("m6-new-10", est$site_id[which.max(above)] == "S001")
  verify("m6-new-13", sum(above > 0) == 15L && sum(above < 0) == 35L)
})

after("finite-population", {
  before <- sitemix::sm_estimate_from_counts(
    sampled_half,
    family = "binomial", indicator = "frpm", fpc = 2 * sampled_half$n_jt
  )
  fpc_fields <- c(
    "population_size", "sampling_fraction", "fpc_variance_multiplier", "fpc_se_multiplier",
    "variance_multiplier_applied", "se_multiplier_applied", "sampling_design", "variance_rule"
  )
  verify("m6-02-8.1", identical(half_fit$se, before$se))
  verify("m6-02-9.1", identical(half_fit$se_raw, before$se_raw))
  verify("m6-02-10.1", all(
    all(fpc_fields %in% names(half_fit)),
    identical(as.list(half_fit)[fpc_fields], as.list(before)[fpc_fields])
  ))
  s001 <- half_fit[half_fit$site_id == "S001", ]
  verify("m6-new-11", isTRUE(all.equal(s001$fpc_variance_multiplier, 9 / 17)))
  verify("m6-new-12", identical(round(c(s001$se, s001$se_smoothed), 4), c(0.1213, 0.1207)))
})

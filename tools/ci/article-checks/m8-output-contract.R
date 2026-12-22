after("s001", {
  verify("m8-new-1", identical(round(s001$theta_raw, 3), c(0.111, 0.222)))
  verify("m8-new-2", identical(round(s001$theta_hat, 3), c(0.340, 0.491)))
  verify("m8-new-3", identical(round(s001$se_raw, 3), c(0.105, 0.139)) && all(round(s001$se, 3) == 0.167))
  verify("m8-new-4", identical(names(est)[c(1, 18)], c("site_id", "flag_below_accountability")))
  verify("m8-02-1.1", nrow(as.data.frame(est)[setdiff(names(est), c("V", "K"))]) == nrow(est))
})

after("fpc-fields", {
  fpc_fields <- c(
    "population_size", "sampling_fraction", "fpc_variance_multiplier", "fpc_se_multiplier",
    "variance_multiplier_applied", "se_multiplier_applied", "sampling_design", "variance_rule"
  )
  verify("m8-03-1.1", all(fpc_fields %in% names(est_fpc)))
  verify("m8-03-2.1", !anyNA(est_fpc[fpc_fields]))
  verify("m8-03-3.1", identical(est_fpc$n_eff, 8))
  verify("m8-new-5", isTRUE(all.equal(est_fpc$fpc_variance_multiplier, 12 / 19)) && est_fpc$sampling_fraction == 0.4)
  verify("m8-new-6", isTRUE(all.equal(est_fpc$se_multiplier_applied, sqrt(12 / 19))))
  verify("m8-new-7", isTRUE(all.equal(est_fpc$se_raw, sqrt(3 / 8 * 5 / 8 / 8 * 12 / 19))))
  verify("m8-07-1.4", identical(est_fpc[, "n", drop = TRUE], est_fpc$n))
  verify("m8-07-1.6", ncol(est_fpc["n"]) == 1L)
})

after("weights", {
  summary <- sitemix::sm_diagnose(est, verbose = FALSE)
  usable <- is.finite(est$theta_hat) & is.finite(est$se) & est$se > 0
  verify("m8-02-2.1", summary$scalar_uncertainty_finite)
  verify("m8-02-3.1", summary$scalar_se_positive)
  verify("m8-02-4.1", summary$indicator_scale_consistent)
  verify("m8-02-5.1", sum(table(usable)) == nrow(est) && nrow(est) == 100L)
  verify("m8-new-8", all(usable))
})

after("matrix-and-table", {
  verify("m8-04-2.1", all(vapply(s001$V, identical, logical(1), v)))
  verify("m8-04-3.1", identical(v$site_id, s001$site_id[1]))
  verify("m8-04-4.1", identical(v$year, s001$year[1]))
  verify("m8-04-5.1", !anyDuplicated(s001$indicator))
  verify("m8-04-6.1", setequal(s001$indicator, v$indicator_order))
  verify("m8-04-7.1", !anyNA(match(v$indicator_order, s001$indicator)))
  verify("m8-04-7.2", length(v$indicator_order) == nrow(s001))
  verify("m8-04-8.1", identical(s001$indicator, v$indicator_order))
  verify("m8-04-9.1", nrow(v$matrix) == ncol(v$matrix))
  verify("m8-04-10.1", all(s001$K == nrow(v$matrix)))
  one <- sitemix::sm_estimate(
    prek_sim[prek_sim$year == 2024, ],
    family = "binomial", indicator = "frpm", vjt = TRUE
  )
  verify("m8-04-11.1", nrow(as.matrix(one$V[[1]])) == 1L && !"K" %in% names(one))
  verify("m8-04-12.1", isTRUE(all.equal(as.matrix(v), t(as.matrix(v)), tolerance = 1e-12)))
  verify("m8-04-13.1", identical(rownames(as.matrix(v)), v$indicator_order))
  verify("m8-04-14.1", identical(colnames(as.matrix(v)), v$indicator_order))
  verify("m8-05-2.1", identical(v$vcov_scale, "raw"))
  verify("m8-05-3.1", identical(v$diag_contract, "row_se_raw_squared"))
  verify("m8-05-4.1", max(abs(diag(as.matrix(v)) - s001$se_raw^2)) < 1e-12)
  verify("m8-07-1.5", identical(est[, "V", drop = TRUE], est$V))
})

after("check-matrices", {
  summary <- sitemix::sm_diagnose(est, verbose = FALSE)
  rows <- sitemix::sm_diagnose(est, level = "row", verbose = FALSE)
  matrices <- sitemix::sm_diagnose(est, level = "vcov", verbose = FALSE)
  verify("m8-04-1.1", summary$v_present)
  verify("m8-04-1.2", summary$v_valid)
  verify("m8-04-1.3", summary$n_identified == nrow(rows) && !"estimate_status" %in% names(rows))
  verify("m8-04-1.4", !any(rows$flag_suppressed))
  verify("m8-04-1.5", !any(rows$suppression_sensitivity_role != "none"))
  verify("m8-04-1.6", is.na(summary$smoothing_provenance_valid) && !summary$v_stale)
  verify("m8-04-1.7", identical(summary$v_stale, FALSE))
  verify("m8-04-1.8", !any(rows$diag_severity == "error"))
  verify("m8-04-1.9", all(matrices$v_valid))
  verify("m8-04-1.10", all(matrices$psd_ok))
  verify("m8-04-1.11", all(matrices$repeated_v_equal))
  verify("m8-04-1.12", all(is.na(matrices$row_sum_zero_ok)) && all(matrices$vcov_method == "sur"))
  verify("m8-04-1.13", !any(matrices$diag_severity == "error"))
  verify("m8-05-1.1", !summary$estimate_vcov_scale_compatible)
  verify("m8-new-9", nrow(matrices) == 50L && all(matrices$vcov_method == "sur") && all(matrices$vcov_scale == "raw"))
})

after("raw-contrast", {
  se <- sqrt(drop(t(a) %*% V %*% a))
  records <- prek_sim[prek_sim$site_id == "S001" & prek_sim$year == 2024, ]
  gap <- records$frpm - records$snap
  verify("m8-05-5.1", identical(v$vcov_scale, "raw"))
  verify("m8-05-5.2", !anyNA(theta) && identical(names(theta), names(a)))
  verify("m8-05-6.1", is.finite(sum(a * theta)) && round(100 * sum(a * theta), 1) == -11.1)
  verify("m8-05-6.2", is.finite(se) && round(100 * se, 1) == 18.9)
  verify("m8-05-6.3", drop(t(a) %*% V %*% a) >= -1e-14)
  verify("m8-new-10", isTRUE(all.equal(se^2, 26 / 729)) && isTRUE(all.equal(V["frpm", "snap"], -2 / 729)))
  verify("m8-new-11", isTRUE(all.equal(se, sqrt(mean((gap - mean(gap))^2) / 9))))
})

after("frechet-stress", {
  row <- subset(as.data.frame(summary(envelope)), scenario == "negative_dependence_stress")
  pair <- envelope$raw_pairwise_intervals[1, ]
  verify("m8-06-1.1", identical(envelope$projected_scenario_role, "stress_scenario_not_bound"))
  verify("m8-06-1.2", identical(envelope$covariance_scale, "raw"))
  verify("m8-06-1.3", all(envelope$raw_pairwise_intervals$interval_scope == "formal_raw_pairwise_interval"))
  verify("m8-06-2.1", nrow(row) == 1L)
  verify("m8-06-2.2", row$diagonal_preserved)
  verify("m8-06-2.3", row$symmetry_preserved)
  verify("m8-06-2.4", row$psd_preserved)
  verify("m8-06-2.5", row$projection_attempted && isTRUE(row$converged))
  verify("m8-new-12", row$projection_status == "projected" && round(row$projection_distance_relative, 3) == 0.165)
  verify("m8-new-13", row$sign_changes == 0 && row$raw_interval_violations == 0 && row$projected_order_reversals == 0)
  verify("m8-new-14", all(
    isTRUE(all.equal(pair$pairwise_covariance_lower, -0.0014)),
    isTRUE(all.equal(pair$pairwise_covariance_upper, 0.0006))
  ))
})

after("stress-contrast", {
  variance <- drop(t(a) %*% stress[names(a), names(a)] %*% a)
  position <- match("D::2025", envelope$site_keys$site_key)
  verify("m8-06-3.1", length(position) == 1L)
  verify("m8-06-3.2", !is.na(position))
  verify("m8-06-4.1", is.matrix(stress))
  verify("m8-06-4.2", !inherits(stress, "sm_vcov") && inherits(envelope, "sm_frechet_envelope"))
  verify("m8-06-4.3", identical(colnames(stress), rownames(stress)))
  verify("m8-06-4.4", setequal(rownames(stress), names(a)))
  verify("m8-06-4.5", !anyNA(a[rownames(stress)]))
  verify("m8-new-15", round(stress["a", "b"], 5) == -0.00103 && round(variance, 5) == 0.00576)
})

after("save", {
  verify("m8-new-16", identical(readRDS(file), est))
})

after("disclosure", {
  scalars <- est[setdiff(names(est), c("V", "K"))]
  verify("m8-07-1.1", inherits(scalars, "sitemix_estimates"))
  verify("m8-07-1.2", is.null(attr(report, "student_counts")) && !is.null(attr(s001, "student_counts")))
  verify("m8-07-1.3", !inherits(report, "sitemix_estimates") && inherits(s001, "sitemix_estimates"))
  verify("m8-new-17", nrow(attr(s001, "student_counts")) == 50L)
  verify("m8-new-18", !is.null(attr(dplyr::as_tibble(s001), "student_counts")))
  verify("m8-new-19", identical(names(attributes(report)), c("names", "row.names", "class")))
})

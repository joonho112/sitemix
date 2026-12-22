# One of nine students at S001 is eligible for meals and two are enrolled in
# SNAP. Nobody is in both groups.
after("overlap", {
  s1 <- students[students$site_id == "S001", ]
  verify("a8-12-1.17", nrow(s1) == 9L)
  verify("a8-12-1.18", sum(s1$frpm) == 1L)
  verify("a8-12-1.19", sum(s1$snap) == 2L)
  verify("a8-12-1.20", sum(s1$frpm == 1 & s1$snap == 1) == 0L)
  v <- as.matrix(est$V[[1]])
  verify("a8-new-1", isTRUE(all.equal(v["frpm", "snap"], -2 / 729)))
  verify("a8-new-2", isTRUE(all.equal(unname(diag(v)), c(8, 14) / 729)))
  verify("a8-new-3", identical(round(100 * sqrt(sum(diag(v)) - c(2, 0) * v["frpm", "snap"]), 1), c(18.9, 17.4)))
})

after("check-matrices", {
  whole <- sitemix::sm_diagnose(est, verbose = FALSE)
  rows <- sitemix::sm_diagnose(est, level = "row", verbose = FALSE)
  matrices <- sitemix::sm_diagnose(est, level = "vcov", verbose = FALSE)
  verify("a8-08-1.1", whole$n_identified == 100L)
  verify("a8-08-1.2", !any(rows$flag_suppressed))
  verify("a8-08-1.3", is.na(whole$smoothing_provenance_valid) && !whole$v_stale)
  verify("a8-08-1.4", identical(whole$v_stale, FALSE))
  verify("a8-08-1.5", all(matrices$v_valid))
  verify("a8-08-1.6", all(matrices$psd_ok))
  verify("a8-08-1.7", all(matrices$repeated_v_equal))
  verify("a8-08-1.8", !any(matrices$diag_severity == "error"))
  verify("a8-12-1.2", inherits(est, "sitemix_estimates"))
  verify("a8-12-1.11", whole$v_present)
  verify("a8-12-1.12", whole$v_valid)
  verify("a8-12-1.13", !whole$estimate_vcov_scale_compatible)
  verify("a8-new-4", nrow(matrices) == 50L && all(matrices$vcov_method == "sur"))
})

# The matrix used for each site belongs to it and lines up with its estimates.
after("differences", {
  first <- which(!duplicated(est[c("site_id", "year")]))
  verify("a8-09-1.1", all(est$site_id == vapply(est$V, `[[`, character(1), "site_id")))
  verify("a8-09-1.2", all(est$year == vapply(est$V, `[[`, integer(1), "year")))
  verify("a8-09-2.1", !anyDuplicated(as.data.frame(est)[c("site_id", "year", "indicator")]))
  verify("a8-09-2.2", all(est$indicator == rep(c("frpm", "snap"), 50)))
  verify("a8-09-2.3", all(vapply(est$V, function(v) setequal(v$indicator_order, c("frpm", "snap")), NA)))
  verify("a8-09-2.4", all(est$K == 2L))
  verify("a8-09-2.5", all(mapply(identical, est$V[first], est$V[first + 1L])))
  labels <- lapply(est$V, function(v) dimnames(as.matrix(v)))
  verify("a8-09-3.1", all(vapply(labels, function(l) identical(l[[1]], c("frpm", "snap")), NA)))
  verify("a8-09-3.2", all(vapply(labels, function(l) identical(l[[2]], c("frpm", "snap")), NA)))
  verify("a8-09-3.3", all(vapply(est$V, `[[`, "", "vcov_scale") == "raw"))
  verify("a8-09-3.4", all(vapply(est$V, `[[`, "", "diag_contract") == "row_se_raw_squared"))
  diagonal <- unlist(lapply(est$V[first], function(v) diag(as.matrix(v))))
  verify("a8-09-3.5", max(abs(diagonal - est$se_raw^2)) < 1e-12)
  verify("a8-09-3.6", all(is.finite(est$theta_raw)))
  verify("a8-09-4.1", all(is.finite(differences$se)))
  smallest <- vapply(est$V[first], function(v) sum(as.matrix(v) * c(1, -1, -1, 1)), numeric(1))
  verify("a8-09-4.2", all(smallest >= -1e-14))
  verify("a8-10-1.1", sum(differences$site_id == "S001") == 1L)
  verify("a8-12-1.14", nrow(differences) == 50L)
  verify("a8-12-1.15", !anyDuplicated(differences[c("site_id", "year")]))
  verify("a8-12-1.16", all(differences$se >= 0))
  verify("a8-12-1.21", abs(differences$difference[1] + 100 / 9) < 1e-12)
  verify("a8-12-1.22", abs(differences$se[1]^2 - 1e4 * 26 / 729) < 1e-9)
  # Every difference and SE from the records, without the package.
  by_hand <- vapply(split(students, students$site_id), function(d) {
    gap <- d$frpm - d$snap
    100 * c(mean(gap), sqrt(mean((gap - mean(gap))^2) / nrow(d)))
  }, numeric(2))
  verify("a8-new-5", max(abs(by_hand[1, differences$site_id] - differences$difference)) < 1e-10)
  verify("a8-new-6", max(abs(by_hand[2, differences$site_id] - differences$se)) < 1e-10)
  # The function refuses the matrices it should not be given.
  counts <- readRDS(system.file("extdata", "prek_sim_counts.rds", package = "sitemix"))
  counts <- counts[counts$year == 2024, c("site_id", "year", "n_jt", "c_jt_frpm", "c_jt_snap")]
  refused <- vapply(c("none", "arcsine"), function(scale) {
    assumed <- suppressWarnings(sitemix::sm_estimate_from_aggregates(
      counts, "multivariate", sampling_relation = "same_units", vst = scale, vjt = TRUE
    ))
    inherits(try(difference_se(assumed$V[[1]]), silent = TRUE), "try-error")
  }, NA)
  verify("a8-new-7", all(refused) && nrow(counts) == 50L)
  missing <- inherits(try(difference_se(NULL), silent = TRUE), "try-error")
  verify("a8-new-8", missing && identical(round(difference_se(est$V[[1]]), 3), 0.189))
})

after("difference-plot", {
  verify("a8-new-9", identical(as.vector(table(sign(round(differences$difference, 8)))), c(9L, 1L, 40L)))
  verify("a8-new-10", sum(abs(differences$difference) < differences$se) == 20L)
  apart <- 100 * sqrt(tapply(est$se_raw^2, est$site_id, sum))[differences$site_id]
  verify("a8-new-11", sum(differences$se < apart) == 44L)
  s005 <- differences$site_id == "S005"
  verify("a8-new-12", identical(round(c(apart[s005], differences$se[s005]), 1), c(S005 = 19.3, 11.7)))
  verify("a8-new-13", identical(round(range(differences$difference)), c(-35, 50)))
})

after("weights", {
  check <- sitemix::sm_diagnose(frpm, verbose = FALSE)
  weight <- inverse_variance(frpm$se)
  verify("a8-03-1.1", all(is.finite(weight)))
  verify("a8-03-1.2", all(weight > 0))
  verify("a8-12-1.1", inherits(frpm, "sitemix_estimates"))
  verify("a8-12-1.3", check$scalar_uncertainty_finite)
  verify("a8-12-1.4", check$scalar_se_positive)
  verify("a8-12-1.5", check$indicator_scale_consistent)
  verify("a8-12-1.6", length(weight) == 50L)
  verify("a8-12-1.7", nrow(frpm) == 50L)
  verify("a8-12-1.8", all(frpm$estimate_scale == "arcsine"))
  verify("a8-12-1.9", max(abs(weight - 4 * frpm$n)) < 1e-12)
  verify("a8-new-14", isTRUE(all.equal(weight[1], 36)) && frpm$flag_small_n[1])
})

# A count of zero has an estimate. A withheld count has none, whatever is
# done about its variance.
after("no-weight", {
  worst <- sitemix::sm_estimate_from_aggregates(
    published, family = "binomial", suppression = "upper_bound",
    suppression_sensitivity_acknowledge = TRUE
  )
  weight <- inverse_variance(c(census$se, withheld$se, worst$se))
  verify("a8-12-1.10", length(weight) == 3L && all(is.na(weight)))
  verify("a8-new-15", identical(census$se, 0) && isTRUE(all.equal(census$theta_raw, 1 / 9)))
  verify("a8-new-16", is.na(withheld$theta_hat) && is.na(withheld$se) && withheld$n == 9L)
  verify("a8-new-17", isTRUE(all.equal(worst$sensitivity_var, 1 / 36)))
  published$c_jt <- 0L
  zero <- sitemix::sm_estimate_from_aggregates(published, family = "binomial")
  verify("a8-new-18", isTRUE(all.equal(inverse_variance(zero$se), 36)))
})

after("save", {
  restored <- readRDS(file)
  verify("a8-07-1.1", identical(est, restored))
  verify("a8-07-1.2", sitemix::sm_diagnose(restored, verbose = FALSE)$v_valid)
})

after("share", {
  groups <- attr(sitemix::sm_diagnose(one_site, verbose = FALSE), "student_counts")
  verify("a8-05-1.1", nrow(groups) == 50L)
  verify("a8-05-1.2", sum(groups$in_current) == 1L)
  verify("a8-05-2.1", is.null(attr(report, "student_counts")) && nrow(report) == 1L)
  verify("a8-new-19", nrow(attr(one_site, "student_counts")) == 50L)
})

after("one-indicator", {
  snap <- as.data.frame(est)[est$indicator == "snap", ]
  verify("a8-new-20", nrow(snap) == 50L)
  # The SE if both counts, but not the overlap, were known.
  overlap <- 0:1
  se <- 100 * sqrt((8 + 14) / 729 - 2 * (overlap / 9 - 2 / 81) / 9)
  verify("a8-12-1.23", abs(se[1] - differences$se[1]) < 1e-12)
  verify("a8-new-21", identical(round(se, 1), c(18.9, 10.5)) && nrow(differences) == 50L)
})

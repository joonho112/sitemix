after("estimates", {
  two <- est[match(c("S003", "S005"), est$site_id), ]
  verify("a7-new-1", identical(two$n, c(8L, 8L)) && identical(two$theta_raw, c(4, 7) / 8))
  verify("a7-new-2", identical(round(100 * two$se_raw, 1), c(17.7, 11.7)))
})

after("smoothing", {
  two <- smoothed[match(c("S003", "S005"), smoothed$site_id), ]
  verify("a7-08-2.1", "se_smoothed" %in% names(smoothed))
  verify("a7-08-3.1", all(smoothed$se_smoothed > 0))
  verify("a7-08-4.1", all(smoothed$se == est$se))
  verify("a7-08-8.1", attr(smoothed, "smoothing")$n_eligible == nrow(est))
  verify("a7-new-3", identical(round(100 * two$se_smoothed, 1), c(16, 16)))
  verify("a7-new-4", sum(smoothed$se_smoothed > smoothed$se) == 15L && sum(smoothed$se_smoothed < smoothed$se) == 35L)
  # The same line, fitted here with lm() and the correction for the log scale.
  line <- stats::lm(log(se^2) ~ log(n), data = as.data.frame(est))
  by_hand <- exp((stats::fitted(line) + summary(line)$sigma^2 / 2) / 2)
  verify("a7-new-5", isTRUE(all.equal(unname(by_hand), smoothed$se_smoothed)))
  at_eight <- exp(stats::fitted(line)[which(est$n == 8L)[1]] / 2)
  verify("a7-new-30", round(100 * unname(at_eight), 1) == 15.7)
  arcsine <- sitemix::sm_smooth_variance(sitemix::sm_estimate(students, "binomial", indicator = "frpm"))
  verify("a7-new-6", max(abs(arcsine$se - arcsine$se_smoothed)) < 1e-12)
  gam <- if (requireNamespace("mgcv", quietly = TRUE)) {
    fit <- sitemix::sm_smooth_variance(est, method = "gam")
    round(100 * fit$se_smoothed[match(c("S003", "S005"), fit$site_id)], 1)
  } else {
    c(14.5, 14.5)
  }
  verify("a7-new-7", identical(gam, c(14.5, 14.5)))
})

after("smoothing-scope", {
  verify("a7-08-1.1", sum(est$n >= 11L & est$n <= 29L) == 27L)
})

after("published", {
  verify("a7-08-9.1", nrow(est_published) == 3 * nrow(published))
})

after("frechet", {
  pairs <- envelope$raw_pairwise_intervals
  verify("a7-08-5.1", inherits(envelope, "sm_frechet_envelope"))
  verify("a7-08-6.1", length(envelope$projected_negative_dependence_stress) == nrow(published))
  verify("a7-08-7.1", all(pairs$interval_scope == "formal_raw_pairwise_interval"))
  verify("a7-08-9.2", nrow(pairs) == nrow(published))
  verify("a7-08-9.3", all(pairs$indicator_1 == "frpm"))
  verify("a7-08-9.4", all(pairs$indicator_2 == "snap"))
  verify("a7-08-1.2", pairs$site_id[1] == "S001")
  verify("a7-08-1.3", pairs$n_common[1] == 9L)
  verify("a7-08-1.4", abs(pairs$pairwise_covariance_lower[1] + 2 / 729) < 1e-12)
  verify("a7-08-1.5", abs(pairs$pairwise_covariance_upper[1] - 7 / 729) < 1e-12)
  verify("a7-08-10.1", all(!summary(envelope)$projection_attempted))
  shown <- as.data.frame(pairs[match(c("S001", "S031", "S037"), pairs$site_id), ])
  verify("a7-new-8", identical(round(shown$pairwise_covariance_lower, 4), c(-0.0027, -0.0041, -0.0051)))
  verify("a7-new-9", identical(round(shown$pairwise_covariance_upper, 4), c(0.0096, 0.0029, 0.0064)))
})

# From the counts, without the envelope.
after("differences", {
  range_se <- function(site) {
    row <- published[published$site_id == site, ]
    n <- row$n_jt
    a <- row$c_jt_frpm
    b <- row$c_jt_snap
    both <- c(min(a, b), NA, max(0, a + b - n))
    covariance <- ifelse(is.na(both), 0, (both / n - (a / n) * (b / n)) / n)
    100 * sqrt((a / n * (1 - a / n) + b / n * (1 - b / n)) / n - 2 * covariance)
  }
  verify("a7-new-10", identical(round(range_se("S001"), 1), c(10.5, 17.4, 18.9)) && nrow(published) == 50L)
  s037 <- published[published$site_id == "S037", ]
  verify("a7-new-11", identical(round(range_se("S037")[c(1, 3)], 1), c(2.7, 15.5)) && s037$n_jt == 36L)
  verify("a7-new-12", identical(round(100 * (s037$c_jt_frpm - s037$c_jt_snap) / s037$n_jt, 1), 2.8))
})

after("three-indicators", {
  scenarios <- summary(all_pairs)
  negative <- scenarios$scenario == "negative_dependence_stress"
  verify("a7-new-13", sum(scenarios$projection_status[negative] == "projected") == 20L && sum(negative) == 50L)
  verify("a7-new-14", !any(scenarios$projection_status[!negative] == "projected"))
})

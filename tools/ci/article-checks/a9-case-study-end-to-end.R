after("prep", {
  sizes <- as.vector(table(prek_sim$site_id, prek_sim$year))
  one_year <- as.vector(table(students$site_id))
  verify("a9-10-1.2", nrow(students) == 1544L)
  verify("a9-10-2.2", median(sizes) == 24 && length(unique(students$site_id)) == 50L)
  verify("a9-new-1", length(sizes) == 250L && identical(sort(one_year)[25:26], c(23L, 24L)))
  verify("a9-new-21", identical(as.vector(table(site_sizes$year)), rep(50L, 5)) && median(site_sizes$n) == 24)
})

after("estimate", {
  two <- est[match(c("S031", "S037"), est$site_id), ]
  verify("a9-10-1.1", nrow(est) == 50L)
  verify("a9-10-2.1", median(est$n) == 23.5)
  verify("a9-10-9.1", !any(est$flag_zero_cell))
  verify("a9-10-10.1", all(est$indicator == "frpm"))
  verify("a9-10-13.1", all(est$estimate_scale == "arcsine"))
  verify("a9-10-14.1", all(is.finite(est$theta_hat)))
  verify("a9-new-2", identical(two$theta_raw, c(7 / 12, 21 / 36)) && identical(two$n, c(12L, 36L)))
  verify("a9-new-3", identical(round(100 * two$se_raw, 1), c(14.2, 8.2)))
  verify("a9-new-4", isTRUE(all.equal(two$se_raw[1] / two$se_raw[2], sqrt(3))))
  # Smoothing on this scale changes nothing. The original is left alone.
  smoothed <- sitemix::sm_smooth_variance(est)
  verify("a9-08-1.1", identical(smoothed$se, est$se))
  verify("a9-08-1.2", max(abs(smoothed$se_smoothed - est$se)) < 1e-10)
  verify("a9-10-17.1", identical(grep("^se", names(est), value = TRUE), c("se_raw", "se")))
})

after("all-years", {
  percent <- round(100 * all_years$theta_raw, 1)
  record <- round(100 * tapply(prek_sim$frpm, prek_sim[c("year", "site_id")], mean), 1)
  verify("a9-new-5", identical(percent[all_years$site_id == "S031"], c(60, 40, 36.4, 58.3, 12.5)))
  verify("a9-new-6", identical(percent[all_years$site_id == "S037"], c(41.7, 51.4, 32.1, 58.3, 46.9)))
  verify("a9-new-18", identical(
    as.vector(record[, c("S031", "S037")]),
    percent[all_years$site_id %in% c("S031", "S037")]
  ))
  s031 <- all_years[all_years$site_id == "S031", ]
  s037 <- all_years[all_years$site_id == "S037", ]
  verify("a9-new-7", identical(s031$n[4:5], c(12L, 8L)) && min(s031$se_raw) > max(s037$se_raw))
  # The site had its fewest students and its smallest SE in 2025.
  verify("a9-new-19", which.min(s031$n) == 5L && which.min(s031$se_raw) == 5L)
  verify("a9-new-20", round(100 * s031$se_raw[5], 1) == 11.7 && s031$theta_raw[5] == 1 / 8)
})

after("diagnose", {
  verify("a9-10-11.1", check$scalar_uncertainty_finite)
  verify("a9-10-11.2", check$scalar_se_positive)
  verify("a9-10-12.1", check$indicator_scale_consistent)
  verify("a9-new-8", check$n_original_complete == 1544L && check$n_flag_small_n == 4L)
  verify("a9-new-9", check$n_flag_below_accountability == 33L && all(est$n[est$flag_small_n] < 30))
})

after("published-sites", {
  s001 <- est[est$site_id == "S001", ]
  s028 <- students[students$site_id == "S028", ]
  first <- match(c("S001", "S028"), joint$site_id)
  covariance <- vapply(joint$V[first], function(v) as.matrix(v)["frpm", "snap"], numeric(1))
  verify("a9-06-1.1", all(vapply(joint$V[first], `[[`, "", "vcov_scale") == "raw"))
  verify("a9-10-3.1", s001$n == 9L)
  verify("a9-10-3.2", joint$n[first[2]] == 26L)
  verify("a9-10-4.1", round(s001$theta_raw, 3) == 0.111)
  verify("a9-10-4.2", round(s001$se_raw, 3) == 0.105)
  verify("a9-10-5.1", round(s001$theta_hat, 3) == 0.340)
  verify("a9-10-5.2", round(s001$se, 3) == 0.167)
  verify("a9-10-6.1", all(round(covariance, 6) == c(-0.002743, 0.003300)))
  verify("a9-new-10", sum(s028$snap) == 17L && sum(s028$frpm * s028$snap) == 14L)
  # The text names the version that produced these numbers.
  version <- as.character(utils::packageVersion("sitemix"))
  verify("a9-new-11", identical(version, "1.0.0"))
})

after("illustrative-rank", {
  sites <- match(c("S031", "S037", "S014", "S001"), ranks$site_id)
  verify("a9-10-7.1", sum(ranks$before <= 10 & ranks$after <= 10) == 8)
  verify("a9-10-8.1", all(ranks$before[sites] == c(8, 8, 10, 50)))
  verify("a9-10-8.2", all(ranks$after[sites] == c(13, 8, 14, 45)))
  verify("a9-10-8.3", all(ranks$n[sites] == c(12, 36, 14, 9)))
  verify("a9-new-12", identical(round(ranks$own_weight[sites[1:2]], 2), c(0.50, 0.75)))
  verify("a9-new-13", identical(round(100 * sin(ranks$mu[1])^2), 43))
  moved <- abs(ranks$before - ranks$after)
  verify("a9-new-14", max(moved) == 5 && setequal(ranks$site_id[moved == 5], c("S001", "S031")))
  # The same calculation with base R.
  tau2 <- var(est$theta_hat) - mean(1 / (4 * est$n))
  weight <- tau2 / (tau2 + 1 / (4 * est$n))
  mu <- sum(est$theta_hat / (tau2 + 1 / (4 * est$n))) / sum(1 / (tau2 + 1 / (4 * est$n)))
  pooled <- mu + weight * (est$theta_hat - mu)
  verify("a9-new-15", max(abs(pooled - ranks$pooled)) < 1e-12)
  verify("a9-new-16", all(rank(-sin(pooled)^2, ties.method = "min") == ranks$after))
})

after("uncertainty-export", {
  verify("a9-10-15.1", nrow(analysis_input) == 50L)
  verify("a9-10-16.1", identical(analysis_input$std_error, est$se))
  verify("a9-new-17", all(
    identical(analysis_input$proportion, est$theta_raw),
    identical(analysis_input$se_raw, est$se_raw)
  ))
})

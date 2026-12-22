after("one-rate", {
  verify("a5-16-1.1", nrow(meals) == 50L)
  verify("a5-16-2.1", identical(unique(meals$estimate_scale), "arcsine"))
  verify("a5-new-1", identical(round(c(meals$theta_raw[1], meals$se_raw[1]), 3), c(0.111, 0.105)))
  verify("a5-new-2", identical(round(c(meals$theta_hat[1], meals$se[1]), 3), c(0.340, 0.167)))
  # The rows of one outcome give the counts that the table was built from.
  verify("a5-06-1.1", identical(meals$theta_raw, counts$c_jt_frpm / counts$n_jt))
})

after("wide", {
  verify("a5-07-1.1", identical(meals_wide$site_id, meals$site_id))
  verify("a5-07-1.2", identical(meals_wide$year, meals$year))
  verify("a5-07-1.3", identical(meals_wide$n, meals$n))
  verify("a5-07-1.4", identical(meals_wide$theta_raw, meals$theta_raw))
  verify("a5-new-20", identical(meals_wide$se_raw, meals$se_raw) && identical(meals_wide$se, meals$se))
})

after("two-rates", {
  first <- subset(as.data.frame(both), site_id == "S001")
  v <- as.matrix(both$V[[1]])
  verify("a5-16-3.1", nrow(both) == 100L)
  verify("a5-16-4.1", both$V[[1]]$vcov_method == "working_independence")
  verify("a5-16-5.1", all(diag(as.matrix(both$V[[1]])) > 0))
  verify("a5-16-6.1", max(abs(v[lower.tri(v)])) < 1e-12)
  verify("a5-09-1.1", identical(first$indicator, c("frpm", "snap")))
  verify("a5-09-1.2", all(first$n == 9L))
  verify("a5-09-1.3", isTRUE(all.equal(first$theta_raw, c(1, 2) / 9)))
  # On the default scale each variance is 1 / (4 * 9).
  arcsine <- sitemix::sm_estimate_from_aggregates(
    published[published$site_id == "S001", ],
    family = "multivariate",
    sampling_relation = "same_units", vjt = TRUE
  )
  verify("a5-09-1.4", isTRUE(all.equal(unname(diag(as.matrix(arcsine$V[[1]]))), rep(1 / 36, 2))))
})

after("two-rates-plot", {
  shown <- subset(as.data.frame(both), site_id %in% c("S001", "S028", "S031"))
  verify("a5-new-3", identical(round(100 * shown$theta_raw, 1), c(11.1, 22.2, 69.2, 65.4, 58.3, 8.3)))
  verify("a5-new-4", identical(round(100 * shown$se_raw, 1), c(10.5, 13.9, 9.1, 9.3, 14.2, 8.0)))
})

after("publisher-csv", {
  verify("a5-04-1.1", identical(from_csv$c_jt, c(NA, NA, 3)))
  verify("a5-04-2.1", identical(from_csv$site_id, c("001", "002", "003")))
  verify("a5-04-2.2", identical(from_csv$suppression_flag, c("*", "*", "")))
  hidden <- sitemix::sm_estimate_from_aggregates(from_csv, family = "binomial", suppression_flag_value = "*")
  verify("a5-new-5", identical(is.na(hidden$theta_raw), c(TRUE, TRUE, FALSE)) && identical(hidden$n, c(9L, 12L, 14L)))
})

after("framing-x", {
  verify("a5-16-7.1", nrow(as_sites) == 10L)
  verify("a5-14-1.1", !anyDuplicated(as.data.frame(as_sites)[c("source_site_id", "year", "source_subgroup")]))
  at_s001 <- subset(as.data.frame(est_sites), site_id %in% c("S001_ell", "S001_non_ell"))
  verify("a5-new-6", identical(round(100 * at_s001$theta_raw, 1), c(66.7, 42.9)))
  verify("a5-new-7", identical(round(100 * at_s001$se_raw, 1), c(13.6, 18.7)))
  verify("a5-new-8", identical(round(100 * -diff(at_s001$theta_raw), 1), 23.8))
  gaps <- tapply(est_sites$theta_raw, sub("_.*$", "", est_sites$site_id), function(x) 100 * abs(diff(x)))
  verify("a5-new-9", max(gaps[names(gaps) != "S001"]) <= 7)
})

after("framing-y", {
  verify("a5-16-8.1", nrow(as_indicators) == 10L)
  verify("a5-14-1.2", !anyDuplicated(as.data.frame(as_indicators)[c("site_id", "year", "indicator")]))
  key <- function(site, group, cases, n) sort(paste(site, group, cases, n))
  verify("a5-14-1.3", identical(
    key(as_sites$source_site_id, as_sites$source_subgroup, as_sites$c_jt, as_sites$n_jt),
    key(as_indicators$site_id, as_indicators$indicator, as_indicators$c_jt, as_indicators$n_jt)
  ))
  verify("a5-14-1.4", identical(
    key(as_sites$source_site_id, as_sites$source_subgroup, as_sites$c_jt, as_sites$n_jt),
    key(subgroups$site_id, subgroups$subgroup, subgroups$c_jt, subgroups$n_jt)
  ))
  verify("a5-new-10", isTRUE(all.equal(sort(est_sites$se_raw), sort(est_indicators$se_raw))))
})

after("suppression", {
  report <- sitemix::sm_suppression_report(published, by = c("indicator", "year"))
  verify("a5-new-11", identical(report$n_rows, c(50L, 50L)) && all(report$n_tier1 == 0L))
  verify("a5-new-12", identical(report$n_tier2, c(33L, 33L)) && identical(report$n_tier3, c(17L, 17L)))
  verify("a5-new-13", all(report$pct_below_accountability == 33 / 50))
})

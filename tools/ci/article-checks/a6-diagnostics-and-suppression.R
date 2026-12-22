after("estimates", {
  group <- ifelse(est$flag_small_n, "small", ifelse(est$flag_below_accountability, "reporting", "neither"))
  verify("a6-new-1", identical(as.vector(table(group)[c("small", "reporting", "neither")]), c(4L, 29L, 17L)))
  verify("a6-new-2", identical(unlist(tapply(est$n, group, range), use.names = FALSE), c(33L, 103L, 10L, 29L, 8L, 9L)))
})

after("flags", {
  verify("a6-10-2.1", inherits(flags, "sitemix_diagnostics_row"))
  verify("a6-10-5.1", nrow(flags) == 50L)
  verify("a6-10-6.1", sum(flags$flag_small_n & flags$flag_below_accountability) == 4L)
  verify("a6-10-6.2", sum(flags$flag_below_accountability) == 33L)
  verify("a6-new-3", !any(flags$flag_small_n & !flags$flag_below_accountability))
})

after("notes", {
  second <- as.data.frame(flags)[2, ]
  verify("a6-new-4", second$site_id == "S002" && second$n == 10L)
  verify("a6-new-5", second$diag_notes == "below_accountability")
})

after("summary", {
  whole <- sitemix::sm_diagnose(est, verbose = FALSE)
  verify("a6-10-1.1", inherits(whole, "sitemix_diagnostics_summary"))
  verify("a6-10-4.1", nrow(whole) == 1L)
  verify("a6-10-7.1", whole$scalar_uncertainty_finite == TRUE)
  verify("a6-10-8.1", whole$scalar_se_positive == TRUE)
  verify("a6-10-9.1", whole$indicator_scale_consistent == TRUE)
  # A census has a standard error of zero, and the diagnostics say why.
  census <- sitemix::sm_estimate(students[students$site_id == "S001", ], "binomial", indicator = "frpm", fpc = 9L)
  verify("a6-new-6", !sitemix::sm_diagnose(census, verbose = FALSE)$scalar_se_positive)
  row <- sitemix::sm_diagnose(census, level = "row", verbose = FALSE)
  verify("a6-new-7", grepl("zero_uncertainty_census", row$diag_notes, fixed = TRUE))
})

after("student-counts", {
  stored <- attr(one_site, "student_counts")
  verify("a6-04-1.1", one_site$n_original_groups == 50L)
  verify("a6-04-1.2", one_site$n_original_dropped_groups == 0L)
  verify("a6-04-1.3", sum(stored$in_current) == 1L)
  verify("a6-04-1.4", one_site$n_current_complete == 9L)
  verify("a6-new-8", identical(stored$n_complete[1:2], c(9L, 10L)) && !stored$dropped[2] && !stored$in_current[2])
})

after("covariance", {
  verify("a6-10-3.1", inherits(matrices, "sitemix_diagnostics_vcov"))
  verify("a6-10-6.3", nrow(matrices) == 50L && all(matrices$v_valid))
  verify("a6-10-6.4", !any(matrices$estimate_vcov_scale_compatible))
  verify("a6-new-9", identical(round(matrices$min_eigenvalue[1], 4), 0.0101))
})

after("suppression", {
  report <- as.data.frame(sitemix::sm_suppression_report(published, by = "year"))
  verify("a6-new-10", all(report$n_rows == 50L) && all(report$n_tier1 == 0L))
  this_year <- report[report$year == 2024L, ]
  verify("a6-new-11", this_year$n_tier2 == 33L && this_year$n_tier3 == 17L)
})

after("marker", {
  tiers <- sitemix::sm_suppression_report(flagged, by = "year", suppression_flag_value = "*")
  verify("a6-08-1.1", tiers$n_tier1 == 1L)
  verify("a6-08-1.2", tiers$n_tier2 == 2L)
  verify("a6-08-1.3", identical(rates$flag_suppressed, c(FALSE, FALSE, TRUE)))
  verify("a6-new-12", identical(round(100 * rates$theta_raw, 1), c(10, 20, NA)))
  verify("a6-new-13", identical(round(100 * rates$se_raw, 1), c(9.5, 12.6, NA)))
  every <- sitemix::sm_estimate_from_aggregates(flagged, family = "binomial", suppression_flag_value = "")
  verify("a6-new-14", all(every$flag_suppressed))
})

after("hidden-denominator", {
  hidden <- sitemix::sm_suppression_report(withheld, by = "year")
  sizes <- sitemix::sm_diagnose(scenario, verbose = FALSE)
  verify("a6-09-1.1", hidden$n_tier1 == 2L)
  verify("a6-09-1.2", hidden$n_denominator_missing == 1L)
  verify("a6-09-1.3", all(is.na(scenario$theta_raw)))
  verify("a6-09-1.4", all(is.na(scenario$se)))
  verify("a6-09-1.5", scenario$sensitivity_var_raw[1] == 0.0625)
  verify("a6-09-1.6", is.na(scenario$sensitivity_var_raw[2]))
  verify("a6-09-1.7", sizes$min_n == 4)
  verify("a6-09-1.8", sizes$median_n == 4)
  verify("a6-09-1.9", sizes$max_n == 4)
  verify("a6-new-15", identical(scenario$n, c(4L, 9L)))
})

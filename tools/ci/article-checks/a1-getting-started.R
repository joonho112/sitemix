# S001 has one eligible student among nine.
after("teaser", {
  verify("a1-06-3.1", nrow(est) == 50L)
  verify("a1-06-4.1", all(est$indicator == "frpm"))
  verify("a1-06-5.1", all(est$estimate_scale == "arcsine"))
  verify("a1-06-6.1", all(is.finite(est$theta_hat)))
  verify("a1-06-7.1", all(est$se > 0))
  verify("a1-06-8.1", "var_method" %in% names(est))
  verify("a1-06-9.1", all(est$var_method == "arcsine_vst"))
  first <- est[est$site_id == "S001", ]
  verify("a1-new-1", first$n == 9L && abs(first$theta_raw - 1 / 9) < 1e-12)
  verify("a1-new-2", round(100 * first$se_raw, 1) == 10.5)
  verify("a1-new-3", identical(round(c(first$theta_hat, first$se), 3), c(0.340, 0.167)))
})

after("three-sites", {
  two <- est[match(c("S031", "S037"), est$site_id), ]
  verify("a1-new-4", identical(two$n, c(12L, 36L)) && all(abs(two$theta_raw - 7 / 12) < 1e-12))
  verify("a1-new-5", identical(round(100 * two$se_raw, 1), c(14.2, 8.2)))
})

after("all-sites", {
  ordered <- est[order(est$theta_raw), ]
  verify("a1-new-6", identical(round(100 * range(est$theta_raw), 1), c(11.1, 87.5)))
  verify("a1-new-7", identical(ordered$n[c(1L, 50L)], c(9L, 8L)))
  verify("a1-new-8", identical(round(100 * range(est$se_raw), 1), c(3.7, 17.7)))
})

after("diagnose", {
  verify("a1-06-1.1", check$n_original_input == 1544L)
  verify("a1-06-1.2", check$n_original_complete == 1544L)
  verify("a1-06-2.1", check$n_flag_small_n == 4L)
  verify("a1-06-2.2", check$n_flag_below_accountability == 33L)
})

# S001 had 0 of 8 students in TANF in 2021 and 1 of 9 eligible for meals in 2024.
after("plug-in", {
  verify("a3-new-17", sum(plug_in$n == 8L & plug_in$se_raw == 0) == 2L)
  zero <- plug_in$theta_raw == 0
  verify("a3-new-1", sum(zero) == 31L && all(plug_in$se_raw[zero] == 0) && all(plug_in$se_raw[!zero] > 0))
  verify("a3-new-2", identical(range(plug_in$n[zero]), c(7L, 89L)))
  verify("a3-new-3", identical(plug_in$n[match(c("S001", "S005"), plug_in$site_id)], c(8L, 11L)))
})

after("wilson", {
  zero <- wilson$theta_raw == 0
  labeled <- match(c("S001", "S005"), wilson$site_id)
  verify("a3-08-5.1", all(wilson$var_method[wilson$theta_raw %in% c(0, 1)] == "wilson_boundary_surrogate"))
  verify("a3-new-4", identical(round(100 * wilson$se_raw[labeled], 1), c(8.3, 8.7)))
  verify("a3-new-5", identical(round(100 * wilson$se_raw[zero][match(c(7L, 89L), wilson$n[zero])], 1), c(9.0, 1.1)))
  verify("a3-new-6", all(diff(wilson$se_raw[zero][order(wilson$n[zero])]) <= 0))
  verify("a3-new-7", identical(wilson$se_raw[!zero], plug_in$se_raw[!zero]))
})

after("three-methods", {
  at <- function(x, site) round(x$se_raw[x$site_id == site], 3)
  verify("a3-08-6.1", all(agresti$var_method[agresti$theta_raw %in% c(0, 1)] == "agresti_coull_boundary_surrogate"))
  verify("a3-new-8", identical(c(at(plug_in, "S001"), at(wilson, "S001"), at(agresti, "S001")), c(0, 0.083, 0.107)))
  verify("a3-new-9", identical(c(at(plug_in, "S005"), at(wilson, "S005"), at(agresti, "S005")), rep(0.087, 3)))
})

after("scales", {
  first <- function(x, name) x[[name]][x$site_id == "S001"]
  verify("a3-08-1.1", nrow(arcsine) == 50L)
  verify("a3-08-2.1", all(arcsine$indicator == "frpm"))
  verify("a3-08-3.1", all(is.finite(arcsine$theta_hat)))
  verify("a3-08-4.1", all(arcsine$se > 0))
  verify("a3-new-10", identical(round(c(first(logit, "theta_hat"), first(logit, "se")), 3), c(-2.079, 1.061)))
  verify("a3-new-11", identical(round(c(first(arcsine, "theta_hat"), first(arcsine, "se")), 3), c(0.340, 0.167)))
  verify("a3-new-12", identical(raw$se_raw, arcsine$se_raw) && identical(raw$se_raw, logit$se_raw))
})

after("arcsine-se", {
  verify("a3-new-13", isTRUE(all.equal(arcsine$se, 1 / (2 * sqrt(arcsine$n)))))
  verify("a3-new-14", identical(range(arcsine$n), c(8L, 103L)) && identical(round(range(arcsine$se), 2), c(0.05, 0.18)))
})

after("accountability", {
  verify("a3-08-7.1", identical(strict$theta_hat, arcsine$theta_hat))
  verify("a3-08-8.1", identical(strict$se, arcsine$se))
  verify("a3-new-15", sum(!strict$flag_below_accountability) == 7L && sum(strict$flag_below_accountability) == 43L)
})

after("finite-population", {
  verify("a3-06-1.1", finite$se_raw[finite$site_id == "census"] == 0)
  verify("a3-06-1.2", finite$se_raw[finite$site_id == "sample"] > 0)
  verify("a3-new-16", identical(round(finite$se_raw[finite$site_id == "sample"], 3), 0.051))
})

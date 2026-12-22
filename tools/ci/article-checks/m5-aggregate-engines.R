after("one-proportion", {
  same <- function(field) isTRUE(all.equal(from_table[[field]], from_counts[[field]], tolerance = 1e-10))
  verify("m5-02-1.1", all(
    same("theta_raw"),
    same("theta_hat"),
    same("se_raw"),
    same("se"),
    same("n"),
    identical(from_table$site_id, from_counts$site_id),
    nrow(from_table) == 50L
  ))
  verify("m5-02-2.1", identical(
    unique(c(from_table$input_mode, from_counts$input_mode)),
    c("aggregate", "counts_full_suff")
  ))
  verify("m5-new-1", isTRUE(all.equal(from_table$theta_raw[from_table$site_id == "S001"], 1 / 9)))
})

after("two-proportions", {
  s001 <- both$site_id == "S001"
  verify("m5-02-3.1", max(abs(v[upper.tri(v)])) < 1e-12)
  verify("m5-02-4.1", both$V[[1L]]$vcov_method == "working_independence")
  verify("m5-02-5.1", attr(both, "sampling_relation") == "same_units")
  verify("m5-02-6.1", attr(both, "denominator_pattern") == "common")
  verify("m5-02-7.1", attr(both, "d1_regime") == "D1a")
  verify("m5-02-8.1", all.equal(unname(diag(v)), both$se[s001]^2, tolerance = 1e-12))
  verify("m5-new-2", isTRUE(all.equal(unname(diag(v)), c(8, 14) / 729)))
})

# The two tables at the start, written out as nine students each.
after("three-answers", {
  zero <- data.frame(meals = c(1, rep(0, 8)), snap = c(0, 1, 1, rep(0, 6)))
  one <- data.frame(meals = c(1, rep(0, 8)), snap = c(1, 1, rep(0, 7)))
  se <- function(d) 100 * sqrt(mean((d$snap - d$meals - mean(d$snap - d$meals))^2) / 9)
  s001 <- prek_sim[prek_sim$site_id == "S001" & prek_sim$year == 2024, ]
  verify("m5-new-3", isTRUE(all.equal(100 * sqrt(sum(diag(v)) + 2 * 2 / 729), se(zero))))
  verify("m5-new-4", isTRUE(all.equal(100 * sqrt(sum(diag(v)) - 2 * 7 / 729), se(one))))
  verify("m5-new-5", identical(round(100 * sqrt(sum(diag(v)) + c(4, -14, 0) / 729), 1), c(18.9, 10.5, 17.4)))
  verify("m5-new-6", sum(s001$frpm * s001$snap) == 0)
})

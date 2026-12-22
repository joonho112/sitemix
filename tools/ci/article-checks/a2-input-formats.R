# S028 has 26 students: 18 eligible for meals, 17 enrolled in SNAP, 14 both.
after("student-rows", {
  one <- est_records[est_records$site_id == "S028", ]
  verify("a2-07-1.1", sum(est_records$indicator == "frpm") == 50L)
  verify("a2-07-4.1", identical(unique(est_records$estimate_scale), "arcsine"))
  verify("a2-new-1", all(one$n == 26L) && all(abs(one$theta_raw - c(18, 17) / 26) < 1e-12))
  verify("a2-new-2", identical(round(100 * one$theta_raw, 1), c(69.2, 65.4)))
  verify("a2-new-3", identical(round(100 * one$se_raw, 1), c(9.1, 9.3)))
})

after("counts", {
  verify("a2-07-2.1", sum(est_counts$indicator == "snap") == 50L)
  # The rows of one indicator leave their covariance matrix, so use data frames.
  snap_records <- subset(as.data.frame(est_records), indicator == "snap")
  snap_counts <- subset(as.data.frame(est_counts), indicator == "snap")
  verify("a2-06-1.1", identical(snap_counts$site_id, snap_records$site_id))
  verify("a2-06-1.2", identical(snap_counts$year, snap_records$year))
  verify("a2-06-1.3", identical(snap_counts$n, snap_records$n))
  verify("a2-06-1.4", isTRUE(all.equal(snap_counts$theta_raw, snap_records$theta_raw)))
  verify("a2-06-1.5", isTRUE(all.equal(snap_counts$theta_hat, snap_records$theta_hat)))
  verify("a2-06-1.6", isTRUE(all.equal(snap_counts$se, snap_records$se)))
  same <- mapply(function(a, b) isTRUE(all.equal(as.matrix(a), as.matrix(b))), est_counts$V, est_records$V)
  verify("a2-new-4", all(same))
})

# The order of the indicators changes the arrangement of the matrix only.
after("joint-count", {
  forward <- as.matrix(s028$V[[1]])
  both <- site_counts[site_counts$site_id == "S028", ]
  both$c_jt_snap_frpm <- both$c_jt_frpm_snap
  backward <- as.matrix(sitemix::sm_estimate_from_counts(
    both, "multivariate",
    indicators = c("snap", "frpm"), vjt = TRUE
  )$V[[1]])
  verify("a2-04-1.1", identical(rownames(backward), rev(rownames(forward))))
  verify("a2-04-2.1", isTRUE(all.equal(forward, backward[rownames(forward), rownames(forward)])))
  range_of_pairs <- c(max(0, both$c_jt_frpm + both$c_jt_snap - both$n_jt), min(both$c_jt_frpm, both$c_jt_snap))
  verify("a2-new-5", all(range_of_pairs == c(9, 17)) && both$c_jt_frpm_snap == 14L)
  covariance <- function(pairs) (pairs / 26 - (18 / 26) * (17 / 26)) / 26
  verify("a2-new-6", abs(forward["frpm", "snap"] - covariance(both$c_jt_frpm_snap)) < 1e-12)
  verify("a2-new-7", identical(
    round(covariance(c(range_of_pairs, both$c_jt_frpm_snap)), 4),
    c(-0.0041, 0.0077, 0.0033)
  ))
})

after("published", {
  records <- subset(as.data.frame(est_records), indicator == "frpm")
  verify("a2-07-3.1", nrow(est_published) == 50L)
  verify("a2-07-5.1", identical(unique(est_published$estimate_scale), "arcsine"))
  verify("a2-05-1.1", identical(records$site_id, est_published$site_id))
  verify("a2-05-1.2", identical(records$year, est_published$year))
  verify("a2-05-1.3", identical(records$n, est_published$n))
  verify("a2-05-1.4", isTRUE(all.equal(records$theta_raw, est_published$theta_raw)))
  verify("a2-05-1.5", isTRUE(all.equal(records$se, est_published$se)))
})

after("three-inputs", {
  verify("a2-new-8", identical(unique(three_inputs$source), c("records", "counts", "published")))
})

# A shuffled table must still be compared site by site.
after("all-sites", {
  shuffled <- three_inputs[order(three_inputs$se_raw, three_inputs$source), ]
  gap <- tapply(shuffled$se_raw, shuffled$site_id, function(x) diff(range(x)))
  verify("a2-new-9", length(gap) == 50L && all(table(shuffled$site_id) == 3L) && max(gap) == 0)
})

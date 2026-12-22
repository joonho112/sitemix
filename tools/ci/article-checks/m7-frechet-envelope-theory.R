# Five of 20 students are eligible for meals and ten are enrolled in SNAP.
after("overlap", {
  x <- rep(1:0, c(5, 15))
  y <- lapply(0:5, function(k) rep(c(1, 0, 1, 0), c(k, 5 - k, 10 - k, 5 + k)))
  covariance <- vapply(y, function(one) mean((x - mean(x)) * (one - mean(one))) / 20, numeric(1))
  se <- vapply(y, function(one) sqrt(mean((one - x - mean(one - x))^2) / 20), numeric(1))
  verify("m7-new-1", isTRUE(all.equal(overlap$covariance, covariance)))
  verify("m7-new-2", isTRUE(all.equal(overlap$se_difference, 100 * se)))
  verify("m7-new-3", identical(range(round(overlap$covariance, 5)), c(-0.00625, 0.00625)))
  verify("m7-new-4", identical(round(overlap$se_difference[c(1, 6)], 1), c(18.5, 9.7)))
  verify("m7-new-5", !any(abs(overlap$covariance) < 1e-10))
})

# Three outcomes, each with probability one half, and one correlation for all pairs.
after("three-halves", {
  drawn <- ggplot2::ggplot_build(ggplot2::last_plot())$data[[2]]
  smallest_eigenvalue <- vapply(drawn$x, function(r) {
    min(eigen(matrix(r, 3, 3) + diag(1 - r, 3), symmetric = TRUE, only.values = TRUE)$values)
  }, numeric(1))
  colours <- split(drawn$x, drawn$colour)
  verify("m7-new-6", isTRUE(all.equal(drawn$y, 0.75 + 1.5 * drawn$x)))
  verify("m7-new-7", max(colours[["grey55"]]) < -0.499 && all(smallest_eigenvalue[drawn$x > -0.499] > -1e-9))
  verify("m7-new-8", min(colours[["#D55E00"]]) > -0.501 && max(colours[["#D55E00"]]) < -1 / 3)
  verify("m7-new-9", min(colours[["#0072B2"]]) > -1 / 3 && max(drawn$x) == 1)
  # Half of the students meet one criterion and half meet two.
  records <- rbind(diag(3), 1 - diag(3))
  verify("m7-new-10", all(colMeans(records) * max(drawn$x) == 0.5) && isTRUE(all.equal(cor(records)[1, 2], -1 / 3)))
})

after("two-indicators", {
  intervals <- two$raw_pairwise_intervals
  row1 <- intervals[intervals$site_key == two$site_keys$site_key[[1L]], ][1L, ]
  independence <- as.matrix(two$V_independence[[1L]])
  negative <- as.matrix(two$projected_negative_dependence_stress[[1L]])
  positive <- as.matrix(two$projected_positive_dependence_stress[[1L]])
  verify("m7-02-1.1", all.equal(
    row1$pairwise_covariance_lower, (row1$joint_probability_lower - row1$p_1 * row1$p_2) / row1$n_common
  ))
  verify("m7-02-2.1", all.equal(
    row1$pairwise_covariance_upper, (row1$joint_probability_upper - row1$p_1 * row1$p_2) / row1$n_common
  ))
  verify("m7-02-3.1", min(eigen(negative, symmetric = TRUE)$values) >= -1e-8 * max(negative))
  verify("m7-02-4.1", min(eigen(positive, symmetric = TRUE)$values) >= -1e-8 * max(positive))
  verify("m7-02-5.1", nrow(negative) == 2L)
  verify("m7-02-6.1", all.equal(negative, as.matrix(two$unprojected_negative_dependence_corner[[1L]])))
  verify("m7-02-7.1", all.equal(positive, as.matrix(two$unprojected_positive_dependence_corner[[1L]])))
  verify("m7-02-8.1", all.equal(diag(negative), diag(independence), tolerance = 1e-8))
  verify("m7-02-9.1", all.equal(diag(positive), diag(independence), tolerance = 1e-8))
  verify("m7-new-11", isTRUE(all.equal(unname(diag(independence)), c(8, 14) / 729)))
  verify("m7-new-12", isTRUE(all.equal(c(negative[1, 2], positive[1, 2]), c(-2, 7) / 729)))
  # The limits at all 50 sites, from the counts.
  n <- published$n_jt
  smallest <- pmax(0, published$c_jt_frpm + published$c_jt_snap - n)
  largest <- pmin(published$c_jt_frpm, published$c_jt_snap)
  product <- published$c_jt_frpm * published$c_jt_snap / n^2
  verify("m7-new-13", max(abs(intervals$pairwise_covariance_lower - (smallest / n - product) / n)) < 1e-12)
  verify("m7-new-14", max(abs(intervals$pairwise_covariance_upper - (largest / n - product) / n)) < 1e-12)
  verify("m7-new-15", est_two$V[[1]]$vcov_scale == "arcsine_delta")
})

after("three-indicators", {
  s029 <- unlist(published[published$site_id == "S029", c("n_jt", "c_jt_frpm", "c_jt_snap", "c_jt_wic")])
  verify("m7-03-1.1", all(est_three$K == 3L))
  verify("m7-new-16", identical(unname(s029), c(29L, 14L, 13L, 16L)))
  shown <- three$raw_pairwise_intervals[three$raw_pairwise_intervals$site_id %in% c("S001", "S029"), ]
  verify("m7-new-17", nrow(three$raw_pairwise_intervals) == 150L)
  verify("m7-new-18", all(shown$pairwise_covariance_lower < 0) && all(shown$pairwise_covariance_upper > 0))
  largest <- tapply(shown$pairwise_covariance_upper, shown$site_id, max)
  verify("m7-new-19", identical(round(as.vector(largest), 3), c(0.011, 0.008)))
})

after("adjusted-matrix", {
  verify("m7-new-20", min(eigen(smallest, symmetric = TRUE)$values) < -0.007)
  verify("m7-new-21", all(
    min(eigen(adjusted, symmetric = TRUE)$values) >= -1e-8,
    all.equal(diag(adjusted), diag(smallest))
  ))
  verify("m7-new-22", all(abs(adjusted[lower.tri(adjusted)]) < abs(smallest[lower.tri(smallest)])))
  verify("m7-new-23", identical(round(1e4 * c(sum(smallest), sum(adjusted)), 1), c(-223.1, 0.3)))
  # Records of 29 students that agree with the three counts and are as even as possible.
  even <- rbind(
    matrix(c(1, 1, 0), 4, 3, byrow = TRUE),
    matrix(c(1, 0, 1), 5, 3, byrow = TRUE),
    matrix(c(0, 1, 1), 5, 3, byrow = TRUE),
    matrix(c(1, 0, 0), 5, 3, byrow = TRUE),
    matrix(c(0, 1, 0), 4, 3, byrow = TRUE),
    matrix(c(0, 0, 1), 6, 3, byrow = TRUE)
  )
  met <- rowSums(even)
  counts <- unlist(published[published$site_id == "S029", c("c_jt_frpm", "c_jt_snap", "c_jt_wic")])
  verify("m7-new-24", all(colSums(even) == counts) && identical(as.vector(table(met)), c(15L, 14L)))
  verify("m7-new-25", round(1e4 * mean((met - sum(counts) / 29)^2) / 29, 1) == 86.1)
})

after("select-pair", {
  pairs <- snap_first$raw_pairwise_intervals
  independence <- snap_first$V_independence[[1L]]
  verify("m7-03-1.2", nrow(pairs) == 50L)
  verify("m7-03-1.3", all(pairs$indicator_1 == "snap"))
  verify("m7-03-1.4", all(pairs$indicator_2 == "frpm"))
  verify("m7-03-1.5", identical(rownames(independence), c("snap", "frpm")))
  verify("m7-03-1.6", identical(colnames(independence), c("snap", "frpm")))
  verify("m7-03-1.7", identical(pairs$site_key, two$raw_pairwise_intervals$site_key))
  verify("m7-03-1.8", identical(pairs$n_common, two$raw_pairwise_intervals$n_common))
  verify("m7-03-1.9", max(abs(
    pairs$pairwise_covariance_lower - two$raw_pairwise_intervals$pairwise_covariance_lower
  )) < 1e-12)
  verify("m7-03-1.10", max(abs(
    pairs$pairwise_covariance_upper - two$raw_pairwise_intervals$pairwise_covariance_upper
  )) < 1e-12)
})

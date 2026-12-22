# Six and four of ten students, with zero to four in both groups.
after("overlap", {
  drawn <- ggplot2::layer_data(ggplot2::last_plot(), 2)
  verify("m3-new-1", isTRUE(all.equal(overlap$covariance, c(-0.024, -0.014, -0.004, 0.006, 0.016))))
  verify("m3-new-2", isTRUE(all.equal(overlap$se_difference, 100 * sqrt(c(0.096, 0.076, 0.056, 0.036, 0.016)))))
  verify("m3-new-3", isTRUE(all.equal(drawn$y, overlap$se_difference)) && identical(as.integer(drawn$x), overlap$both))
  verify("m3-new-4", identical(overlap$se_difference > 100 * sqrt(0.048), c(TRUE, TRUE, TRUE, FALSE, FALSE)))
})

# One of nine students at S001 was eligible for meals, two were enrolled in SNAP, none both.
after("covariance-by-hand", {
  matrix <- as.matrix(est$V[[1]])
  by_hand <- (mean(s001$frpm * s001$snap) - mean(s001$frpm) * mean(s001$snap)) / nrow(s001)
  eig <- eigen((matrix + t(matrix)) / 2, symmetric = TRUE, only.values = TRUE)$values
  verify("m3-02-1.1", identical(rownames(matrix), c("frpm", "snap")))
  verify("m3-02-1.2", identical(colnames(matrix), rownames(matrix)))
  verify("m3-02-2.1", nrow(s001) == est$n[1L])
  verify("m3-02-2.2", all.equal(matrix["frpm", "snap"], by_hand, tolerance = 1e-10))
  verify("m3-02-3.1", min(eig) >= -(64 * 2 * .Machine$double.eps * max(abs(eig)) + 64 * 2 * .Machine$double.xmin))
  verify("m3-02-4.1", est$V[[1L]]$vcov_method == "sur")
  verify("m3-02-5.1", est$V[[1L]]$vcov_scale == "raw")
  verify("m3-02-6.1", est$V[[1L]]$diag_contract == "row_se_raw_squared")
  verify("m3-02-7.1", est$estimate_scale[[1L]] == "arcsine")
  verify("m3-02-8.1", est$V[[1L]]$psd_repair == "none")
  verify("m3-new-5", isTRUE(all.equal(matrix["frpm", "snap"], -2 / 729)))
})

after("raw-diagonal", {
  matrix <- as.matrix(est$V[[1]])
  verify("m3-03-1.1", all(
    all.equal(unname(diag(matrix)), est$se_raw^2, tolerance = 1e-10),
    identical(est$V[[1]]$indicator_order, est$indicator)
  ))
  verify("m3-new-6", identical(round(unname(diag(matrix)), 5), c(0.01097, 0.01920)))
  verify("m3-new-7", isTRUE(all.equal(est$se^2, c(1, 1) / 36)))
})

after("finite-population-matrix", {
  matrix <- as.matrix(est$V[[1]])
  census <- sm_estimate(
    s001, family = "multivariate", indicators = c("frpm", "snap"), fpc = 9, vjt = TRUE
  )
  verify("m3-04-1.1", all.equal(as.matrix(plug_in$V[[1]]), matrix * 9 / 17, tolerance = 1e-10))
  verify("m3-04-2.1", all.equal(as.matrix(corrected$V[[1]]), matrix * 9 / 8 * (1 - 9 / 18), tolerance = 1e-10))
  verify("m3-04-3.1", all(as.matrix(census$V[[1]]) == 0))
  verify("m3-04-3.2", all(census$se_raw == 0))
  verify("m3-04-3.3", all(census$se == 0))
  verify("m3-new-8", all(
    isTRUE(all.equal(plug_in$fpc_variance_multiplier, c(9, 9) / 17)),
    isTRUE(all.equal(corrected$fpc_variance_multiplier, c(9, 9) / 17))
  ))
  verify("m3-new-9", all(
    isTRUE(all.equal(plug_in$variance_multiplier_applied, c(9, 9) / 17)),
    isTRUE(all.equal(corrected$variance_multiplier_applied, c(0.5, 0.5)))
  ))
  verify("m3-new-10", identical(
    round(c(as.matrix(plug_in$V[[1]])[1, 2], as.matrix(corrected$V[[1]])[1, 2]), 5), c(-0.00145, -0.00154)
  ))
})

after("joint-counts", {
  matrix <- as.matrix(overlapping$V[[1]])
  labels <- c("r", "s", "t")
  wilson <- qnorm(0.975) / (2 * (10 + qnorm(0.975)^2))
  verify("m3-05-1.1", identical(dimnames(matrix), list(labels, labels)))
  verify("m3-05-1.2", abs(matrix["r", "s"] + 0.004) < 1e-12)
  verify("m3-05-1.3", all(matrix["t", c("r", "s")] == 0))
  verify("m3-05-1.4", abs(matrix["t", "t"] - wilson^2) < 1e-12)
  verify("m3-05-1.5", max(abs(diag(matrix) - overlapping$se_raw^2)) < 1e-12)
  verify("m3-new-11", identical(round(overlapping$se_raw[3], 4), 0.0708) && overlapping$theta_raw[3] == 0)
})

after("joint-counts-corrected", {
  before <- as.matrix(overlapping$V[[1]])
  matrix <- as.matrix(half_sampled$V[[1]])
  wilson <- qnorm(0.975) / (2 * (10 + qnorm(0.975)^2))
  verify("m3-06-1.1", abs(matrix["r", "s"] - before["r", "s"] * 10 / 9 / 2) < 1e-12)
  verify("m3-06-1.2", abs(matrix["t", "t"] - wilson^2 * 10 / 19) < 1e-12)
  verify("m3-06-1.3", max(abs(diag(matrix) - half_sampled$se_raw^2)) < 1e-12)
  verify("m3-new-12", identical(round(matrix[cbind(c(1, 1, 3), c(1, 2, 3))], 5), c(0.01333, -0.00222, 0.00264)))
})

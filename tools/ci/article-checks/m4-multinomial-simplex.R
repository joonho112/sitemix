# At S001 seven of nine simulated records are english, none other and two spanish.
after("language", {
  totals <- tapply(est$theta_raw, est$site_id, sum)
  v <- est$V[[1]]
  verify("m4-02-1.1", length(totals) == 50L)
  verify("m4-02-1.2", all(abs(totals - 1) < 1e-12))
  verify("m4-02-2.1", max(abs(rowSums(s001_matrix))) < 1e-12)
  verify("m4-02-2.2", identical(rownames(s001_matrix), c("english", "other", "spanish")))
  verify("m4-02-2.3", identical(colnames(s001_matrix), v$indicator_order))
  verify("m4-02-3.1", v$vcov_method == "multinomial")
  verify("m4-02-4.1", v$vcov_scale == "raw")
  verify("m4-02-5.1", v$psd_repair == "none")
  verify("m4-02-6.1", v$matrix_rank == v$positive_support - 1L)
  verify("m4-02-7.1", length(unique(v$variance_rule)) == 1L)
  verify("m4-02-8.1", length(unique(v$variance_multiplier_applied)) == 1L)
  verify("m4-new-1", isTRUE(all.equal(est$theta_raw[est$site_id == "S001"], c(7, 0, 2) / 9)))
  verify("m4-new-2", all(s001_matrix["other", ] == 0) && all(s001_matrix[, "other"] == 0))
  verify("m4-new-3", isTRUE(all.equal(unname(s001_matrix[c(1, 3), c(1, 3)]), 14 / 729 * matrix(c(1, -1, -1, 1), 2))))
})

after("empty-category", {
  matrix <- as.matrix(sampled$V[[1]])
  p <- c(0.6, 0.4, 0)
  labels <- c("r", "s", "t")
  wilson <- qnorm(0.975) / (2 * (10 + qnorm(0.975)^2))
  verify("m4-03-1.1", identical(dimnames(matrix), list(labels, labels)))
  verify("m4-03-1.2", max(abs(matrix - (diag(p) - tcrossprod(p)) / 10)) < 1e-12)
  verify("m4-03-1.3", all(matrix["t", ] == 0))
  verify("m4-03-1.4", all(matrix[, "t"] == 0))
  verify("m4-03-1.5", abs(sampled$se_raw[sampled$indicator == "t"] - wilson) < 1e-12)
  verify("m4-new-4", isTRUE(all.equal(matrix["r", "s"] / sqrt(matrix["r", "r"] * matrix["s", "s"]), -1)))
  verify("m4-new-5", isTRUE(all.equal(matrix["r", "r"] + matrix["s", "s"] - 2 * matrix["r", "s"], 0.096)))
})

after("census", {
  matrix <- as.matrix(census$V[[1]])
  verify("m4-03-2.1", all(matrix == 0))
  verify("m4-03-2.2", all(census$se_raw == 0))
  verify("m4-03-2.3", all(census$se == 0))
  verify("m4-03-2.4", census$V[[1L]]$matrix_rank == 1L)
  verify("m4-new-6", identical(qr(matrix)$rank, 0L) && identical(qr(as.matrix(sampled$V[[1]]))$rank, 1L))
  verify("m4-new-7", identical(c(sampled$V[[1]]$positive_support, census$V[[1]]$positive_support), c(2L, 2L)))
})

after("half-sampled", {
  v <- half_sampled$V[[1]]
  matrix <- as.matrix(v)
  empty <- half_sampled$indicator == "t"
  wilson <- qnorm(0.975) / (2 * (10 + qnorm(0.975)^2))
  verify("m4-04-1.1", max(abs(matrix - as.matrix(sampled$V[[1]]) * 10 / 9 / 2)) < 1e-12)
  verify("m4-04-1.2", max(abs(v$variance_multiplier_applied - 0.5)) < 1e-12)
  verify("m4-04-1.3", abs(half_sampled$variance_multiplier_applied[empty] - 10 / 19) < 1e-12)
  verify("m4-04-1.4", abs(half_sampled$se_raw[empty] - wilson * sqrt(10 / 19)) < 1e-12)
  verify("m4-new-8", all(
    isTRUE(all.equal(unname(diag(matrix))[!empty], half_sampled$se_raw[!empty]^2)),
    diag(matrix)[empty] == 0
  ))
  verify("m4-new-9", identical(round(c(matrix["r", "s"], half_sampled$se_raw[empty]^2), 5), c(-0.01333, 0.00264)))
})

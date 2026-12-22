# At S001 one of nine students was eligible for meals, two were enrolled in
# SNAP, one of these two also in WIC, and none in TANF.
after("overlapping", {
  first <- benefits$V[[1]]
  verify("a4-10-1.1", nrow(benefits) == 200L)
  verify("a4-10-2.1", inherits(benefits$V[[1]], "sm_vcov"))
  verify("a4-10-3.1", first$vcov_method == "sur")
  verify("a4-10-4.1", first$vcov_scale == "raw")
  verify("a4-10-5.1", min(eigen(as.matrix(first), symmetric = TRUE)$values) >= -1e-10)
  verify("a4-new-1", isTRUE(all.equal(benefits$theta_raw[benefits$site_id == "S001"], c(1, 2, 1, 0) / 9)))
})

after("overlapping-matrix", {
  v <- as.matrix(benefits$V[[1]])
  verify("a4-new-2", isTRUE(all.equal(v["frpm", "snap"], (0 - (1 / 9) * (2 / 9)) / 9)))
  verify("a4-new-3", isTRUE(all.equal(v["snap", "wic"], (1 / 9 - (2 / 9) * (1 / 9)) / 9)) && v["snap", "wic"] > 0)
  verify("a4-new-4", all(v["tanf", c("frpm", "snap", "wic")] == 0))
  verify("a4-new-5", identical(signif(unname(diag(v)), 3), c(0.0110, 0.0192, 0.0110, 0.00582)))
  verify("a4-new-6", isTRUE(all.equal(unname(sqrt(diag(v))), benefits$se_raw[benefits$site_id == "S001"])))
  verify("a4-new-7", identical(round(sqrt(v["tanf", "tanf"]), 3), 0.076))
})

after("read-matrix", {
  order <- c("frpm", "snap", "wic", "tanf")
  verify("a4-new-8", identical(s001$V[[1]]$indicator_order, order) && identical(s001$indicator, order))
})

after("complete-rows", {
  counts <- attr(check, "student_counts")
  verify("a4-04-1.1", check$n_original_input == 1544L)
  verify("a4-04-1.2", check$n_original_complete == 1532L)
  verify("a4-04-1.3", check$n_original_dropped_groups == 1L)
  verify("a4-04-1.4", nrow(retained) == 98L)
  verify("a4-04-1.5", !any(retained$site_id == "S001"))
  verify("a4-04-1.6", all(retained$n[retained$site_id == "S002"] == 7L))
  verify("a4-new-9", identical(counts$n_input[1:2], c(9L, 10L)) && identical(counts$n_complete[1:2], c(0L, 7L)))
  verify("a4-new-10", !anyNA(incomplete$frpm[incomplete$site_id == "S002"]))
})

after("language", {
  verify("a4-10-6.1", nrow(language) == 150L)
  verify("a4-10-7.1", language$V[[1]]$vcov_method == "multinomial")
  verify("a4-07-1.1", identical(language$V[[1]]$indicator_order, c("english", "other", "spanish")))
  verify("a4-new-11", isTRUE(all.equal(language$theta_raw[language$site_id == "S001"], c(7, 0, 2) / 9)))
})

after("language-matrix", {
  v <- as.matrix(language$V[[1]])
  verify("a4-10-8.1", max(abs(rowSums(v))) < 1e-10)
  verify("a4-new-12", all(v["other", ] == 0) && all(v[, "other"] == 0))
  verify("a4-new-13", isTRUE(all.equal(v["english", "spanish"], -(7 / 9) * (2 / 9) / 9)))
  verify("a4-new-14", identical(round(language$se_raw[2], 3), 0.076) && identical(language$indicator[2], "other"))
})

# The table of differences, recalculated from the matrices.
after("one-indicator", {
  se <- function(v, a, b, sign) 100 * sqrt(v[a, a] + v[b, b] - 2 * sign * v[a, b])
  v1 <- as.matrix(benefits$V[[1]])
  v2 <- as.matrix(language$V[[1]])
  verify("a4-new-15", identical(round(c(se(v1, "frpm", "snap", 1), se(v1, "frpm", "snap", 0)), 1), c(18.9, 17.4)))
  verify("a4-new-16", identical(
    round(c(se(v2, "english", "spanish", 1), se(v2, "english", "spanish", 0)), 1),
    c(27.7, 19.6)
  ))
  differences <- c(benefits$theta_raw[1] - benefits$theta_raw[2], language$theta_raw[1] - language$theta_raw[3])
  verify("a4-new-17", identical(round(100 * differences, 1), c(-11.1, 55.6)))
  # Rounded inputs give the same result.
  verify("a4-new-18", all(
    identical(round(100 * sqrt(c(0.0110 + 0.0192 + 2 * 0.0027, 4 * 0.0192)), 1), c(18.9, 27.7)),
    identical(signif(v1["frpm", "frpm"], 3), 0.0110)
  ))
})

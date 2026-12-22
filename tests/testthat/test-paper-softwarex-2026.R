# SoftwareX 36, 103131. The published 0.3.1 scripts stay in the repository.
# This check uses only prek_sim and the installed API. Source for the literals:
# 0c8c22ce92850de9bc889b4f3e5295e4ed163dd7, paper/scripts/reproduce.R:25-62.
softwarex_values <- function(panel) {
  group <- stats::aggregate(
    list(c_jt = panel$frpm, tanf = panel$tanf, n_jt = rep(1L, nrow(panel))),
    panel[c("site_id", "year")], sum
  )
  all_years <- as.data.frame(sm_estimate(panel, "binomial", "frpm"))
  d0 <- as.data.frame(sm_estimate_from_aggregates(
    group[c("site_id", "year", "c_jt", "n_jt")], "binomial", "frpm"
  ))
  key <- c("site_id", "year", "indicator")
  align <- function(x) x[order(x$site_id, x$year, x$indicator), ]
  d0 <- align(d0)
  all_years <- align(all_years)
  estimates <- c("theta_hat", "se", "theta_raw", "se_raw")
  delta <- max(abs(as.matrix(d0[estimates]) - as.matrix(all_years[estimates])))

  d <- panel[panel$year == 2024L, ]
  a <- align(as.data.frame(sm_estimate(d, "binomial", "frpm")))
  first <- match("S001", a$site_id)
  top <- which.max(a$theta_raw)
  low <- pmax(0, a$theta_raw - 1.96 * a$se_raw)
  high <- pmin(1, a$theta_raw + 1.96 * a$se_raw)
  indicators <- c("frpm", "snap", "wic", "tanf")
  b <- sm_estimate(d, "multivariate", indicators = indicators, vjt = TRUE)
  one <- b$V[[match("S001", b$site_id)]]
  other <- b$V[[match("S028", b$site_id)]]
  s <- d[d$site_id == "S001", ]
  joint <- mean(s$frpm * s$snap)
  sur <- (joint - mean(s$frpm) * mean(s$snap)) / nrow(s)
  count <- rowSums(d[indicators])
  d$tier <- ifelse(count == 0, "none", ifelse(count <= 2, "one_two", "three_plus"))
  tiers <- sm_estimate(d, "multinomial", indicator = "tier", vjt = TRUE)
  simplex <- tiers$V[[match("S001", tiers$site_id)]]

  margins <- do.call(rbind, lapply(indicators, function(i) {
    x <- stats::aggregate(list(c_jt = d[[i]], n_jt = rep(1L, nrow(d))), d[key[1:2]], sum)
    x$indicator <- i
    x
  }))
  warnings <- character()
  d1 <- withCallingHandlers(
    sm_estimate_from_aggregates(
      margins, "multivariate", indicator_col = "indicator", sampling_relation = "same_units", vjt = TRUE
    ),
    sitemix_warning_working_independence_default = function(w) {
      warnings <<- c(warnings, class(w)[1L])
      invokeRestart("muffleWarning")
    }
  )
  bounds <- sm_frechet_envelope(d1, population_regime = "d1a")$raw_pairwise_intervals
  pair <- bounds[bounds$indicator_1 == "frpm" & bounds$indicator_2 == "snap", ]
  observed <- tapply(d$frpm * d$snap, d$site_id, mean)
  actual <- unname(as.numeric(observed[pair$site_id]))
  lower <- pair$joint_probability_lower
  upper <- pair$joint_probability_upper
  edge <- abs(actual - lower) < 1e-12 | abs(actual - upper) < 1e-12

  # Ascending site IDs break ties both in rank() and in which.max().
  # S001 and S031 each move five places. The first such site determines
  # both mover_top and mover_top_n in the published example.
  tau2 <- max(0, stats::var(a$theta_hat) - mean(a$se^2))
  mu <- stats::weighted.mean(a$theta_hat, 1 / (tau2 + a$se^2))
  weight <- tau2 / (tau2 + a$se^2)
  shrunk <- mu + weight * (a$theta_hat - mu)
  before <- rank(-sin(a$theta_hat)^2, ties.method = "first")
  after <- rank(-sin(shrunk)^2, ties.method = "first")
  leaving <- which(before <= 10L & after > 10L)
  leaving <- leaving[order(before[leaving])]
  moved <- which.max(abs(before - after))
  transition <- function(i) paste0(a$site_id[i], ":", before[i], ">", after[i])
  values <- list(
    panel_rows = nrow(panel), panel_sites = length(unique(panel$site_id)),
    panel_years = length(unique(panel$year)), panel_cells = nrow(group),
    cell_n_min = min(group$n_jt), cell_n_max = max(group$n_jt),
    tanf_zero_cells = sum(group$tanf == 0), cells_under_10 = sum(group$n_jt < 10),
    median_n_2024 = stats::median(a$n), boundary_all = sum(all_years$flag_zero_cell),
    s001_theta_raw = round(a$theta_raw[first], 3), s001_se_raw = round(a$se_raw[first], 3),
    s001_n = a$n[first], top_site = a$site_id[top], top_p = round(a$theta_raw[top], 2),
    top_overlap = sum(high >= low[top] & a$site_id != a$site_id[top]), other_sites = nrow(a) - 1L,
    s001_cov_frpm_snap = round(as.matrix(one)["frpm", "snap"], 6),
    s028_cov_frpm_snap = round(as.matrix(other)["frpm", "snap"], 6),
    s028_n = b$n[match("S028", b$site_id)], s001_sur_check = round(sur, 6),
    c_s001_rank = simplex$matrix_rank, c_s001_support = simplex$positive_support,
    d0_max_abs_diff = delta, frechet_sites = nrow(pair), frechet_at_edge = sum(edge),
    tau2 = round(tau2, 4), mu = round(mu, 3), lam_min = round(min(weight), 2),
    lam_max = round(max(weight), 2), spearman = round(stats::cor(before, after, method = "spearman"), 3),
    top10_stay = sum(before <= 10L & after <= 10L),
    leaver_1 = transition(leaving[1L]), leaver_2 = transition(leaving[2L]),
    mover_top = transition(moved), leaver_1_n = a$n[leaving[1L]], leaver_2_n = a$n[leaving[2L]],
    mover_top_n = a$n[moved]
  )
  list(
    values = values, a = a, panel = all_years, d0 = d0, b = b, tiers = tiers,
    d1 = d1, bounds = bounds, warnings = warnings, actual = actual,
    lower = lower, upper = upper, sur = sur, one = one, info = attr(panel, "build_info")
  )
}

test_that("SoftwareX published values and probability-scale coordinates are reproducible", {
  x <- softwarex_values(prek_sim)
  expected <- list(
    panel_rows = 7845, panel_sites = 50, panel_years = 5, panel_cells = 250,
    cell_n_min = 6, cell_n_max = 134, tanf_zero_cells = 157, cells_under_10 = 21,
    median_n_2024 = 23.5, boundary_all = 2, s001_theta_raw = 0.111, s001_se_raw = 0.105,
    s001_n = 9, top_site = "S005", top_p = 0.88, top_overlap = 23, other_sites = 49,
    s001_cov_frpm_snap = -0.002743, s028_cov_frpm_snap = 0.0033, s028_n = 26,
    s001_sur_check = -0.002743, c_s001_rank = 1, c_s001_support = 2, d0_max_abs_diff = 0,
    frechet_sites = 50, frechet_at_edge = 13, tau2 = 0.0206, mu = 0.715,
    lam_min = 0.4, lam_max = 0.89, spearman = 0.988, top10_stay = 8,
    leaver_1 = "S031:8>13", leaver_2 = "S014:10>14", mover_top = "S001:50>45",
    leaver_1_n = 12, leaver_2_n = 14, mover_top_n = 9
  )
  expect_identical(names(x$values), names(expected))
  for (name in names(expected)) {
    observed <- x$values[[name]]
    target <- expected[[name]]
    expect_equal(observed, target, tolerance = 0, info = name)
  }
  expect_equal(x$info$panel_summary$tanf_zero_cells, x$values$tanf_zero_cells)
  expect_equal(x$info$panel_summary$cells_under_10, x$values$cells_under_10)
  for (key in c("site_id", "year", "indicator", "n", "flag_zero_cell")) {
    expect_identical(x$d0[[key]], x$panel[[key]])
  }
  # Earlier D1 tests may have triggered this once-per-session warning.
  expect_true(!length(x$warnings) || identical(x$warnings, "sitemix_warning_working_independence_default"))
  expect_identical(x$one$indicator_order, c("frpm", "snap", "wic", "tanf"))
  expect_identical(x$one$vcov_scale, "raw")
  expect_identical(dimnames(as.matrix(x$one)), rep(list(x$one$indicator_order), 2L))
  expect_equal(as.matrix(x$one)["frpm", "snap"], x$sur, tolerance = 1e-12)
  expect_identical(x$tiers$V[[1L]]$vcov_scale, "raw")
  expect_identical(x$d1$V[[1L]]$vcov_scale, "arcsine_delta")
  expect_identical(x$d1$V[[1L]]$vcov_method, "working_independence")
  r <- x$bounds
  expect_true(all(r$interval_scale == "raw_probability"))
  expect_equal(nrow(r), 300L)
  expect_true(all(r$n_common == x$a$n[match(r$site_id, x$a$site_id)]))
  expect_true(all(x$lower - 1e-12 <= x$actual & x$actual <= x$upper + 1e-12))
  expect_equal(r$joint_probability_lower, pmax(r$p_1 + r$p_2 - 1, 0), tolerance = 1e-12)
  expect_equal(r$joint_probability_upper, pmin(r$p_1, r$p_2), tolerance = 1e-12)
  for (side in c("lower", "upper")) {
    bound <- r[[paste0("joint_probability_", side)]]
    covariance <- r[[paste0("pairwise_covariance_", side)]]
    expect_equal(r$n_common * covariance, bound - r$p_1 * r$p_2, tolerance = 1e-12)
  }
})

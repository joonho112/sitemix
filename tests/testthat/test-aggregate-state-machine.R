state_quiet_d1 <- function(expr) {
  withCallingHandlers(
    expr,
    sitemix_warning_working_independence_default = function(w) invokeRestart("muffleWarning")
  )
}

state_d1_long <- function(denominators = c(100L, 100L, 80L, 80L)) {
  data.frame(
    site_id = c("S1", "S1", "S2", "S2"),
    year = rep(2025L, 4L),
    indicator = c("a", "b", "a", "b"),
    c_jt = c(10L, 20L, 8L, 16L),
    n_jt = denominators,
    stringsAsFactors = FALSE
  )
}

test_that("aggregate auto dispatch follows the D0/D1 shape truth table", {
  d0_long <- data.frame(
    site_id = c("S1", "S2"),
    year = rep(2025L, 2L),
    indicator = rep("a", 2L),
    c_jt = c(1L, 2L),
    n_jt = c(10L, 20L),
    stringsAsFactors = FALSE
  )
  d0_wide <- data.frame(
    site_id = c("S1", "S2"),
    year = rep(2025L, 2L),
    c_jt_a = c(1L, 2L),
    n_jt = c(10L, 20L)
  )
  d1_wide_common <- data.frame(
    site_id = c("S1", "S2"),
    year = rep(2025L, 2L),
    c_jt_a = c(1L, 2L),
    c_jt_b = c(3L, 4L),
    n_jt = c(10L, 20L)
  )
  d1_wide_varying <- data.frame(
    site_id = c("S1", "S2"),
    year = rep(2025L, 2L),
    c_jt_a = c(1L, 2L),
    c_jt_b = c(3L, 4L),
    n_jt_a = c(10L, 20L),
    n_jt_b = c(12L, 25L)
  )

  long_d0 <- sitemix::sm_estimate_from_aggregates(
    d0_long,
    family = "binomial",
    indicator = "a",
    min_n = 1L
  )
  wide_d0 <- sitemix::sm_estimate_from_aggregates(
    d0_wide,
    family = "binomial",
    indicator = "a",
    min_n = 1L
  )
  long_unknown <- state_quiet_d1(
    sitemix::sm_estimate_from_aggregates(
      state_d1_long(),
      family = "multivariate",
      min_n = 1L
    )
  )
  wide_same <- state_quiet_d1(
    sitemix::sm_estimate_from_aggregates(
      d1_wide_common,
      family = "multivariate",
      sampling_relation = "same_units",
      min_n = 1L
    )
  )
  wide_different <- state_quiet_d1(
    sitemix::sm_estimate_from_aggregates(
      d1_wide_varying,
      family = "multivariate",
      sampling_relation = "different_units",
      min_n = 1L
    )
  )

  expect_equal(attr(long_d0, "aggregate_case"), "D0")
  expect_equal(attr(wide_d0, "aggregate_case"), "D0")
  expect_equal(attr(long_unknown, "aggregate_case"), "D1")
  expect_equal(attr(long_unknown, "sampling_relation"), "unknown")
  expect_equal(attr(long_unknown, "denominator_pattern"), "common")
  expect_equal(attr(long_unknown, "d1_regime"), "unknown")
  expect_equal(attr(wide_same, "sampling_relation"), "same_units")
  expect_equal(attr(wide_same, "denominator_pattern"), "common")
  expect_equal(attr(wide_same, "d1_regime"), "D1a")
  expect_equal(attr(wide_different, "sampling_relation"), "different_units")
  expect_equal(attr(wide_different, "denominator_pattern"), "varying")
  expect_equal(attr(wide_different, "d1_regime"), "D1b")
})

test_that("sampling provenance and denominator pattern are independent facts", {
  varying_same <- state_quiet_d1(
    sitemix::sm_estimate_from_aggregates(
      state_d1_long(c(100L, 120L, 80L, 90L)),
      family = "multivariate",
      sampling_relation = "same_units",
      min_n = 1L
    )
  )
  common_different <- state_quiet_d1(
    sitemix::sm_estimate_from_aggregates(
      state_d1_long(),
      family = "multivariate",
      sampling_relation = "different_units",
      min_n = 1L
    )
  )
  mixed_unknown <- state_quiet_d1(
    sitemix::sm_estimate_from_aggregates(
      state_d1_long(c(100L, 100L, 80L, 90L)),
      family = "multivariate",
      min_n = 1L
    )
  )

  expect_equal(attr(varying_same, "d1_regime"), "D1a")
  expect_equal(attr(varying_same, "denominator_pattern"), "varying")
  expect_equal(attr(common_different, "d1_regime"), "D1b")
  expect_equal(attr(common_different, "denominator_pattern"), "common")
  expect_equal(attr(mixed_unknown, "d1_regime"), "unknown")
  expect_equal(attr(mixed_unknown, "denominator_pattern"), "mixed")

  by_group <- attr(mixed_unknown, "d1_regime_by_group")
  expect_named(
    by_group,
    c("site_id", "year", "K", "sampling_relation", "denominator_pattern", "d1_regime")
  )
  expect_equal(by_group$denominator_pattern, c("common", "varying"))
  expect_equal(by_group$sampling_relation, rep("unknown", 2L))
  expect_equal(by_group$d1_regime, rep("unknown", 2L))
})

test_that("D1 requires one complete ordered indicator set", {
  incomplete <- state_d1_long()
  incomplete <- incomplete[!(incomplete$site_id == "S2" & incomplete$indicator == "b"), ]

  err <- rlang::catch_cnd(
    state_quiet_d1(
      sitemix::sm_estimate_from_aggregates(
        incomplete,
        family = "multivariate",
        min_n = 1L
      )
    )
  )
  expect_s3_class(err, "sitemix_error_invalid_aggregate_schema")
  expect_equal(err$expected_indicators, c("a", "b"))
  expect_equal(err$actual_indicators, "a")
  expect_equal(err$missing_indicators, "b")
  expect_match(err$fix, "Complete every site-year", fixed = TRUE)

  heterogeneous <- data.frame(
    site_id = c("S1", "S1", "S2", "S2"),
    year = rep(2025L, 4L),
    indicator = c("a", "b", "a", "c"),
    c_jt = c(1L, 2L, 3L, 4L),
    n_jt = rep(10L, 4L),
    stringsAsFactors = FALSE
  )
  expect_error(
    state_quiet_d1(
      sitemix::sm_estimate_from_aggregates(
        heterogeneous,
        family = "multivariate",
        min_n = 1L
      )
    ),
    class = "sitemix_error_invalid_aggregate_schema"
  )
})

test_that("explicit order and subgroup-as-indicator framing are deterministic", {
  subgroup_rows <- data.frame(
    site_id = c("S1", "S1", "S2", "S2"),
    year = rep(2025L, 4L),
    indicator = c("ALL", "EL", "EL", "ALL"),
    c_jt = c(10L, 4L, 5L, 12L),
    n_jt = c(100L, 40L, 30L, 80L),
    stringsAsFactors = FALSE
  )
  out <- state_quiet_d1(
    sitemix::sm_estimate_from_aggregates(
      subgroup_rows,
      family = "multivariate",
      indicators = c("EL", "ALL"),
      framing = "subgroup_as_indicator",
      sampling_relation = "different_units",
      vjt = TRUE,
      min_n = 1L
    )
  )

  expect_equal(out$indicator[out$site_id == "S1"], c("EL", "ALL"))
  expect_equal(out$indicator[out$site_id == "S2"], c("EL", "ALL"))
  expect_equal(unique(out$framing), "subgroup_as_indicator")
  expect_equal(attr(out, "d1_regime"), "D1b")
  expect_equal(attr(out, "denominator_pattern"), "varying")
  expect_equal(out$V[[1L]]$vcov_method, "working_independence")
  expect_true(all(as.matrix(out$V[[1L]])[row(as.matrix(out$V[[1L]])) != col(as.matrix(out$V[[1L]]))] == 0))
})

test_that("sampling_relation rejects denominator-derived pseudo-provenance", {
  expect_error(
    state_quiet_d1(
      sitemix::sm_estimate_from_aggregates(
        state_d1_long(),
        family = "multivariate",
        sampling_relation = "equal_denominators",
        min_n = 1L
      )
    ),
    class = "sitemix_error_invalid_sampling_relation"
  )
})

test_that("wide and long reports retain subgroup rows and their denominators", {
  raw <- data.frame(
    site_id = c("T", "S"), year = 2024L, group = c("G2", "G1"),
    c_jt_x = c(NA, 1L), n_jt_x = c(100L, 10L),
    c_jt_y = c(NA, 2L), n_jt_y = c(NA, 40L), flag = c("*", "")
  )
  original <- raw
  long <- do.call(rbind, lapply(c("x", "y"), function(label) {
    data.frame(
      raw[c("site_id", "year", "group", "flag")], indicator = label,
      c_jt = raw[[paste0("c_jt_", label)]], n_jt = raw[[paste0("n_jt_", label)]]
    )
  }))
  report <- function(data) {
    sm_suppression_report(
      data, by = c("subgroup", "year", "indicator"), subgroup_col = "group",
      suppression_col = "flag", suppression_flag_value = "*"
    )
  }
  ref <- report(long)
  expect_identical(ref$subgroup, c("G1", "G1", "G2", "G2"))
  expect_identical(ref$indicator, c("x", "y", "x", "y"))
  expect_equal(ref$n_rows, rep(1L, 4L))
  expect_equal(ref$n_tier1, c(0L, 0L, 1L, 1L))
  expect_equal(ref$n_tier2, c(1L, 0L, 0L, 0L))
  expect_equal(ref$n_tier3, c(0L, 1L, 0L, 0L))
  expect_equal(ref$n_suppressed_hidden_denominator, c(0L, 0L, 0L, 1L))
  expect_equal(ref$pct_suppressed, c(0, 0, 1, 1))
  expect_equal(ref$median_n_suppressed, c(NA, NA, 100, NA))
  expect_identical(report(raw), ref)
  expect_identical(report(raw[2:1, ]), ref)
  expect_identical(raw, original)

  wide <- raw[c("site_id", "year", "group", "c_jt_x", "n_jt_x")]
  names(wide)[5L] <- "n_jt"
  simple <- sm_suppression_report(wide, subgroup_col = "group")
  expect_equal(simple$n_rows, c(1L, 1L))
  expect_identical(simple$subgroup, c("G1", "G2"))
  expect_equal(simple$pct_suppressed, c(0, 1))
})

test_that("direct D0 and D1 reject unpivoted groups in either layout", {
  raw <- data.frame(
    site_id = "S", year = 2024L, group = c("G1", "G2"),
    c_jt_x = c(1L, 5L), n_jt = c(10L, 20L)
  )
  for (family in c("binomial", "multivariate")) {
    multi <- family == "multivariate"
    wide <- raw
    if (multi) wide$c_jt_y <- c(4L, 6L)
    long <- data.frame(raw[c("site_id", "year", "group", "n_jt")], indicator = "x", c_jt = raw$c_jt_x)
    if (multi) long <- rbind(long, transform(long, indicator = "y", c_jt = wide$c_jt_y))
    pivot <- if (multi) "sm_pivot_subgroups_to_indicators" else "sm_pivot_subgroups_to_sites"
    for (x in list(wide, long)) {
      err <- rlang::catch_cnd(sm_estimate_from_aggregates(x, family, subgroup_col = "group"))
      expect_identical(class(err)[1L], "sitemix_error_invalid_framing")
      expect_s3_class(err, "sitemix_error")
      expect_identical(err$actual, "subgroup rows present")
      expect_match(err$message, "subgroup", fixed = TRUE)
      expect_match(err$fix, pivot, fixed = TRUE)
    }
  }
  args <- list(data = raw, subgroup_col = "group", numerator_col = "c_jt_x", denominator_col = "n_jt")
  sites <- do.call(sm_pivot_subgroups_to_sites, args)
  indicators <- do.call(sm_pivot_subgroups_to_indicators, args)
  a <- sm_estimate_from_aggregates(sites, "binomial", framing = "subgroup_as_site")
  b <- state_quiet_d1(sm_estimate_from_aggregates(
    indicators, "multivariate", framing = "subgroup_as_indicator", sampling_relation = "different_units"
  ))
  expect_equal(a$theta_raw[match(c("S_G1", "S_G2"), a$site_id)], c(0.1, 0.25))
  expect_equal(b$theta_raw[match(c("G1", "G2"), b$indicator)], c(0.1, 0.25))
})

test_that("framing is resolved before suppression or duplicate handling", {
  x <- data.frame(
    site_id = "S", year = 2024L, subgroup = c(NA_character_, "<NA>"),
    c_jt_x = NA_integer_, n_jt = NA_integer_, suppression_flag = TRUE
  )
  for (multi in c(FALSE, TRUE)) {
    if (multi) x$c_jt_y <- NA_integer_
    family <- if (multi) "multivariate" else "binomial"
    expect_error(
      sm_estimate_from_aggregates(x, family),
      class = "sitemix_error_invalid_framing"
    )
  }
})

test_that("duplicate checking compares complete aggregate keys", {
  x <- data.frame(
    site_id = c("S\r2024", "S"), year = 2024L,
    indicator = c("x", "2024\rx"), subgroup = NA_character_
  )
  validate <- sitemix:::.sm_validate_aggregate_duplicate_keys
  expect_no_error(validate(x))
  x <- rbind(x, transform(x, subgroup = "<NA>"))
  expect_no_error(validate(x))
  expect_error(validate(rbind(x, x[1L, ])), class = "sitemix_error_invalid_aggregate_row")
})

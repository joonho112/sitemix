subset_semantics_cache <- new.env(parent = emptyenv())

subset_fixture_b <- function() {
  if (is.null(subset_semantics_cache$b)) {
    data_env <- new.env(parent = emptyenv())
    utils::data("prek_sim", package = "sitemix", envir = data_env)
    dat <- data_env$prek_sim
    sites <- unique(dat$site_id[dat$year == 2024L])[1:2]
    subset_semantics_cache$b <- sm_estimate(
      dat[dat$year == 2024L & dat$site_id %in% sites, , drop = FALSE],
      family = "multivariate",
      indicators = c("frpm", "snap"),
      vjt = TRUE,
      description = "subset semantics fixture"
    )
  }
  subset_semantics_cache$b
}

subset_fixture_c <- function() {
  if (is.null(subset_semantics_cache$c)) {
    counts <- data.frame(
      site_id = c("M1", "M2"),
      year = c(2025L, 2025L),
      n_jt = c(30L, 40L),
      c_jt_eng = c(10L, 14L),
      c_jt_spa = c(12L, 16L),
      c_jt_oth = c(8L, 10L),
      stringsAsFactors = FALSE
    )
    subset_semantics_cache$c <- sm_estimate_from_counts(
      counts,
      family = "multinomial",
      indicators = c("eng", "spa", "oth"),
      vjt = TRUE
    )
  }
  subset_semantics_cache$c
}

subset_fixture_d1 <- function() {
  if (is.null(subset_semantics_cache$d1)) {
    aggregate <- data.frame(
      site_id = rep(c("D1", "D2"), each = 2L),
      year = rep(2025L, 4L),
      indicator = rep(c("a", "b"), 2L),
      c_jt = c(8L, 12L, 15L, 10L),
      n_jt = c(20L, 25L, 25L, 30L),
      stringsAsFactors = FALSE
    )
    subset_semantics_cache$d1 <- suppressWarnings(
      sm_estimate_from_aggregates(
        aggregate,
        family = "multivariate",
        sampling_relation = "same_units",
        vjt = TRUE,
        fpc = 100L,
        min_n = 1L
      )
    )
  }
  subset_semantics_cache$d1
}

subset_fixture_smoothed <- function() {
  if (is.null(subset_semantics_cache$smoothed)) {
    data_env <- new.env(parent = emptyenv())
    utils::data("prek_sim", package = "sitemix", envir = data_env)
    dat <- data_env$prek_sim
    sites <- unique(dat$site_id[dat$year == 2024L])[1:10]
    estimates <- sm_estimate(
      dat[dat$year == 2024L & dat$site_id %in% sites, , drop = FALSE],
      family = "binomial",
      indicator = "frpm"
    )
    subset_semantics_cache$smoothed <- suppressWarnings(
      sm_smooth_variance(estimates, min_rows = 5L, overwrite = FALSE)
    )
  }
  subset_semantics_cache$smoothed
}

subset_d1_input <- function(sites = "S") {
  data.frame(
    site_id = rep(sites, each = 2L), year = 2024L, indicator = c("x", "y"),
    n_jt = 10L, c_jt = c(2L, 6L)
  )
}

subset_d1_estimate <- function(data, vjt = FALSE, fpc = NULL, relation = "same_units") {
  withCallingHandlers(
    sm_estimate_from_aggregates(
      data, "multivariate", sampling_relation = relation, fpc = fpc, vjt = vjt, vst = "none"
    ),
    sitemix_warning_working_independence_default = function(w) invokeRestart("muffleWarning")
  )
}

expect_subset_design_lost <- function(expr, reason = "design", info = NULL) {
  err <- rlang::catch_cnd(expr, classes = "error")
  expect_design_condition(err, reason, info)
}

expect_design_condition <- function(err, reason = "design", info = NULL) {
  testthat::expect_identical(class(err)[[1L]], "sitemix_error_design_lost", info = info)
  if (!inherits(err, "sitemix_error_design_lost")) return(invisible(NULL))
  testthat::expect_s3_class(err, "sitemix_error")
  headline <- strsplit(err$message, "\n", fixed = TRUE)[[1L]][[1L]]
  testthat::expect_match(headline, reason, ignore.case = TRUE, info = info)
  testthat::expect_true(is.character(err$fix) && length(err$fix) == 1L && nzchar(err$fix))
}

test_that("base row subsets preserve complete matrix groups and reject partial groups", {
  x <- subset_fixture_b()
  first_site <- x$site_id[[1L]]
  idx <- which(x$site_id == first_site)

  complete <- x[idx, , drop = FALSE]
  expect_s3_class(complete, "sitemix_estimates")
  expect_true(validate.sitemix_estimates(complete))
  expect_identical(attr(complete, "family", exact = TRUE), "multivariate")
  expect_identical(
    attr(complete, "description", exact = TRUE),
    "subset semantics fixture"
  )
  expect_identical(
    attr(complete, "sitemix_role", exact = TRUE),
    "summary_uncertainty"
  )

  expect_error(
    x[idx[[1L]], , drop = FALSE],
    "partial covariance group",
    class = "sitemix_error_estimate_vcov_invariant"
  )

  empty <- x[0, , drop = FALSE]
  expect_s3_class(empty, "sitemix_estimates")
  expect_true(validate.sitemix_estimates(empty))
})

test_that("base row reorder realigns every repeated covariance coordinate", {
  x <- subset_fixture_b()
  first_site <- x$site_id[[1L]]
  group <- x[x$site_id == first_site, , drop = FALSE]
  expected_order <- rev(group$indicator)
  expected_matrix <- as.matrix(group$V[[1L]])[
    expected_order,
    expected_order,
    drop = FALSE
  ]

  reordered <- group[rev(seq_len(nrow(group))), , drop = FALSE]
  expect_s3_class(reordered, "sitemix_estimates")
  expect_true(validate.sitemix_estimates(reordered))
  expect_identical(reordered$V[[1L]]$indicator_order, expected_order)
  expect_equal(as.matrix(reordered$V[[1L]]), expected_matrix)
  expect_true(all(vapply(
    reordered$V,
    function(value) sitemix:::.sm_vcov_value_equal(value, reordered$V[[1L]]),
    logical(1)
  )))
  expect_identical(reordered$K, rep(2L, 2L))

  site_order <- rev(unique(x$site_id))
  rows <- unlist(lapply(site_order, function(site) which(x$site_id == site)))
  blocks <- x[rows, , drop = FALSE]
  expect_true(validate.sitemix_estimates(blocks))
  expect_identical(unique(blocks$site_id), site_order)
})

test_that("multinomial reorder preserves analytic rank and simplex covariance", {
  x <- subset_fixture_c()
  group <- x[x$site_id == "M1", , drop = FALSE]
  expected_order <- rev(group$indicator)
  expected <- as.matrix(group$V[[1L]])[
    expected_order,
    expected_order,
    drop = FALSE
  ]

  reordered <- group[rev(seq_len(nrow(group))), , drop = FALSE]
  expect_true(validate.sitemix_estimates(reordered))
  expect_identical(reordered$V[[1L]]$indicator_order, expected_order)
  expect_identical(reordered$V[[1L]]$matrix_rank, 2L)
  expect_identical(reordered$V[[1L]]$positive_support, 3L)
  expect_equal(as.matrix(reordered$V[[1L]]), expected)
  coordinate_fields <- c(
    "scalar_correction_rule", "sampling_fraction",
    "fpc_variance_multiplier", "fpc_se_multiplier",
    "variance_multiplier_applied", "se_multiplier_applied", "variance_rule"
  )
  for (field in coordinate_fields) {
    expect_identical(
      reordered$V[[1L]][[field]],
      rev(group$V[[1L]][[field]]),
      info = field
    )
  }
  expect_equal(
    as.vector(as.matrix(reordered$V[[1L]]) %*% rep(1, 3)),
    rep(0, 3),
    tolerance = 1e-12
  )
})

test_that("column selection drops or preserves the class deterministically", {
  x <- subset_fixture_b()

  missing_required <- x[, setdiff(names(x), "se"), drop = FALSE]
  expect_s3_class(missing_required, "tbl_df")
  expect_false(inherits(missing_required, "sitemix_estimates"))
  expect_null(attr(missing_required, "family", exact = TRUE))
  expect_null(attr(missing_required, "sitemix_role", exact = TRUE))

  scalar_transport <- x[
    ,
    setdiff(names(x), c("V", "K")),
    drop = FALSE
  ]
  expect_s3_class(scalar_transport, "sitemix_estimates")
  expect_true(validate.sitemix_estimates(scalar_transport))
  expect_false("V" %in% names(scalar_transport))
  expect_false("K" %in% names(scalar_transport))
  expect_identical(
    attr(scalar_transport, "family", exact = TRUE),
    attr(x, "family", exact = TRUE)
  )

  scalar_transport$audit_note <- seq_len(nrow(scalar_transport))
  expect_true(validate.sitemix_estimates(scalar_transport))
  expect_identical(scalar_transport$audit_note, seq_len(nrow(x)))

  reserved <- scalar_transport
  reserved$vcov_method <- "audit"
  expect_error(
    validate.sitemix_estimates(reserved),
    "reserved names",
    class = "sitemix_error_estimate_var_method"
  )

  audit_first <- scalar_transport[
    ,
    c("audit_note", setdiff(names(scalar_transport), "audit_note")),
    drop = FALSE
  ]
  expect_s3_class(audit_first, "tbl_df")
  expect_false(inherits(audit_first, "sitemix_estimates"))

  expect_error(
    scalar_transport[c(1L, 1L), , drop = FALSE],
    "unique by",
    class = "sitemix_error_estimate_var_method"
  )
})

test_that("dplyr verbs share immediate subset and mutation semantics", {
  testthat::skip_if_not_installed("dplyr")
  x <- subset_fixture_b()
  first_site <- x$site_id[[1L]]

  complete <- dplyr::filter(x, site_id == first_site)
  expect_s3_class(complete, "sitemix_estimates")
  expect_true(validate.sitemix_estimates(complete))

  expect_error(
    dplyr::filter(x, site_id == first_site, indicator == "frpm"),
    "partial covariance group",
    class = "sitemix_error_estimate_vcov_invariant"
  )

  reordered <- dplyr::arrange(complete, dplyr::desc(indicator))
  expect_true(validate.sitemix_estimates(reordered))
  expect_identical(reordered$V[[1L]]$indicator_order, reordered$indicator)

  missing_required <- dplyr::select(x, -se)
  expect_s3_class(missing_required, "tbl_df")
  expect_false(inherits(missing_required, "sitemix_estimates"))

  scalar_transport <- dplyr::select(x, -V, -K)
  expect_s3_class(scalar_transport, "sitemix_estimates")
  expect_true(validate.sitemix_estimates(scalar_transport))

  with_audit <- dplyr::mutate(
    scalar_transport,
    audit_note = dplyr::row_number()
  )
  expect_s3_class(with_audit, "sitemix_estimates")
  expect_true(validate.sitemix_estimates(with_audit))
  expect_identical(
    attr(with_audit, "family", exact = TRUE),
    attr(x, "family", exact = TRUE)
  )

  relocated <- dplyr::relocate(with_audit, audit_note, .before = site_id)
  expect_s3_class(relocated, "tbl_df")
  expect_false(inherits(relocated, "sitemix_estimates"))

  expect_error(
    dplyr::mutate(scalar_transport, se = se + 0.1),
    "not reproducible",
    class = "sitemix_error_estimate_var_method"
  )
})

test_that("D1 full-group subsets refresh group provenance and repeated V", {
  x <- subset_fixture_d1()
  one <- x[x$site_id == "D1" & x$year == 2025L, , drop = FALSE]
  by_group <- attr(one, "d1_regime_by_group", exact = TRUE)

  expect_s3_class(one, "sitemix_estimates")
  expect_true(validate.sitemix_estimates(one))
  expect_equal(nrow(by_group), 1L)
  expect_identical(by_group$site_id, "D1")
  expect_identical(attr(one, "sampling_relation", exact = TRUE), "same_units")
  expect_identical(attr(one, "denominator_pattern", exact = TRUE), "varying")
  expect_identical(attr(one, "d1_regime", exact = TRUE), "D1a")
  expect_identical(attr(one, "suppression", exact = TRUE)$n_suppressed, 0L)

  original_v <- one$V[[1L]]
  reordered <- one[rev(seq_len(nrow(one))), , drop = FALSE]
  expect_true(validate.sitemix_estimates(reordered))
  expect_identical(reordered$V[[1L]]$indicator_order, reordered$indicator)
  expect_identical(
    reordered$V[[1L]]$sampling_fraction,
    rev(original_v$sampling_fraction)
  )
  expect_identical(
    reordered$V[[1L]]$fpc_variance_multiplier,
    rev(original_v$fpc_variance_multiplier)
  )
  expect_identical(
    reordered$V[[1L]]$variance_multiplier_applied,
    rev(original_v$variance_multiplier_applied)
  )

  expect_error(
    one[1L, , drop = FALSE],
    "partial covariance group",
    class = "sitemix_error_estimate_vcov_invariant"
  )

  # Obtain a mixed pattern from the denominators themselves, not by changing
  # the record of which design produced an existing estimate.
  data <- data.frame(
    site_id = rep(c("D1", "D2"), each = 2L), year = 2025L, indicator = c("a", "b"),
    c_jt = c(8L, 12L, 15L, 10L), n_jt = c(20L, 20L, 25L, 30L)
  )
  mixed <- subset_d1_estimate(data, vjt = TRUE, fpc = 100L)
  mixed <- mixed[seq_len(nrow(mixed)), , drop = FALSE]
  expect_true(validate.sitemix_estimates(mixed))
  expect_identical(attr(mixed, "denominator_pattern", exact = TRUE), "mixed")

  for (field in c("denominator_pattern", "site_id")) {
    damaged <- x
    by_group <- attr(damaged, "d1_regime_by_group", exact = TRUE)
    by_group[[field]][[1L]] <- if (field == "site_id") "missing-D1" else "common"
    attr(damaged, "d1_regime_by_group") <- by_group
    expect_subset_design_lost(damaged[seq_len(nrow(damaged)), , drop = FALSE])
  }
})

test_that("smoothing provenance remaps after row selection or optional-column removal", {
  x <- subset_fixture_smoothed()
  selected <- x[c(5L, 2L, 8L), , drop = FALSE]
  smoothing <- attr(selected, "smoothing", exact = TRUE)

  expect_true(validate.sitemix_estimates(selected))
  expect_identical(smoothing$eligible_rows, seq_len(3L))
  expect_identical(smoothing$n_eligible, 3L)
  expect_identical(smoothing$target_column, "se_smoothed")

  smoothing_columns <- intersect(
    names(x),
    c(
      "se_smoothed", "se_raw_smoothed", "var_method_smoothed",
      "se_pre_smoothing", "se_raw_pre_smoothing", "residual_log_var"
    )
  )
  canonical <- x[, setdiff(names(x), smoothing_columns), drop = FALSE]
  expect_s3_class(canonical, "sitemix_estimates")
  expect_true(validate.sitemix_estimates(canonical))
  expect_null(attr(canonical, "smoothing", exact = TRUE))
  expect_null(attr(canonical, "smoother_fit", exact = TRUE))
  expect_null(attr(canonical, "smoother_fit_summary", exact = TRUE))
})

test_that("suppression acknowledgement provenance follows retained rows", {
  aggregate <- data.frame(
    site_id = c("S1", "S2", "S3"),
    year = rep(2025L, 3L),
    indicator = rep("a", 3L),
    c_jt = c(NA_integer_, 4L, 6L),
    n_jt = c(10L, 10L, 10L),
    suppression_flag = c(TRUE, FALSE, FALSE),
    stringsAsFactors = FALSE
  )
  x <- sm_estimate_from_aggregates(
    aggregate,
    family = "binomial",
    suppression = "upper_bound",
    suppression_sensitivity_acknowledge = TRUE,
    vjt = FALSE,
    min_n = 1L
  )

  identified <- x[!x$flag_suppressed, , drop = FALSE]
  identified_suppression <- attr(identified, "suppression", exact = TRUE)
  expect_true(validate.sitemix_estimates(identified))
  expect_identical(identified_suppression$n_suppressed, 0L)
  expect_false(identified_suppression$sensitivity_acknowledged)
  expect_identical(identified_suppression$sensitivity_role, "none")
  expect_false(identified_suppression$has_hidden_denominator)

  sensitivity <- x[x$flag_suppressed, , drop = FALSE]
  sensitivity_suppression <- attr(sensitivity, "suppression", exact = TRUE)
  expect_true(validate.sitemix_estimates(sensitivity))
  expect_identical(sensitivity_suppression$n_suppressed, 1L)
  expect_true(sensitivity_suppression$sensitivity_acknowledged)
  expect_identical(
    sensitivity_suppression$sensitivity_role,
    "nonidentified_variance_sensitivity"
  )
})

test_that("empty aggregate subsets retain typed suppression provenance", {
  aggregate <- data.frame(
    site_id = c("S1", "S2"),
    year = rep(2025L, 2L),
    indicator = rep("a", 2L),
    c_jt = c(NA_integer_, 4L),
    n_jt = c(10L, 10L),
    suppression_flag = c(TRUE, FALSE),
    stringsAsFactors = FALSE
  )
  d0_drop <- sm_estimate_from_aggregates(
    aggregate,
    family = "binomial",
    suppression = "drop",
    vjt = FALSE,
    min_n = 1L
  )
  d0_upper <- sm_estimate_from_aggregates(
    aggregate,
    family = "binomial",
    suppression = "upper_bound",
    suppression_sensitivity_acknowledge = TRUE,
    vjt = FALSE,
    min_n = 1L
  )

  for (value in list(d0_drop, d0_upper, subset_fixture_d1())) {
    empty <- value[0, , drop = FALSE]
    suppression <- attr(empty, "suppression", exact = TRUE)
    expect_s3_class(empty, "sitemix_estimates")
    expect_true(validate.sitemix_estimates(empty))
    expect_identical(nrow(empty), 0L)
    expect_identical(suppression$n_suppressed, 0L)
    expect_false(suppression$sensitivity_acknowledged)
    expect_identical(suppression$sensitivity_role, "none")
    expect_false(suppression$has_hidden_denominator)
    expect_true(suppression$denominator_observed_on_suppressed)
  }
  expect_equal(
    nrow(attr(subset_fixture_d1()[0, , drop = FALSE], "d1_regime_by_group")),
    0L
  )
})

test_that("sensitivity-only subsets recover observed versus hidden denominators", {
  aggregate <- data.frame(
    site_id = c("H", "O", "Z"),
    year = rep(2025L, 3L),
    indicator = rep("a", 3L),
    c_jt = c(NA_integer_, NA_integer_, 5L),
    n_jt = c(NA_integer_, 10L, 10L),
    suppression_flag = c(TRUE, TRUE, FALSE),
    stringsAsFactors = FALSE
  )
  x <- sm_estimate_from_aggregates(
    aggregate,
    family = "binomial",
    suppression = "upper_bound",
    suppression_sensitivity_acknowledge = TRUE,
    suppressed_n_strategy = "worst_case_bound",
    suppressed_n_bound = 1L,
    vjt = FALSE,
    min_n = 1L
  )

  observed <- x[x$site_id == "O", , drop = FALSE]
  observed_suppression <- attr(observed, "suppression", exact = TRUE)
  expect_identical(
    observed$sensitivity_method,
    "worst_case_variance_observed_n"
  )
  expect_true(validate.sitemix_estimates(observed))
  expect_false(observed_suppression$has_hidden_denominator)
  expect_true(observed_suppression$denominator_observed_on_suppressed)
  expect_true(observed_suppression$sensitivity_acknowledged)

  hidden <- x[x$site_id == "H", , drop = FALSE]
  hidden_suppression <- attr(hidden, "suppression", exact = TRUE)
  expect_identical(
    hidden$sensitivity_method,
    "unquantified_hidden_denominator"
  )
  expect_true(validate.sitemix_estimates(hidden))
  expect_true(hidden_suppression$has_hidden_denominator)
  expect_false(hidden_suppression$denominator_observed_on_suppressed)
  expect_true(hidden_suppression$sensitivity_acknowledged)
})

test_that("complete IID core selections retain the same formal D1a interval", {
  for (vjt in c(FALSE, TRUE)) {
    x <- subset_d1_estimate(subset_d1_input(), vjt = vjt)
    selections <- list(x[, 1:18], subset(x, select = 1:18))
    if (requireNamespace("dplyr", quietly = TRUE)) {
      selections$selected <- dplyr::select(x, 1:18)
    }
    for (value in selections) {
      expect_s3_class(value, "sitemix_estimates")
      expect_identical(attr(value, "sm_design_version", exact = TRUE), 1L)
      expect_true(is.list(attr(value, "sm_design", exact = TRUE)))
      limits <- sm_frechet_envelope(value, population_regime = "d1a")$raw_pairwise_intervals
      expect_identical(nrow(limits), 1L)
      expect_identical(limits$interval_scope, "formal_raw_pairwise_interval")
      expect_equal(limits$pairwise_covariance_lower, -0.012, tolerance = 1e-12)
      expect_equal(limits$pairwise_covariance_upper, 0.008, tolerance = 1e-12)
    }
  }
})

test_that("dropping any FPC field from an estimate fails during extraction", {
  fields <- c(
    "population_size", "sampling_fraction", "fpc_variance_multiplier", "fpc_se_multiplier",
    "variance_multiplier_applied", "se_multiplier_applied", "sampling_design", "variance_rule"
  )
  for (n_pop in c(10L, 20L)) {
    for (vjt in c(FALSE, TRUE)) {
      x <- subset_d1_estimate(subset_d1_input(), vjt = vjt, fpc = n_pop)
      expect_true(all(fields %in% names(x)))
      expect_subset_design_lost(x[, 1:18], "FPC")
      expect_subset_design_lost(subset(x, select = 1:18), "FPC")
      for (drop_fields in c(as.list(fields), list(fields))) {
        keep <- setdiff(names(x), drop_fields)
        info <- paste(n_pop, vjt, paste(drop_fields, collapse = ","))
        expect_subset_design_lost(x[, keep, drop = FALSE], "FPC", info)
        if (requireNamespace("dplyr", quietly = TRUE)) {
          expect_subset_design_lost(dplyr::select(x, -dplyr::all_of(drop_fields)), "FPC", info)
        }
      }
    }
  }
})

test_that("ordinary reports and single columns do not carry estimate design attributes", {
  x <- subset_d1_estimate(subset_d1_input(), vjt = TRUE, fpc = 20)
  expect_identical(x[, "n", drop = TRUE], x$n)
  expect_identical(x[, "V", drop = TRUE], x$V)
  reports <- list(x["n"], x[, "n", drop = FALSE], x[1L, c("site_id", "theta_hat"), drop = TRUE])
  if (requireNamespace("dplyr", quietly = TRUE)) {
    reports$selected <- dplyr::select(x, site_id, theta_hat)
  }
  for (report in reports) {
    expect_s3_class(report, "data.frame")
    expect_false(inherits(report, "sitemix_estimates"))
    expect_null(attr(report, "sm_design", exact = TRUE))
    expect_null(attr(report, "sm_design_version", exact = TRUE))
  }
  expect_identical(reports[[1L]]$n, x$n)
  expect_identical(dim(reports[[3L]]), c(1L, 2L))
})

test_that("V and K travel together only for multivariate estimates", {
  for (x in list(subset_fixture_b(), subset_fixture_c(), subset_fixture_d1())) {
    for (field in c("V", "K")) {
      expect_error(
        x[, setdiff(names(x), field), drop = FALSE],
        class = "sitemix_error_estimate_vcov_invariant"
      )
      if (requireNamespace("dplyr", quietly = TRUE)) {
        expect_error(
          dplyr::select(x, -dplyr::all_of(field)),
          class = "sitemix_error_estimate_vcov_invariant"
        )
      }
    }
    scalar <- x[, setdiff(names(x), c("V", "K")), drop = FALSE]
    expect_true(validate.sitemix_estimates(scalar))
    expect_identical(attr(scalar, "sm_design_version", exact = TRUE), 1L)
  }

  d <- data.frame(site_id = "S", year = 2024L, x = 0:1)
  a <- sm_estimate(d, "binomial", indicator = "x", vjt = TRUE)
  d0 <- sm_estimate_from_aggregates(subset_d1_input()[1L, ], "binomial", vjt = TRUE)
  for (one in list(a, d0)) {
    expect_true("V" %in% names(one) && !"K" %in% names(one))
    expect_s3_class(one[1L, , drop = TRUE], "sitemix_estimates")
    expect_identical(one[, "V", drop = TRUE], one$V)
  }
})

test_that("report export strips design metadata and reclassification cannot restore it", {
  for (vjt in c(FALSE, TRUE)) {
    for (size in list(NULL, 20L)) {
      x <- subset_d1_estimate(subset_d1_input(), vjt = vjt, fpc = size)
      plain <- as.data.frame(x)
      expect_identical(class(plain), "data.frame")
      expect_setequal(names(attributes(plain)), c("class", "names", "row.names"))
      expect_identical(names(plain), names(x))
      expect_true(all(vapply(names(x), function(nm) identical(plain[[nm]], x[[nm]]), logical(1))))
      class(plain) <- class(x)
      for (regime in c("d1a", "d1b")) {
        expect_subset_design_lost(sm_frechet_envelope(plain, population_regime = regime))
      }
    }
  }
})

test_that("row combinations cannot inherit eligibility from either input", {
  iid <- subset_d1_estimate(subset_d1_input())
  other <- subset_d1_estimate(subset_d1_input("T"))
  different <- subset_d1_estimate(subset_d1_input("T"), relation = "different_units")
  finite <- subset_d1_estimate(subset_d1_input("T"), fpc = 20L)
  bare <- as.data.frame(finite)[, 1:18]
  sources <- list(new_key = other, duplicate = iid, relation = different, bare = bare)
  joins <- list(base = rbind)
  if (requireNamespace("dplyr", quietly = TRUE)) joins$dplyr <- dplyr::bind_rows

  for (method in names(joins)) {
    combine <- joins[[method]]
    for (what in names(sources)) {
      for (flip in c(FALSE, TRUE)) {
        info <- paste(method, what, flip)
        rhs <- sources[[what]]
        out <- tryCatch(if (flip) combine(rhs, iid) else combine(iid, rhs), error = identity)
        if (inherits(out, "error")) {
          expect_design_condition(out, info = info)
        } else if (inherits(out, "sitemix_estimates")) {
          expect_subset_design_lost(sm_diagnose(out, verbose = FALSE), info = info)
          expect_subset_design_lost(sm_frechet_envelope(out, population_regime = "d1a"), info = info)
        } else {
          expect_s3_class(out, "data.frame")
          expect_identical(nrow(out), 4L)
          expect_null(attr(out, "sm_design", exact = TRUE))
          expect_null(attr(out, "sm_design_version", exact = TRUE))
        }
      }
    }
  }

  # Re-estimating the pooled original rows is valid. Filtering the result
  # must retire absent keys, even if they appeared in the original input.
  pooled <- subset_d1_estimate(subset_d1_input(c("S", "T")))
  expect_identical(nrow(sm_frechet_envelope(pooled, population_regime = "d1a")$raw_pairwise_intervals), 2L)
  first <- pooled[pooled$site_id == "S", ]
  expect_identical(nrow(sm_frechet_envelope(first, population_regime = "d1a")$raw_pairwise_intervals), 1L)
  expect_subset_design_lost({
    first$site_id <- "T"
    sm_diagnose(first, verbose = FALSE)
  })
})

test_that("group filtering preserves valid FPC and dplyr cannot insert or replace it", {
  for (vjt in c(FALSE, TRUE)) {
    data <- subset_d1_input(c("S", "T"))
    x <- subset_d1_estimate(data, vjt = vjt, fpc = rep(c(10L, 20L), each = 2L))
    census <- subset(x, site_id == "S")
    expect_equal(census$population_size, c(10, 10))
    expect_identical(census$se_raw, c(0, 0))
    expect_true(validate.sitemix_estimates(census))
    if (requireNamespace("dplyr", quietly = TRUE)) {
      ordered <- dplyr::arrange(x, dplyr::desc(site_id), dplyr::desc(indicator))
      one <- dplyr::filter(ordered, site_id == "T")
      annotated <- dplyr::mutate(one, audit_note = "intact")
      expect_true(validate.sitemix_estimates(annotated))
      expect_equal(annotated$population_size, c(20, 20))
      expect_identical(annotated$indicator, c("y", "x"))
      expect_subset_design_lost(sm_diagnose(dplyr::mutate(x, population_size = NULL), verbose = FALSE), "FPC")
      expect_subset_design_lost(sm_diagnose(dplyr::mutate(x, sampling_fraction = 1), verbose = FALSE), "FPC")
      iid <- subset_d1_estimate(data, vjt = vjt)
      expect_subset_design_lost(sm_diagnose(dplyr::mutate(iid, population_size = 20L), verbose = FALSE), "FPC")
    }
  }
})

test_that("reconstruction validates a changed covariance copy before aligning rows", {
  x <- subset_d1_estimate(subset_d1_input(), vjt = TRUE)
  altered <- x
  attr(altered, "sm_design")$boundary_method <- "none"
  expect_subset_design_lost(sm_diagnose(altered, verbose = FALSE))
  if (requireNamespace("dplyr", quietly = TRUE)) {
    bad <- x$V
    bad[[2L]]$matrix[1L, 1L] <- 10
    expect_error(dplyr::mutate(x, V = bad), class = "sitemix_error_estimate_vcov_invariant")
    expect_error(dplyr::mutate(x, K = 7L), class = "sitemix_error_estimate_vcov_invariant")
    rearranged <- dplyr::arrange(x, dplyr::desc(indicator))
    expect_identical(rearranged$V[[1L]]$indicator_order, rearranged$indicator)
  }
})

test_that("invalid covariance subsets provide actionable details", {
  x <- subset_fixture_d1()
  bad <- list(
    tryCatch(x[1L, ], error = identity),
    tryCatch(x[, setdiff(names(x), "K")], error = identity),
    tryCatch(x[c(1L, 1L), ], error = identity)
  )
  if (requireNamespace("dplyr", quietly = TRUE)) {
    values <- x$V
    values[[2L]]$matrix[1L, 1L] <- 10
    bad <- c(bad, list(
      tryCatch(dplyr::mutate(x, V = values), error = identity),
      tryCatch(dplyr::mutate(x, K = 100L), error = identity)
    ))
  }
  for (condition in bad) {
    expect_s3_class(condition, "sitemix_error")
    expect_gt(length(condition$actual), 0L)
    expect_true(is.character(condition$fix) && nzchar(condition$fix))
  }
})

test_that("diagnosing invalid covariance copies retains the cause and recovery advice", {
  x <- subset_fixture_d1()
  first <- other <- zero <- bad_list <- x
  first$V[[1L]]$matrix[1L, 1L] <- 44
  other$V[[2L]]$matrix[1L, 1L] <- 44
  zero$K <- 0L
  bad_list$V <- seq_len(nrow(x))
  errors <- lapply(list(first, other, zero, bad_list), function(z) {
    tryCatch(sm_diagnose(z, verbose = FALSE), error = identity)
  })
  if (requireNamespace("dplyr", quietly = TRUE)) {
    values <- lapply(x$V, function(v) {
      v$matrix[1L, 1L] <- 44
      v
    })
    errors <- c(errors, list(
      tryCatch(dplyr::mutate(x, V = values), error = identity),
      tryCatch(dplyr::mutate(x, V = list(1)), error = identity)
    ))
  }
  for (err in errors) {
    expect_s3_class(err, "sitemix_error_estimate_vcov_invariant")
    expect_gt(length(err$actual), 0L)
    expect_true(is.character(err$fix) && nzchar(err$fix))
  }
  expect_equal(errors[[1L]]$actual, 44)
  expect_identical(errors[[3L]]$actual, 0L)
})

test_that("renaming core columns returns reports without estimate attributes", {
  x <- subset_d1_estimate(subset_d1_input(), vjt = TRUE, fpc = 20)
  expect_true(is.function(utils::getS3method("names<-", "sitemix_estimates")))
  named <- x
  names(named)[1L] <- "school"
  reports <- list(named)
  if (requireNamespace("dplyr", quietly = TRUE)) {
    reports$select <- dplyr::select(x, school = site_id, dplyr::everything())
    reports$rename <- dplyr::rename(x, school = site_id)
    reports$upper <- dplyr::rename_with(x, toupper)
  }
  for (report in reports) {
    expect_s3_class(report, "tbl_df")
    expect_false(inherits(report, "sitemix_estimates"))
    expect_setequal(names(attributes(report)), c("names", "row.names", "class"))
    expect_identical(report[1L][[1L]], x$site_id)
    expect_identical(report[[5L]], x$theta_hat)
  }
  expect_identical(named$school, x$site_id)
  expect_identical(names(x)[1L], "site_id")

  audit <- x
  audit$note <- "report"
  names(audit)[ncol(audit)] <- "label"
  expect_true(validate.sitemix_estimates(audit))
  expect_identical(attr(audit, "sm_design"), attr(x, "sm_design"))
})

test_that("renaming cannot disguise a damaged design or a retained covariance", {
  x <- subset_d1_estimate(subset_d1_input(), vjt = TRUE, fpc = 20)
  labels <- names(x)
  hidden <- labels
  hidden[labels == "population_size"] <- "population"
  expect_subset_design_lost(stats::setNames(x, hidden), "FPC")
  broken <- x
  broken$population_size <- NULL
  expect_subset_design_lost(stats::setNames(broken, toupper(names(broken))), "FPC")

  aliases <- labels
  aliases[match(c("V", "K"), labels)] <- c("matrix_alias", "dimension_alias")
  expect_error(stats::setNames(x, aliases), class = "sitemix_error_estimate_vcov_invariant")
  if (requireNamespace("dplyr", quietly = TRUE)) {
    expect_subset_design_lost(dplyr::rename(x, pop = population_size), "FPC")
    expect_error(
      dplyr::select(x, -V, alias = V),
      class = "sitemix_error_estimate_vcov_invariant"
    )
  }
})

test_that("smoothing candidates cannot be relabelled or replaced after a fit", {
  x <- subset_fixture_smoothed()
  x$note <- rep(999, nrow(x))
  for (field in c("se_smoothed", "var_method_smoothed")) {
    labels <- names(x)
    labels[labels == field] <- "alias"
    for (rename in list("names<-", `names<-`)) {
      direct <- tryCatch(do.call(rename, list(x, labels)), error = identity)
      expect_s3_class(direct, "sitemix_error_estimate_var_method")
      expect_null(conditionCall(direct))
      expect_null(direct$parent)
    }
    err <- tryCatch(stats::setNames(x, labels), error = identity)
    expect_s3_class(err, "sitemix_error_estimate_var_method")
    expect_match(err$fix, "as.data.frame", fixed = TRUE)
  }
  if (requireNamespace("dplyr", quietly = TRUE)) {
    expect_error(
      dplyr::rename(x, note = se_smoothed, se_smoothed = note),
      class = "sitemix_error_estimate_var_method"
    )
  }
  y <- x[5:2, 1:18]
  y$se_smoothed <- x$se_smoothed[5:2]
  expect_true(validate.sitemix_estimates(y))
  y$se_smoothed[1L] <- 999
  expect_error(sm_diagnose(y, verbose = FALSE), class = "sitemix_error_estimate_var_method")
  z <- x
  z$var_method_smoothed <- x$var_method
  expect_error(sm_diagnose(z, verbose = FALSE), class = "sitemix_error_estimate_var_method")
  expect_true(validate.sitemix_estimates(x))
})

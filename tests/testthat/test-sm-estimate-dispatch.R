public_binomial_data <- function() {
  data.frame(
    site_id = c("S1", "S1", "S2", "S2"),
    year = c(2024L, 2024L, 2024L, 2024L),
    absent = c(1L, 0L, 0L, 0L),
    stringsAsFactors = FALSE
  )
}

test_that("sm_estimate exports the locked v1.0 public signature", {
  exports <- getNamespaceExports("sitemix")
  expect_true("sm_estimate" %in% exports)
  expect_true("sm_estimate_from_counts" %in% exports)
  expect_true("sm_estimate_from_aggregates" %in% exports)

  v1_prefix <- c(
    "data", "family", "indicator", "indicators", "id_cols",
    "vst", "boundary_method", "bias_correction", "vjt", "min_n",
    "accountability_n", "fpc", "anscombe", "from_counts", "na_action",
    "description"
  )
  aggregate_suffix <- c(
    "from_aggregates", "aggregate_case", "framing", "sampling_relation", "suppression",
    "suppression_col", "suppression_flag_value", "suppression_when",
    "suppressed_theta_hat", "suppression_sensitivity_acknowledge",
    "suppressed_n_strategy", "suppressed_n_bound",
    "numerator_col", "denominator_col", "indicator_col", "subgroup_col"
  )
  expect_equal(names(formals(sitemix::sm_estimate)), c(v1_prefix, aggregate_suffix))
  expect_equal(names(formals(sitemix::sm_estimate))[seq_along(v1_prefix)], v1_prefix)
  expect_equal(eval(formals(sitemix::sm_estimate)$vst), c("arcsine", "logit", "none"))
  expect_equal(eval(formals(sitemix::sm_estimate)$boundary_method), c("wilson_floor", "agresti_coull", "none"))
  expect_equal(eval(formals(sitemix::sm_estimate)$na_action), c("drop_rows", "error"))
  expect_equal(eval(formals(sitemix::sm_estimate)$accountability_n), 30L)
  expect_false(eval(formals(sitemix::sm_estimate)$from_aggregates))
  expect_equal(eval(formals(sitemix::sm_estimate)$aggregate_case), c("auto", "D0", "D1"))
  expect_equal(
    eval(formals(sitemix::sm_estimate)$sampling_relation),
    c("unknown", "same_units", "different_units")
  )

  wrapper_expected <- c("data", "family", "indicator", "indicators", "id_cols",
                        "accountability_n", "...")
  expect_equal(names(formals(sitemix::sm_estimate_from_counts)), wrapper_expected)
  expect_null(eval(formals(sitemix::sm_estimate_from_counts)$indicator))
  expect_null(eval(formals(sitemix::sm_estimate_from_counts)$indicators))
  expect_equal(eval(formals(sitemix::sm_estimate_from_counts)$id_cols), c("site_id", "year"))

  aggregate_wrapper_expected <- c(
    "data", "family", "indicator", "indicators", "id_cols",
    "numerator_col", "denominator_col", "indicator_col", "subgroup_col",
    "aggregate_case", "framing", "sampling_relation", "accountability_n", "suppression",
    "suppression_col", "suppression_flag_value", "suppression_when",
    "suppressed_theta_hat", "suppression_sensitivity_acknowledge",
    "suppressed_n_strategy", "suppressed_n_bound", "..."
  )
  expect_equal(names(formals(sitemix::sm_estimate_from_aggregates)), aggregate_wrapper_expected)
  expect_null(eval(formals(sitemix::sm_estimate_from_aggregates)$indicator))
  expect_equal(eval(formals(sitemix::sm_estimate_from_aggregates)$aggregate_case), c("auto", "D0", "D1"))
  expect_equal(
    eval(formals(sitemix::sm_estimate_from_aggregates)$sampling_relation),
    c("unknown", "same_units", "different_units")
  )
})

test_that("sm_estimate dispatches binomial calls to the Scenario A engine", {
  out <- sitemix::sm_estimate(
    public_binomial_data(),
    family = "binomial",
    indicator = "absent",
    description = "public dispatch"
  )

  expect_s3_class(out, "sitemix_estimates")
  expect_equal(attr(out, "family"), "binomial")
  expect_equal(attr(out, "description"), "public dispatch")
  expect_equal(out$theta_raw, c(0.5, 0))
  expect_equal(out$input_mode, rep("student_level", 2))
  expect_false("V" %in% names(out))
})

test_that("sm_estimate_from_counts is equivalent to direct from_counts dispatch", {
  counts <- data.frame(
    site_id = c("S1", "S2"),
    year = c(2024L, 2024L),
    n_jt = c(2L, 2L),
    c_jt_absent = c(1L, 0L)
  )

  direct <- sitemix::sm_estimate(
    counts,
    family = "binomial",
    indicator = "absent",
    from_counts = TRUE,
    vjt = TRUE
  )
  wrapper <- sitemix::sm_estimate_from_counts(
    counts,
    family = "binomial",
    indicator = "absent",
    vjt = TRUE
  )

  expect_equal(as.data.frame(direct), as.data.frame(wrapper), ignore_attr = TRUE)
  expect_equal(wrapper$input_mode, rep("counts_full_suff", 2))
  expect_true("V" %in% names(wrapper))
  expect_error(
    sitemix::sm_estimate_from_counts(
      counts,
      family = "binomial",
      indicator = "absent",
      from_counts = FALSE
    ),
    class = "sitemix_error_invalid_from_counts"
  )
  expect_error(
    sitemix::sm_estimate_from_counts(
      counts,
      family = "binomial",
      indicator = "absent",
      from_aggregates = TRUE
    ),
    class = "sitemix_error_input_path_conflict"
  )
})

test_that("sm_estimate_from_aggregates is equivalent to direct aggregate dispatch", {
  aggregate <- data.frame(
    site_id = c("S1", "S2"),
    year = c(2024L, 2024L),
    indicator = c("absent", "absent"),
    c_jt = c(1L, 0L),
    n_jt = c(2L, 2L),
    stringsAsFactors = FALSE
  )

  direct <- sitemix::sm_estimate(
    aggregate,
    family = "binomial",
    indicator = "absent",
    from_aggregates = TRUE,
    vjt = TRUE
  )
  wrapper <- sitemix::sm_estimate_from_aggregates(
    aggregate,
    family = "binomial",
    indicator = "absent",
    vjt = TRUE
  )

  expect_equal(as.data.frame(direct), as.data.frame(wrapper), ignore_attr = TRUE)
  expect_equal(wrapper$input_mode, rep("aggregate", 2))
  expect_equal(attr(wrapper, "aggregate_case"), "D0")
  expect_true("V" %in% names(wrapper))
  expect_error(
    sitemix::sm_estimate_from_aggregates(
      aggregate,
      family = "binomial",
      indicator = "absent",
      from_aggregates = FALSE
    ),
    class = "sitemix_error_invalid_from_aggregates"
  )
  expect_error(
    sitemix::sm_estimate_from_aggregates(
      aggregate,
      family = "binomial",
      indicator = "absent",
      from_counts = TRUE
    ),
    class = "sitemix_error_input_path_conflict"
  )
  expect_error(
    sitemix::sm_estimate(
      aggregate,
      family = "binomial",
      indicator = "absent",
      from_counts = TRUE,
      from_aggregates = TRUE
    ),
    class = "sitemix_error_input_path_conflict"
  )
})

test_that("public dispatch preserves exact argument classes", {
  expect_error(
    sitemix::sm_estimate(public_binomial_data(), family = "D0", indicator = "absent"),
    class = "sitemix_error_invalid_family"
  )
  expect_error(
    sitemix::sm_estimate(public_binomial_data(), family = "binomial", indicator = "absent", vst = "identity"),
    class = "sitemix_error_invalid_vst"
  )
  expect_error(
    sitemix::sm_estimate(public_binomial_data(), family = "binomial", indicator = "absent", na_action = "omit"),
    class = "sitemix_error_invalid_na_action"
  )
  expect_error(
    sitemix::sm_estimate(public_binomial_data(), family = "binomial", indicator = "absent", vjt = c(TRUE, FALSE)),
    class = "sitemix_error_invalid_vjt"
  )
})

test_that("empty valid inputs fail after column checks, before estimation or reporting", {
  d <- data.frame(site_id = "S", year = 2024L, x = 1L, y = 0L, group = "a")[0, ]
  ct <- data.frame(site_id = "S", year = 2024L, n_jt = 4L, c_jt_x = 1L, c_jt_y = 3L)[0, ]
  joint <- ct
  joint$c_jt_x_y <- integer()
  long <- data.frame(site_id = "S", year = 2024L, indicator = "x", n_jt = 4L, c_jt = 1L)[0, ]
  checks <- list(
    function() sm_estimate(d, "binomial", "x"),
    function() sm_estimate(d, "multivariate", indicators = c("x", "y")),
    function() sm_estimate(d, "multinomial", "group"),
    function() sm_estimate_from_counts(ct, "binomial", "x"),
    function() sm_estimate_from_counts(joint, "multivariate", indicators = c("x", "y")),
    function() sm_estimate_from_counts(ct, "multinomial"),
    function() sm_estimate_from_aggregates(long, "binomial", "x"),
    function() sm_estimate_from_aggregates(ct, "multivariate"),
    function() sm_suppression_report(long),
    function() sm_suppression_report(long[-3L]),
    function() sm_suppression_report(ct),
    function() {
      sm_pivot_subgroups_to_sites(long, subgroup_col = "indicator", numerator_col = "c_jt", denominator_col = "n_jt")
    },
    function() {
      sm_pivot_subgroups_to_indicators(
        long, subgroup_col = "indicator", numerator_col = "c_jt", denominator_col = "n_jt"
      )
    }
  )
  for (check in checks) {
    err <- tryCatch(check(), error = identity)
    expect_identical(class(err)[1L], "sitemix_error_input_empty")
    expect_s3_class(err, "sitemix_error_input")
    expect_match(conditionMessage(err), "zero rows", fixed = TRUE)
    expect_identical(err$actual, 0L)
    expect_true(nzchar(err$fix))
  }
  expect_error(sm_estimate(d, "binomial", "z"), class = "sitemix_error_input_columns")
  expect_error(sm_estimate_from_counts(ct, "binomial", "z"), class = "sitemix_error_input_columns")
  expect_error(sm_suppression_report(ct[-3L]), class = "sitemix_error_invalid_aggregate_schema")
})

test_that("errors for unknown wrapper arguments omit data and never evaluate their values", {
  marker <- "TEST_ONLY_SYNTHETIC_ROW_91A0"
  ct <- data.frame(site_id = marker, year = 2024L, n_jt = 10L, c_jt_x = 3L)
  ag <- data.frame(site_id = marker, year = 2024L, n_jt = 10L, c_jt = 3L)
  for (spec in list(
    list(fn = sm_estimate_from_counts, data = ct),
    list(fn = sm_estimate_from_aggregates, data = ag)
  )) {
    for (arg in c("mni_n", "wrapper", "controlled", "vstt")) {
      args <- list(data = spec$data, family = "binomial", indicator = "x")
      args[[arg]] <- marker
      err <- tryCatch(do.call(spec$fn, args), error = identity)
      expect_identical(class(err)[1L], "sitemix_error_argument")
      expect_s3_class(err, "sitemix_error")
      expect_identical(err$actual, arg)
      expect_true(nzchar(err$fix))
      expect_match(conditionMessage(err), arg, fixed = TRUE)
      expect_false(grepl(marker, conditionMessage(err), fixed = TRUE))
      expect_null(conditionCall(err))
      expect_null(err$parent)
    }
    fail_if_forced <- function() stop(marker)
    expect_error(spec$fn(spec$data, "binomial", "x", mni_n = fail_if_forced()), class = "sitemix_error_argument")
    args <- list(spec$data, "binomial", "x", min_n = 3L)
    args <- c(args, list(min_n = 4L))
    expect_error(do.call(spec$fn, args), class = "sitemix_error_argument")
    expect_equal(spec$fn(spec$data, "binomial", "x", min_n = 3L, vst = "none")$theta_hat, 0.3)
  }
  positional <- sm_estimate_from_counts(ct, "binomial", "x", NULL, c("site_id", "year"), 30L, "none")
  expect_equal(positional$theta_hat, 0.3)
})

test_that("direct conditions do not copy the public call or data into diagnostics", {
  marker <- "SYNTHETIC_8441_PUBLIC_ROW"
  d <- data.frame(site_id = marker, year = 2024L, indicator = "x", c_jt = 3L, n_jt = 10L)
  x <- sm_estimate_from_aggregates(d, "binomial")
  sensitivity <- sm_estimate_from_aggregates(
    transform(d, c_jt = NA_integer_), "binomial", suppression = "upper_bound",
    suppression_sensitivity_acknowledge = TRUE
  )
  pair <- withCallingHandlers(
    sm_estimate_from_aggregates(
      transform(d[c(1L, 1L), ], indicator = c("x", "y"), c_jt = c(2L, 6L)),
      "multivariate", sampling_relation = "same_units"
    ),
    sitemix_warning_working_independence_default = function(w) invokeRestart("muffleWarning")
  )
  check <- function(expr, expected) {
    cnd <- tryCatch(expr, error = identity, warning = identity)
    expect_identical(class(cnd)[1L], expected)
    expect_null(conditionCall(cnd))
    expect_null(cnd$parent)
    expect_false(grepl(marker, conditionMessage(cnd), fixed = TRUE))
    expect_true(nzchar(cnd$fix))
  }
  check(
    do.call(sm_estimate, list(d, "binomial", from_counts = TRUE, from_aggregates = TRUE)),
    "sitemix_error_input_path_conflict"
  )
  check(
    do.call(sm_estimate, list(d, "multinomial", from_aggregates = TRUE)),
    "sitemix_error_ambiguous_dispatch"
  )
  check(
    do.call(sm_pivot_subgroups_to_sites, list(
      d, subgroup_col = "indicator", numerator_col = "c_jt",
      denominator_col = "n_jt", level_override = "site"
    )),
    "sitemix_error_invalid_level_override"
  )
  check(
    do.call(sm_smooth_variance, list(sensitivity)),
    "sitemix_error_suppression_sensitivity_excluded"
  )
  check(do.call(sm_smooth_variance, list(x)), "sitemix_warning_smoother_skipped")
  check(
    do.call(sm_frechet_envelope, list(pair, population_regime = "d1a", shrink_alpha = 0.3)),
    "sitemix_error_invalid_shrink_alpha"
  )
  check(
    do.call(sm_frechet_envelope, list(pair, population_regime = "d1a", psd_method = "shrink", foo = 1)),
    "sitemix_error_invalid_psd_method"
  )
})

test_that("wrappers reserve both input switches even after positional matching", {
  counts <- data.frame(site_id = "S", year = 2024L, n_jt = 10L, c_jt_x = 3L)
  published <- data.frame(site_id = "S", year = 2024L, n_jt = 10L, c_jt = 3L)
  check <- function(fn, args, prefix, reserved) {
    # Replay the names vector returned for positional arguments by R 4.1.0-4.1.2.
    controlled <- setdiff(c("from_counts", "from_aggregates"), reserved)
    legacy <- function(x) .sm_check_estimate_dots(fn, controlled, x, length(x))
    expect_null(legacy(NA_character_))
    expect_null(legacy(c(NA_character_, "min_n")))
    expect_error(legacy(c(NA_character_, "vstt")), class = "sitemix_error_argument")
    expect_error(legacy(c(NA_character_, reserved)), class = "sitemix_error_input_path_conflict")
    control <- setNames(list(call("stop", "unexpected evaluation", call. = FALSE)), reserved)
    for (tail in list(control, unname(control), list(FALSE), list(TRUE))) {
      err <- tryCatch(do.call(fn, c(args, prefix, tail)), error = identity)
      expect_identical(class(err)[1L], "sitemix_error_input_path_conflict")
      expect_identical(err$actual, reserved)
      expect_null(conditionCall(err))
      expect_null(err$parent)
    }
    expect_equal(do.call(fn, c(args, prefix))$theta_hat, 0.3)
    expect_equal(do.call(fn, c(args, unname(prefix)))$theta_hat, 0.3)
    expect_error(
      do.call(fn, c(args, unname(prefix), unname(control))),
      class = "sitemix_error_input_path_conflict"
    )
  }
  id <- c("site_id", "year")
  prefix <- list(
    vst = "none", boundary_method = "wilson_floor", bias_correction = NULL,
    vjt = FALSE, min_n = 3L, fpc = NULL, anscombe = FALSE
  )
  check(
    sm_estimate_from_counts, list(counts, "binomial", "x", NULL, id, 30L),
    c(prefix, list(na_action = "drop_rows", description = NULL)), "from_aggregates"
  )
  check(
    sm_estimate_from_aggregates,
    list(
      published, "binomial", "x", NULL, id, NULL, NULL, NULL, NULL, "auto",
      NA_character_, "unknown", 30L, "drop", NULL, NULL, NULL, 0.5, FALSE, "observed_n", NULL
    ),
    prefix, "from_counts"
  )
})

test_that("a choice with a name, I() or dimensions is the same choice", {
  students <- subset(prek_sim, year == 2024)
  forms <- function(value) list(c(choice = value), I(value), matrix(value))
  same <- function(actual, expected) {
    expect_identical(as.data.frame(actual), as.data.frame(expected))
  }
  fit <- function(...) sm_estimate(students, family = "binomial", indicator = "frpm", ...)
  logit <- fit(vst = "logit")
  expect_identical(unique(logit$estimate_scale), "logit")
  for (value in forms("logit")) same(fit(vst = value), logit)

  smooth <- function(...) suppressWarnings(sm_smooth_variance(logit, min_rows = 20, ...))
  raw <- smooth(scale = "se_raw")
  middle <- smooth(scope = "tier2")
  expect_false(identical(attr(middle, "smoothing")$eligible_rows, attr(smooth(), "smoothing")$eligible_rows))
  for (value in forms("se_raw")) same(smooth(scale = value), raw)
  for (value in forms("tier2")) {
    same(smooth(scope = value), middle)
    expect_identical(attr(smooth(scope = value), "smoothing"), attr(middle, "smoothing"))
  }

  counts <- data.frame(
    site_id = "A", year = 2024L, indicator = c("x", "y", "z"), c_jt = c(5, 6, 7), n_jt = 12
  )
  published <- suppressWarnings(sm_estimate_from_aggregates(
    counts, family = "multivariate", sampling_relation = "same_units", vjt = TRUE
  ))
  projection <- function(method) {
    sm_frechet_envelope(published, population_regime = "d1a", psd_method = method)$projection_diagnostics
  }
  for (value in forms("higham")) expect_identical(projection(value), projection("higham"))
})

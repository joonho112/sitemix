quiet_step313_d1 <- function(expr) {
  withCallingHandlers(
    expr,
    sitemix_warning_working_independence_default = function(w) invokeRestart("muffleWarning")
  )
}

step313_d1 <- function(
  K = 2L,
  sampling_relation = "same_units",
  vjt = TRUE,
  ...
) {
  indicators <- letters[seq_len(K)]
  data <- data.frame(
    site_id = rep("S1", K),
    year = rep(2025L, K),
    indicator = indicators,
    c_jt = c(20L, 70L, 40L)[seq_len(K)],
    n_jt = rep(100L, K),
    stringsAsFactors = FALSE
  )
  quiet_step313_d1(
    sitemix::sm_estimate_from_aggregates(
      data,
      family = "multivariate",
      sampling_relation = sampling_relation,
      vjt = vjt,
      vst = "none",
      boundary_method = "none",
      min_n = 1L,
      ...
    )
  )
}

test_that("formal K2 raw pairwise intervals match the independent /n oracle", {
  estimates <- step313_d1(K = 2L)
  envelope <- sitemix::sm_frechet_envelope(
    estimates,
    population_regime = "d1a",
    return_correlations = TRUE
  )
  interval <- envelope$raw_pairwise_intervals

  expect_equal(nrow(interval), 1L)
  expect_equal(interval$p_1, 0.2)
  expect_equal(interval$p_2, 0.7)
  expect_equal(interval$n_common, 100)
  expect_equal(interval$joint_probability_lower, 0)
  expect_equal(interval$joint_probability_upper, 0.2)
  expect_equal(interval$pairwise_covariance_lower, (0 - 0.2 * 0.7) / 100)
  expect_equal(interval$pairwise_covariance_upper, (0.2 - 0.2 * 0.7) / 100)
  expect_equal(interval$interval_scale, "raw_probability")
  expect_equal(interval$covariance_construction, "formal_iid_pairwise_covariance_over_n")
  expect_equal(interval$interval_scope, "formal_raw_pairwise_interval")

  expect_identical(
    envelope$unprojected_negative_dependence_corner,
    envelope$projected_negative_dependence_stress
  )
  expect_identical(
    envelope$unprojected_positive_dependence_corner,
    envelope$projected_positive_dependence_stress
  )
  expect_equal(unique(envelope$projection_diagnostics$projected_order_reversals), 0L)
  expect_equal(sum(envelope$projection_diagnostics$raw_interval_violations), 0L)
  expect_true(sitemix:::.sm_validate_frechet_envelope_object(envelope))
})

test_that("canonical fields and deprecated aliases have exact identity", {
  envelope <- sitemix::sm_frechet_envelope(
    step313_d1(K = 3L),
    population_regime = "d1a",
    return_correlations = TRUE
  )

  expect_identical(envelope$V_lower_raw, envelope$unprojected_negative_dependence_corner)
  expect_identical(envelope$V_upper_raw, envelope$unprojected_positive_dependence_corner)
  expect_identical(envelope$V_lower_psd, envelope$projected_negative_dependence_stress)
  expect_identical(envelope$V_upper_psd, envelope$projected_positive_dependence_stress)
  expect_identical(envelope$R_lower, envelope$pairwise_correlation_lower)
  expect_identical(envelope$R_upper, envelope$pairwise_correlation_upper)
  expect_equal(nrow(envelope$psd_diagnostics), 1L)
  expect_equal(nrow(envelope$projection_diagnostics), 2L)
  expect_true(all(c("L_iters", "U_iters") %in% names(envelope$psd_diagnostics)))
  expect_false(any(grepl("V_lower|V_upper|lower bound|upper bound", format(envelope))))

  alias_tamper <- envelope
  alias_tamper$V_lower_psd[[1L]][1L, 2L] <- 0
  expect_error(
    sitemix:::.sm_validate_frechet_envelope_object(alias_tamper),
    class = "sitemix_error_frechet_envelope_missing"
  )
})

test_that("formal D1a provenance fails closed outside the approved IID plugin oracle", {
  unknown <- step313_d1(K = 2L, sampling_relation = "unknown", vjt = FALSE)
  expect_error(
    sitemix::sm_frechet_envelope(unknown, population_regime = "d1a"),
    class = "sitemix_error_invalid_population_regime"
  )

  fpc <- step313_d1(K = 2L, fpc = 200)
  expect_error(
    sitemix::sm_frechet_envelope(fpc, population_regime = "d1a"),
    class = "sitemix_error_invalid_population_regime"
  )

  corrected <- step313_d1(K = 2L, bias_correction = "binomial_bc")
  expect_error(
    sitemix::sm_frechet_envelope(corrected, population_regime = "d1a"),
    class = "sitemix_error_invalid_population_regime"
  )
})

test_that("D1b unknown provenance remains explicit heuristic stress semantics", {
  estimates <- step313_d1(K = 2L, sampling_relation = "unknown", vjt = FALSE)
  expect_warning(
    envelope <- sitemix::sm_frechet_envelope(
      estimates,
      population_regime = "d1b",
      subgroup_conditional_action = "warn"
    ),
    class = "sitemix_warning_frechet_d1b_heuristic"
  )
  interval <- envelope$raw_pairwise_intervals

  expect_equal(envelope$frechet_scope, "heuristic_stress_test")
  expect_true(is.na(interval$n_common))
  expect_equal(interval$covariance_construction, "heuristic_se_scaled_pairwise_correlation")
  expect_equal(interval$interval_scope, "heuristic_pairwise_stress_range")
  expect_true(sitemix:::.sm_validate_frechet_envelope_object(envelope))

  boundary_data <- data.frame(
    site_id = c("S1", "S1"),
    year = c(2025L, 2025L),
    indicator = c("a", "b"),
    c_jt = c(0L, 50L),
    n_jt = c(100L, 100L)
  )
  boundary_estimates <- quiet_step313_d1(
    sitemix::sm_estimate_from_aggregates(
      boundary_data,
      family = "multivariate",
      sampling_relation = "unknown",
      vjt = FALSE,
      min_n = 1L
    )
  )
  boundary <- sitemix::sm_frechet_envelope(
    boundary_estimates,
    population_regime = "d1b",
    subgroup_conditional_action = "allow"
  )
  expect_true(is.na(boundary$raw_pairwise_intervals$pairwise_correlation_lower))
  expect_true(is.na(boundary$raw_pairwise_intervals$pairwise_correlation_upper))
  expect_equal(boundary$raw_pairwise_intervals$pairwise_covariance_lower, 0)
  expect_equal(boundary$raw_pairwise_intervals$pairwise_covariance_upper, 0)
  expect_true(sitemix:::.sm_validate_frechet_envelope_object(boundary))
})

test_that("smoothing preserves D1a intervals and only raw SE changes affect D1b", {
  margins <- data.frame(
    site_id = rep(paste0("S", 1:8), each = 2L), year = 2024L,
    indicator = rep(c("a", "b"), 8L),
    n_jt = rep(c(12L, 15L, 20L, 25L, 30L, 40L, 50L, 80L), each = 2L),
    c_jt = c(3L, 4L, 5L, 6L, 6L, 8L, 8L, 10L, 9L, 12L, 12L, 16L, 15L, 20L, 24L, 32L)
  )
  p <- margins$c_jt / margins$n_jt
  original <- p * (1 - p) / margins$n_jt
  # Intercept-only log variance with the default residual bias correction.
  fitted_var <- exp(mean(log(original)) + stats::var(log(original)) / 2)
  for (regime in c("d1a", "d1b")) {
    x <- quiet_step313_d1(
      sm_estimate_from_aggregates(
        margins, "multivariate", vst = "none", vjt = FALSE,
        sampling_relation = if (regime == "d1a") "same_units" else "different_units"
      )
    )
    for (field in c("se", "se_raw")) {
      fit <- withCallingHandlers(
        sm_smooth_variance(x, scale = field, formula = log_var ~ 1, overwrite = TRUE, min_rows = 5L),
        sitemix_warning_raw_scale_smoothing = function(w) invokeRestart("muffleWarning")
      )
      expect_equal(fit$se^2, rep(fitted_var, nrow(margins)))
      expect_identical(fit$se_pre_smoothing, x$se)
      expect_identical(fit$se_raw, if (field == "se") x$se_raw else fit$se)
      result <- sm_frechet_envelope(fit, population_regime = regime, subgroup_conditional_action = "allow")
      stress <- regime == "d1b" && field == "se_raw"
      expected <- if (stress) rep(fitted_var, 2L) else original[1:2]
      expect_equal(unname(diag(result$V_independence[[1L]])), expected)
      # At S1, p = 1/4 and q = 1/3, giving correlations -1/sqrt(6) and 2/sqrt(6).
      pair <- result$raw_pairwise_intervals
      endpoints <- c(pair$pairwise_covariance_lower[1L], pair$pairwise_covariance_upper[1L])
      expect_equal(endpoints, c(-1, 2) * sqrt(prod(expected) / 6))
    }
  }
})

test_that("K3 projection diagnostics expose sign changes without calling scenarios bounds", {
  result <- suppressWarnings(
    sitemix:::.sm_frechet_from_vectors(
      p = c(0.49089526406023648, 0.47698444876819845, 0.54220616049133241),
      s = c(0.012305699816638264, 0.070966493547329659, 0.138531664038827329),
      indicators = c("a", "b", "c"),
      psd_method = "higham",
      psd_tol = 1e-8,
      psd_max_iter = 1000L,
      return_correlations = FALSE,
      nearpd_args = list()
    )
  )

  expect_lt(result$unprojected_negative_dependence_corner["a", "b"], 0)
  expect_gt(result$projected_negative_dependence_stress["a", "b"], 0)
  expect_equal(
    result$projection_diagnostics$sign_changes[
      result$projection_diagnostics$scenario == "negative_dependence_stress"
    ],
    1L
  )
})

test_that("entrywise K3 diagnostics detect tiny real order and interval violations", {
  negative_raw <- diag(1, 3L)
  positive_raw <- diag(1, 3L)
  negative_projected <- negative_raw
  positive_projected <- positive_raw
  negative_raw[1L, 2L] <- negative_raw[2L, 1L] <- -1e-12
  positive_raw[1L, 2L] <- positive_raw[2L, 1L] <- 1e-12
  negative_projected[1L, 2L] <- negative_projected[2L, 1L] <- 2e-12
  positive_projected[1L, 2L] <- positive_projected[2L, 1L] <- 1e-12

  diagnostics <- sitemix:::.sm_frechet_projection_semantics(
    unprojected_negative = negative_raw,
    unprojected_positive = positive_raw,
    projected_negative = negative_projected,
    projected_positive = positive_projected
  )

  expect_equal(diagnostics$negative_sign_changes, 1L)
  expect_equal(diagnostics$projected_order_reversals, 1L)
  expect_equal(diagnostics$projected_negative_raw_interval_violations, 1L)
  expect_equal(diagnostics$projected_raw_interval_violations, 1L)
  expect_equal(diagnostics$projected_order_reversal_max, 1e-12)
  expect_equal(diagnostics$projected_negative_max_raw_interval_violation, 1e-12)
})

test_that("already-PSD K3 corners bypass both projection backends exactly", {
  zero_data <- data.frame(
    site_id = rep("S1", 3L),
    year = rep(2025L, 3L),
    indicator = c("a", "b", "c"),
    c_jt = c(0L, 2L, 0L),
    n_jt = rep(2L, 3L),
    stringsAsFactors = FALSE
  )
  zero_estimates <- quiet_step313_d1(
    sitemix::sm_estimate_from_aggregates(
      zero_data,
      family = "multivariate",
      sampling_relation = "same_units",
      vst = "none",
      boundary_method = "none",
      vjt = FALSE,
      min_n = 1L
    )
  )
  for (method in c("higham", "shrink")) {
    envelope <- sitemix::sm_frechet_envelope(
      zero_estimates,
      population_regime = "d1a",
      psd_method = method
    )
    zero <- matrix(0, 3L, 3L, dimnames = list(c("a", "b", "c"), c("a", "b", "c")))
    expect_identical(envelope$unprojected_negative_dependence_corner[[1L]], zero)
    expect_identical(envelope$projected_negative_dependence_stress[[1L]], zero)
    expect_identical(envelope$unprojected_positive_dependence_corner[[1L]], zero)
    expect_identical(envelope$projected_positive_dependence_stress[[1L]], zero)
    expect_true(all(envelope$projection_diagnostics$iterations == 0L))
    expect_true(all(envelope$projection_diagnostics$raw_was_psd))
    expect_false(any(envelope$projection_diagnostics$projection_attempted))
    expect_true(all(is.na(envelope$projection_diagnostics$converged)))
  }

  nonzero <- matrix(
    c(1, 0.1, 0.2, 0.1, 1, 0.15, 0.2, 0.15, 1),
    nrow = 3L,
    dimnames = list(c("a", "b", "c"), c("a", "b", "c"))
  )
  for (method in c("higham", "shrink")) {
    projected <- sitemix:::.sm_frechet_psd_project(
      nonzero,
      method = method,
      psd_tol = 1e-8,
      psd_max_iter = 100L,
      shrink_alpha = NULL,
      nearpd_args = list()
    )
    expect_identical(projected$mat, nonzero)
    expect_identical(projected$iters, 0L)
    expect_true(projected$was_psd)
  }
})

test_that("object validation rejects pairwise and projected-diagnostic tampering", {
  envelope <- sitemix::sm_frechet_envelope(
    step313_d1(K = 3L),
    population_regime = "d1a"
  )

  pair_tamper <- envelope
  pair_tamper$raw_pairwise_intervals$pairwise_covariance_lower[[1L]] <- 0
  expect_error(
    sitemix:::.sm_validate_frechet_envelope_object(pair_tamper),
    class = "sitemix_error_frechet_envelope_missing"
  )

  diagnostics_tamper <- envelope
  diagnostics_tamper$projection_diagnostics$projected_order_reversals[[1L]] <- 99L
  expect_error(
    sitemix:::.sm_validate_frechet_envelope_object(diagnostics_tamper),
    class = "sitemix_error_frechet_envelope_missing"
  )

  projected_tamper <- envelope
  changed <- projected_tamper$projected_negative_dependence_stress
  changed[[1L]][1L, 2L] <- changed[[1L]][2L, 1L] <- 0.09
  projected_tamper$projected_negative_dependence_stress <- changed
  projected_tamper$V_lower_psd <- changed
  expect_error(
    sitemix:::.sm_validate_frechet_envelope_object(projected_tamper),
    class = "sitemix_error_frechet_envelope_missing"
  )

  scope_tamper <- sitemix::sm_frechet_envelope(
    step313_d1(K = 2L, sampling_relation = "unknown", vjt = FALSE),
    population_regime = "d1b",
    subgroup_conditional_action = "allow"
  )
  scope_tamper$frechet_scope <- "formal"
  expect_error(
    sitemix:::.sm_validate_frechet_envelope_object(scope_tamper),
    class = "sitemix_error_frechet_envelope_missing"
  )

  ghost_tamper <- envelope
  ghost <- ghost_tamper$raw_pairwise_intervals[1L, , drop = FALSE]
  ghost$site_id <- "GHOST"
  ghost$site_key <- "GHOST::2025"
  ghost_tamper$raw_pairwise_intervals <- vctrs::vec_rbind(
    ghost_tamper$raw_pairwise_intervals,
    ghost
  )
  expect_error(
    sitemix:::.sm_validate_frechet_envelope_object(ghost_tamper),
    class = "sitemix_error_frechet_envelope_missing"
  )

  heuristic_tamper <- sitemix::sm_frechet_envelope(
    step313_d1(K = 2L, sampling_relation = "unknown", vjt = FALSE),
    population_regime = "d1b",
    subgroup_conditional_action = "allow"
  )
  changed_value <- heuristic_tamper$raw_pairwise_intervals$pairwise_covariance_lower[[1L]] / 2
  heuristic_tamper$raw_pairwise_intervals$pairwise_covariance_lower[[1L]] <- changed_value
  changed <- heuristic_tamper$unprojected_negative_dependence_corner
  changed[[1L]][1L, 2L] <- changed[[1L]][2L, 1L] <- changed_value
  heuristic_tamper$unprojected_negative_dependence_corner <- changed
  heuristic_tamper$projected_negative_dependence_stress <- changed
  heuristic_tamper$V_lower_raw <- changed
  heuristic_tamper$V_lower_psd <- changed
  expect_error(
    sitemix:::.sm_validate_frechet_envelope_object(heuristic_tamper),
    class = "sitemix_error_frechet_envelope_missing"
  )

  pair_projected_tamper <- sitemix::sm_frechet_envelope(
    step313_d1(K = 2L),
    population_regime = "d1a"
  )
  changed <- pair_projected_tamper$projected_negative_dependence_stress
  changed[[1L]][1L, 2L] <- changed[[1L]][2L, 1L] <- changed[[1L]][1L, 2L] / 2
  pair_projected_tamper$projected_negative_dependence_stress <- changed
  pair_projected_tamper$V_lower_psd <- changed
  expect_error(
    sitemix:::.sm_validate_frechet_envelope_object(pair_projected_tamper),
    class = "sitemix_error_frechet_envelope_missing"
  )

  denominator_tamper <- envelope
  denominator_tamper$raw_pairwise_intervals$n_common[[2L]] <- 200
  expect_error(
    sitemix:::.sm_validate_frechet_envelope_object(denominator_tamper),
    class = "sitemix_error_frechet_envelope_missing"
  )

  marginal_tamper <- envelope
  marginal_tamper$raw_pairwise_intervals$p_1[[2L]] <-
    marginal_tamper$raw_pairwise_intervals$p_1[[2L]] + 0.01
  expect_error(
    sitemix:::.sm_validate_frechet_envelope_object(marginal_tamper),
    class = "sitemix_error_frechet_envelope_missing"
  )

  diagonal_tamper <- envelope
  canonical_matrix_fields <- c(
    "V_independence",
    "unprojected_negative_dependence_corner",
    "unprojected_positive_dependence_corner",
    "projected_negative_dependence_stress",
    "projected_positive_dependence_stress"
  )
  for (field in canonical_matrix_fields) {
    changed <- diagonal_tamper[[field]]
    changed[[1L]][1L, 1L] <- changed[[1L]][1L, 1L] + 1e-5
    diagonal_tamper[[field]] <- changed
  }
  diagonal_tamper$V_lower_raw <- diagonal_tamper$unprojected_negative_dependence_corner
  diagonal_tamper$V_upper_raw <- diagonal_tamper$unprojected_positive_dependence_corner
  diagonal_tamper$V_lower_psd <- diagonal_tamper$projected_negative_dependence_stress
  diagonal_tamper$V_upper_psd <- diagonal_tamper$projected_positive_dependence_stress
  expect_error(
    sitemix:::.sm_validate_frechet_envelope_object(diagonal_tamper),
    class = "sitemix_error_frechet_envelope_missing"
  )
})

test_that("public Frechet format rejects every stale replay component", {
  envelope <- sitemix::sm_frechet_envelope(
    step313_d1(K = 3L),
    population_regime = "d1a",
    return_correlations = TRUE,
    psd_method = "shrink",
    shrink_alpha = 0.4
  )

  cases <- list(
    site_keys = list(
      message = "Frechet site-key metadata is invalid.",
      mutate = function(x) {
        x$site_keys$site_key <- "wrong"
        x
      }
    ),
    matrix_lists = list(
      message = "Frechet matrix lists are not aligned with site keys.",
      mutate = function(x) {
        names(x$V_independence) <- "wrong"
        x
      }
    ),
    projection_diagnostics = list(
      message = "Projection diagnostics are not aligned with site keys.",
      mutate = function(x) {
        x$projection_diagnostics <- x$projection_diagnostics[2:1, , drop = FALSE]
        x
      }
    ),
    wide_diagnostics = list(
      message = "Deprecated wide PSD diagnostics are not aligned with site keys.",
      mutate = function(x) {
        x$psd_diagnostics$site_key <- "wrong"
        x
      }
    ),
    interval_schema = list(
      message = "Raw pairwise interval schema is incomplete.",
      mutate = function(x) {
        x$raw_pairwise_intervals$interval_scale <- NULL
        x
      }
    ),
    matrix_geometry = list(
      message = "A Frechet matrix failed dimension, name, finiteness, or symmetry validation.",
      mutate = function(x) {
        x$V_independence[[1L]][1L, 2L] <-
          x$V_independence[[1L]][1L, 2L] + 1e-5
        x
      }
    ),
    canonical_diagonal = list(
      message = "A projected or unprojected Frechet matrix changed the canonical diagonal.",
      mutate = function(x) {
        changed <- x$unprojected_negative_dependence_corner
        diag(changed[[1L]]) <- diag(changed[[1L]]) + 1e-5
        x$unprojected_negative_dependence_corner <- changed
        x$V_lower_raw <- changed
        x
      }
    ),
    interval_alignment = list(
      message = "Raw pairwise intervals failed pair alignment, ordering, or scale validation.",
      mutate = function(x) {
        x$raw_pairwise_intervals$interval_scale[[1L]] <- "wrong"
        x
      }
    ),
    corner_endpoint = list(
      message = "Raw pairwise interval endpoints do not match the unprojected corners.",
      mutate = function(x) {
        changed <- x$unprojected_negative_dependence_corner
        changed[[1L]][1L, 2L] <- changed[[1L]][2L, 1L] <-
          changed[[1L]][1L, 2L] + 1e-5
        x$unprojected_negative_dependence_corner <- changed
        x$V_lower_raw <- changed
        x
      }
    ),
    incomplete_correlations = list(
      message = "Pairwise correlation endpoint matrices are incomplete.",
      mutate = function(x) {
        x$pairwise_correlation_lower <- list()
        x$R_lower <- list()
        x
      }
    ),
    correlation_dimnames = list(
      message = "Pairwise correlation endpoints are not indicator-aligned.",
      mutate = function(x) {
        changed <- x$pairwise_correlation_lower
        dimnames(changed[[1L]]) <- list(c("wrong", "b", "c"), c("wrong", "b", "c"))
        x$pairwise_correlation_lower <- changed
        x$R_lower <- changed
        x
      }
    ),
    correlation_values = list(
      message = "Pairwise correlation matrices do not match raw interval rows.",
      mutate = function(x) {
        changed <- x$pairwise_correlation_lower
        changed[[1L]][1L, 2L] <- changed[[1L]][2L, 1L] <-
          changed[[1L]][1L, 2L] + 0.01
        x$pairwise_correlation_lower <- changed
        x$R_lower <- changed
        x
      }
    ),
    projection_config = list(
      message = "Frechet projection configuration is missing or malformed.",
      mutate = function(x) {
        x$projection_config <- 1
        x
      }
    ),
    diagnostic_schema = list(
      message = "Projected matrices or projection diagnostics do not match deterministic replay.",
      mutate = function(x) {
        x$projection_diagnostics$extra <- 1
        x
      }
    )
  )

  for (case_name in names(cases)) {
    case <- cases[[case_name]]
    error <- expect_error(
      format(case$mutate(envelope)),
      class = "sitemix_error_frechet_envelope_missing",
      info = case_name
    )
    expect_match(
      conditionMessage(error),
      case$message,
      fixed = TRUE,
      info = case_name
    )
  }
})

test_that("public Frechet methods replay a selected pair in the requested order", {
  envelope <- sitemix::sm_frechet_envelope(
    step313_d1(K = 3L, vjt = FALSE),
    indicator = c("c", "a"),
    population_regime = "d1a",
    psd_method = "shrink"
  )

  rendered <- format(envelope)
  summarized <- summary(envelope)

  expect_match(rendered[[1L]], "sm_frechet_envelope", fixed = TRUE)
  expect_s3_class(summarized, "summary.sm_frechet_envelope")
  expect_identical(unique(summarized$K), 2L)
  expect_identical(nrow(envelope$raw_pairwise_intervals), 1L)
  expect_identical(rownames(envelope$V_independence[[1L]]), c("c", "a"))
})


test_that("degenerate Frechet margins produce valid collapsed intervals", {
  for (n in c(1L, 5L, 20L, 24L, 40L)) {
    records <- expand.grid(
      count = unique(c(0L, 1L, floor(.6 * n), n - 1L, n)),
      edge = c(0, n), swap = c(FALSE, TRUE)
    )
    ok <- vapply(seq_len(nrow(records)), function(i) {
      a <- records$edge[i]
      b <- records$count[i]
      counts <- if (records$swap[i]) c(b, a) else c(a, b)
      d <- data.frame(site_id = "S", year = 2026L, indicator = c("a", "b"),
                      c_jt = counts, n_jt = n)
      e <- suppressWarnings(sm_estimate_from_aggregates(
        d, family = "multivariate", indicator_col = "indicator",
        sampling_relation = "same_units", min_n = 1L
      ))
      env <- sm_frechet_envelope(e, population_regime = "d1a")
      z <- env$raw_pairwise_intervals
      # Independent count-scale oracle; production computes from probabilities.
      lower <- max(0, sum(as.double(counts)) - n) / n
      upper <- min(counts) / n
      printed <- capture.output(print(env))
      summary(env)
      identical(z$joint_probability_lower, lower) &&
        identical(z$joint_probability_upper, upper) &&
        z$pairwise_covariance_lower == 0 && z$pairwise_covariance_upper == 0 &&
        length(printed) > 0
    }, logical(1))
    expect_true(all(ok), info = paste("n =", n, "cases =", length(ok)))
  }
})

frechet_margins <- function(counts, n = 10L, relation = "same_units", ...) {
  data <- data.frame(
    site_id = "S", year = 2024L, indicator = letters[seq_along(counts)],
    c_jt = counts, n_jt = n
  )
  quiet_step313_d1(sm_estimate_from_aggregates(
    data, "multivariate", sampling_relation = relation, ...
  ))
}

test_that("formal eligibility checks all original correction requests before selection", {
  for (v in c(FALSE, TRUE)) {
    edge <- c(0L, 10L, 6L)
    corrected <- frechet_margins(
      edge, bias_correction = "binomial_bc", boundary_method = "none", vjt = v
    )
    finite <- frechet_margins(edge, fpc = 20L, vjt = v)
    census <- frechet_margins(edge, fpc = 10L, vjt = v)
    shifted <- frechet_margins(edge, anscombe = TRUE, vjt = v)

    check_cause <- function(x, cause) {
      err <- expect_error(
        sm_frechet_envelope(x, indicator = c("a", "b"), population_regime = "d1a"),
        class = "sitemix_error_invalid_population_regime"
      )
      expect_identical(class(err)[1L], "sitemix_error_invalid_population_regime")
      expect_s3_class(err, "sitemix_error")
      expect_match(strsplit(conditionMessage(err), "\n")[[1L]][1L], cause, fixed = TRUE)
      expect_true(nzchar(err$fix))
    }

    check_cause(corrected, "binomial_bc")
    check_cause(finite, "FPC")
    check_cause(census, "FPC")
    check_cause(shifted, "Anscombe")
    boundary_only <- frechet_margins(
      c(0L, 10L), bias_correction = "binomial_bc", boundary_method = "none", vjt = v
    )
    check_cause(boundary_only, "binomial_bc")
  }
})

test_that("formal selection checks labels, cardinality and completeness in every group", {
  for (v in c(FALSE, TRUE)) {
    data <- data.frame(
      site_id = rep(c("T", "S"), each = 3L), year = 2024L,
      indicator = rep(c("x", "y", "z"), 2L),
      c_jt = c(12L, 4L, 8L, 2L, 6L, 4L), n_jt = rep(c(20L, 10L), each = 3L)
    )
    x <- quiet_step313_d1(sm_estimate_from_aggregates(
      data, "multivariate", sampling_relation = "same_units", vjt = v
    ))
    full <- sm_frechet_envelope(x, population_regime = "d1a")
    expect_identical(nrow(full$raw_pairwise_intervals), 6L)
    pair <- sm_frechet_envelope(x, indicator = c("y", "x"), population_regime = "d1a")
    tab <- pair$raw_pairwise_intervals
    expect_identical(tab$site_id, c("S", "T"))
    expect_identical(tab$indicator_1, c("y", "y"))
    expect_identical(tab$indicator_2, c("x", "x"))
    expect_identical(tab$n_common, c(10, 20))
    expect_equal(tab$p_1, c(0.6, 0.2))
    expect_equal(tab$p_2, c(0.2, 0.6))
    expect_lt(max(abs(tab$pairwise_covariance_lower - c(-0.012, -0.006))), 1e-12)
    expect_lt(max(abs(tab$pairwise_covariance_upper - c(0.008, 0.004))), 1e-12)
    expect_true(sitemix:::.sm_validate_frechet_envelope_object(pair))
    for (mat in pair$V_independence) {
      expect_identical(dimnames(mat), list(c("y", "x"), c("y", "x")))
    }
    for (bad in list("missing", c("x", "x"), "", character(), NA_character_, 1)) {
      expect_error(
        sm_frechet_envelope(x, indicator = bad, population_regime = "d1a"),
        class = "sitemix_error_invalid_indicator"
      )
    }
    expect_error(
      sm_frechet_envelope(x, indicator = "x", population_regime = "d1a"),
      class = "sitemix_error_invalid_indicators"
    )
    if (v) {
      expect_error(x[x$indicator != "z", ], class = "sitemix_error_estimate_vcov_invariant")
    } else {
      partial <- x[x$site_id == "S" | x$indicator == "z", ]
      expect_error(
        sm_frechet_envelope(partial, indicator = c("x", "y"), population_regime = "d1a"),
        class = "sitemix_error_invalid_indicators"
      )
    }
  }
})

test_that("raw D1a limits agree over 15 allowed boundary and transformation choices", {
  for (method in c("none", "wilson_floor", "agresti_coull")) {
    for (vst in c("none", "arcsine", "logit")) {
      estimate <- frechet_margins(c(2L, 6L), boundary_method = method, vst = vst, vjt = FALSE)
      tab <- sm_frechet_envelope(estimate, population_regime = "d1a")$raw_pairwise_intervals
      expect_identical(nrow(tab), 1L)
      expect_lt(abs(tab$pairwise_covariance_lower + 0.012), 1e-12)
      expect_lt(abs(tab$pairwise_covariance_upper - 0.008), 1e-12)

      if (vst != "logit") {
        boundary <- frechet_margins(c(0L, 6L), boundary_method = method, vst = vst, vjt = FALSE)
        edge <- sm_frechet_envelope(boundary, population_regime = "d1a")$raw_pairwise_intervals
        expect_identical(nrow(edge), 1L)
        expect_identical(edge$pairwise_covariance_lower, 0)
        expect_identical(edge$pairwise_covariance_upper, 0)
        expect_true(is.na(edge$pairwise_correlation_lower))
        expect_true(is.na(edge$pairwise_correlation_upper))
      }
    }
  }
})

test_that("formal D1a endpoints match feasible B samples and detect a large-n divisor error", {
  d1 <- frechet_margins(c(2L, 6L))
  tab <- sm_frechet_envelope(d1, population_regime = "d1a")$raw_pairwise_intervals
  empirical <- vapply(list(3:8, 1:6), function(successes) {
    records <- data.frame(
      site_id = "S", year = 2024L, a = as.integer(1:10 <= 2L),
      b = as.integer(1:10 %in% successes)
    )
    fit <- sm_estimate(records, "multivariate", indicators = c("a", "b"), vst = "none", vjt = TRUE)
    as.matrix(fit$V[[1L]])["a", "b"]
  }, numeric(1L))
  expect_equal(empirical, c(tab$pairwise_covariance_lower, tab$pairwise_covariance_upper), tolerance = 1e-12)

  n <- 1e6
  x <- frechet_margins(c(2e5, 6e5), n = n)
  large <- sm_frechet_envelope(x, population_regime = "d1a")$raw_pairwise_intervals
  actual <- c(large$pairwise_covariance_lower, large$pairwise_covariance_upper)
  centered <- c(0, 0.2) - 0.2 * 0.6
  expect_identical(large$n_common, n)
  expect_lt(max(abs(actual - centered / n)), 1e-12)
  expect_lt(max(abs(n * actual - centered)), 1e-12)
  expect_gt(min(abs(n * centered / (n - 1) - centered)), 1e-12)
})

test_that("D1b selection keeps stress semantics and cannot relabel same-unit estimates", {
  for (relation in c("unknown", "different_units")) {
    d1 <- frechet_margins(c(2L, 6L, 1L), c(10L, 12L, 20L), relation = relation, vjt = TRUE)
    choose_pair <- function(action) {
      sm_frechet_envelope(
        d1, indicator = c("b", "a"), population_regime = "d1b",
        subgroup_conditional_action = action
      )
    }
    expect_warning(warned <- choose_pair("warn"), class = "sitemix_warning_frechet_d1b_heuristic")
    expect_silent(allowed <- choose_pair("allow"))
    expect_error(choose_pair("error"), class = "sitemix_error_frechet_d1b_disallowed")
    expect_identical(warned$raw_pairwise_intervals, allowed$raw_pairwise_intervals)
    expect_identical(allowed$raw_pairwise_intervals$interval_scope, "heuristic_pairwise_stress_range")
    expect_true(is.na(allowed$raw_pairwise_intervals$n_common))
    expect_identical(allowed$projected_scenario_role, "stress_scenario_not_bound")
    expect_true(sitemix:::.sm_validate_frechet_envelope_object(allowed))
  }
  expect_error(
    sm_frechet_envelope(frechet_margins(c(2L, 6L)), population_regime = "d1b"),
    class = "sitemix_error_invalid_population_regime"
  )
})

test_that("PSD projection keeps a boundary row and validates both stress scenarios", {
  x <- frechet_margins(c(0L, 5L, 5L, 5L), vjt = TRUE)
  for (method in c("higham", "shrink")) {
    result <- sm_frechet_envelope(x, population_regime = "d1a", psd_method = method)
    mat <- result$projected_negative_dependence_stress[[1L]]
    expect_true(all(mat["a", ] == 0))
    expect_equal(unname(diag(mat)), c(0, 0.025, 0.025, 0.025), tolerance = 1e-12)
    expect_true(any(result$projection_diagnostics$projection_attempted))
    expect_true(all(result$projection_diagnostics$converged[result$projection_diagnostics$projection_attempted]))
    expect_true(sitemix:::.sm_validate_frechet_envelope_object(result))
    broken <- result
    broken$projection_diagnostics$raw_interval_violations[1L] <- 99L
    expect_error(summary(broken), class = "sitemix_error_frechet_envelope_missing")
  }
})

test_that("indicator selection cannot conceal incompatible original marginals", {
  varying <- frechet_margins(c(2L, 6L, 1L), n = c(10L, 10L, 12L))
  expect_error(
    sm_frechet_envelope(varying, indicator = c("a", "b"), population_regime = "d1a"),
    "common denominator", class = "sitemix_error_invalid_population_regime"
  )
  suppressed <- frechet_margins(c(2L, 6L, NA_integer_))
  expect_error(
    sm_frechet_envelope(suppressed, indicator = c("a", "b"), population_regime = "d1a"),
    class = "sitemix_error_invalid_indicators"
  )
})

test_that("pair labels cannot hide a duplicated pair behind a delimiter", {
  ids <- c("A", "B\rC", "A\rB", "C")
  rows <- data.frame(site_id = "S", year = 2024L, indicator = ids, c_jt = 5L, n_jt = 10L)
  e <- quiet_step313_d1(sm_estimate_from_aggregates(
    rows, "multivariate", sampling_relation = "same_units", indicators = ids
  ))
  env <- sm_frechet_envelope(e, indicator = ids, population_regime = "d1a")
  expect_true(sitemix:::.sm_validate_frechet_envelope_object(env))
  expect_identical(nrow(env$raw_pairwise_intervals), 6L)
  # Both pairs print as A\rB\rC if concatenated. Their coordinates differ.
  env$raw_pairwise_intervals$indicator_1[1L] <- ids[3L]
  env$raw_pairwise_intervals$indicator_2[1L] <- ids[4L]
  expect_error(summary(env), class = "sitemix_error_frechet_envelope_missing")
})

test_that("format and print still revalidate modified stress matrices and diagnostics", {
  e <- frechet_margins(c(0L, 5L, 5L, 5L), vjt = TRUE)
  for (method in c("higham", "shrink")) {
    x <- sm_frechet_envelope(e, population_regime = "d1a", psd_method = method)
    expect_true(any(summary(x)$projection_attempted))
    expect_identical(utils::capture.output(print(x)), format(x))
    tampered <- x
    tampered$projection_diagnostics$raw_interval_violations[1L] <- 99L
    changed <- x
    changed$projected_negative_dependence_stress[[1L]][1L, 1L] <- 44
    for (bad in list(tampered, changed)) {
      expect_error(format(bad, n = 0L), class = "sitemix_error_frechet_envelope_missing")
      expect_error(print(bad), class = "sitemix_error_frechet_envelope_missing")
    }
  }
})

# Sampling evidence is issued by the estimators, never by subsetting or
# deserialization. The row map distinguishes the requested correction from
# the rule actually applied, including a boundary where no BC was possible.
.sm_fpc_fields <- c(
  "population_size", "sampling_fraction", "fpc_variance_multiplier",
  "fpc_se_multiplier", "variance_multiplier_applied", "se_multiplier_applied",
  "sampling_design", "variance_rule"
)

.sm_design_key <- c("site_id", "year", "indicator")

.sm_design_lost <- function(field, reason = "missing or inconsistent") {
  .sm_abort_estimate(
    paste0("Sampling design evidence is ", reason, " for `", field, "`."),
    class = "sitemix_error_design_lost",
    expected = "the original design and matching records for every retained key",
    actual = field,
    fix = "Re-estimate from the original data. Use as.data.frame() for reporting only."
  )
}

.sm_design_unknown <- function(x) {
  is.null(attr(x, "sm_design_version", exact = TRUE)) &&
    is.null(attr(x, "sm_design", exact = TRUE))
}

.sm_design_fields <- function(x, fpc) {
  keep <- c(
    .sm_design_key, "n", "n_eff", "theta_raw", "se_raw", "se",
    "estimate_scale", "input_mode",
    "framing", "flag_suppressed", "var_method", if (fpc) .sm_fpc_fields
  )
  as.data.frame(x)[keep]
}

.sm_population_state <- function(rows, finite) {
  state <- rep(if (finite) "sample" else "iid", nrow(rows))
  if (finite) state[rows$population_size == rows$n] <- "census"
  state
}

.sm_boundary_state <- function(rows, method) {
  state <- rep("interior", nrow(rows))
  state[rows$theta_raw %in% c(0, 1)] <- method
  state[rows$flag_suppressed] <- "suppressed"
  state
}

.sm_record_design <- function(x, fpc, bias_correction, anscombe, boundary_method) {
  finite <- !is.null(fpc)
  rows <- .sm_design_fields(x, finite)
  rows$population_state <- .sm_population_state(rows, finite)
  rows$bc_requested <- rep(!is.null(bias_correction), nrow(rows))
  rows$boundary_method <- rep(boundary_method, nrow(rows))
  rows$boundary <- .sm_boundary_state(rows, boundary_method)
  attr(x, "sm_design_version") <- 1L
  attr(x, "sm_design") <- list(
    family = attr(x, "family", exact = TRUE),
    aggregate_case = attr(x, "aggregate_case", exact = TRUE),
    sampling_relation = attr(x, "sampling_relation", exact = TRUE),
    groups = attr(x, "d1_regime_by_group", exact = TRUE),
    # Original denominators include groups with no retained student rows.
    student_counts = attr(x, "student_counts", exact = TRUE),
    fpc = finite,
    bias_correction = bias_correction %||% "none",
    anscombe = anscombe,
    boundary_method = boundary_method,
    rows = rows
  )
  x
}

.sm_design_positions <- function(keys, reference, subset = FALSE) {
  if (!is.data.frame(reference) || !all(names(keys) %in% names(reference)) ||
        (!subset && nrow(keys) != nrow(reference))) {
    .sm_design_lost("design keys")
  }
  at <- tryCatch(
    vctrs::vec_match(keys, reference[names(keys)]),
    error = function(e) .sm_design_lost("design keys")
  )
  if (anyNA(at) || anyDuplicated(at)) .sm_design_lost("design keys")
  at
}

.sm_subset_design <- function(x) {
  design <- attr(x, "sm_design", exact = TRUE)
  keys <- as.data.frame(x)[.sm_design_key]
  at <- .sm_design_positions(keys, design$rows, subset = TRUE)
  design$rows <- vctrs::vec_slice(design$rows, at)
  if (!is.null(design$groups)) {
    groups <- vctrs::vec_unique(keys[c("site_id", "year")])
    at <- .sm_design_positions(groups, design$groups, subset = TRUE)
    design$groups <- vctrs::vec_slice(design$groups, at)
  }
  attr(x, "sm_design") <- design
  x
}

# Only a successful fit may replace canonical SEs. Keep the prior values
# alongside the fitted ones so adding a pre-smoothing column cannot bypass
# the checks. Match by key even when the input rows have been reordered.
.sm_record_se_overwrite <- function(x, fields) {
  design <- attr(x, "sm_design", exact = TRUE)
  at <- .sm_design_positions(design$rows[.sm_design_key], as.data.frame(x))
  # Record the exact method on each row, including partially smoothed groups.
  if (is.null(design$rows$var_method_issued)) {
    design$rows$var_method_issued <- design$rows$var_method
  }
  design$rows$var_method <- x$var_method[at]
  for (field in fields) {
    # The first, unsmoothed SE and the immediately preceding SE need not
    # coincide after a second fit.
    issued <- paste0(field, "_issued")
    if (is.null(design$rows[[issued]])) design$rows[[issued]] <- design$rows[[field]]
    prior <- paste0(field, "_pre_smoothing")
    design$rows[[prior]] <- design$rows[[field]]
    design$rows[[field]] <- x[[field]][at]
  }
  attr(x, "sm_design") <- design
  x
}

# Retain the issued candidate and label by key, even if a user exports
# just the core columns, then reattaches those from a different fit.
.sm_record_smoothing_candidate <- function(x, target) {
  design <- attr(x, "sm_design", exact = TRUE)
  at <- .sm_design_positions(design$rows[.sm_design_key], as.data.frame(x))
  for (field in c(target, "var_method_smoothed")) {
    design$rows[[field]] <- x[[field]][at]
  }
  attr(x, "sm_design") <- design
  x
}

.sm_check_design_groups <- function(x, design) {
  for (field in c("family", "aggregate_case", "sampling_relation")) {
    if (!identical(attr(x, field, exact = TRUE), design[[field]])) {
      .sm_design_lost(field)
    }
  }
  groups <- attr(x, "d1_regime_by_group", exact = TRUE)
  if (!identical(design$aggregate_case, "D1")) {
    if (!is.null(groups) || !is.null(design$groups)) .sm_design_lost("D1 groups")
    return(invisible(TRUE))
  }
  if (!is.data.frame(groups) || !identical(names(groups), names(design$groups))) {
    .sm_design_lost("d1_regime_by_group")
  }
  keys <- c("site_id", "year")
  at <- .sm_design_positions(groups[keys], design$groups)
  if (!identical(groups, vctrs::vec_slice(design$groups, at))) {
    .sm_design_lost("d1_regime_by_group")
  }
  if (nrow(groups)) {
    for (field in c("denominator_pattern", "d1_regime")) {
      if (!identical(attr(x, field, exact = TRUE), .sm_subset_metadata_summary(groups[[field]]))) {
        .sm_design_lost(field)
      }
    }
  }
  invisible(TRUE)
}

.sm_validate_design <- function(x) {
  fpc_present <- .sm_fpc_fields %in% names(x)
  if (any(fpc_present) && !all(fpc_present)) .sm_design_lost("FPC columns")
  if (.sm_design_unknown(x)) return(invisible(NULL))

  design <- attr(x, "sm_design", exact = TRUE)
  if (!identical(attr(x, "sm_design_version", exact = TRUE), 1L) || !is.list(design) ||
        !is.data.frame(design$rows) || !is.logical(design$fpc) || length(design$fpc) != 1L ||
        !is.logical(design$anscombe) || length(design$anscombe) != 1L || is.na(design$anscombe) ||
        !is.character(design$bias_correction) || length(design$bias_correction) != 1L ||
        !design$bias_correction %in% c("none", "binomial_bc") ||
        !is.character(design$boundary_method) || length(design$boundary_method) != 1L ||
        !design$boundary_method %in% c("none", "wilson_floor", "agresti_coull")) {
    .sm_design_lost("design version or record")
  }
  if (!identical(design$fpc, all(fpc_present))) .sm_design_lost("FPC columns")
  if (!identical(attr(x, "student_counts", exact = TRUE), design[["student_counts"]])) {
    .sm_design_lost("student_counts")
  }
  .sm_check_design_groups(x, design)
  current <- .sm_design_fields(x, design$fpc)
  at <- .sm_design_positions(current[.sm_design_key], design$rows)
  saved <- vctrs::vec_slice(design$rows, at)
  if (any(c("se_issued", "se_raw_issued") %in% names(saved)) &&
        !identical(saved$var_method_issued, .sm_strip_smoothing_var_method(saved$var_method))) {
    .sm_design_lost("var_method")
  }
  for (field in names(current)) {
    if (!identical(current[[field]], saved[[field]])) {
      if (field == "se") {
        .sm_schema_error(
          "`se` is not reproducible from the fitted or original estimates.",
          expected = "the reported uncertainty for this row",
          actual = "modified se"
        )
      }
      .sm_design_lost(if (field %in% .sm_fpc_fields) paste("FPC", field) else field)
    }
  }
  # Audit columns can be omitted, but any supplied column must have been
  # issued for that scale. Check canonical values before secondary evidence.
  for (field in intersect(c("se_pre_smoothing", "se_raw_pre_smoothing"), names(x))) {
    if (!field %in% names(saved) || !identical(x[[field]], saved[[field]])) .sm_design_lost(field)
  }
  candidates <- c("se_smoothed", "se_raw_smoothed", "var_method_smoothed")
  for (field in intersect(candidates, intersect(names(x), names(saved)))) {
    if (!identical(x[[field]], saved[[field]])) {
      .sm_schema_error(
        "A smoothing result differs from its recorded value.",
        expected = "the fitted or skipped value for each retained key",
        actual = field
      )
    }
  }
  if (!identical(saved$population_state, .sm_population_state(current, design$fpc))) {
    .sm_design_lost("FPC population state")
  }
  if (!identical(saved$boundary_method, rep(design$boundary_method, nrow(x))) ||
        !identical(saved$boundary, .sm_boundary_state(current, design$boundary_method))) {
    .sm_design_lost("boundary method")
  }
  if (!identical(saved$bc_requested, rep(design$bias_correction == "binomial_bc", nrow(x))) ||
        !identical(saved$estimate_scale == "arcsine_anscombe", rep(design$anscombe, nrow(x)))) {
    .sm_design_lost("correction request")
  }
  invisible(saved)
}

# A legacy file can prove that a formal interval is *ineligible*. It can
# never prove that no FPC or boundary correction was requested.
.sm_legacy_d1a_fpc <- function(x) {
  if (!identical(attr(x, "family", exact = TRUE), "multivariate") ||
        !identical(attr(x, "aggregate_case", exact = TRUE), "D1") ||
        !identical(attr(x, "sampling_relation", exact = TRUE), "same_units") ||
        !identical(attr(x, "d1_regime", exact = TRUE), "D1a") ||
        !all(.sm_fpc_fields %in% names(x)) || !nrow(x)) return(FALSE)
  validate.sitemix_estimates(x)
  groups <- attr(x, "d1_regime_by_group", exact = TRUE)
  obs <- vctrs::vec_group_loc(as.data.frame(x)[c("site_id", "year")])
  at <- .sm_design_positions(obs$key, groups)
  if (!all(c("K", "sampling_relation", "denominator_pattern", "d1_regime") %in% names(groups))) {
    return(FALSE)
  }
  all(groups$sampling_relation == "same_units" & groups$denominator_pattern == "common" &
        groups$d1_regime == "D1a") &&
    all(vapply(seq_along(at), function(i) {
      idx <- obs$loc[[i]]
      length(idx) >= 2L && groups$K[at[i]] == length(idx) && !any(x$flag_suppressed[idx]) &&
        length(unique(x$n[idx])) == 1L && length(unique(x$population_size[idx])) == 1L &&
        all(is.finite(x$theta_raw[idx]))
    }, logical(1)))
}

.sm_require_design <- function(x, population_regime = NULL) {
  if (!.sm_design_unknown(x)) return(invisible(TRUE))
  if (identical(population_regime, "d1a") &&
        isTRUE(tryCatch(.sm_legacy_d1a_fpc(x), error = function(e) FALSE))) {
    .sm_abort_argument(
      "FPC is incompatible with formal D1a intervals.",
      class = "sitemix_error_invalid_population_regime",
      expected = "a verified IID design",
      actual = "FPC",
      fix = "Re-estimate from the original data under an appropriate sampling design."
    )
  }
  .sm_design_lost("design history", "unverified")
}

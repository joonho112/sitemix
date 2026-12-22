# Public diagnostics --------------------------------------------------------

# These strings annotate row diagnostics. They are not emitted R condition
# classes and therefore do not belong to `.sm_warning_classes_known`.
.sm_diagnostic_warning_codes_known <- c(
  suppression_sensitivity = "sitemix_warning_suppression_sensitivity",
  suppression_dropped = "sitemix_warning_suppression_dropped",
  estimate_vcov_scale = "sitemix_warning_estimate_vcov_scale_mismatch",
  mixed_vcov_scale = "sitemix_warning_mixed_vcov_scale_relation"
)

#' Check site estimates, standard errors, and covariance matrices
#'
#' @encoding UTF-8
#'
#' @description
#' `sm_diagnose()` summarizes how many students contributed to each
#' estimate and checks the reported uncertainty. Start with the summary.
#' To find the estimates behind a count in the summary, request
#' `level = "row"`. For a joint analysis, check the scale of each
#' covariance matrix with `level = "vcov"`.
#'
#' @details
#' \strong{Which estimates need a closer look?} In the example below,
#' 4 of the 50 sites had fewer than 10 students in 2024. Those 4 are
#' among the 33 sites with fewer than 30 students. The two counts
#' overlap because `flag_small_n` compares `n` with `min_n` and
#' `flag_below_accountability` compares it with `accountability_n`.
#' Both comparisons are strict. Both flags leave the estimates in place.
#'
#' An observed proportion of 0 or 1 sets `flag_zero_cell` to `TRUE`.
#' When a publisher withholds a count, `flag_suppressed` is `TRUE` and
#' `flag_zero_cell` is `NA`. Use [sm_suppression_report()] to examine
#' the original published rows. Its three tiers are mutually exclusive.
#'
#' \strong{Which students contributed?} For estimates from student
#' records, compare `n_original_input` with `n_original_complete` in
#' the summary. A site-year with no complete records contributes to
#' `n_original_dropped_groups` but has no estimate. To find it, look
#' for `dropped` in `attr(result, "student_counts")`. This table gives
#' `n_input` and `n_complete` for each original site-year at all three
#' levels. After subsetting, `in_current` identifies the site-years
#' still represented. The summary counts their complete students once
#' in `n_current_complete`, even with several indicators.
#'
#' \strong{When can a standard error be zero?} Suppose all 10 students
#' in a finite population of 10 are observed. Under simple random
#' sampling without replacement (`"SRSWOR"`), there is no sampling
#' uncertainty about that population's proportion. If `n` equals
#' `population_size` and both `se_raw` and `se` are zero under this design,
#' `scalar_se_positive` is `FALSE` but `zero_uncertainty_census` is
#' `TRUE` for the row. The summary counts these cases in
#' `n_zero_uncertainty_census`. An unexplained nonpositive SE is an error.
#'
#' \strong{Reading the result.} At each level, `diag_notes` lists
#' findings separated by semicolons. The most serious finding determines
#' `diag_severity`, in the following order.
#' \describe{
#'   \item{\code{"error"}}{Check for invalid estimates, standard errors
#'     or matrices, mixed scales for one indicator, inconsistent smoothing
#'     settings, or a matrix left unchanged when smoothing replaced
#'     standard errors on the same scale.}
#'   \item{\code{"warning"}}{Check for suppressed estimates, sensitivity
#'     calculations, a lack of identified estimates, or differences
#'     between the scales of the estimates, smoothing, and matrices.}
#'   \item{\code{"note"}}{Examples include small denominators, observed
#'     proportions of 0 or 1, and zero sampling uncertainty in a census.}
#'   \item{\code{"ok"}}{None of the checks at this level raised a concern.
#'     The choice of a subsequent model still depends on the study design.}
#' }
#'
#' The function first checks `x` and can stop if its recorded design is
#' inconsistent. For an older object, say `old_fit`, run
#' `result <- sm_diagnose(old_fit, verbose = FALSE)`. If
#' `attr(result, "design_status")` is `"unverified"`, the design cannot
#' be verified and `student_counts` is omitted. Re-estimate from the
#' original data before smoothing or analyzing dependence.
#'
#' @param x A `sitemix_estimates` tibble produced by [sm_estimate()] or
#'   one of its wrappers.
#' @param level One of `"summary"` (default), `"row"`, or `"vcov"`.
#'   The last requires a `V` column. Request it with `vjt = TRUE`
#'   when estimating the proportions.
#' @param verbose If `TRUE` (default), print a short summary in addition
#'   to returning the requested tibble. Use `FALSE` for the tibble alone.
#'
#' @return A tibble. The class and the meaning of a row depend on `level`.
#' \describe{
#'   \item{\code{"summary"}}{One row of class `sitemix_diagnostics_summary`.
#'     Compare `n_cells` (estimates, including suppressed rows) with
#'     `n_groups` (site-years). Each observed `var_method` adds an integer
#'     column named \verb{n_var_method_<label>}. The columns
#'     `scalar_uncertainty_finite` and `scalar_se_positive` check the
#'     identified estimates and SEs. `indicator_scale_consistent` checks
#'     for a common scale within each indicator.}
#'   \item{\code{"row"}}{One row per input estimate, of class
#'     `sitemix_diagnostics_row`. The original columns are retained.
#'     `diag_warnings` and `diag_errors` are lists of diagnostic codes.
#'     A code in these columns does not itself issue an R warning or
#'     stop the call.}
#'   \item{\code{"vcov"}}{One row per site-year matrix, of class
#'     `sitemix_diagnostics_vcov`. Compare `estimate_scale` and
#'     `vcov_scale`. A valid matrix on the probability scale can accompany
#'     transformed estimates. `psd_ok` compares the smallest eigenvalue
#'     (`min_eigenvalue`) with `-psd_tol`. The checks also cover repeated
#'     copies of a matrix and, where applicable, zero row sums.}
#' }
#'
#' In the summary, `min_n`, `median_n` and `max_n` describe observed
#' denominators. The counts `n_flag_small_n` and
#' `n_flag_below_accountability` include comparisons using an upper
#' bound on a hidden denominator. A bound of 10 leaves `flag_small_n`
#' false at the default threshold even if fewer than 10 students
#' contributed. On a sensitivity row, `sensitivity_n` is missing when
#' only a bound is known.
#'
#' The summary separates `n_identified`, `n_suppressed_missing` and
#' `n_suppression_sensitivity`. The last two count rows whose estimates
#' and SEs remain missing. When present, `estimate_status` labels the
#' three groups `"identified"`, `"suppressed_missing"`, and
#' `"suppression_sensitivity"`. `suppression_sensitivity_role` describes
#' the hypothetical variance calculation.
#'
#' `sensitivity_numeric_variance_available` tells you whether the
#' available counts allow a numerical variance. Check
#' `sensitivity_acknowledged` to see whether the analyst acknowledged
#' this use of the counts.
#'
#' The summary distinguishes a stored matrix (`v_present`), its validity
#' (`v_valid`), and whether its scale matches that of the estimates
#' (`estimate_vcov_scale_compatible`). After selecting columns, check
#' `var_method` as well as `smoothing_present`. The latter reports whether
#' the smoothing settings are still attached. `smoothing_provenance_valid`
#' says whether those settings agree with the estimates and with the record of
#' the fit. It is `FALSE` if, for example, someone changed `scope` by hand.
#' `smoothing_v_relation` compares the scales used for smoothing and
#' covariance, and `v_stale` flags an unchanged matrix after replacement of
#' standard errors on a matching scale.
#'
#' @seealso
#' \itemize{
#'   \item \code{\link[=sm_estimate]{sm_estimate()}} for producing estimates
#'     and descriptions of the estimate columns.
#'   \item [sm_plot_se()] for a plot of each standard error against the number
#'     of students, with the flagged estimates marked.
#'   \item \code{\link[=sm_suppression_report]{sm_suppression_report()}} for
#'     examining suppression in published input data.
#'   \item \code{vignette("a6-diagnostics-and-suppression")} for the applied
#'     walkthrough of all three levels.
#' }
#'
#' @examples
#' library(sitemix)
#' est <- sm_estimate(
#'   subset(prek_sim, year == 2024),
#'   family = "binomial",
#'   indicator = "frpm"
#' )
#'
#' # One row for the whole result. How many of the 50 sites have fewer than ten
#' # students, and how many have fewer than 30?
#' checks <- sm_diagnose(est, verbose = FALSE)
#' checks[c("n_cells", "n_flag_small_n", "n_flag_below_accountability")]
#'
#' # One row for each site. S001 has nine students and falls below both.
#' rows <- sm_diagnose(est, level = "row", verbose = FALSE)
#' head(rows[c("site_id", "n", "flag_small_n", "flag_below_accountability")], 3)
#' @family audit
#' @export
sm_diagnose <- function(
  x,
  level = c("summary", "row", "vcov"),
  verbose = TRUE
) {
  .sm_diagnose_validate_x(x)
  level <- .sm_diagnose_level(level)
  .sm_diagnose_validate_verbose(verbose)

  out <- switch(
    level,
    summary = .sm_diagnose_summary(x),
    row = .sm_diagnose_row(x),
    vcov = .sm_diagnose_vcov(x)
  )
  # Unverified estimates have no trustworthy original student denominators.
  students <- if (!.sm_design_unknown(x)) attr(x, "student_counts", exact = TRUE)
  if (!is.null(students)) {
    # Count a site-year's retained students once even with multiple indicators.
    keys <- c("site_id", "year")
    current <- data.frame(site_id = x$site_id, year = x$year)
    students$in_current <- vctrs::vec_in(students[keys], current)
    if (identical(level, "summary")) {
      out$n_original_input <- sum(students$n_input)
      out$n_original_complete <- sum(students$n_complete)
      out$n_original_groups <- nrow(students)
      out$n_original_dropped_groups <- sum(students$dropped)
      out$n_current_complete <- sum(students$n_complete[students$in_current])
    }
    attr(out, "student_counts") <- students
  }

  if (.sm_design_unknown(x)) {
    attr(out, "design_status") <- "unverified"
    if (isTRUE(verbose)) message("Unverified sampling design. Re-estimate before further analysis.")
  }
  if (isTRUE(verbose)) {
    .sm_diagnose_cli_summary(x, summary = .sm_diagnose_summary(x))
    if (!is.null(students)) {
      cli::cli_inform(paste0(
        "Of {sum(students$n_input)} original student rows, {sum(students$n_complete)} were complete. ",
        "Complete rows were absent in {sum(students$dropped)} of {nrow(students)} original site-years. ",
        "This result includes {sum(students$in_current)} site-year{?s}. ",
        "Inspect the `student_counts` attribute for details."
      ))
    }
  }
  out
}

.sm_diagnose_validate_x <- function(x) {
  if (!inherits(x, "sitemix_estimates")) {
    .sm_abort_input(
      "`x` must be a `sitemix_estimates` object.",
      class = "sitemix_error_input_class",
      expected = "sitemix_estimates",
      actual = paste(class(x), collapse = "/"),
      fix = "Use output from `sm_estimate()`, `sm_estimate_from_counts()` or `sm_estimate_from_aggregates()`."
    )
  }
  validate.sitemix_estimates(x)
  invisible(TRUE)
}

.sm_diagnose_level <- function(level) {
  choices <- c("summary", "row", "vcov")
  if (is.character(level) && identical(level, choices)) {
    return(choices[[1]])
  }
  if (!is.character(level) || length(level) != 1L || is.na(level) || !level %in% choices) {
    .sm_abort_argument(
      "`level` must be one supported diagnostic level.",
      class = "sitemix_error_invalid_diagnose_level",
      expected = choices,
      actual = as.character(level),
      fix = "Use `level = \"summary\"`, `\"row\"`, or `\"vcov\"`."
    )
  }
  level
}

.sm_diagnose_validate_verbose <- function(verbose) {
  if (!is.logical(verbose) || length(verbose) != 1L || is.na(verbose)) {
    .sm_abort_argument(
      "`verbose` must be TRUE or FALSE.",
      class = "sitemix_error_invalid_verbose",
      expected = c("TRUE", "FALSE"),
      actual = paste(class(verbose), collapse = "/"),
      fix = "Pass a scalar logical value."
    )
  }
  invisible(TRUE)
}

.sm_diagnose_vcov_missing <- function() {
  .sm_abort_argument(
    "`sm_diagnose(level = \"vcov\")` requires a `V` list-column.",
    class = "sitemix_error_diagnose_vcov_missing",
    expected = "`sitemix_estimates` with `V`",
    actual = "no `V` column",
    fix = "Re-run `sm_estimate(..., vjt = TRUE)` or use `level = \"summary\"`."
  )
}

.sm_diagnose_summary <- function(x) {
  facts <- .sm_uncertainty_facts(x)
  severity <- .sm_diagnose_summary_severity(x, facts)
  groups <- .sm_site_year_groups(x)
  var_method_counts <- table(x$var_method, useNA = "no")
  # A bound on a hidden denominator is operational, not a published count.
  observed_n <- x$n
  sensitivity <- .sm_is_suppression_sensitivity_row(x)
  if (any(sensitivity)) observed_n[sensitivity] <- x$sensitivity_n[sensitivity]
  observed_n <- observed_n[!is.na(observed_n)]
  denominators <- if (!length(observed_n)) {
    list(min = NA_integer_, median = NA_real_, max = NA_integer_)
  } else {
    list(
      min = as.integer(min(observed_n)),
      median = as.numeric(stats::median(observed_n)),
      max = as.integer(max(observed_n))
    )
  }
  out <- tibble::tibble(
    family = .sm_diagnose_attr_chr(x, "family"),
    sitemix_role = .sm_diagnose_attr_chr(x, "sitemix_role"),
    n_cells = as.integer(nrow(x)),
    n_groups = as.integer(length(groups)),
    n_sites = as.integer(length(unique(x$site_id))),
    n_years = as.integer(length(unique(x$year))),
    n_indicators = as.integer(length(unique(x$indicator))),
    n_flag_small_n = as.integer(sum(x$flag_small_n)),
    n_flag_zero_cell = as.integer(sum(x$flag_zero_cell, na.rm = TRUE)),
    n_flag_both = as.integer(sum(x$flag_small_n & x$flag_zero_cell, na.rm = TRUE)),
    n_flag_suppressed = as.integer(sum(x$flag_suppressed)),
    n_flag_below_accountability = as.integer(sum(x$flag_below_accountability)),
    n_identified = facts$n_identified,
    n_suppressed_missing = facts$n_suppressed_missing,
    n_suppression_sensitivity = facts$n_suppression_sensitivity,
    n_zero_uncertainty_census = facts$n_zero_uncertainty_census,
    min_n = denominators$min,
    median_n = denominators$median,
    max_n = denominators$max,
    estimate_scale = .sm_diagnose_estimate_scale(x),
    v_present = .sm_has_v(x),
    k_present = "K" %in% names(x),
    n_psd_repair_fired = .sm_diagnose_psd_repair_count(x, groups),
    scalar_uncertainty_finite = facts$scalar_uncertainty_finite,
    scalar_se_positive = facts$scalar_se_positive,
    scalar_se_nonpositive_unexplained = facts$scalar_se_nonpositive_unexplained,
    indicator_scale_consistent = facts$indicator_scale_consistent,
    v_valid = facts$v_valid,
    estimate_vcov_scale_compatible = facts$estimate_vcov_scale_compatible,
    suppression_sensitivity_present = facts$suppression_sensitivity_present,
    suppression_sensitivity_role = facts$suppression_sensitivity_role,
    sensitivity_numeric_variance_available = facts$sensitivity_numeric_variance_available,
    sensitivity_acknowledged = facts$sensitivity_acknowledged,
    smoothing_present = facts$smoothing_present,
    smoothing_provenance_valid = facts$smoothing_provenance_valid,
    smoothing_v_relation = facts$smoothing_v_relation,
    v_stale = facts$v_stale,
    diag_severity = severity$severity,
    diag_notes = severity$notes
  )

  for (method in names(var_method_counts)) {
    out[[paste0("n_var_method_", method)]] <- as.integer(var_method_counts[[method]])
  }

  class(out) <- c("sitemix_diagnostics_summary", class(out))
  out
}

.sm_diagnose_summary_severity <- function(x, facts) {
  errors <- character()
  warnings <- character()
  notes <- character()

  if (facts$n_identified > 0L && !isTRUE(facts$scalar_uncertainty_finite)) {
    errors <- c(errors, "scalar_uncertainty_nonfinite")
  }
  if (isTRUE(facts$scalar_se_nonpositive_unexplained)) {
    errors <- c(errors, "scalar_se_nonpositive")
  }
  if (!isTRUE(facts$indicator_scale_consistent)) {
    errors <- c(errors, "mixed_estimate_scale_within_indicator")
  }
  if (identical(facts$v_valid, FALSE)) {
    errors <- c(errors, "invalid_vcov")
  }
  if (identical(facts$smoothing_provenance_valid, FALSE)) {
    errors <- c(errors, "invalid_smoothing_provenance")
  }
  if (isTRUE(facts$v_stale)) {
    errors <- c(errors, "stale_matching_scale_vcov")
  }

  if (facts$n_identified == 0L) {
    warnings <- c(warnings, "no_identified_scalar_uncertainty")
  }
  if (facts$n_suppressed_missing > 0L) {
    warnings <- c(warnings, "suppressed_missing")
  }
  if (isTRUE(facts$suppression_sensitivity_present)) {
    warnings <- c(warnings, "nonidentified_variance_sensitivity")
  }
  if (identical(facts$estimate_vcov_scale_compatible, FALSE)) {
    warnings <- c(warnings, "estimate_vcov_scale_incompatible")
  }
  if (identical(facts$smoothing_v_relation, "mixed")) {
    warnings <- c(warnings, "mixed_smoothing_vcov_scale_relation")
  }

  if (sum(x$flag_small_n) > 0L) notes <- c(notes, "small_n")
  if (sum(x$flag_zero_cell, na.rm = TRUE) > 0L) notes <- c(notes, "zero_cell")
  if (sum(x$flag_below_accountability) > 0L) {
    notes <- c(notes, "below_accountability")
  }
  if (facts$n_zero_uncertainty_census > 0L) {
    notes <- c(notes, "zero_uncertainty_census")
  }

  severity <- if (length(errors)) {
    "error"
  } else if (length(warnings)) {
    "warning"
  } else if (length(notes)) {
    "note"
  } else {
    "ok"
  }
  list(
    severity = severity,
    notes = paste(unique(c(errors, warnings, notes)), collapse = "; ")
  )
}

.sm_diagnose_estimate_scale <- function(x) {
  scales <- unique(x$estimate_scale)
  if (length(scales) == 0L) {
    NA_character_
  } else if (length(scales) == 1L) {
    scales[[1L]]
  } else {
    "mixed"
  }
}

.sm_diagnose_attr_chr <- function(x, name) {
  value <- attr(x, name, exact = TRUE)
  if (is.null(value)) {
    return(NA_character_)
  }
  as.character(value)
}

.sm_diagnose_psd_repair_count <- function(x, groups) {
  if (!.sm_has_v(x)) {
    return(NA_integer_)
  }
  as.integer(sum(vapply(groups, function(idx) {
    identical(x$V[[idx[[1]]]]$psd_repair, "eigen_clip_tol")
  }, logical(1))))
}

.sm_diagnose_row <- function(x) {
  facts <- .sm_uncertainty_facts(x)
  warnings <- vector("list", nrow(x))
  errors <- vector("list", nrow(x))
  notes <- character(nrow(x))
  scale_by_indicator <- split(x$estimate_scale, x$indicator)
  mixed_indicators <- names(scale_by_indicator)[
    vapply(scale_by_indicator, function(value) length(unique(value)) > 1L, logical(1))
  ]

  for (i in seq_len(nrow(x))) {
    row_warnings <- character()
    row_errors <- character()
    row_notes <- character()

    if (!.sm_is_suppressed_unavailable_row(x)[[i]] &&
        (!is.finite(x$theta_hat[[i]]) ||
          !is.finite(x$se[[i]]) ||
          (x$se[[i]] <= 0 && !facts$zero_uncertainty_census_rows[[i]]))) {
      row_errors <- c(row_errors, "sitemix_error_estimate_var_method")
    }
    if (x$indicator[[i]] %in% mixed_indicators) {
      row_errors <- c(row_errors, "sitemix_error_estimate_var_method")
      row_notes <- c(row_notes, "mixed_estimate_scale_within_indicator")
    }
    if (identical(facts$smoothing_provenance_valid, FALSE)) {
      row_errors <- c(row_errors, "sitemix_error_estimate_var_method")
      row_notes <- c(row_notes, "invalid_smoothing_provenance")
    }
    if (isTRUE(facts$v_stale_rows[[i]])) {
      row_errors <- c(row_errors, "sitemix_error_smoothing_v_stale")
      row_notes <- c(row_notes, "stale_matching_scale_vcov")
    }
    if (identical(facts$estimate_vcov_scale_compatible_rows[[i]], FALSE)) {
      row_warnings <- c(
        row_warnings,
        unname(.sm_diagnostic_warning_codes_known[["estimate_vcov_scale"]])
      )
      row_notes <- c(row_notes, "estimate_vcov_scale_incompatible")
    }
    if (identical(facts$smoothing_v_relation, "mixed")) {
      row_warnings <- c(
        row_warnings,
        unname(.sm_diagnostic_warning_codes_known[["mixed_vcov_scale"]])
      )
      row_notes <- c(row_notes, "mixed_smoothing_vcov_scale_relation")
    }
    if (isTRUE(x$flag_small_n[[i]])) {
      row_notes <- c(row_notes, "small_n")
    }
    if (isTRUE(x$flag_zero_cell[[i]])) {
      row_notes <- c(row_notes, "zero_cell")
    }
    if (isTRUE(x$flag_below_accountability[[i]])) {
      row_notes <- c(row_notes, "below_accountability")
    }
    if (isTRUE(facts$zero_uncertainty_census_rows[[i]])) {
      row_notes <- c(row_notes, "zero_uncertainty_census")
    }
    if (isTRUE(x$flag_suppressed[[i]])) {
      if (.sm_is_suppression_sensitivity_row(x)[[i]]) {
        row_warnings <- c(
          row_warnings,
          unname(.sm_diagnostic_warning_codes_known[["suppression_sensitivity"]])
        )
        row_notes <- c(row_notes, "nonidentified_variance_sensitivity")
      } else {
        row_warnings <- c(
          row_warnings,
          unname(.sm_diagnostic_warning_codes_known[["suppression_dropped"]])
        )
        row_notes <- c(row_notes, "suppressed_missing")
      }
    }

    warnings[[i]] <- unique(row_warnings)
    errors[[i]] <- unique(row_errors)
    notes[[i]] <- paste(unique(row_notes), collapse = "; ")
  }

  severity <- vapply(seq_len(nrow(x)), function(i) {
    if (length(errors[[i]]) > 0L) {
      "error"
    } else if (length(warnings[[i]]) > 0L) {
      "warning"
    } else if (nzchar(notes[[i]])) {
      "note"
    } else {
      "ok"
    }
  }, character(1))

  # Build a report from the columns. sm_diagnose() attaches only verified
  # student counts and marks estimates whose design cannot be verified.
  out <- tibble::as_tibble(as.data.frame(x))
  unavailable <- .sm_is_suppressed_unavailable_row(x)
  row_scalar_finite <- is.finite(x$theta_hat) & is.finite(x$se)
  row_scalar_positive <- row_scalar_finite & x$se > 0
  row_scalar_finite[unavailable] <- NA
  row_scalar_positive[unavailable] <- NA
  sensitivity <- .sm_is_suppression_sensitivity_row(x)
  numeric_sensitivity <- rep(NA, nrow(x))
  if (any(sensitivity)) {
    numeric_sensitivity[sensitivity] <-
      is.finite(x$sensitivity_n[sensitivity]) &
      is.finite(x$sensitivity_var_raw[sensitivity]) &
      is.finite(x$sensitivity_var[sensitivity])
  }
  out$scalar_uncertainty_finite <- row_scalar_finite
  out$scalar_se_positive <- row_scalar_positive
  out$scalar_se_nonpositive_unexplained <-
    !unavailable & row_scalar_finite & x$se <= 0 &
    !facts$zero_uncertainty_census_rows
  out$zero_uncertainty_census <- facts$zero_uncertainty_census_rows
  out$v_present <- rep(.sm_has_v(x), nrow(x))
  out$v_valid <- rep(facts$v_valid, nrow(x))
  out$estimate_vcov_scale_compatible <- facts$estimate_vcov_scale_compatible_rows
  out$suppression_sensitivity_role <- ifelse(
    sensitivity,
    "nonidentified_variance_sensitivity",
    "none"
  )
  out$sensitivity_numeric_variance_available <- numeric_sensitivity
  out$smoothing_provenance_valid <- rep(
    facts$smoothing_provenance_valid,
    nrow(x)
  )
  out$smoothing_v_relation <- rep(facts$smoothing_v_relation, nrow(x))
  out$v_stale <- facts$v_stale_rows
  out$diag_severity <- severity
  out$diag_warnings <- warnings
  out$diag_errors <- errors
  out$diag_notes <- notes
  class(out) <- c("sitemix_diagnostics_row", class(out))
  out
}

.sm_diagnose_vcov <- function(x) {
  if (!.sm_has_v(x)) {
    .sm_diagnose_vcov_missing()
  }
  if (nrow(x) == 0L) {
    return(.sm_diagnose_vcov_empty())
  }

  facts <- .sm_uncertainty_facts(x)
  groups <- .sm_site_year_groups(x)
  rows <- lapply(groups, function(idx) {
    V <- x$V[[idx[[1]]]]
    mat <- (as.matrix(V) + t(as.matrix(V))) / 2
    values <- eigen(mat, symmetric = TRUE, only.values = TRUE)$values
    min_eig <- min(values)
    psd_tol <- .sm_psd_tolerance(mat)
    simplex <- .sm_diagnose_simplex_residual(V, mat)
    repeated <- .sm_diagnose_repeated_v_equal(x, idx)
    scale_compatible <- all(facts$estimate_vcov_scale_compatible_rows[idx])
    stale <- if (anyNA(facts$v_stale_rows[idx])) {
      NA
    } else {
      any(facts$v_stale_rows[idx])
    }
    census <- any(facts$zero_uncertainty_census_rows[idx]) &&
      all(facts$zero_uncertainty_census_rows[idx])
    v_valid <- min_eig >= -psd_tol && repeated &&
      !identical(simplex$ok, FALSE)
    notes <- character()
    if (!scale_compatible) notes <- c(notes, "estimate_vcov_scale_incompatible")
    if (identical(facts$smoothing_v_relation, "mixed")) {
      notes <- c(notes, "mixed_smoothing_vcov_scale_relation")
    }
    if (isTRUE(stale)) notes <- c(notes, "stale_matching_scale_vcov")
    if (identical(facts$smoothing_provenance_valid, FALSE)) {
      notes <- c(notes, "invalid_smoothing_provenance")
    }
    if (census) notes <- c(notes, "zero_uncertainty_census")
    severity <- if (!v_valid || isTRUE(stale) ||
        identical(facts$smoothing_provenance_valid, FALSE)) {
      "error"
    } else if (!scale_compatible ||
        identical(facts$smoothing_v_relation, "mixed")) {
      "warning"
    } else if (census) {
      "note"
    } else {
      "ok"
    }
    tibble::tibble(
      site_id = x$site_id[[idx[[1]]]],
      year = x$year[[idx[[1]]]],
      family = V$family,
      K = as.integer(nrow(mat)),
      indicator_order = list(V$indicator_order),
      matrix_rank = V$matrix_rank,
      min_eigenvalue = min_eig,
      psd_tol = psd_tol,
      psd_ok = min_eig >= -psd_tol,
      v_valid = v_valid,
      psd_repair = V$psd_repair,
      vcov_method = if (is.na(V$vcov_method)) NA_character_ else V$vcov_method,
      vcov_scale = V$vcov_scale,
      estimate_scale = V$estimate_scale,
      matrix_boundary_rule = V$matrix_boundary_rule,
      scalar_correction_rule = list(V$scalar_correction_rule),
      positive_support = V$positive_support,
      n_jt = V$n_jt,
      n_eff = V$n_eff,
      simplex_residual = simplex$residual,
      row_sum_zero_ok = simplex$ok,
      repeated_v_equal = repeated,
      zero_uncertainty_census = census,
      estimate_vcov_scale_compatible = scale_compatible,
      smoothing_provenance_valid = facts$smoothing_provenance_valid,
      smoothing_v_relation = facts$smoothing_v_relation,
      v_stale = stale,
      diag_severity = severity,
      diag_notes = paste(unique(notes), collapse = "; ")
    )
  })

  out <- vctrs::vec_rbind(!!!rows)
  class(out) <- c("sitemix_diagnostics_vcov", class(out))
  out
}

.sm_diagnose_vcov_empty <- function() {
  out <- tibble::tibble(
    site_id = character(),
    year = integer(),
    family = character(),
    K = integer(),
    indicator_order = list(),
    matrix_rank = integer(),
    min_eigenvalue = numeric(),
    psd_tol = numeric(),
    psd_ok = logical(),
    v_valid = logical(),
    psd_repair = character(),
    vcov_method = character(),
    vcov_scale = character(),
    estimate_scale = character(),
    matrix_boundary_rule = character(),
    scalar_correction_rule = list(),
    positive_support = integer(),
    n_jt = integer(),
    n_eff = numeric(),
    simplex_residual = numeric(),
    row_sum_zero_ok = logical(),
    repeated_v_equal = logical(),
    zero_uncertainty_census = logical(),
    estimate_vcov_scale_compatible = logical(),
    smoothing_provenance_valid = logical(),
    smoothing_v_relation = character(),
    v_stale = logical(),
    diag_severity = character(),
    diag_notes = character()
  )
  class(out) <- c("sitemix_diagnostics_vcov", class(out))
  out
}

.sm_diagnose_repeated_v_equal <- function(x, idx) {
  first <- x$V[[idx[[1]]]]
  all(vapply(idx, function(row) .sm_vcov_value_equal(first, x$V[[row]]), logical(1)))
}

.sm_diagnose_simplex_residual <- function(V, mat) {
  if (!identical(V$family, "multinomial")) {
    return(list(residual = NA_real_, ok = NA))
  }
  tol <- .sm_simplex_tolerance(mat)
  residual <- max(abs(as.vector(mat %*% rep(1, ncol(mat)))))
  list(residual = residual, ok = residual <= tol)
}

.sm_diagnose_cli_summary <- function(x, summary) {
  cli::cli_h2("sitemix_estimates diagnostics")
  # Repeated `i` names are cli information-bullet markers, not call arguments.
  # nolint start: duplicate_argument_linter.
  cli::cli_inform(c(
    "i" = "{summary$n_cells} cells | {summary$n_groups} groups | {summary$n_indicators} indicators | family = {attr(x, 'family', exact = TRUE)}",
    "i" = "{summary$n_flag_small_n} small-n rows | {summary$n_flag_zero_cell} zero-cell rows | {summary$n_flag_below_accountability} below-accountability rows",
    "i" = paste0(
      "Scalar uncertainty: finite={summary$scalar_uncertainty_finite}; ",
      "SE positive={summary$scalar_se_positive}; ",
      "indicator scales consistent={summary$indicator_scale_consistent}"
    ),
    "i" = paste0(
      "V present: {summary$v_present}; valid={summary$v_valid}; ",
      "estimate/V scales compatible=",
      "{summary$estimate_vcov_scale_compatible}; ",
      "PSD repairs: {summary$n_psd_repair_fired}"
    ),
    "i" = paste0(
      "Suppression: missing={summary$n_suppressed_missing}; ",
      "sensitivity={summary$n_suppression_sensitivity}; ",
      "role={summary$suppression_sensitivity_role}"
    ),
    "i" = paste0(
      "Smoothing: present={summary$smoothing_present}; ",
      "V relation={summary$smoothing_v_relation}; stale={summary$v_stale}; ",
      "diagnostic severity={summary$diag_severity}"
    )
  ))
  # nolint end
  invisible(TRUE)
}

#' @noRd
#' @export
format.sitemix_diagnostics_summary <- function(x, ...) {
  paste0("<sitemix_diagnostics_summary[", nrow(x), " x ", ncol(x), "]>")
}

#' @noRd
#' @export
print.sitemix_diagnostics_summary <- function(x, ...) {
  fields <- c(
    "n_cells", "n_groups", "n_indicators", "scalar_uncertainty_finite",
    "scalar_se_positive", "indicator_scale_consistent", "v_valid",
    "suppression_sensitivity_role", "v_stale", "diag_severity"
  )
  if (nrow(x) != 1L || !all(fields %in% names(x))) {
    print(tibble::as_tibble(x), ...)
    return(invisible(x))
  }
  cat(
    "sitemix_diagnostics_summary: ",
    x$n_cells[[1]],
    " cells | ",
    x$n_groups[[1]],
    " groups | ",
    x$n_indicators[[1]],
    " indicators | scalar finite=",
    x$scalar_uncertainty_finite[[1]],
    " SE positive=",
    x$scalar_se_positive[[1]],
    " scales consistent=",
    x$indicator_scale_consistent[[1]],
    " V valid=",
    x$v_valid[[1]],
    " sensitivity role=",
    x$suppression_sensitivity_role[[1]],
    " V stale=",
    x$v_stale[[1]],
    " severity=",
    x$diag_severity[[1]],
    "\n",
    sep = ""
  )
  print(tibble::as_tibble(x), ...)
  invisible(x)
}

#' @noRd
#' @export
format.sitemix_diagnostics_row <- function(x, ...) {
  paste0("<sitemix_diagnostics_row[", nrow(x), " x ", ncol(x), "]>")
}

#' @noRd
#' @export
print.sitemix_diagnostics_row <- function(x, ...) {
  if (!"diag_severity" %in% names(x)) {
    print(tibble::as_tibble(x), ...)
    return(invisible(x))
  }
  counts <- table(factor(x$diag_severity, levels = c("ok", "note", "warning", "error")))
  cat(
    "sitemix_diagnostics_row: ",
    nrow(x),
    " rows | ok=",
    unname(counts[["ok"]]),
    " note=",
    unname(counts[["note"]]),
    " warning=",
    unname(counts[["warning"]]),
    " error=",
    unname(counts[["error"]]),
    "\n",
    sep = ""
  )
  print(tibble::as_tibble(x), ...)
  invisible(x)
}

#' @noRd
#' @export
format.sitemix_diagnostics_vcov <- function(x, ...) {
  paste0("<sitemix_diagnostics_vcov[", nrow(x), " x ", ncol(x), "]>")
}

#' @noRd
#' @export
print.sitemix_diagnostics_vcov <- function(x, ...) {
  fields <- c("diag_severity", "psd_ok", "psd_repair", "vcov_scale")
  if (!all(fields %in% names(x))) {
    print(tibble::as_tibble(x), ...)
    return(invisible(x))
  }
  counts <- table(factor(
    x$diag_severity,
    levels = c("ok", "note", "warning", "error")
  ))
  cat(
    "sitemix_diagnostics_vcov: ",
    nrow(x),
    " matrices | PSD ok=",
    sum(x$psd_ok),
    "/",
    nrow(x),
    " | PSD repairs=",
    sum(x$psd_repair == "eigen_clip_tol"),
    " | scale=",
    paste(unique(x$vcov_scale), collapse = ","),
    " | note=",
    unname(counts[["note"]]),
    " | warning=",
    unname(counts[["warning"]]),
    " error=",
    unname(counts[["error"]]),
    "\n",
    sep = ""
  )
  print(tibble::as_tibble(x), ...)
  invisible(x)
}

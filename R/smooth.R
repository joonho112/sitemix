# Variance smoothing helper -------------------------------------------------

#' Compare reported standard errors with a fitted variance model
#'
#' @encoding UTF-8
#'
#' @description
#' Fit a regression to the logarithms of the estimated variances across
#' rows. By default, the result puts \code{se_smoothed} beside \code{se}
#' so you can compare the two standard errors (SEs). Point estimates
#' stay fixed.
#'
#' This experimental generalized variance function is intended for
#' sensitivity analysis. Small samples alone do not establish that
#' smoothing will improve precision, interval coverage or a subsequent
#' analysis. The model describes variance estimates. It does not fit a
#' Fay--Herriot model or estimate posterior means for the sites.
#'
#' @details
#' \strong{What can change?} In the example, the working variance on
#' the arcsine scale is already \eqn{1/(4n)}. Its logarithm is a linear
#' function of \eqn{\log n} with slope \eqn{-1}. The fitted and original
#' SEs therefore agree up to rounding. Agreement here tells us little
#' about the accuracy of either SE.
#'
#' The model uses only observed rows with a finite, positive
#' denominator and a finite, positive SE in the selected column. A census
#' with zero sampling SE contributes no row to this regression. Both
#' fitting and prediction use the same eligible rows. In the example,
#' all 50 sites qualify by default. Only 27 qualify with
#' \code{scope = "tier2"}, too few for the default \code{min_rows}.
#'
#' \strong{How is the variance fitted?} Write \code{log_var} for the
#' logarithm of the squared SE and \code{log_n} for the logarithm of
#' the denominator. The default formula is \code{log_var ~ log_n}.
#' For \code{method = "gam"}, the default replaces \code{log_n} with
#' \code{s(log_n)}. The package requests restricted maximum likelihood
#' (\code{method = "REML"}) in \code{mgcv::gam()}. The default Gaussian
#' model uses an identity link. Check any fitting warnings even when a
#' model is returned.
#'
#' Only \code{scale = "se_raw"} adds \code{offset(p_offset)} to either
#' default formula. Choosing \code{scale = "se"} with untransformed
#' estimates leaves the offset out, even when the two input SE columns
#' agree. The offset is \code{log(p_star * (1 - p_star))}. Use
#' \code{theta_raw} for \code{p_star} in the interior. At a flagged
#' boundary, the function uses the Wilson center
#' \eqn{(C+z^2/2)/(n+z^2)}, where \eqn{C} counts cases and
#' \eqn{z} is \code{qnorm(0.975)}. It keeps the result away from zero
#' and one at machine precision. A finite-population correction already
#' in the input SE enters the response. The default formula adds no
#' further term for that correction.
#'
#' With \code{bias_correct = TRUE}, the fitted SE is
#' \eqn{\sqrt{\exp(\hat\eta + \hat\sigma^2/2)}}, where
#' \eqn{\hat\eta} is the predicted log variance including any offset.
#' The residual variance is \code{sigma(fit)^2} for a linear model or
#' \code{summary(fit)$scale} for a GAM. Under normal log-scale errors
#' with constant variance, the result estimates the square root of the
#' conditional mean of the variance inputs. This calculation treats the
#' fitted parameters as fixed. It does not ensure an unbiased estimate
#' of the true sampling variance. Reconsider the correction if the
#' error distribution or variance changes.
#'
#' \strong{Warnings and errors.}
#' \describe{
#'   \item{\code{sitemix_warning_smoother_skipped}}{Fewer than
#'     \code{min_rows} rows qualify. The alternative SE and method columns
#'     copy the inputs. The call skips the fit even with
#'     \code{overwrite = TRUE}. It adds no new pre-smoothing values,
#'     residuals or fitted model.}
#'   \item{\code{sitemix_warning_smoother_multi_year_default}}{Eligible
#'     rows span several years and \code{by = NULL}.}
#'   \item{\code{sitemix_warning_unexpected_slope}}{For a loglinear fit
#'     to \code{se} with only arcsine or Anscombe-arcsine rows eligible,
#'     the finite coefficient of \code{log_n} differs from \eqn{-1} by
#'     more than 0.15.}
#'   \item{\code{sitemix_warning_raw_scale_smoothing}}{The first request
#'     for \code{scale = "se_raw"} after loading the package. Check the
#'     rate term if you supply your own formula.}
#' }
#' \code{sitemix_error_invalid_smoothing_flag} means that a logical
#' argument was not a single \code{TRUE} or \code{FALSE}.
#' A fit must use all eligible rows, have full rank and positive residual
#' degrees of freedom, and yield finite coefficients, residuals and
#' predictions. A GAM must also report convergence.
#'
#' @param x A \code{sitemix_estimates} table from [sm_estimate()] or
#'   one of its wrappers. Start from the original estimates. Refit
#'   objects saved by version 0.3.1 from their inputs. Rows with missing
#'   estimates due to suppression can stay in the table. The function
#'   rejects the whole table if it contains rows from a suppression
#'   sensitivity analysis. Fit the variance model before that analysis.
#' @param method Use \code{"loglinear"} (default) for \code{stats::lm()}
#'   or \code{"gam"} for a generalized additive model. The latter requires
#'   the optional package \code{mgcv}.
#' @param scale Select \code{"se"} (default) for the SE on each row's
#'   \code{estimate_scale} or \code{"se_raw"} for the SE of the proportion.
#'   With \code{estimate_scale = "none"}, both are in proportion units.
#' @param scope Use \code{"all"} (default) for every eligible row or
#'   \code{"tier2"} to restrict the fit to \eqn{11 \le n \le 29}{11 <= n <= 29}.
#'   This range is fixed. It ignores the reporting threshold
#'   (\code{accountability_n}) and the flag that depends on it
#'   (\code{flag_below_accountability}). The Tier 2 definition in
#'   [sm_suppression_report()] depends on the reporting threshold.
#' @param by Distinct column names, or \code{NULL} (default) to pool
#'   rows across years. The default formula adds a fixed effect for
#'   each named column, treated as a factor. For example,
#'   \code{by = "year"} adds year effects to one model. For separate
#'   fits, call the function on each year's data.
#' @param formula A formula with \code{log_var} on the left, or
#'   \code{NULL} (default) for the model in \emph{Details}. Available
#'   columns are \code{log_var}, \code{log_n}, \code{n}, \code{theta_raw},
#'   \code{p_offset} and factors named \code{by_1}, \code{by_2} and so on
#'   in the order supplied to \code{by}. Include desired factors explicitly.
#'   For \code{se_raw}, include \code{offset(p_offset)} or another term
#'   for the rate. Ordinary formula operators and \code{offset()} are
#'   allowed. GAM formulas also allow \code{s()}, \code{te()}, \code{ti()}
#'   and \code{t2()}.
#' @param bias_correct If \code{TRUE} (default), add half the estimated
#'   residual variance before applying the exponential function. If \code{FALSE}, omit
#'   this term. This choice is separate from \code{bias_correction} in
#'   [sm_estimate()].
#' @param min_n An additional lower limit on \code{n}, inclusive.
#'   Supply one finite number of at least 1, or \code{NULL} (default).
#' @param min_rows Minimum number of eligible rows required to fit.
#'   Supply one whole number of at least 2. The default is \code{50L}.
#' @param overwrite Leave at \code{FALSE} (default) to keep both SE
#'   columns. With \code{TRUE}, a successful fit also replaces the
#'   selected SE on eligible rows. Replacing \code{se} leaves
#'   \code{se_raw} unchanged, even for untransformed estimates.
#'   Replacing \code{se_raw} also updates \code{se} on rows with
#'   \code{estimate_scale = "none"}. See \emph{Value} for the effect
#'   on covariance matrices and subsequent analyses.
#' @param return_diagnostics If \code{TRUE}, keep the residuals and
#'   fitted model after a successful fit. The default is \code{FALSE}.
#' @param ... Additional arguments to \code{stats::lm()} or
#'   \code{mgcv::gam()}, according to \code{method}.
#'
#' @return A \code{sitemix_estimates} tibble with the same rows and
#'   point estimates as \code{x}. The function adds or updates the
#'   following columns.
#'   \describe{
#'     \item{\code{se_smoothed} or \code{se_raw_smoothed}}{The fitted
#'       alternative for \code{se} or \code{se_raw}, respectively.
#'       Ineligible rows keep their input SE.}
#'     \item{\code{var_method_smoothed}}{Fitted rows add
#'       \code{" + gvf_smooth_loglinear"} or \code{" + gvf_smooth_gam"}
#'       to the original method. Other rows keep \code{var_method}.
#'       Whenever
#'       an overwrite replaces \code{se}, it also updates
#'       \code{var_method}. This includes a replacement of \code{se_raw}
#'       on rows with \code{estimate_scale = "none"}. On transformed
#'       rows, replacing \code{se_raw} leaves \code{se} and
#'       \code{var_method} unchanged.}
#'     \item{\code{se_pre_smoothing}, \code{se_raw_pre_smoothing}}{
#'       Each overwritten column is saved immediately before its most
#'       recent replacement. Keep the initial estimates separately if
#'       you fit more than once.}
#'     \item{\code{residual_log_var}}{With \code{return_diagnostics = TRUE},
#'       a completed fit adds residuals on fitted rows and \code{NA}
#'       elsewhere. The \code{smoother_fit} attribute holds the model.}
#'   }
#'
#'   Covariance matrices and finite-population information stay unchanged.
#'   If any eligible row has a \code{V} matrix on the selected scale,
#'   an attempted overwrite raises \code{sitemix_error_smoothing_v_stale}
#'   because the diagonal could disagree with the new SE. A matrix on
#'   another scale can remain in the table. Use the original SEs to
#'   interpret that matrix.
#'
#'   For published margins, [sm_frechet_envelope()] uses the current
#'   \code{se_raw} for the D1b independence diagonal, pairwise covariance
#'   ranges and covariance scenarios. Replacing only \code{se} has no
#'   effect on these results. D1a uses the original proportions and
#'   common denominator regardless of smoothing.
#'
#'   Two attributes describe completed and skipped fits.
#'   \code{smoother_fit_summary} records status, method, formula, number
#'   of eligible rows and the relation to \code{V}. After a fit it also
#'   reports rank, convergence, prediction checks and model summaries.
#'   \code{smoothing} records settings, the alternative column, eligible
#'   row indices and \code{v}. Its \code{v$relation} is \code{"absent"},
#'   \code{"matching"}, \code{"incompatible"} or \code{"mixed"}.
#'   Its \code{v$matrix_effect} records whether matrices were absent or
#'   retained unchanged. For reporting, use \code{as.data.frame()} before
#'   renaming columns or combining results.
#'
#' @references
#' Wood, S. N. (2017). \emph{Generalized Additive Models: An
#' Introduction with R} (2nd ed.). Chapman and Hall/CRC.
#'
#' @seealso
#' [sm_estimate()] for the original estimates, [sm_plot_smoothing()] to
#' plot the original and smoothed SEs, [sm_diagnose()] for checks on their
#' uncertainty and \code{mgcv::gam()} for the GAM fit.
#'
#' \code{vignette("a7-variance-smoothing-and-frechet", package = "sitemix")}
#' gives a worked example. See
#' \code{vignette("m6-variance-smoothing-theory", package = "sitemix")}
#' for assumptions and simulation results.
#'
#' @examples
#' library(sitemix)
#' est <- sm_estimate(
#'   subset(prek_sim, year == 2024),
#'   family = "binomial",
#'   indicator = "frpm",
#'   vst = "none"
#' )
#'
#' # The model predicts the SE from the number of students. S003 and S005 both have
#' # eight, so they receive the same smoothed SE.
#' smoothed <- sm_smooth_variance(est)
#' subset(
#'   smoothed,
#'   site_id %in% c("S003", "S005"),
#'   select = c(site_id, n, theta_raw, se, se_smoothed)
#' )
#' @family smoothing
#' @export
sm_smooth_variance <- function(
  x,
  method = c("loglinear", "gam"),
  scale = c("se", "se_raw"),
  scope = c("all", "tier2"),
  by = NULL,
  formula = NULL,
  bias_correct = TRUE,
  min_n = NULL,
  min_rows = 50L,
  overwrite = FALSE,
  return_diagnostics = FALSE,
  ...
) {
  .sm_validate_smooth_x(x)
  if (any(.sm_is_suppression_sensitivity_row(x))) {
    .sm_abort_argument(
      "Suppression-sensitivity rows are excluded from variance smoothing.",
      class = "sitemix_error_suppression_sensitivity_excluded",
      call = NULL,
      expected = "identified or suppressed-missing rows only",
      actual = "non-identified variance sensitivity present",
      fix = "Smooth an identified estimates object; consume separated sensitivity fields only in a dedicated sensitivity analysis."
    )
  }
  method <- .sm_public_choice(method, c("loglinear", "gam"), "method", "sitemix_error_invalid_smoothing_method")
  scale <- .sm_public_choice(scale, c("se", "se_raw"), "scale", "sitemix_error_invalid_smoothing_scale")
  scope <- .sm_public_choice(scope, c("all", "tier2"), "scope", "sitemix_error_invalid_smoothing_scope")
  by <- .sm_validate_smoothing_by(by, x)
  bias_correct <- .sm_validate_smoothing_flag(bias_correct, "bias_correct")
  overwrite <- .sm_validate_smoothing_flag(overwrite, "overwrite")
  return_diagnostics <- .sm_validate_smoothing_flag(return_diagnostics, "return_diagnostics")
  min_rows <- .sm_validate_smoothing_min_rows(min_rows)
  min_n <- .sm_validate_smoothing_min_n(min_n)
  .sm_validate_smoothing_formula(formula)

  model_formula <- formula %||% .sm_smoothing_default_formula(method, scale, by)
  .sm_validate_smoothing_model_formula(model_formula, by = by, method = method)

  if (identical(method, "gam") && !requireNamespace("mgcv", quietly = TRUE)) {
    .sm_abort_argument(
      "`method = \"gam\"` requires the optional `mgcv` package.",
      class = "sitemix_error_smoother_gam_unavailable",
      call = NULL,
      expected = "installed `mgcv` package",
      actual = "package not available",
      fix = "Install `mgcv` or use `method = \"loglinear\"`."
    )
  }
  if (identical(scale, "se_raw")) {
    .sm_warn_raw_scale_smoothing()
  }

  out <- x
  selected <- out[[scale]]
  eligible <- .sm_smoothing_eligible_rows(out, selected, scope = scope, min_n = min_n)
  v_fact <- .sm_smoothing_v_fact(out, scale = scale, eligible = eligible)
  .sm_warn_smoother_multi_year_default(out, eligible = eligible, by = by)
  if (sum(eligible) < min_rows) {
    target_column <- .sm_smoothing_target_column(scale)
    out[[target_column]] <- selected
    out$var_method_smoothed <- out$var_method
    attr(out, "smoother_fit_summary") <- .sm_smoother_summary_skipped(
      method = method,
      scale = scale,
      scope = scope,
      n_fit = sum(eligible),
      min_rows = min_rows,
      model_formula = model_formula,
      target_column = target_column,
      v_fact = v_fact
    )
    attr(out, "smoothing") <- .sm_smoothing_provenance(
      method = method,
      scale = scale,
      scope = scope,
      by = by,
      min_n = min_n,
      min_rows = min_rows,
      bias_correct = bias_correct,
      overwrite = overwrite,
      model_formula = model_formula,
      eligible = eligible,
      target_column = target_column,
      v_fact = v_fact,
      status = "skipped"
    )
    .sm_warn(
      "Variance smoothing skipped because too few eligible rows were available.",
      class = "sitemix_warning_smoother_skipped",
      call = NULL,
      expected = paste0("at least ", min_rows, " eligible rows"),
      actual = paste0(sum(eligible), " eligible rows"),
      fix = "Lower `min_rows`, widen `scope`, or use unsmoothed SEs."
    )
    out <- .sm_record_smoothing_candidate(out, target_column)
    validate.sitemix_estimates(out)
    return(out)
  }

  .sm_abort_matching_v_overwrite(
    x = out,
    scale = scale,
    overwrite = overwrite,
    v_fact = v_fact
  )

  fit_data <- .sm_smoothing_fit_data(out, selected, eligible = eligible, by = by)
  fit <- tryCatch(
    .sm_smoothing_fit(
      fit_data = fit_data,
      method = method,
      model_formula = model_formula,
      ...
    ),
    error = function(error) {
      if (inherits(error, "sitemix_error")) {
        stop(error)
      }
      .sm_abort_smoothing_fit(
        "The GVF/log-variance model could not be fit.",
        actual = conditionMessage(error),
        model_formula = model_formula
      )
    }
  )
  fit_fact <- .sm_validate_smoothing_fit(
    fit,
    method = method,
    n_expected = nrow(fit_data),
    model_formula = model_formula
  )
  pred <- tryCatch(
    .sm_smoothing_predict(fit, fit_data = fit_data, method = method),
    error = function(error) {
      if (inherits(error, "sitemix_error")) {
        stop(error)
      }
      .sm_abort_argument(
        "The GVF/log-variance model could not produce predictions.",
        class = "sitemix_error_smoother_prediction",
        call = NULL,
        expected = paste0(nrow(fit_data), " finite numeric predictions"),
        actual = conditionMessage(error),
        fix = "Inspect the model specification and prediction method; no fallback is applied.",
        formula = paste(deparse(model_formula), collapse = " ")
      )
    }
  )
  pred_fact <- .sm_validate_smoothing_prediction(
    pred,
    n_expected = nrow(fit_data),
    model_formula = model_formula
  )
  correction <- if (isTRUE(bias_correct)) {
    .sm_smoothing_bias_correction(fit, method = method, model_formula = model_formula)
  } else {
    0
  }
  fitted_log_var <- pred + correction
  candidate <- sqrt(exp(fitted_log_var))
  .sm_validate_smoothed_values(
    candidate,
    n_expected = sum(eligible),
    model_formula = model_formula
  )
  smoothed <- selected
  smoothed[eligible] <- candidate

  target_column <- .sm_smoothing_target_column(scale)
  out[[target_column]] <- smoothed
  out$var_method_smoothed <- .sm_smoothing_var_method(
    out$var_method,
    smooth_rows = eligible,
    method = method
  )
  out <- .sm_apply_smoothing_overwrite(
    out = out,
    selected = selected,
    smoothed = smoothed,
    smooth_rows = eligible,
    scale = scale,
    overwrite = overwrite
  )
  if (isTRUE(return_diagnostics)) {
    residuals <- rep(NA_real_, nrow(out))
    residuals[eligible] <- stats::residuals(fit)
    out$residual_log_var <- residuals
    attr(out, "smoother_fit") <- fit
  }
  fit_summary <- .sm_smoother_summary(
    fit = fit,
    method = method,
    scale = scale,
    scope = scope,
    n_fit = sum(eligible),
    min_rows = min_rows,
    bias_correct = bias_correct,
    overwrite = overwrite,
    model_formula = model_formula,
    target_column = target_column,
    fit_fact = fit_fact,
    pred_fact = pred_fact,
    v_fact = v_fact
  )
  .sm_warn_unexpected_slope(fit_summary, out, eligible = eligible)
  attr(out, "smoother_fit_summary") <- fit_summary
  attr(out, "smoothing") <- .sm_smoothing_provenance(
    method = method,
    scale = scale,
    scope = scope,
    by = by,
    min_n = min_n,
    min_rows = min_rows,
    bias_correct = bias_correct,
    overwrite = overwrite,
    model_formula = model_formula,
    eligible = eligible,
    target_column = target_column,
    v_fact = v_fact,
    status = "fit"
  )

  out <- .sm_record_smoothing_candidate(out, target_column)
  validate.sitemix_estimates(out)
  out
}

.sm_validate_smooth_x <- function(x) {
  if (!inherits(x, "sitemix_estimates")) {
    .sm_abort_input(
      "`x` must be a `sitemix_estimates` object.",
      class = "sitemix_error_input_class",
      expected = "sitemix_estimates",
      actual = paste(class(x), collapse = "/"),
      fix = "Create estimates with `sm_estimate()` or `sm_estimate_from_aggregates()`."
    )
  }
  .sm_require_design(x)
  validate.sitemix_estimates(x)
  invisible(TRUE)
}

.sm_validate_smoothing_by <- function(by, x) {
  if (is.null(by)) {
    return(NULL)
  }
  if (!is.character(by) || length(by) == 0L || anyNA(by) || any(by == "") || anyDuplicated(by)) {
    .sm_abort_argument(
      "`by` must be NULL or distinct column names.",
      class = "sitemix_error_invalid_smoothing_by",
      expected = "NULL or distinct column names",
      actual = as.character(by),
      fix = "Use columns present in `x`."
    )
  }
  missing <- setdiff(by, names(x))
  if (length(missing) > 0L) {
    .sm_abort_argument(
      "`by` columns must exist in `x`.",
      class = "sitemix_error_invalid_smoothing_by",
      expected = by,
      actual = names(x),
      fix = paste0("Missing: ", .sm_cli_collapse(missing, quote = TRUE), ".")
    )
  }
  by
}

.sm_validate_smoothing_flag <- function(x, arg) {
  if (!is.logical(x) || length(x) != 1L || is.na(x)) {
    .sm_abort_argument(
      paste0("`", arg, "` must be TRUE or FALSE."),
      class = "sitemix_error_invalid_smoothing_flag",
      expected = c("TRUE", "FALSE"),
      actual = paste(class(x), collapse = "/"),
      location = list(argument = arg),
      fix = "Pass a scalar logical value."
    )
  }
  x
}

.sm_validate_smoothing_min_rows <- function(min_rows) {
  issue <- .sm_integer_scalar_issue(min_rows, minimum = 2L)
  if (!is.null(issue)) {
    .sm_abort_argument(
      paste0("`min_rows` must be an integer scalar of at least 2 (", issue, ")."),
      class = "sitemix_error_invalid_smoothing_min_rows",
      expected = "integer min_rows >= 2",
      actual = .sm_integer_actual(min_rows),
      fix = "Use a whole-number fitting threshold such as 50L."
    )
  }
  as.integer(min_rows)
}

.sm_validate_smoothing_min_n <- function(min_n) {
  if (is.null(min_n)) {
    return(NULL)
  }
  if (!is.numeric(min_n) || length(min_n) != 1L || is.na(min_n) || !is.finite(min_n) || min_n < 1) {
    .sm_abort_argument(
      "`min_n` must be NULL or a positive finite number.",
      class = "sitemix_error_invalid_min_n",
      expected = "NULL or min_n >= 1",
      actual = as.character(min_n),
      fix = "Use a positive denominator threshold."
    )
  }
  as.numeric(min_n)
}

.sm_validate_smoothing_formula <- function(formula) {
  if (!is.null(formula) && !inherits(formula, "formula")) {
    .sm_abort_argument(
      "`formula` must be NULL or a formula.",
      class = "sitemix_error_invalid_smoothing_formula",
      expected = "NULL or formula",
      actual = paste(class(formula), collapse = "/"),
      fix = "Pass a model formula such as `log_var ~ log_n`."
    )
  }
  invisible(TRUE)
}

.sm_validate_smoothing_model_formula <- function(formula, by, method) {
  if (length(formula) != 3L ||
      !is.symbol(formula[[2L]]) ||
      !identical(as.character(formula[[2L]]), "log_var")) {
    .sm_abort_argument(
      "The smoothing formula must have `log_var` as its exact left-hand side.",
      class = "sitemix_error_invalid_smoothing_formula",
      expected = "log_var ~ ...",
      actual = paste(deparse(formula), collapse = " "),
      fix = "Use `log_var` as the response; choose predictors on the right-hand side only."
    )
  }

  allowed_variables <- c(
    "log_var", "log_n", "n", "theta_raw", "p_offset",
    paste0("by_", seq_along(by))
  )
  variables <- all.vars(formula)
  unsupported_variables <- setdiff(variables, allowed_variables)
  if (length(unsupported_variables) > 0L) {
    .sm_abort_argument(
      "The smoothing formula refers to unsupported data variables.",
      class = "sitemix_error_invalid_smoothing_formula",
      expected = allowed_variables,
      actual = unsupported_variables,
      fix = "Use only documented helper variables and generated `by_*` factor terms."
    )
  }

  allowed_calls <- c("~", "+", "-", "*", "/", ":", "^", "(", "offset")
  if (identical(method, "gam")) {
    allowed_calls <- c(allowed_calls, "s", "te", "ti", "t2")
  }
  calls <- unique(.sm_smoothing_formula_calls(formula))
  unsupported_calls <- setdiff(calls, allowed_calls)
  if (length(unsupported_calls) > 0L) {
    .sm_abort_argument(
      "The smoothing formula contains unsupported functions or operators.",
      class = "sitemix_error_invalid_smoothing_formula",
      expected = allowed_calls,
      actual = unsupported_calls,
      fix = "Use ordinary model terms, `offset()`, and documented GAM smooth terms only."
    )
  }

  invisible(TRUE)
}

.sm_smoothing_formula_calls <- function(expression) {
  if (!is.call(expression)) {
    return(character())
  }
  head <- expression[[1L]]
  name <- if (is.symbol(head)) as.character(head) else "<computed-call>"
  children <- unlist(
    lapply(as.list(expression)[-1L], .sm_smoothing_formula_calls),
    use.names = FALSE
  )
  c(name, children)
}

.sm_smoothing_target_column <- function(scale) {
  if (identical(scale, "se")) "se_smoothed" else "se_raw_smoothed"
}

.sm_smoothing_expected_vcov_scale <- function(estimate_scale, scale) {
  if (identical(scale, "se_raw")) {
    return(rep("raw", length(estimate_scale)))
  }
  unname(c(
    none = "raw",
    arcsine = "arcsine_delta",
    arcsine_anscombe = "arcsine_delta",
    logit = "logit_delta"
  )[estimate_scale])
}

.sm_smoothing_v_fact <- function(x, scale, eligible) {
  expected <- .sm_smoothing_expected_vcov_scale(x$estimate_scale, scale)
  if (!"V" %in% names(x)) {
    return(list(
      present = FALSE,
      relation = "absent",
      expected_scales = unique(expected[eligible]),
      actual_scales = character(),
      matching_rows = integer(),
      incompatible_rows = integer(),
      matrix_effect = "absent"
    ))
  }

  actual <- vapply(x$V, function(value) value$vcov_scale, character(1))
  matching <- eligible & !is.na(expected) & actual == expected
  incompatible <- eligible & !matching
  relation <- if (any(matching) && any(incompatible)) {
    "mixed"
  } else if (any(matching)) {
    "matching"
  } else {
    "incompatible"
  }
  list(
    present = TRUE,
    relation = relation,
    expected_scales = unique(expected[eligible]),
    actual_scales = unique(actual[eligible]),
    matching_rows = which(matching),
    incompatible_rows = which(incompatible),
    matrix_effect = "unchanged"
  )
}

.sm_abort_matching_v_overwrite <- function(x, scale, overwrite, v_fact) {
  if (!isTRUE(overwrite) || !isTRUE(v_fact$present) || length(v_fact$matching_rows) == 0L) {
    return(invisible(FALSE))
  }
  first <- v_fact$matching_rows[[1L]]
  .sm_abort_argument(
    "Cannot overwrite scalar SEs while retaining a matching-scale `V` matrix.",
    class = "sitemix_error_smoothing_v_stale",
    expected = "append-only smoothing or an approved matrix rebuild policy",
    actual = paste0(
      "scale = \"", scale, "\"; ", length(v_fact$matching_rows),
      " eligible rows have matching V"
    ),
    row_identity = .sm_row_identity(x, first),
    fix = "Use `overwrite = FALSE`, or remove/rebuild `V` before requesting overwrite.",
    scale = scale,
    n_matching = length(v_fact$matching_rows),
    expected_scales = v_fact$expected_scales,
    vcov_scales = v_fact$actual_scales
  )
}

.sm_warn_unexpected_slope <- function(fit_summary, x, eligible, threshold = 0.15) {
  if (!is.data.frame(fit_summary) || nrow(fit_summary) != 1L) {
    return(invisible(FALSE))
  }
  if (!identical(fit_summary$method[[1]], "loglinear") ||
      !identical(fit_summary$scale[[1]], "se")) {
    return(invisible(FALSE))
  }
  eligible_scales <- unique(x$estimate_scale[eligible])
  if (length(eligible_scales) == 0L ||
      !all(eligible_scales %in% c("arcsine", "arcsine_anscombe"))) {
    return(invisible(FALSE))
  }
  slope_from_minus_one <- fit_summary$slope_from_minus_one[[1]]
  if (!is.finite(slope_from_minus_one) || abs(slope_from_minus_one) <= threshold) {
    return(invisible(FALSE))
  }
  slope_log_n <- fit_summary$slope_log_n[[1]]
  .sm_warn(
    "Loglinear arcsine variance smoothing found an unexpected denominator slope.",
    class = "sitemix_warning_unexpected_slope",
    expected = "loglinear arcsine slope near -1 (|slope_from_minus_one| <= 0.15)",
    actual = paste0(
      "slope_log_n = ", signif(slope_log_n, 6),
      "; slope_from_minus_one = ", signif(slope_from_minus_one, 6)
    ),
    fix = "Inspect `smoother_fit_summary`, use unsmoothed SEs, or change the smoothing specification.",
    slope_log_n = slope_log_n,
    slope_from_minus_one = slope_from_minus_one,
    threshold = threshold
  )
  invisible(TRUE)
}

.sm_smoothing_eligible_rows <- function(x, selected, scope, min_n) {
  eligible <- !x$flag_suppressed &
    is.finite(selected) &
    selected > 0 &
    is.finite(x$n) &
    x$n > 0
  if (identical(scope, "tier2")) {
    eligible <- eligible & x$n >= 11L & x$n <= 29L
  }
  if (!is.null(min_n)) {
    eligible <- eligible & x$n >= min_n
  }
  eligible
}

.sm_smoothing_offset_p <- function(theta_raw, n, flag_zero_cell, z = stats::qnorm(0.975)) {
  .sm_check_probability(theta_raw, allow_boundary = TRUE)
  .sm_check_positive_n(n)
  if (!is.logical(flag_zero_cell) || length(flag_zero_cell) != length(theta_raw) || anyNA(flag_zero_cell)) {
    .sm_abort_estimate(
      "`flag_zero_cell` must be a logical vector aligned with `theta_raw`.",
      class = "sitemix_error_estimate_var_method",
      expected = "logical vector without missing values",
      actual = paste(class(flag_zero_cell), collapse = "/"),
      fix = "Use validated `sitemix_estimates` output before smoothing."
    )
  }

  p <- theta_raw
  boundary <- flag_zero_cell & (p <= 0 | p >= 1)
  if (any(boundary)) {
    z2 <- z^2
    p[boundary] <- (p[boundary] + z2 / (2 * n[boundary])) / (1 + z2 / n[boundary])
  }
  pmin(1 - .Machine$double.eps, pmax(.Machine$double.eps, p))
}

.sm_smoothing_fit_data <- function(x, selected, eligible, by) {
  p_offset <- .sm_smoothing_offset_p(
    theta_raw = x$theta_raw[eligible],
    n = x$n[eligible],
    flag_zero_cell = x$flag_zero_cell[eligible]
  )
  fit_data <- data.frame(
    log_var = log(selected[eligible]^2),
    log_n = log(x$n[eligible]),
    n = as.numeric(x$n[eligible]),
    theta_raw = x$theta_raw[eligible],
    p_offset = log(p_offset * (1 - p_offset)),
    stringsAsFactors = FALSE
  )
  for (i in seq_along(by)) {
    fit_data[[paste0("by_", i)]] <- factor(x[[by[[i]]]][eligible])
  }
  fit_data
}

.sm_smoothing_default_formula <- function(method, scale, by) {
  by_terms <- if (length(by) > 0L) paste0("by_", seq_along(by)) else character()
  rhs <- if (identical(method, "gam")) "s(log_n)" else "log_n"
  if (identical(scale, "se_raw")) {
    rhs <- paste(rhs, "offset(p_offset)", sep = " + ")
  }
  if (length(by_terms) > 0L) {
    rhs <- paste(c(rhs, by_terms), collapse = " + ")
  }
  stats::as.formula(paste("log_var ~", rhs))
}

.sm_smoothing_fit <- function(fit_data, method, model_formula, ...) {
  if (identical(method, "gam")) {
    mgcv::gam(model_formula, data = fit_data, method = "REML", ...)
  } else {
    stats::lm(model_formula, data = fit_data, ...)
  }
}

.sm_smoothing_predict <- function(fit, fit_data, method) {
  pred <- stats::predict(fit, newdata = fit_data, type = "response")
  as.numeric(pred)
}

.sm_validate_smoothing_fit <- function(fit, method, n_expected, model_formula) {
  coefficients <- tryCatch(stats::coef(fit), error = function(error) numeric())
  model_rank <- fit$rank %||% NA_integer_
  residual_df <- tryCatch(stats::df.residual(fit), error = function(error) NA_real_)
  residuals <- tryCatch(stats::residuals(fit), error = function(error) numeric())
  n_observed <- tryCatch(stats::nobs(fit), error = function(error) NA_integer_)
  converged <- if (identical(method, "gam")) isTRUE(fit$converged) else inherits(fit, "lm")
  full_rank <- length(model_rank) == 1L &&
    is.finite(model_rank) &&
    identical(as.integer(model_rank), as.integer(length(coefficients))) &&
    length(coefficients) > 0L &&
    all(is.finite(coefficients))

  problems <- character()
  if (!identical(as.integer(n_observed), as.integer(n_expected))) {
    problems <- c(problems, "fitted-row count differs from eligible-row count")
  }
  if (!isTRUE(full_rank)) {
    problems <- c(problems, "model matrix is rank-deficient or coefficients are non-finite")
  }
  if (length(residual_df) != 1L || !is.finite(residual_df) || residual_df <= 0) {
    problems <- c(problems, "residual degrees of freedom are not positive")
  }
  if (!isTRUE(converged)) {
    problems <- c(problems, "fit did not converge")
  }
  if (length(residuals) != n_expected || any(!is.finite(residuals))) {
    problems <- c(problems, "fit residuals are missing or non-finite")
  }
  if (length(problems) > 0L) {
    .sm_abort_smoothing_fit(
      "The GVF/log-variance fit failed validity checks.",
      actual = unique(problems),
      model_formula = model_formula
    )
  }

  list(
    rank = as.integer(model_rank),
    n_coefficients = as.integer(length(coefficients)),
    residual_df = as.numeric(residual_df),
    converged = converged,
    full_rank = full_rank
  )
}

.sm_abort_smoothing_fit <- function(message, actual, model_formula) {
  .sm_abort_argument(
    message,
    class = "sitemix_error_smoother_fit",
    expected = "identifiable full-rank fit with positive residual df, convergence, and finite residuals",
    actual = actual,
    fix = "Simplify the formula, increase eligible rows, or use unsmoothed SEs.",
    formula = paste(deparse(model_formula), collapse = " ")
  )
}

.sm_validate_smoothing_prediction <- function(pred, n_expected, model_formula) {
  valid_type <- is.numeric(pred) && is.null(dim(pred))
  valid_length <- length(pred) == n_expected
  valid_finite <- valid_length && all(is.finite(pred))
  if (!valid_type || !valid_length || !valid_finite) {
    .sm_abort_argument(
      "The GVF/log-variance model returned invalid predictions.",
      class = "sitemix_error_smoother_prediction",
      expected = paste0(n_expected, " finite numeric predictions"),
      actual = paste0(
        "type = ", paste(class(pred), collapse = "/"),
        "; length = ", length(pred),
        "; all_finite = ", valid_finite
      ),
      fix = "Inspect the model specification and prediction method; no fallback is applied.",
      formula = paste(deparse(model_formula), collapse = " ")
    )
  }
  list(
    prediction_n = as.integer(length(pred)),
    prediction_finite = TRUE
  )
}

.sm_validate_smoothed_values <- function(values, n_expected, model_formula) {
  if (!is.numeric(values) ||
      length(values) != n_expected ||
      any(!is.finite(values)) ||
      any(values < 0)) {
    .sm_abort_argument(
      "Back-transformed GVF predictions are non-finite or negative.",
      class = "sitemix_error_smoother_prediction",
      expected = paste0(n_expected, " finite non-negative standard errors"),
      actual = paste0(
        "length = ", length(values),
        "; non_finite = ", sum(!is.finite(values)),
        "; negative = ", sum(values < 0, na.rm = TRUE)
      ),
      fix = "Revise the formula or disable smoothing; no fallback is applied.",
      formula = paste(deparse(model_formula), collapse = " ")
    )
  }
  invisible(TRUE)
}

.sm_smoothing_bias_correction <- function(fit, method, model_formula) {
  if (identical(method, "gam")) {
    sigma2 <- tryCatch(summary(fit)$scale, error = function(e) NA_real_)
  } else {
    sigma2 <- tryCatch(stats::sigma(fit)^2, error = function(e) NA_real_)
  }
  if (length(sigma2) != 1L || is.na(sigma2) || !is.finite(sigma2) || sigma2 < 0) {
    .sm_abort_smoothing_fit(
      "The GVF/log-variance fit has an invalid residual variance for bias correction.",
      actual = as.character(sigma2),
      model_formula = model_formula
    )
  }
  0.5 * sigma2
}

.sm_smoothing_var_method <- function(var_method, smooth_rows, method) {
  result <- var_method
  suffix <- paste0(" + gvf_smooth_", method)
  result[smooth_rows] <- paste0(.sm_strip_smoothing_var_method(result[smooth_rows]), suffix)
  result
}

.sm_apply_smoothing_overwrite <- function(out, selected, smoothed, smooth_rows, scale, overwrite) {
  if (!isTRUE(overwrite)) {
    return(out)
  }
  if (identical(scale, "se")) {
    out$se_pre_smoothing <- selected
    out$se[smooth_rows] <- smoothed[smooth_rows]
    out$var_method[smooth_rows] <- out$var_method_smoothed[smooth_rows]
  } else {
    out$se_raw_pre_smoothing <- selected
    out$se_raw[smooth_rows] <- smoothed[smooth_rows]
    raw_scale_rows <- smooth_rows & out$estimate_scale == "none"
    if (any(raw_scale_rows)) {
      out$se_pre_smoothing <- out$se
      scale <- c("se_raw", "se")
      out$se[raw_scale_rows] <- smoothed[raw_scale_rows]
      out$var_method[raw_scale_rows] <- out$var_method_smoothed[raw_scale_rows]
    }
  }
  .sm_record_se_overwrite(out, fields = scale)
}

.sm_smoother_summary <- function(
  fit,
  method,
  scale,
  scope,
  n_fit,
  min_rows,
  bias_correct,
  overwrite,
  model_formula,
  target_column,
  fit_fact,
  pred_fact,
  v_fact
) {
  slope <- NA_real_
  r_squared <- NA_real_
  deviance_explained <- NA_real_
  if (identical(method, "loglinear")) {
    coef <- stats::coef(fit)
    slope <- if ("log_n" %in% names(coef)) unname(coef[["log_n"]]) else NA_real_
    r_squared <- tryCatch(suppressWarnings(summary(fit)$r.squared), error = function(e) NA_real_)
  } else {
    deviance_explained <- tryCatch(suppressWarnings(summary(fit)$dev.expl), error = function(e) NA_real_)
  }
  data.frame(
    status = "fit",
    method = method,
    scale = scale,
    scope = scope,
    n_fit = as.integer(n_fit),
    min_rows = as.integer(min_rows),
    bias_correct = bias_correct,
    overwrite = overwrite,
    formula = paste(deparse(model_formula), collapse = " "),
    target_column = target_column,
    provenance_column = "var_method_smoothed",
    fit_rank = fit_fact$rank,
    n_coefficients = fit_fact$n_coefficients,
    residual_df = fit_fact$residual_df,
    full_rank = fit_fact$full_rank,
    converged = fit_fact$converged,
    prediction_n = pred_fact$prediction_n,
    prediction_finite = pred_fact$prediction_finite,
    v_present = v_fact$present,
    v_relation = v_fact$relation,
    v_matching_rows = as.integer(length(v_fact$matching_rows)),
    v_incompatible_rows = as.integer(length(v_fact$incompatible_rows)),
    slope_log_n = slope,
    slope_from_minus_one = if (is.finite(slope)) slope + 1 else NA_real_,
    r_squared = r_squared,
    deviance_explained = deviance_explained,
    stringsAsFactors = FALSE
  )
}

.sm_smoother_summary_skipped <- function(
  method,
  scale,
  scope,
  n_fit,
  min_rows,
  model_formula,
  target_column,
  v_fact
) {
  data.frame(
    status = "skipped",
    method = method,
    scale = scale,
    scope = scope,
    n_fit = as.integer(n_fit),
    min_rows = as.integer(min_rows),
    formula = paste(deparse(model_formula), collapse = " "),
    target_column = target_column,
    provenance_column = "var_method_smoothed",
    v_present = v_fact$present,
    v_relation = v_fact$relation,
    v_matching_rows = as.integer(length(v_fact$matching_rows)),
    v_incompatible_rows = as.integer(length(v_fact$incompatible_rows)),
    stringsAsFactors = FALSE
  )
}

.sm_smoothing_provenance <- function(
  method,
  scale,
  scope,
  by,
  min_n,
  min_rows,
  bias_correct,
  overwrite,
  model_formula,
  eligible,
  target_column,
  v_fact,
  status
) {
  list(
    status = status,
    model = "experimental_gvf_log_variance",
    method = method,
    scale = scale,
    scope = scope,
    by = by,
    formula = paste(deparse(model_formula), collapse = " "),
    min_n = min_n,
    min_rows = min_rows,
    bias_correct = bias_correct,
    overwrite = overwrite,
    target_column = target_column,
    provenance_column = "var_method_smoothed",
    eligible_rows = which(eligible),
    n_eligible = as.integer(sum(eligible)),
    v = v_fact
  )
}

.sm_warn_raw_scale_smoothing <- local({
  warned <- FALSE
  function() {
    if (isTRUE(warned)) {
      return(invisible(FALSE))
    }
    warned <<- TRUE
    .sm_warn(
      "Raw-scale variance smoothing is using a scale-aware default offset.",
      class = "sitemix_warning_raw_scale_smoothing",
      call = NULL,
      expected = "raw-scale model includes the rate-dependent offset `p_offset`",
      actual = "`scale = \"se_raw\"` requested",
      fix = "If you override `formula`, include `offset(p_offset)` or another rate-dependent term."
    )
    invisible(TRUE)
  }
})

.sm_warn_smoother_multi_year_default <- function(x, eligible, by) {
  if (!is.null(by)) {
    return(invisible(FALSE))
  }
  years <- sort(unique(x$year[eligible]))
  if (length(years) <= 1L) {
    return(invisible(FALSE))
  }
  .sm_warn(
    "Variance smoothing is pooling eligible rows across multiple years.",
    class = "sitemix_warning_smoother_multi_year_default",
    expected = "explicit year-aware smoothing when year effects matter",
    actual = paste0(length(years), " eligible years: ", .sm_cli_collapse(as.character(years), quote = FALSE)),
    fix = "Use `by = \"year\"` to add year fixed effects in one pooled smoothing model, or keep `by = NULL` only when a fully pooled trend is intended."
  )
  invisible(TRUE)
}

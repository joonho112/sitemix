# sm_vcov class -------------------------------------------------------------

#' Read or construct a covariance matrix for one site and year
#'
#' @encoding UTF-8
#'
#' @description
#' If you called [sm_estimate()] with \code{vjt = TRUE}, the \code{V}
#' column already contains the covariance objects. For the first row,
#' use \code{v1 <- est$V[[1L]]} and \code{as.matrix(v1)}. Check
#' \code{v1$indicator_order} and \code{v1$vcov_scale} before matching
#' the entries to estimates.
#'
#' Use \code{sm_vcov()} when you have a covariance matrix of your own.
#' It checks the matrix and records how it was calculated.
#'
#' @details
#' In the example, the first two estimates describe eligibility for free
#' or reduced-price meals and enrollment in SNAP at S001 in 2024. The
#' matrix lists \code{frpm} first and \code{snap} second. The first
#' diagonal entry is about 0.01097, the square of the SE for the
#' proportion eligible. The reported arcsine estimate has a different
#' SE. Calling \code{as.matrix()} leaves the scale and order unchanged.
#'
#' For example, to record a variance of 0.01 for one proportion, use
#' \code{sm_vcov(matrix(0.01, 1, 1), indicator_order = "rate",
#' family = "binomial", estimate_scale = "none", vcov_scale = "raw")}.
#' The constructor labels an unnamed matrix. It never rearranges entries
#' to match a new order.
#'
#' The constructor checks dimensions, names, field values, symmetry and
#' positive semidefiniteness. For multinomial matrices it also checks
#' that the rows sum to zero. Symmetry, positive semidefiniteness, zero
#' row sums and numerical rank each have a tolerance that depends on
#' matrix scale and has a small absolute minimum. The tolerance for
#' numerical rank is stricter than that for positive semidefiniteness.
#' \code{format()}, \code{print()} and \code{as.matrix()} repeat these
#' checks and can fail after an inconsistent edit.
#'
#' @param matrix A finite, numeric, symmetric positive semidefinite
#'   matrix with \eqn{K} rows and columns, \eqn{K \ge 1}{K >= 1}.
#' @param site_id One character or integer site ID, stored as text.
#'   The default is \code{NA_character_}.
#' @param year One integer year. The default is \code{NA_integer_}.
#' @param indicator_order A character vector of \eqn{K} distinct, nonempty
#'   indicator names in matrix order. Both axes must match this order.
#'   The default is \code{colnames(matrix)}. If neither axis has names,
#'   supply the vector explicitly.
#' @param family Required. Use \code{"binomial"} for a single proportion,
#'   \code{"multivariate"} for several binary indicators or
#'   \code{"multinomial"} for mutually exclusive, exhaustive categories.
#' @param vcov_method Use the default \code{NA_character_} only for
#'   \code{"binomial"}. For \code{"multivariate"}, choose \code{"sur"}
#'   or \code{"working_independence"}. For \code{"multinomial"}, use
#'   \code{"multinomial"}. See \emph{Covariance methods}.
#' @param estimate_scale Required. The scale of the reported point
#'   estimates, one of \code{"none"}, \code{"arcsine"},
#'   \code{"arcsine_anscombe"} or \code{"logit"}.
#' @param vcov_scale Required. The scale of the matrix, one of
#'   \code{"raw"}, \code{"arcsine_delta"}, \code{"logit_delta"} or
#'   \code{"reference_raw"}. See \emph{Covariance scale}.
#' @param matrix_boundary_rule How the calculation treats a proportion
#'   of zero or one. Use \code{"none"} (default),
#'   \code{"diagonal_boundary_floor"} or \code{"simplex_preserve"}.
#' @param scalar_correction_rule One character label for each indicator,
#'   in \code{indicator_order}. The default is \code{"none"} for every
#'   indicator. See \emph{Scalar correction rules}.
#' @param psd_repair Record \code{"none"} (default) or
#'   \code{"eigen_clip_tol"} if small negative eigenvalues were clipped.
#'   This argument records a repair already made.
#' @param matrix_rank One integer or \code{NULL} (default) to compute
#'   the rank. For multinomial counts use \code{positive_support - 1},
#'   even for a census. Otherwise use the numerical rank.
#' @param positive_support For multinomial counts, supply the number
#'   of categories with positive counts, from 1 to \eqn{K}. Otherwise
#'   leave the default \code{NA_integer_}.
#' @param n_jt The common positive integer denominator, or
#'   \code{NA_integer_} (default) when unavailable or denominators differ.
#' @param n_eff The positive denominator used for the working SE, or
#'   \code{NA_real_} (default) if unavailable or it varies. For Anscombe
#'   the SE uses \code{n + 1/2} and the point estimate uses \code{n + 3/4}.
#'   Otherwise the package records \code{n}. A finite-population
#'   correction leaves this field unchanged.
#' @param population_size The fixed population size \eqn{N} for this site
#'   and year under simple random sampling without replacement (SRSWOR).
#'   Supply a positive whole number. Otherwise use \code{NA_real_} (default).
#' @param sampling_fraction The fraction \eqn{n/N}, one number or one
#'   per indicator. Each fraction must be positive, at most one and imply
#'   an integer sample size. Without SRSWOR use \code{NA_real_} (default).
#' @param fpc_variance_multiplier The conventional finite-population
#'   multiplier \eqn{q = (N-n)/(N-1)}, zero for a census. Supply one
#'   value or one per indicator. All four multipliers default to 1
#'   when the design is unspecified.
#' @param fpc_se_multiplier Square root of the conventional multiplier,
#'   one value or one per indicator.
#' @param variance_multiplier_applied The actual variance multiplier,
#'   one value or one per indicator. Under SRSWOR use \eqn{q} for the
#'   plug-in calculation or \eqn{(N-n)/N} for the design correction.
#' @param se_multiplier_applied Square root of the applied variance
#'   multiplier, one value or one per indicator.
#' @param sampling_design Use \code{"not_specified"} (default) or
#'   \code{"SRSWOR"}.
#' @param variance_rule Use \code{"plugin"} (default) or
#'   \code{"design_corrected"}. Supply one label or one per indicator.
#' @param diag_contract Which squared SE agrees with the diagonal.
#'   The default is \code{"not_checked"} for an object constructed
#'   without corresponding estimate rows. See \emph{Diagonal and standard errors}.
#'
#' @return A list of class \code{sm_vcov}. Each argument has a field of
#'   the same name. The \code{matrix} field holds the named covariance
#'   matrix. The remaining fields identify the site, year, indicators,
#'   scales, calculation, rank and sampling design. \code{as.matrix()}
#'   returns just the named numeric matrix.
#'
#' @section Scalar correction rules:
#' The \code{scalar_correction_rule} labels refer to individual standard
#' errors. Use \code{"none"} for no correction, \code{"binomial_bc"} for
#' the correction using \eqn{n-1}, and \code{"wilson_boundary_surrogate"}
#' or \code{"agresti_coull_boundary_surrogate"} for a boundary SE based
#' on the Wilson or Agresti--Coull calculation.
#'
#' @section Covariance scale:
#' For overlapping indicators with joint counts (B) and for multinomial
#' categories (C), the matrix describes \code{theta_raw} even if the
#' reported estimates are on the arcsine or logit scale. For one
#' proportion (A or D0) and for published margins under working
#' independence (D1), the matrix describes \code{theta_hat}.
#'
#' @section Multivariate student-level covariance (Scenario B):
#' Let \eqn{y_i} be student \eqn{i}'s vector of binary responses and
#' \eqn{Q = \sum_i (y_i - \bar y)(y_i - \bar y)^\top}. The plug-in
#' covariance of the proportions is \eqn{Q/n^2}, or \eqn{qQ/n^2} under
#' SRSWOR. With \code{bias_correction = "binomial_bc"} and \eqn{n>1},
#' use \eqn{Q/[n(n-1)]} or, under SRSWOR, \eqn{(N-n)Q/[Nn(n-1)]}.
#' Positive rescaling preserves symmetry, positive semidefiniteness and
#' correlations wherever defined. A census gives a zero matrix with
#' undefined correlations.
#'
#' A constant indicator has zero covariance with every other indicator.
#' The Wilson rule can put a positive variance on its diagonal to match
#' the separate raw SE. That entry uses the conventional finite-population
#' multiplier even when the other indicators use the design correction.
#' Agresti--Coull boundary adjustment is unavailable for this matrix.
#' The package checks the method, scales, diagonal, denominators and
#' boundary rules against the estimate rows.
#'
#' @section Multinomial covariance (Scenario C):
#' Let \eqn{\hat\pi} be the vector of category proportions and
#' \eqn{M = \mathrm{diag}(\hat\pi)-\hat\pi\hat\pi^\top}. The plug-in
#' matrix is \eqn{M/n}, or \eqn{qM/n} under SRSWOR. With
#' \code{bias_correction = "binomial_bc"} and \eqn{n>1}, it is
#' \eqn{M/(n-1)} or, under SRSWOR, \eqn{(N-n)M/[N(n-1)]}. One variance
#' rule and one multiplier apply to the entire matrix. It remains positive
#' semidefinite with zero row sums because the proportions sum to one.
#'
#' For counts 6, 4 and 0, the last row and column are zero. A positive
#' Wilson SE for the last category leaves its diagonal at zero. The
#' scalar and matrix calculations can therefore use different multipliers.
#' Agresti--Coull boundary adjustment is unavailable for this matrix.
#' With \eqn{S} positive counts, \code{matrix_rank} records \eqn{S-1},
#' here 1. At a census the recorded rank still describes the categories
#' present, even though the sampling covariance matrix is zero.
#'
#' @section Diagonal and standard errors:
#' Read \code{diag_contract} before comparing diagonal entries with
#' squared standard errors.
#' \describe{
#'   \item{\code{"row_se_squared"}}{Use \code{se^2} in A, D0 and D1.}
#'   \item{\code{"row_se_raw_squared"}}{Use \code{se_raw^2} in B and C.}
#'   \item{\code{"row_se_raw_squared_except_boundary_surrogates"}}{
#'     In C a boundary diagonal stays zero even when the scalar SE is
#'     positive. The remaining entries agree with \code{se_raw^2}.}
#'   \item{\code{"not_checked"}}{The object was constructed without
#'     checking against estimate rows.}
#' }
#'
#' @section Covariance methods:
#' \describe{
#'   \item{\code{NA_character_}}{A single binomial proportion.}
#'   \item{\code{"sur"}}{Joint counts give the covariances of binary
#'     proportions directly. The connection to seemingly unrelated
#'     regressions (Zellner, 1962) is through equations with only an
#'     intercept and correlated responses for the same student.}
#'   \item{\code{"multinomial"}}{The proportions of mutually exclusive
#'     categories sum to one.}
#'   \item{\code{"working_independence"}}{Published marginal counts
#'     alone leave the joint counts unknown. The zeros off the diagonal
#'     in D1 express the working assumption of independence.}
#' }
#'
#' @section Standard-error methods:
#' The \code{var_method} column identifies the calculation for each
#' estimate, while \code{vcov_method} describes the matrix.
#' \itemize{
#'   \item Arcsine SEs use \code{"arcsine_vst"}, \code{"arcsine_anscombe"}
#'     or \code{"arcsine_delta_binomial_bc"}.
#'   \item Logit SEs use \code{"logit_delta"} or
#'     \code{"logit_delta_binomial_bc"}.
#'   \item Proportions use \code{"binomial"} or \code{"binomial_bc"}.
#'   \item \code{"wilson_boundary_surrogate"} identifies the Wilson SE at zero or one.
#'   \item \code{"agresti_coull_boundary_surrogate"} identifies the alternative SE.
#'   \item Suppressed counts use \code{"suppressed_drop"} or
#'     \code{"suppression_sensitivity"}.
#' }
#' After [sm_smooth_variance()], check \code{var_method_smoothed}.
#' Its suffix identifies the model, either \code{" + gvf_smooth_loglinear"}
#' or \code{" + gvf_smooth_gam"}. When
#' \code{se} is overwritten the label also changes in \code{var_method}.
#' Older labels ending in \code{" + fh_smooth_*"} remain readable.
#'
#' @references
#' Zellner, A. (1962). An efficient method of estimating seemingly
#' unrelated regressions and tests for aggregation bias.
#' \emph{Journal of the American Statistical Association},
#' \bold{57}(298), 348--368.
#' \doi{10.1080/01621459.1962.10480664}
#'
#' @seealso
#' [sm_estimate()] to estimate proportions and request a matrix,
#' [sm_plot_covariance()] to plot it,
#' [sm_diagnose()] with \code{level = "vcov"} to check it and
#' [sm_frechet_envelope()] for sensitivity to dependence in D1.
#'
#' \itemize{
#'   \item \code{vignette("m2-scalar-se-binomial")} for scalar SEs.
#'   \item \code{vignette("m3-multivariate-sur-covariance")} for joint counts.
#'   \item \code{vignette("m4-multinomial-simplex")} for category counts.
#'   \item \code{vignette("m5-aggregate-engines")} for published counts.
#'   \item \code{vignette("m6-variance-smoothing-theory")} for smoothing.
#'   \item \code{vignette("m7-frechet-envelope-theory")} for covariance bounds.
#' }
#'
#' @examples
#' library(sitemix)
#' est <- sm_estimate(
#'   subset(prek_sim, year == 2024),
#'   family = "multivariate",
#'   indicators = c("frpm", "snap"),
#'   vjt = TRUE
#' )
#'
#' # The covariance matrix of the two proportions at S001
#' v <- est$V[[1]]
#' v
#'
#' # The numbers alone, with the indicators as row and column names
#' as.matrix(v)
#' @family covariance
#' @export
sm_vcov <- function(
  matrix,
  site_id = NA_character_,
  year = NA_integer_,
  indicator_order = colnames(matrix),
  family,
  vcov_method = NA_character_,
  estimate_scale,
  vcov_scale,
  matrix_boundary_rule = "none",
  scalar_correction_rule = rep("none", length(indicator_order)),
  psd_repair = "none",
  matrix_rank = NULL,
  positive_support = NA_integer_,
  n_jt = NA_integer_,
  n_eff = NA_real_,
  population_size = NA_real_,
  sampling_fraction = NA_real_,
  fpc_variance_multiplier = 1,
  fpc_se_multiplier = 1,
  variance_multiplier_applied = 1,
  se_multiplier_applied = 1,
  sampling_design = "not_specified",
  variance_rule = "plugin",
  diag_contract = "not_checked"
) {
  if (missing(family)) {
    .sm_abort_required_vcov_argument(
      "family",
      c("binomial", "multivariate", "multinomial")
    )
  }
  if (missing(estimate_scale)) {
    .sm_abort_required_vcov_argument(
      "estimate_scale",
      c("none", "arcsine", "arcsine_anscombe", "logit")
    )
  }
  if (missing(vcov_scale)) {
    .sm_abort_required_vcov_argument(
      "vcov_scale",
      c("raw", "arcsine_delta", "logit_delta", "reference_raw")
    )
  }

  x <- .sm_new_sm_vcov(
    matrix = matrix,
    site_id = site_id,
    year = year,
    indicator_order = indicator_order,
    family = family,
    vcov_method = vcov_method,
    estimate_scale = estimate_scale,
    vcov_scale = vcov_scale,
    matrix_boundary_rule = matrix_boundary_rule,
    scalar_correction_rule = scalar_correction_rule,
    psd_repair = psd_repair,
    matrix_rank = matrix_rank,
    positive_support = positive_support,
    n_jt = n_jt,
    n_eff = n_eff,
    population_size = population_size,
    sampling_fraction = sampling_fraction,
    fpc_variance_multiplier = fpc_variance_multiplier,
    fpc_se_multiplier = fpc_se_multiplier,
    variance_multiplier_applied = variance_multiplier_applied,
    se_multiplier_applied = se_multiplier_applied,
    sampling_design = sampling_design,
    variance_rule = variance_rule,
    diag_contract = diag_contract
  )
  .sm_validate_sm_vcov(x)
  x
}

.sm_new_sm_vcov <- function(
  matrix,
  site_id = NA_character_,
  year = NA_integer_,
  indicator_order,
  family,
  vcov_method = NA_character_,
  estimate_scale,
  vcov_scale,
  matrix_boundary_rule = "none",
  scalar_correction_rule,
  psd_repair = "none",
  matrix_rank = NULL,
  positive_support = NA_integer_,
  n_jt = NA_integer_,
  n_eff = NA_real_,
  population_size = NA_real_,
  sampling_fraction = NA_real_,
  fpc_variance_multiplier = 1,
  fpc_se_multiplier = 1,
  variance_multiplier_applied = 1,
  se_multiplier_applied = 1,
  sampling_design = "not_specified",
  variance_rule = "plugin",
  diag_contract = "not_checked"
) {
  if (!is.matrix(matrix) || !is.numeric(matrix)) {
    .sm_abort_vcov(
      "`matrix` must be a numeric matrix.",
      class = "sitemix_error_vcov_invariant",
      expected = "numeric matrix",
      actual = paste(class(matrix), collapse = "/"),
      fix = "Pass a square numeric covariance matrix."
    )
  }
  if (nrow(matrix) < 1L || ncol(matrix) < 1L) {
    .sm_abort_vcov(
      "`matrix` must have at least one covariance coordinate.",
      class = "sitemix_error_vcov_invariant",
      expected = "K x K numeric matrix with K >= 1",
      actual = paste(dim(matrix), collapse = " x "),
      fix = "Pass a non-empty square covariance matrix."
    )
  }
  if (!is.character(indicator_order) || !is.null(dim(indicator_order))) {
    .sm_abort_vcov(
      "`indicator_order` must be a character vector.",
      class = "sitemix_error_vcov_dimnames",
      expected = "character vector aligned to matrix coordinates",
      actual = paste(class(indicator_order), collapse = "/"),
      fix = "Pass indicator labels as an explicit character vector."
    )
  }

  year <- .sm_vcov_as_integerish(year, "year", allow_na = TRUE)
  positive_support <- .sm_vcov_as_integerish(
    positive_support,
    "positive_support",
    allow_na = TRUE
  )
  n_jt <- .sm_vcov_as_integerish(n_jt, "n_jt", allow_na = TRUE)
  if (!is.null(matrix_rank)) {
    matrix_rank <- .sm_vcov_as_integerish(matrix_rank, "matrix_rank")
  }

  if (is.null(dimnames(matrix)) || all(vapply(dimnames(matrix), is.null, logical(1)))) {
    if (length(indicator_order) == nrow(matrix) && nrow(matrix) == ncol(matrix)) {
      dimnames(matrix) <- list(indicator_order, indicator_order)
    }
  }

  if (is.null(matrix_rank)) {
    matrix_rank <- if (identical(family, "multinomial") &&
        is.integer(positive_support) && length(positive_support) == 1L &&
        !is.na(positive_support)) {
      as.integer(max(0L, positive_support - 1L))
    } else {
      .sm_matrix_rank(matrix)
    }
  }

  structure(
    list(
      matrix = matrix,
      site_id = as.character(site_id),
      year = year,
      indicator_order = indicator_order,
      family = family,
      vcov_method = vcov_method,
      estimate_scale = estimate_scale,
      vcov_scale = vcov_scale,
      matrix_boundary_rule = matrix_boundary_rule,
      scalar_correction_rule = as.character(scalar_correction_rule),
      psd_repair = psd_repair,
      matrix_rank = matrix_rank,
      positive_support = positive_support,
      n_jt = n_jt,
      n_eff = as.numeric(n_eff),
      population_size = as.numeric(population_size),
      sampling_fraction = as.numeric(sampling_fraction),
      fpc_variance_multiplier = as.numeric(fpc_variance_multiplier),
      fpc_se_multiplier = as.numeric(fpc_se_multiplier),
      variance_multiplier_applied = as.numeric(variance_multiplier_applied),
      se_multiplier_applied = as.numeric(se_multiplier_applied),
      sampling_design = as.character(sampling_design),
      variance_rule = as.character(variance_rule),
      diag_contract = as.character(diag_contract)
    ),
    class = "sm_vcov"
  )
}

# Internal constructor compatibility alias. It is intentionally not exported.
new_sm_vcov <- .sm_new_sm_vcov

.sm_validate_sm_vcov <- function(x) {
  if (!inherits(x, "sm_vcov")) {
    .sm_abort_vcov(
      "`x` must be an `sm_vcov` object.",
      class = "sitemix_error_vcov_invariant",
      expected = "sm_vcov",
      actual = paste(class(x), collapse = "/"),
      fix = "Construct covariance objects with `sm_vcov()`."
    )
  }

  mat <- x$matrix
  k <- .sm_validate_vcov_matrix(mat)
  .sm_validate_indicator_order(x$indicator_order, k)
  .sm_validate_vcov_dimnames(mat, x$indicator_order)
  .sm_validate_vcov_metadata(x, k)
  .sm_validate_vcov_symmetry(mat)
  .sm_validate_vcov_psd(mat)
  .sm_validate_vcov_rank(x)
  if (identical(x$family, "multinomial")) {
    .sm_validate_vcov_simplex(mat)
  }

  invisible(TRUE)
}

# Internal pseudo-S3 compatibility alias. It is neither exported nor registered
# as an S3 method; package code uses the dotted validator.
validate.sm_vcov <- .sm_validate_sm_vcov

#' @noRd
#' @export
format.sm_vcov <- function(x, ...) {
  .sm_validate_sm_vcov(x)
  method <- if (is.na(x$vcov_method)) "NA" else x$vcov_method
  paste0(
    "<sm_vcov[",
    nrow(x$matrix),
    "x",
    ncol(x$matrix),
    "] ",
    x$family,
    "/",
    method,
    " ",
    x$vcov_scale,
    " rank=",
    x$matrix_rank,
    ">"
  )
}

#' @noRd
#' @export
print.sm_vcov <- function(x, ...) {
  .sm_validate_sm_vcov(x)
  method <- if (is.na(x$vcov_method)) "NA" else x$vcov_method
  cat(
    "sm_vcov[",
    nrow(x$matrix),
    "x",
    ncol(x$matrix),
    "] site_id=",
    x$site_id,
    " year=",
    x$year,
    " family=",
    x$family,
    " vcov_method=",
    method,
    " vcov_scale=",
    x$vcov_scale,
    "\n",
    sep = ""
  )
  print(signif(x$matrix, 4))
  cat(
    "matrix_rank=",
    x$matrix_rank,
    " psd_repair=",
    x$psd_repair,
    " estimate_scale=",
    x$estimate_scale,
    " matrix_boundary_rule=",
    x$matrix_boundary_rule,
    " indicators=",
    paste(x$indicator_order, collapse = ","),
    "\n",
    sep = ""
  )
  invisible(x)
}

#' @noRd
#' @export
as.matrix.sm_vcov <- function(x, ...) {
  .sm_validate_sm_vcov(x)
  unclass(x$matrix)
}

.sm_abort_required_vcov_argument <- function(field, expected) {
  .sm_abort_vcov(
    paste0("`", field, "` is required."),
    class = "sitemix_error_vcov_invariant",
    expected = expected,
    actual = "missing",
    fix = paste0("Supply `", field, "` explicitly when constructing `sm_vcov`."),
    call = rlang::caller_env(2L)
  )
}

.sm_vcov_as_integerish <- function(x, field, allow_na = FALSE) {
  untyped_na <- allow_na && is.logical(x) && length(x) == 1L && is.na(x)
  numeric_scalar <- is.numeric(x) && length(x) == 1L
  numeric_na <- numeric_scalar && allow_na && is.na(x) && !is.nan(x)
  valid_value <- numeric_scalar && (
    numeric_na ||
      (!is.na(x) && is.finite(x) && x == floor(x) &&
        abs(x) <= .Machine$integer.max)
  )

  if (!untyped_na && !valid_value) {
    .sm_abort_vcov(
      paste0("`", field, "` must be a whole-number scalar before coercion."),
      class = "sitemix_error_vcov_invariant",
      expected = if (allow_na) {
        "whole-number numeric scalar within integer range, or NA"
      } else {
        "whole-number numeric scalar within integer range"
      },
      actual = if (length(x)) as.character(x) else paste0("<", typeof(x), "(0)>"),
      fix = paste0("Pass `", field, "` as an integer or whole-number numeric scalar.")
    )
  }

  as.integer(x)
}

.sm_validate_vcov_matrix <- function(mat) {
  if (!is.matrix(mat) || !is.numeric(mat)) {
    .sm_abort_vcov(
      "`matrix` must be a numeric matrix.",
      class = "sitemix_error_vcov_invariant",
      expected = "numeric matrix",
      actual = paste(class(mat), collapse = "/"),
      fix = "Pass a square numeric covariance matrix."
    )
  }
  if (length(dim(mat)) != 2L || nrow(mat) != ncol(mat)) {
    .sm_abort_vcov(
      "`matrix` must be square.",
      class = "sitemix_error_vcov_invariant",
      expected = "K x K matrix",
      actual = paste(dim(mat), collapse = " x "),
      fix = "Check covariance helper output before constructing `sm_vcov`."
    )
  }
  if (anyNA(mat) || any(!is.finite(mat))) {
    .sm_abort_vcov(
      "`matrix` must contain finite values.",
      class = "sitemix_error_vcov_invariant",
      expected = "finite numeric matrix",
      actual = "NA, NaN, or Inf present",
      fix = "Check covariance helper output before constructing `sm_vcov`."
    )
  }

  nrow(mat)
}

.sm_validate_indicator_order <- function(indicator_order, k) {
  if (!is.character(indicator_order) || length(indicator_order) != k || anyNA(indicator_order) || any(indicator_order == "")) {
    .sm_abort_vcov(
      "`indicator_order` must be a non-missing character vector of length K.",
      class = "sitemix_error_vcov_dimnames",
      expected = paste0("character vector of length ", k),
      actual = paste0("length ", length(indicator_order)),
      fix = "Pass indicator labels in the same order as matrix rows and columns."
    )
  }
  if (anyDuplicated(indicator_order)) {
    .sm_abort_vcov(
      "`indicator_order` must not contain duplicates.",
      class = "sitemix_error_vcov_dimnames",
      expected = "unique indicator labels",
      actual = paste(indicator_order[duplicated(indicator_order)], collapse = ", "),
      fix = "Use one covariance coordinate per indicator/category."
    )
  }

  invisible(TRUE)
}

.sm_validate_vcov_dimnames <- function(mat, indicator_order) {
  dn <- dimnames(mat)
  if (is.null(dn) || is.null(dn[[1]]) || is.null(dn[[2]])) {
    .sm_abort_vcov(
      "`matrix` must have row and column dimnames.",
      class = "sitemix_error_vcov_dimnames",
      expected = "rownames and colnames matching `indicator_order`",
      actual = "missing dimnames",
      fix = "Set dimnames before validating `sm_vcov`."
    )
  }
  if (!identical(rownames(mat), indicator_order) || !identical(colnames(mat), indicator_order)) {
    .sm_abort_vcov(
      "`matrix` dimnames must match `indicator_order`.",
      class = "sitemix_error_vcov_dimnames",
      expected = indicator_order,
      actual = unique(c(rownames(mat), colnames(mat))),
      fix = "Use the same indicator order in row metadata and covariance matrices."
    )
  }

  invisible(TRUE)
}

.sm_validate_vcov_metadata <- function(x, k) {
  .sm_vcov_scalar_chr(x$site_id, "site_id", allow_na = TRUE)
  .sm_vcov_scalar_int(x$year, "year", allow_na = TRUE)
  .sm_vcov_scalar_chr(x$family, "family", allowed = c("binomial", "multivariate", "multinomial"))
  .sm_vcov_scalar_chr(
    x$vcov_method,
    "vcov_method",
    allowed = c("sur", "multinomial", "working_independence"),
    allow_na = TRUE
  )
  .sm_vcov_scalar_chr(x$estimate_scale, "estimate_scale", allowed = c("none", "arcsine", "arcsine_anscombe", "logit"))
  .sm_vcov_scalar_chr(x$vcov_scale, "vcov_scale", allowed = c("raw", "arcsine_delta", "logit_delta", "reference_raw"))
  .sm_vcov_scalar_chr(x$matrix_boundary_rule, "matrix_boundary_rule", allowed = c("none", "diagonal_boundary_floor", "simplex_preserve"))
  .sm_vcov_scalar_chr(x$psd_repair, "psd_repair", allowed = c("none", "eigen_clip_tol"))
  .sm_vcov_scalar_int(x$matrix_rank, "matrix_rank")
  .sm_vcov_scalar_int(x$positive_support, "positive_support", allow_na = TRUE)
  .sm_vcov_scalar_int(x$n_jt, "n_jt", allow_na = TRUE, positive = TRUE)
  .sm_vcov_scalar_num(x$n_eff, "n_eff", allow_na = TRUE, positive = TRUE)
  .sm_validate_vcov_design_metadata(x, k)

  valid_scalar_rules <- c(
    "none",
    "wilson_boundary_surrogate",
    "agresti_coull_boundary_surrogate",
    "binomial_bc"
  )
  if (!is.character(x$scalar_correction_rule) || length(x$scalar_correction_rule) != k || anyNA(x$scalar_correction_rule) || any(!x$scalar_correction_rule %in% valid_scalar_rules)) {
    .sm_abort_vcov(
      "`scalar_correction_rule` must align to `indicator_order`.",
      class = "sitemix_error_vcov_invariant",
      expected = valid_scalar_rules,
      actual = unique(as.character(x$scalar_correction_rule)),
      fix = "Use one scalar correction label per covariance coordinate."
    )
  }

  if (identical(x$family, "binomial") && (!is.na(x$vcov_method))) {
    .sm_abort_vcov(
      "Scenario A `sm_vcov` objects must use `vcov_method = NA`.",
      class = "sitemix_error_vcov_invariant",
      expected = NA_character_,
      actual = x$vcov_method,
      fix = "Store matrix construction labels only for multivariate matrices."
    )
  }
  if (identical(x$family, "multinomial") && !identical(x$vcov_method, "multinomial")) {
    .sm_abort_vcov(
      "Multinomial `sm_vcov` objects require `vcov_method = \"multinomial\"`.",
      class = "sitemix_error_vcov_invariant",
      expected = "multinomial",
      actual = x$vcov_method,
      fix = "Use the multinomial covariance constructor for Scenario C."
    )
  }
  if (identical(x$family, "multivariate") && !x$vcov_method %in% c("sur", "working_independence")) {
    .sm_abort_vcov(
      "Multivariate `sm_vcov` objects require a multivariate covariance method.",
      class = "sitemix_error_vcov_invariant",
      expected = c("sur", "working_independence"),
      actual = x$vcov_method,
      fix = "Use `sur` for Scenario B or `working_independence` for D1 aggregate rows."
    )
  }

  invisible(TRUE)
}

.sm_validate_vcov_design_metadata <- function(x, k, tol = 1e-10) {
  .sm_vcov_scalar_num(x$population_size, "population_size", allow_na = TRUE, positive = TRUE)
  .sm_vcov_scalar_chr(
    x$sampling_design,
    "sampling_design",
    allowed = c("not_specified", "SRSWOR")
  )
  .sm_vcov_scalar_chr(
    x$diag_contract,
    "diag_contract",
    allowed = c(
      "not_checked",
      "row_se_squared",
      "row_se_raw_squared",
      "row_se_raw_squared_except_boundary_surrogates"
    )
  )
  .sm_vcov_num_vector(x$sampling_fraction, "sampling_fraction", k, allow_na = TRUE)
  .sm_vcov_num_vector(x$fpc_variance_multiplier, "fpc_variance_multiplier", k)
  .sm_vcov_num_vector(x$fpc_se_multiplier, "fpc_se_multiplier", k)
  .sm_vcov_num_vector(x$variance_multiplier_applied, "variance_multiplier_applied", k)
  .sm_vcov_num_vector(x$se_multiplier_applied, "se_multiplier_applied", k)
  .sm_vcov_chr_vector(
    x$variance_rule,
    "variance_rule",
    k,
    allowed = c("plugin", "design_corrected")
  )

  fraction <- rep_len(x$sampling_fraction, k)
  q <- rep_len(x$fpc_variance_multiplier, k)
  q_se <- rep_len(x$fpc_se_multiplier, k)
  applied <- rep_len(x$variance_multiplier_applied, k)
  applied_se <- rep_len(x$se_multiplier_applied, k)
  rule <- rep_len(x$variance_rule, k)

  if (identical(x$sampling_design, "not_specified")) {
    if (!is.na(x$population_size) || any(!is.na(fraction)) ||
        any(abs(q - 1) > tol) || any(abs(q_se - 1) > tol) ||
        any(abs(applied - 1) > tol) || any(abs(applied_se - 1) > tol)) {
      .sm_abort_vcov(
        "Unspecified sampling designs must use neutral finite-population metadata.",
        class = "sitemix_error_vcov_invariant",
        expected = "population/fraction missing and all multipliers equal to 1",
        actual = "non-neutral finite-population metadata",
        fix = "Use the covariance FPC metadata helper when constructing package objects."
      )
    }
    return(invisible(TRUE))
  }

  N <- x$population_size
  if (is.na(N) || N != floor(N) || anyNA(fraction) ||
      any(fraction <= 0 | fraction > 1)) {
    .sm_abort_vcov(
      "SRSWOR covariance metadata requires a whole population size and valid sampling fractions.",
      class = "sitemix_error_vcov_invariant",
      expected = "whole population_size and 0 < sampling_fraction <= 1",
      actual = c(population_size = N, sampling_fraction = fraction),
      fix = "Normalize the fixed population size by site-year before matrix construction."
    )
  }
  n_from_fraction <- fraction * N
  if (any(abs(n_from_fraction - round(n_from_fraction)) > tol * pmax(1, N))) {
    .sm_abort_vcov(
      "SRSWOR sampling fractions must imply whole-number sample sizes.",
      class = "sitemix_error_vcov_invariant",
      expected = "sampling_fraction * population_size is whole",
      actual = n_from_fraction,
      fix = "Record fractions from the observed integer denominators."
    )
  }
  n <- round(n_from_fraction)
  expected_q <- ifelse(N == n, 0, (N - n) / (N - 1))
  expected_applied <- expected_q
  corrected <- rule == "design_corrected"
  expected_applied[corrected] <- (N - n[corrected]) / N
  if (any(abs(q - expected_q) > tol) ||
      any(abs(q_se^2 - q) > tol) ||
      any(abs(applied - expected_applied) > tol) ||
      any(abs(applied_se^2 - applied) > tol)) {
    .sm_abort_vcov(
      "SRSWOR covariance multipliers are inconsistent with the recorded rule.",
      class = "sitemix_error_vcov_invariant",
      expected = "q for plug-in and (N-n)/N for design-corrected coordinates",
      actual = "inconsistent finite-population multiplier metadata",
      fix = "Construct covariance provenance with the covariance FPC metadata helper."
    )
  }
  invisible(TRUE)
}

.sm_vcov_scalar_chr <- function(x, field, allowed = NULL, allow_na = FALSE) {
  ok <- is.character(x) && length(x) == 1L
  if (!ok || (!allow_na && is.na(x)) || (!is.null(allowed) && !is.na(x) && !x %in% allowed)) {
    .sm_abort_vcov(
      paste0("`", field, "` has an invalid value."),
      class = "sitemix_error_vcov_invariant",
      expected = allowed %||% "single character value",
      actual = as.character(x),
      fix = "Use the locked `sm_vcov` metadata lexicon."
    )
  }
  invisible(TRUE)
}

.sm_vcov_scalar_int <- function(x, field, allow_na = FALSE, positive = FALSE) {
  ok <- is.integer(x) && length(x) == 1L
  if (!ok || (!allow_na && is.na(x)) || (!is.na(x) && positive && x <= 0L)) {
    .sm_abort_vcov(
      paste0("`", field, "` has an invalid value."),
      class = "sitemix_error_vcov_invariant",
      expected = if (positive) "positive integer scalar" else "integer scalar",
      actual = as.character(x),
      fix = "Use scalar metadata aligned to the site-year group."
    )
  }
  invisible(TRUE)
}

.sm_vcov_scalar_num <- function(x, field, allow_na = FALSE, positive = FALSE) {
  ok <- is.numeric(x) && length(x) == 1L
  if (!ok || (!allow_na && is.na(x)) || (!is.na(x) && (!is.finite(x) || (positive && x <= 0)))) {
    .sm_abort_vcov(
      paste0("`", field, "` has an invalid value."),
      class = "sitemix_error_vcov_invariant",
      expected = if (positive) "positive numeric scalar" else "numeric scalar",
      actual = as.character(x),
      fix = "Use scalar metadata aligned to the site-year group."
    )
  }
  invisible(TRUE)
}

.sm_vcov_num_vector <- function(x, field, k, allow_na = FALSE) {
  ok <- is.numeric(x) && length(x) %in% c(1L, k)
  if (!ok || (!allow_na && anyNA(x)) ||
      any(!is.na(x) & !is.finite(x)) ||
      any(!is.na(x) & x < 0)) {
    .sm_abort_vcov(
      paste0(field, " has invalid coordinate metadata."),
      class = "sitemix_error_vcov_invariant",
      expected = paste0("non-negative numeric length 1 or K = ", k),
      actual = as.character(x),
      fix = "Use scalar metadata or one value per covariance coordinate."
    )
  }
  invisible(TRUE)
}

.sm_vcov_chr_vector <- function(x, field, k, allowed) {
  ok <- is.character(x) && length(x) %in% c(1L, k) &&
    !anyNA(x) && all(x %in% allowed)
  if (!ok) {
    .sm_abort_vcov(
      paste0(field, " has invalid coordinate metadata."),
      class = "sitemix_error_vcov_invariant",
      expected = allowed,
      actual = as.character(x),
      fix = "Use one locked rule or one rule per covariance coordinate."
    )
  }
  invisible(TRUE)
}

.sm_validate_vcov_symmetry <- function(mat) {
  tol <- .sm_symmetry_tolerance(mat)
  asymmetry <- max(abs(mat - t(mat)))
  if (asymmetry > tol) {
    .sm_abort_vcov(
      "`matrix` must be symmetric.",
      class = "sitemix_error_vcov_invariant",
      expected = paste0("max asymmetry <= ", tol),
      actual = asymmetry,
      fix = "Symmetrize or repair covariance construction before `sm_vcov()`."
    )
  }
  invisible(TRUE)
}

.sm_validate_vcov_psd <- function(mat) {
  values <- eigen(mat, symmetric = TRUE, only.values = TRUE)$values
  tol <- .sm_psd_tolerance(mat)
  if (min(values) < -tol) {
    .sm_abort_vcov(
      "`matrix` must be positive semi-definite within tolerance.",
      class = "sitemix_error_vcov_invariant",
      expected = paste0("min eigenvalue >= ", signif(-tol, 4)),
      actual = signif(min(values), 6),
      fix = "Check covariance construction or record an allowed PSD repair."
    )
  }
  invisible(TRUE)
}

.sm_validate_vcov_rank <- function(x) {
  if (identical(x$family, "multinomial")) {
    k <- length(x$indicator_order)
    if (is.na(x$positive_support) || x$positive_support < 1L ||
        x$positive_support > k) {
      .sm_abort_vcov(
        "Multinomial `positive_support` must be between one and K.",
        class = "sitemix_error_vcov_invariant",
        expected = paste0("integer in [1, ", k, "]"),
        actual = x$positive_support,
        fix = "Record the number of categories with positive observed count."
      )
    }
    expected <- as.integer(x$positive_support - 1L)
    if (!identical(as.integer(x$matrix_rank), expected)) {
      .sm_abort_vcov(
        "Multinomial `matrix_rank` must equal `positive_support - 1`.",
        class = "sitemix_error_vcov_invariant",
        expected = expected,
        actual = x$matrix_rank,
        fix = "Use the analytic simplex support rank, including for a zero-variance census."
      )
    }
    return(invisible(TRUE))
  }

  rank <- .sm_matrix_rank(x$matrix)
  if (!identical(as.integer(rank), as.integer(x$matrix_rank))) {
    .sm_abort_vcov(
      "`matrix_rank` does not match the numerical matrix rank.",
      class = "sitemix_error_vcov_invariant",
      expected = rank,
      actual = x$matrix_rank,
      fix = "Let `sm_vcov()` compute `matrix_rank` or pass the matching value."
    )
  }
  invisible(TRUE)
}

.sm_validate_vcov_simplex <- function(mat) {
  tol <- .sm_simplex_tolerance(mat)
  residual <- as.vector(mat %*% rep(1, ncol(mat)))
  if (max(abs(residual)) > tol) {
    .sm_abort_vcov(
      "Multinomial covariance matrices must satisfy the simplex row-sum-zero identity.",
      class = "sitemix_error_vcov_invariant",
      expected = "V %*% 1 = 0",
      actual = paste(signif(residual, 6), collapse = ", "),
      fix = "Use the full-simplex multinomial covariance formula."
    )
  }
  invisible(TRUE)
}

.sm_matrix_rank <- function(mat) {
  if (!is.matrix(mat) || !is.numeric(mat) || nrow(mat) != ncol(mat) || anyNA(mat) || any(!is.finite(mat))) {
    return(NA_integer_)
  }
  if (max(abs(mat - t(mat))) > .sm_symmetry_tolerance(mat)) {
    return(NA_integer_)
  }

  values <- eigen(mat, symmetric = TRUE, only.values = TRUE)$values
  as.integer(sum(values > .sm_rank_tolerance(mat, values = values)))
}

.sm_psd_tolerance <- function(mat) {
  values <- eigen((mat + t(mat)) / 2, symmetric = TRUE, only.values = TRUE)$values
  .sm_scaled_matrix_tolerance(
    scale = max(abs(values)),
    dimension = nrow(mat),
    multiplier = 64
  )
}

.sm_rank_tolerance <- function(mat, values = NULL) {
  if (is.null(values)) {
    values <- eigen((mat + t(mat)) / 2, symmetric = TRUE, only.values = TRUE)$values
  }
  .sm_scaled_matrix_tolerance(
    scale = max(abs(values)),
    dimension = nrow(mat),
    multiplier = 8
  )
}

.sm_symmetry_tolerance <- function(mat) {
  .sm_scaled_matrix_tolerance(
    scale = norm(mat, type = "I"),
    dimension = nrow(mat),
    multiplier = 64
  )
}

.sm_simplex_tolerance <- function(mat) {
  .sm_scaled_matrix_tolerance(
    scale = norm(mat, type = "I"),
    dimension = nrow(mat),
    multiplier = 64
  )
}

.sm_scaled_matrix_tolerance <- function(scale, dimension, multiplier) {
  relative <- multiplier * max(1, dimension) * .Machine$double.eps * scale
  absolute <- multiplier * max(1, dimension) * .Machine$double.xmin
  relative + absolute
}

`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

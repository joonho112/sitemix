# Count-input wrapper -------------------------------------------------------

#' Estimate proportions and standard errors from site counts
#'
#' @encoding UTF-8
#'
#' @description
#' `sm_estimate_from_counts()` estimates a proportion and its standard error
#' for each group at each site in each year. Supply one row per site and
#' year, with the two identifiers named in `id_cols`. The denominator
#' `n_jt` is the number of students included in that row. Use the same
#' students for all counts in the row.
#'
#' @details
#' Choose `family` according to how the groups are defined. All counts
#' must be whole numbers within R's integer range. The denominator must
#' be positive and each group count must lie between zero and `n_jt`.
#' \describe{
#'   \item{\code{"binomial"} (A)}{For one group, supply a single count
#'     named \verb{c_jt_<indicator>}. For example, `indicator = "snap"`
#'     selects `c_jt_snap`, the number enrolled in SNAP. Omit `indicators`.}
#'   \item{\code{"multivariate"} (B)}{For groups that can overlap, list
#'     at least two names in `indicators`. Supply a count for each group
#'     and a count of students in both groups for every pair, even with
#'     `vjt = FALSE`. Omit `indicator`.}
#'   \item{\code{"multinomial"} (C)}{When each student belongs to exactly
#'     one category, supply at least two category counts. All columns
#'     beginning with `c_jt_` count as categories and must sum to `n_jt`
#'     in each row. Omit `indicator`. To change the order of the categories
#'     from their column order, list each suffix once in `indicators`.}
#' }
#'
#' \strong{Counting students in both groups.} At site S028 in 2024,
#' 18 of the 26 students in [prek_sim] were eligible for free or
#' reduced-price meals and 17 were enrolled in SNAP. Of these 17, 14
#' were also eligible for meals. With `indicators = c("frpm", "snap")`,
#' the three counts are `c_jt_frpm = 18`, `c_jt_snap = 17`, and
#' `c_jt_frpm_snap = 14`. The first two counts alone tell us only that
#' at least 9 students (18 + 17 - 26) and at most 17 belonged to both
#' groups. The function checks these bounds for each pair.
#'
#' Name each pair in the order given in `indicators`. The reverse name
#' alone will not work. If both orders are supplied, their counts must
#' agree. Choose labels that give each column a unique meaning. For
#' example, `c_jt_a_b` could refer to a single group `a_b` or to the
#' pair `a` and `b`. Two pairs can also yield the same name. In either
#' case, rename the groups or supply student records to [sm_estimate()].
#'
#' \strong{Covariance for overlapping groups.} Set `vjt = TRUE` to
#' estimate covariances from counts for two or three indicators. For
#' three, the pairwise bounds alone do not guarantee that all counts
#' could have come from the same students. The function checks this
#' additional condition only when you request covariance. With four or
#' more indicators, use `vjt = FALSE` (the
#' default) for separate estimates and standard errors. Requesting
#' covariance from these counts raises `sitemix_error_input_indicator_count`.
#' Use student records with [sm_estimate()] to estimate those covariances.
#'
#' Counts constructed from the same retained student rows, including the
#' same missing-value exclusions, give the same estimates and standard
#' errors up to numerical rounding when the family, indicator order, and
#' estimation options match. Covariance values also agree for supported
#' requests. The `input_mode` column distinguishes the two input types.
#'
#' @inheritParams sm_estimate
#' @param data A data frame or tibble with one row per site and year.
#'   Include the columns in \code{id_cols}, the denominator \code{n_jt} and the
#'   count columns described in \emph{Details}.
#' @param family Required. Use \code{"binomial"} for one indicator,
#'   \code{"multivariate"} for indicators that can overlap or \code{"multinomial"}
#'   for categories that partition the students.
#' @param indicator For one binary indicator, the suffix of its count
#'   column. For other families leave this at \code{NULL} (default).
#' @param indicators For overlapping indicators, give their names in the
#'   order used for joint counts. For categories, specify their order
#'   here or use the column order by leaving \code{NULL} (default).
#'   Omit for a single binary indicator.
#' @param ... Additional arguments to [sm_estimate()]. Use full argument
#'   names. This function sets `from_counts = TRUE` and
#'   `from_aggregates = FALSE`. Omit both arguments even if you would
#'   set them to `FALSE`. Passing `from_counts` raises
#'   `sitemix_error_invalid_from_counts`. You can also call
#'   `sm_estimate(..., from_counts = TRUE)` directly.
#'
#' @return A `sitemix_estimates` tibble with one row per indicator or
#'   category at each site and year. The `input_mode` is `"counts_full_suff"`.
#'   Report the observed proportion `theta_raw` with `se_raw`, or use
#'   `theta_hat` and `se` together on the scale named in `estimate_scale`.
#'   With `vjt = TRUE`, `V` contains a variance on the selected scale for
#'   A or a covariance matrix on the probability scale for B and C.
#'   See the \emph{Value} section of [sm_estimate()] for the remaining
#'   columns and object attributes.
#'
#' @seealso
#' \itemize{
#'   \item \code{\link[=sm_estimate]{sm_estimate()}} for estimation options
#'     and returned columns.
#'   \item \code{\link[=sm_estimate_from_aggregates]{sm_estimate_from_aggregates()}}
#'     for published aggregate rows.
#'   \item [sm_plot_estimates()] to plot the estimates and their standard errors.
#'   \item \code{\link[=sm_diagnose]{sm_diagnose()}} for checking estimates
#'     and their uncertainty.
#'   \item \code{vignette("a2-input-formats")} for choosing an input format.
#'   \item \code{vignette("a3-scenario-binomial")} for a binomial example
#'     using counts.
#'   \item \code{vignette("m2-scalar-se-binomial")} for why sufficient
#'     counts reproduce the binomial calculations from student rows.
#' }
#'
#' @examples
#' library(sitemix)
#'
#' # The number of students at each site and how many are enrolled in SNAP
#' counts <- readRDS(
#'   system.file("extdata", "prek_sim_counts.rds", package = "sitemix")
#' )
#' snap <- subset(
#'   counts,
#'   year == 2024,
#'   select = c(site_id, year, n_jt, c_jt_snap)
#' )
#' head(snap, 3)
#'
#' est <- sm_estimate_from_counts(snap, family = "binomial", indicator = "snap")
#' head(est[c("site_id", "n", "theta_raw", "se_raw")], 3)
#'
#' # A covariance also needs the number of students in both groups. Here four of
#' # ten students are in group a, six in group b and one in both.
#' groups <- data.frame(
#'   site_id = "S", year = 2024L, n_jt = 10L,
#'   c_jt_a = 4L, c_jt_b = 6L, c_jt_a_b = 1L
#' )
#' overlap <- sm_estimate_from_counts(
#'   groups,
#'   family = "multivariate",
#'   indicators = c("a", "b"),
#'   vjt = TRUE
#' )
#' as.matrix(overlap$V[[1]]) # the covariance is (0.1 - 0.4 * 0.6) / 10
#' @family estimation
#' @export
sm_estimate_from_counts <- function(
  data,
  family,
  indicator = NULL,
  indicators = NULL,
  id_cols = c("site_id", "year"),
  accountability_n = 30L,
  ...
) {
  if (missing(family)) {
    .sm_abort_missing_family()
  }
  dot_names <- ...names()
  if ("from_counts" %in% dot_names) {
    .sm_abort_argument(
      "`from_counts` is controlled by `sm_estimate_from_counts()`.",
      class = "sitemix_error_invalid_from_counts",
      expected = "omit `from_counts`",
      actual = "from_counts",
      call = NULL,
      fix = "Call `sm_estimate()` directly if you need to set `from_counts`."
    )
  }

  .sm_check_estimate_dots(sm_estimate_from_counts, "from_counts", dot_names, ...length())
  sm_estimate(
    data = data,
    family = family,
    indicator = indicator,
    indicators = indicators,
    id_cols = id_cols,
    accountability_n = accountability_n,
    from_counts = TRUE,
    from_aggregates = FALSE,
    ...
  )
}

# Aggregate-input wrapper ---------------------------------------------------

#' Estimate site-year proportions from published aggregate rows
#'
#' @encoding UTF-8
#'
#' @description
#' Estimate proportions and standard errors by site and year from a table
#' of published counts. For example, a school may report how many students
#' were eligible for free or reduced-price meals and how many enrolled in
#' SNAP without reporting how many students met both conditions.
#'
#' @inheritParams sm_estimate
#' @param data A data frame of counts in long or wide form, as described
#'   below. Each row must identify the site and year.
#' @param family Use \code{"binomial"} for one proportion per site and
#'   year (D0) or \code{"multivariate"} for two or more proportions (D1).
#'   Required. For mutually exclusive and exhaustive categories, supply
#'   complete category counts to [sm_estimate_from_counts()]. Here
#'   \code{"multinomial"} raises \code{sitemix_error_ambiguous_dispatch}.
#' @param indicator A single name for D0. In a long table it labels
#'   every row, replacing any existing labels. In a wide table it selects
#'   the numerator with that exact suffix. The default \code{NULL} keeps
#'   the long labels or uses the sole wide numerator. Leave this argument
#'   \code{NULL} for D1.
#' @param indicators A character vector of distinct names to select and
#'   order at least two D1 indicators. The default \code{NULL} uses all
#'   available indicators. For wide D0, a single suffix here can replace
#'   \code{indicator}. Omit \code{indicators} for long D0.
#' @param aggregate_case By default, \code{"auto"} treats one distinct
#'   indicator as D0 and two or more as D1. Specify \code{"D0"} or
#'   \code{"D1"} to require that case. The case must agree with \code{family}.
#' @param ... Additional named arguments to [sm_estimate()], such as
#'   \code{vst}, \code{min_n} and \code{vjt}. Use full names. This function
#'   sets \code{from_aggregates = TRUE} and \code{from_counts = FALSE}.
#'   Omit both switches, even if you would set them to \code{FALSE}.
#'
#'   \code{sitemix_error_invalid_from_aggregates} means the first switch
#'   was supplied.
#'
#'   \code{sitemix_error_input_path_conflict} means that you supplied
#'   \code{from_counts}.
#'
#' @details
#' \strong{Selecting one rate.} In a long table, each site, year and
#' indicator has one row with numerator \code{c_jt} and denominator
#' \code{n_jt}. Filter the rows to the rate of interest first.
#' For instance, \code{indicator = "frpm"} assigns that label to every
#' remaining row, even if the table has no \code{indicator} column.
#' Replacing several labels issues a warning and can create duplicate rows
#' for the same site, year and indicator.
#'
#' In a wide table, each site and year has one row. Here
#' \code{indicator = "frpm"} selects \code{c_jt_frpm}. Supply either one
#' common \code{n_jt} or a matching \verb{n_jt_<indicator>} for each
#' selected \verb{c_jt_<indicator>}. Mixing the two denominator formats
#' is an error. With several numerators, select one for D0 using either
#' \code{indicator} or \code{indicators}, never both.
#'
#' \strong{Percentages.} The numerator \code{c_jt} must be a whole number.
#' If the table gives a percentage and a number of students, compute the
#' count first, for instance with \code{round(n_jt * percent / 100)}. A
#' percentage rounded to one decimal place identifies the count for at
#' most 1,000 students, and a whole percentage for at most 100. For more
#' students the count is approximate, and the SE does not include the
#' rounding error.
#'
#' \strong{Column names.} The column arguments refer to the original
#' table. The function reads them together, so you can swap two names.
#' A column assigned to a new role no longer supplies its old role by
#' default. After mapping, a long \code{c_jt} or \code{indicator} column
#' cannot occur alongside wide numerator columns. Remove joint counts
#' before selecting wide marginal counts. For example, when \code{c_jt_a}
#' and \code{c_jt_b} are present, \code{c_jt_a_b} could be a joint count.
#' The function rejects this combination even if you select only \code{"a"}.
#' Use long form for an indicator named \code{"a_b"} in such a table.
#'
#' \strong{Estimating several rates.} For the wide table in the example,
#' \code{sm_estimate_from_aggregates(wide, "multivariate", vjt = TRUE)}
#' estimates both rates. Each site and year must have the same ordered set
#' of indicators. Denominators can differ. Even if both denominators are
#' nine, the counts might describe different students. Set
#' \code{sampling_relation = "same_units"} only when you know the counts
#' describe the same students.
#'
#' The two totals alone cannot tell us how often the outcomes coincide.
#' For D1 the first call warns about working independence, even if you
#' omit the matrix. With \code{vjt = TRUE}, the diagonal entries are
#' \code{se^2} on the scale in \code{estimate_scale}. The zeros elsewhere express the
#' assumption made for this calculation. See [sm_frechet_envelope()] for
#' pairwise bounds on raw covariances under its stated assumptions and for
#' separate sensitivity analyses.
#'
#' \strong{Subgroups.} A \code{subgroup} column requires a choice even
#' if each site and year occurs only once. To analyze just one subgroup,
#' keep its rows and remove the subgroup column. To keep all subgroups,
#' choose one of two arrangements.
#' \itemize{
#'   \item [sm_pivot_subgroups_to_sites()] gives each site and subgroup
#'     pair its own identifier (D0, Framing X).
#'   \item [sm_pivot_subgroups_to_indicators()] keeps the groups as
#'     indicators within sites (D1, Framing Y).
#' }
#' Specify \code{framing} to retain this label in the estimates.
#' For an indicator pivot called \code{fy}, use
#' \code{indicators = attr(fy, "indicator_set")} to preserve its order.
#'
#' \strong{Suppressed counts.} By default, either a publisher flag or
#' a missing numerator with a positive denominator marks a row as
#' suppressed. A missing flag by itself leaves the row unmarked. In wide
#' form a publisher flag applies to every selected indicator in that row.
#' Use long form if the publisher flags indicators separately. A custom
#' \code{suppression_when} replaces the default rule. Check the counts
#' first with [sm_suppression_report()].
#'
#' With \code{suppression = "drop"}, the row stays in the result and
#' requires a published denominator. If the publisher also hides the
#' denominator, exclude the row first (the entire site and year for D1)
#' or specify a justified bound for a sensitivity analysis. The bound
#' does not establish the sample size. When any retained row is suppressed,
#' leave \code{vjt = FALSE} and \code{fpc = NULL}. Suppressed rows cannot
#' enter either the D1a or the D1b calculation in [sm_frechet_envelope()].
#'
#' @return A \code{sitemix_estimates} tibble with one row for each site,
#'   year and indicator. Pair \code{theta_raw} with \code{se_raw} for the
#'   proportion and its standard error. Pair \code{theta_hat} with \code{se}
#'   on the scale named by \code{estimate_scale}. The \code{var_method}
#'   column records how the standard error was calculated.
#'
#'   Where \code{flag_suppressed} is true, both estimates and both standard
#'   errors are missing. With \code{suppression = "upper_bound"}, separate
#'   \code{sensitivity_*} columns describe the variance under the stated
#'   assumptions. A hidden denominator leaves the sensitivity variance
#'   missing even when a bound is recorded.
#'
#'   With \code{vjt = TRUE}, the \code{V} column contains one-by-one
#'   matrices for D0 or diagonal matrices for D1, stored as [sm_vcov()]
#'   objects. See [sm_estimate()] for all columns and attributes.
#'
#' @seealso
#' [sm_plot_estimates()] to plot the estimates, including the rows that the
#' publisher withheld.
#'
#' \code{vignette("a5-published-aggregates")} for examples with published
#' counts.
#'
#' \code{vignette("m5-aggregate-engines")} for the assumptions behind D0 and D1.
#'
#' @examples
#' library(sitemix)
#'
#' # A published table with one row for each site
#' counts <- readRDS(
#'   system.file("extdata", "prek_sim_counts.rds", package = "sitemix")
#' )
#' published <- subset(
#'   counts,
#'   year == 2024,
#'   select = c(site_id, year, n_jt, c_jt_frpm)
#' )
#' head(published, 3)
#'
#' meals <- sm_estimate_from_aggregates(
#'   published,
#'   family = "binomial",
#'   indicator = "frpm"
#' )
#' head(meals[c("site_id", "n", "theta_raw", "se_raw")], 3)
#'
#' # A table with other column names. A "*" marks a count that was withheld.
#' report <- data.frame(
#'   site_id = c("S", "T", "U"), year = 2024L, indicator = "meals",
#'   cases = c(1L, 2L, NA), total = 10L, flag = c("", "", "*")
#' )
#' rates <- sm_estimate_from_aggregates(
#'   report,
#'   family = "binomial",
#'   numerator_col = "cases",
#'   denominator_col = "total",
#'   suppression_col = "flag",
#'   suppression_flag_value = "*"
#' )
#' rates[c("site_id", "n", "flag_suppressed", "theta_raw", "se_raw")]
#' @family estimation
#' @export
sm_estimate_from_aggregates <- function(
  data,
  family,
  indicator = NULL,
  indicators = NULL,
  id_cols = c("site_id", "year"),
  numerator_col = NULL,
  denominator_col = NULL,
  indicator_col = NULL,
  subgroup_col = NULL,
  aggregate_case = c("auto", "D0", "D1"),
  framing = NA_character_,
  sampling_relation = c("unknown", "same_units", "different_units"),
  accountability_n = 30L,
  suppression = c("drop", "upper_bound"),
  suppression_col = NULL,
  suppression_flag_value = NULL,
  suppression_when = NULL,
  suppressed_theta_hat = 0.5,
  suppression_sensitivity_acknowledge = FALSE,
  suppressed_n_strategy = c("observed_n", "worst_case_bound"),
  suppressed_n_bound = NULL,
  ...
) {
  if (missing(family)) {
    .sm_abort_missing_family()
  }
  dot_names <- ...names()
  if ("from_aggregates" %in% dot_names) {
    .sm_abort_argument(
      "`from_aggregates` is controlled by `sm_estimate_from_aggregates()`.",
      class = "sitemix_error_invalid_from_aggregates",
      expected = "omit `from_aggregates`",
      actual = "from_aggregates",
      call = NULL,
      fix = "Call `sm_estimate()` directly if you need to set `from_aggregates`."
    )
  }

  .sm_check_estimate_dots(sm_estimate_from_aggregates, "from_aggregates", dot_names, ...length())
  sm_estimate(
    data = data,
    family = family,
    indicator = indicator,
    indicators = indicators,
    id_cols = id_cols,
    numerator_col = numerator_col,
    denominator_col = denominator_col,
    indicator_col = indicator_col,
    subgroup_col = subgroup_col,
    aggregate_case = aggregate_case,
    framing = framing,
    sampling_relation = sampling_relation,
    accountability_n = accountability_n,
    suppression = suppression,
    suppression_col = suppression_col,
    suppression_flag_value = suppression_flag_value,
    suppression_when = suppression_when,
    suppressed_theta_hat = suppressed_theta_hat,
    suppression_sensitivity_acknowledge = suppression_sensitivity_acknowledge,
    suppressed_n_strategy = suppressed_n_strategy,
    suppressed_n_bound = suppressed_n_bound,
    from_counts = FALSE,
    from_aggregates = TRUE,
    ...
  )
}

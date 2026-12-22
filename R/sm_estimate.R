# Public estimation dispatch ------------------------------------------------

#' Estimate site-year proportions and standard errors
#'
#' @encoding UTF-8
#'
#' @description
#' Estimate a proportion and its standard error (SE) for each site and
#' year. For example, to estimate the fraction of students eligible for
#' free or reduced-price meals, use \code{family = "binomial"} and
#' \code{indicator = "frpm"} with the student records in [prek_sim].
#' The first pair of columns to look at is \code{theta_raw} and \code{se_raw}.
#' Multiply both by 100 to report a percentage and its SE in percentage
#' points.
#'
#' With several outcomes per student, choose \code{"multivariate"} if the
#' outcomes can overlap and \code{"multinomial"} if each student belongs to
#' exactly one category. Set \code{vjt = TRUE} to estimate the covariances.
#'
#' @details
#' \strong{Choosing the input.} By default each row describes one student.
#' The two wrappers select the input for you.
#'
#' [sm_estimate_from_counts()] sets \code{from_counts} for counts from
#' a common sample.
#'
#' [sm_estimate_from_aggregates()] sets \code{from_aggregates}
#' for published tables. The letters in the table identify these cases in
#' the examples and methods articles.
#'
#' \tabular{llll}{
#'   Input \tab \code{binomial} \tab \code{multivariate} \tab \code{multinomial} \cr
#'   Student rows \tab A \tab B \tab C \cr
#'   Sufficient counts \tab A \tab B \tab C \cr
#'   Published aggregates \tab D0 \tab D1 \tab Not supported \cr
#' }
#'
#' For example, the numbers of students eligible for meals and enrolled
#' in SNAP do not tell us how many meet both conditions. To estimate
#' their covariance in B from counts, supply both marginal counts and
#' the joint count. With more indicators, supply every pairwise count
#' in the order given by \code{indicators}. For two or three indicators,
#' \code{vjt = TRUE} checks that a common sample could produce the counts.
#' With four or more, use student records to estimate the matrix. You
#' can still use counts for the separate estimates with \code{vjt = FALSE}.
#'
#' For published tables, D0 uses one numerator and denominator. D1 uses
#' several marginal counts. Its optional matrix sets the covariances to
#' zero under a working independence assumption. Equal denominators
#' alone do not establish that the same students contributed to each
#' count. Record what you know in \code{sampling_relation}. See
#' [sm_frechet_envelope()] to examine other assumptions about overlap.
#'
#' \strong{Missing observations and order.} With student records, each
#' estimate uses students with complete data on all requested indicators.
#' Adding an indicator can therefore change the denominator for the
#' first one. Use \code{attr(sm_diagnose(x, verbose = FALSE), "student_counts")}
#' to find losses, including groups that lost all their records. The
#' call stops if no complete records remain anywhere.
#'
#' For a categorical variable, the result includes every category observed
#' in at least one group after exclusions. It omits unused factor levels.
#' To compare the same categories in separate analyses, supply counts,
#' including zeros for absent categories.
#'
#' An explicit indicator order takes precedence. Otherwise indicator and
#' category factors retain the order of the levels used. Site identifiers
#' are converted to character, including factors. Text sorts in UTF-8
#' byte order and years sort numerically. Empty site identifiers and
#' empty category labels are invalid.
#'
#' \strong{Input errors.} The call stops if you leave out \code{family}
#' (\code{sitemix_error_invalid_family}) or set both \code{from_counts}
#' and \code{from_aggregates} to \code{TRUE}
#' (\code{sitemix_error_input_path_conflict}). It also stops if you ask for
#' multinomial estimates from published aggregates
#' (\code{sitemix_error_ambiguous_dispatch}).
#' For C, supply all category counts with \code{from_counts = TRUE}.
#' The function checks argument values even when the chosen input
#' does not use them. It checks required columns and combinations of
#' arguments for the input in use.
#'
#' \strong{How the SE depends on the sample.} Let \eqn{C} of \eqn{n}
#' students have the outcome, and write \eqn{p=C/n}. For independent
#' students with a common probability of the outcome, the usual
#' estimated variance of an interior proportion is \eqn{p(1-p)/n}.
#' With \code{bias_correction = "binomial_bc"} the denominator is \eqn{n-1}.
#'
#' For simple random sampling without replacement from a list of size
#' \eqn{N>1}, the default variance has the additional factor
#' \eqn{(N-n)/(N-1)}. For the corrected interior variance, the factor
#' is \eqn{1-n/N}. The SE takes the square root of the corresponding
#' factor. At a census, including a list of one student, the sampling
#' SE is zero for that list.
#'
#' \strong{Changing the scale.} By default \code{theta_hat} is
#' \eqn{\arcsin\sqrt{p}}{asin(sqrt(p))}. Before either correction,
#' the first-order approximation for its SE at an interior proportion is
#' \deqn{\mathrm{SE}(\hat\theta) = 1 / (2\sqrt{n}).}{SE(theta_hat) = 1 / (2 * sqrt(n)).}
#' The default calculation also uses this expression at zero and one,
#' where the usual derivative argument breaks down. The choice of
#' \code{boundary_method} affects the SE on the proportion scale.
#' For corrected interior variances the arcsine and logit SEs follow
#' from the delta method.
#'
#' With \code{anscombe = TRUE} the estimate becomes
#' \deqn{\arcsin\sqrt{(C+3/8)/(n+3/4)}.}{asin(sqrt((C + 3/8)/(n + 3/4))).}
#' The approximate SE uses \eqn{n+1/2} in place of \eqn{n}.
#' Requesting this adjustment on another scale raises
#' \code{sitemix_error_anscombe_requires_arcsine}. See
#' \code{vignette("m2-scalar-se-binomial", package = "sitemix")}.
#'
#' \strong{Reading the method labels.} The \code{var_method} column
#' records how the function obtained the SE for each row.
#' \itemize{
#'   \item Arcsine: \code{"arcsine_vst"}, \code{"arcsine_anscombe"},
#'     or \code{"arcsine_delta_binomial_bc"}.
#'   \item Logit: \code{"logit_delta"} or
#'     \code{"logit_delta_binomial_bc"}.
#'   \item Untransformed: \code{"binomial"} or \code{"binomial_bc"}.
#'   \item \code{"wilson_boundary_surrogate"} identifies the Wilson SE at zero or one.
#'   \item \code{"agresti_coull_boundary_surrogate"} identifies the alternative SE.
#'   \item Suppressed rows: \code{"suppressed_drop"} or
#'     \code{"suppression_sensitivity"}.
#' }
#' [sm_smooth_variance()] records experimental alternatives with
#' \code{" + gvf_smooth_loglinear"} or \code{" + gvf_smooth_gam"}
#' in \code{var_method_smoothed}. They replace \code{var_method} only
#' when an allowed overwrite is requested. Older \code{" + fh_smooth_*"}
#' labels can still be read. The method used for a covariance matrix is
#' recorded separately in its \code{vcov_method} field. See [sm_vcov()].
#'
#' @param data A data frame or tibble with the two columns in \code{id_cols}.
#'   For student records, include the outcome columns named in \code{indicator}
#'   or \code{indicators}. For counts, supply \code{n_jt} and the \verb{c_jt_*}
#'   columns described in [sm_estimate_from_counts()]. For published
#'   tables, see [sm_estimate_from_aggregates()] for column names and
#'   how to specify your own.
#' @param family Required. Use \code{"binomial"} for a single binary outcome,
#'   \code{"multivariate"} for several binary outcomes that can overlap, or
#'   \code{"multinomial"} for mutually exclusive and exhaustive categories.
#'   Published tables allow only the first two choices.
#' @param indicator One name, or \code{NULL} (default). In student records,
#'   name the binary column (logical or numeric 0/1) for A or the category
#'   column (factor or character) for C. For A counts, give the suffix
#'   of the count column. In a wide D0 table, \code{"snap"} selects
#'   \code{c_jt_snap}. In a long D0 table, first subset the rows to SNAP.
#'   This argument labels all remaining rows. Leave it \code{NULL} for B,
#'   multinomial counts and D1.
#' @param indicators A character vector, or \code{NULL} (default). Give the
#'   indicator names in order for B or D1, or the category suffixes in
#'   order for C counts. A wide D0 table accepts a single suffix here
#'   in place of \code{indicator}. Omit for A, categorical student records
#'   and long D0 tables.
#' @param id_cols Names of the site and year columns, in that order.
#'   Defaults to \code{c("site_id", "year")}.
#' @param vst Scale for \code{theta_hat} and \code{se}. Use \code{"arcsine"} (default)
#'   for the arcsine square root, \code{"logit"} for the log odds or \code{"none"}
#'   for the proportion. The result records this choice in \code{estimate_scale}.
#' @param boundary_method How to calculate \code{se_raw} when the observed
#'   proportion is zero or one. The default, \code{"wilson_floor"}, uses
#'   the half-width of the 95 percent Wilson interval divided by the
#'   corresponding normal quantile. The \code{"agresti_coull"} option uses
#'   an adjusted binomial SE. Choose \code{"none"} to retain a zero raw SE.
#'   All three leave the observed proportion unchanged and set
#'   \code{flag_zero_cell = TRUE}. The logit is undefined at either endpoint.
#' @param bias_correction By default (\code{NULL}) use the observed proportion
#'   in the binomial variance formula. Use \code{"binomial_bc"} for the
#'   \eqn{n-1} correction at interior proportions, including the delta
#'   method SEs. The correction for B and C applies to the joint matrix.
#'   Incompatible with \code{anscombe = TRUE}.
#' @param vjt Set to \code{TRUE} to include a covariance matrix for each site
#'   and year in \code{V}. Defaults to \code{FALSE}. If any observed proportion
#'   is zero or one, matrix output precludes the Agresti--Coull choice.
#'   See \emph{Scale conventions} for the scale of each matrix.
#' @param min_n The \code{flag_small_n} indicator marks denominators below
#'   this positive integer (default \code{10L}). The estimate stays in the result.
#' @param accountability_n The \code{flag_below_accountability} indicator marks
#'   denominators below this positive integer (default \code{30L}). The row
#'   stays in the result.
#' @param fpc Population size for simple random sampling without replacement.
#'   Leave \code{NULL} (default) for no finite population correction. Supply a
#'   positive whole number for a common size. If sizes differ, supply
#'   one value per input row, repeating the same size within each site
#'   and year. For example, with student records in \code{d}, use
#'   \code{fpc = d$roster_size} if each student's row gives the size of the
#'   full roster. Each size must be at least the retained sample size.
#'   Equality gives a census. Omit \code{fpc} if any aggregate row is
#'   suppressed, including rows kept for a sensitivity analysis.
#' @param anscombe Set to \code{TRUE} for the adjusted arcsine estimate and SE
#'   in \emph{Details}. Defaults to \code{FALSE}. Requires \code{vst = "arcsine"}
#'   and rules out \code{boundary_method = "agresti_coull"} and
#'   \code{bias_correction = "binomial_bc"}.
#' @param from_counts Set to \code{TRUE} for one row of sufficient counts per
#'   site and year. Defaults to \code{FALSE}. [sm_estimate_from_counts()]
#'   sets this argument for you. Leave \code{from_aggregates} off.
#' @param na_action With student records, \code{"drop_rows"} (default) warns
#'   and omits records with missing values for any requested indicator.
#'   With \code{"error"} any such value
#'   raises \code{sitemix_error_input_missing}.
#' @param description A single string, or \code{NULL} (default).
#'   An optional label stored in the returned object's
#'   \code{description} attribute.
#' @param from_aggregates A single logical value (default \code{FALSE}).
#'   Set to \code{TRUE} for published aggregates (D0/D1).
#'   [sm_estimate_from_aggregates()] sets it for you. Leave
#'   \code{from_counts = FALSE} for this input type.
#' @param aggregate_case For a published table, \code{"auto"} (default)
#'   infers the case from the indicators. Specify \code{"D0"} for one
#'   indicator or \code{"D1"} for several. Ignored for other inputs once
#'   the value has been checked.
#' @param framing How you arranged published subgroups. The default is
#'   \code{NA_character_}. Choose \code{"subgroup_as_site"} for separate
#'   site and subgroup pairs or \code{"subgroup_as_indicator"} for several
#'   groups within each site. This labels the result without
#'   reshaping the table. After a pivot, specify this argument to keep
#'   the label. If omitted, the result has missing \code{framing} values
#'   even if the input contains a column of that name. Other values raise \code{sitemix_error_invalid_framing}.
#' @param sampling_relation Who contributed to each D1 count? Use
#'   \code{"same_units"} for the same people (D1a), \code{"different_units"}
#'   for different groups (D1b), or \code{"unknown"} (default) when the
#'   table does not say. The \code{d1_regime} labels are \code{"D1a"}, \code{"D1b"}
#'   and \code{"unknown"}, respectively. Only D1 uses this information.
#'   Other values raise \code{sitemix_error_invalid_sampling_relation}.
#' @param suppression How to handle published rows with suppressed counts.
#'   Despite its name, \code{"drop"} (default) keeps a row with a known
#'   denominator and leaves its estimates and SEs missing. First exclude
#'   hidden denominators if using this option. In D1 retain complete
#'   sets of indicators for each site and year.
#'
#'   With \code{"upper_bound"}, the main estimates and SEs remain missing.
#'   Separate columns describe a sensitivity analysis. If any rows are
#'   suppressed, this option requires \code{vst = "arcsine"}, \code{anscombe = FALSE}
#'   and explicit acknowledgement below. Suppressed rows cannot supply
#'   covariance matrices or inputs to [sm_frechet_envelope()].
#' @param suppression_col Name of the publisher's flag column. By default
#'   (\code{NULL}) use \code{suppression_flag} if present. A missing numerator
#'   can also identify a suppressed row.
#' @param suppression_flag_value One or more values that mark suppression.
#'   With text or factor flags, specify how the publisher marked a
#'   suppressed count. Use \code{"*"} for an asterisk. Include \code{""}
#'   only if a blank means suppressed. For logical flags, including
#'   those returned by the subgroup pivots, leave the default \code{NULL}
#'   or supply a single \code{TRUE}. If \code{TRUE}
#'   denotes an observed count, reverse the flag first. A function of
#'   counts alone in \code{suppression_when} can bypass flag conversion.
#' @param suppression_when An optional function of counts \code{C} and \code{N},
#'   returning one logical value per row. By default (\code{NULL}), sitemix
#'   uses the flag and missing numerators. A function replaces this
#'   rule. Its optional \code{flag} argument receives the logical flag after
#'   conversion. For example, \code{function(C, N, flag) is.na(C) | flag}
#'   marks both missing numerators and flagged rows. Always mark a
#'   missing numerator when the denominator is positive.
#' @param suppressed_theta_hat Probability for the variance calculation
#'   with \code{suppression = "upper_bound"}. Supply a finite number strictly
#'   between zero and one. With suppressed rows the value must be \code{0.5}
#'   (default), which maximizes Bernoulli variance. The function records
#'   it in \code{sensitivity_probability} and leaves the estimate missing.
#' @param suppression_sensitivity_acknowledge Set to \code{TRUE} to acknowledge
#'   that the additional variances describe a hypothetical case. Required
#'   for \code{"upper_bound"} with suppressed rows. Defaults to \code{FALSE}.
#' @param suppressed_n_strategy Use \code{"observed_n"} (default) for published
#'   denominators. Use \code{"worst_case_bound"} to record an upper bound
#'   for a hidden denominator. Both choices retain any published denominator
#'   as \code{n}, \code{n_eff} and the sensitivity denominator on suppressed rows.
#'   When the denominator is hidden, \code{n} and \code{n_eff} record the bound.
#'   No numerical sensitivity variance is available. Size flags compare
#'   the bound with the thresholds. A bound of 10 can leave \code{flag_small_n}
#'   false even if fewer than 10 students contributed.
#' @param suppressed_n_bound Positive integer no larger than \code{min_n}, or
#'   \code{NULL} (default). Required for a hidden denominator when recording
#'   a bound with \code{"upper_bound"} and \code{"worst_case_bound"}.
#'   A bound never replaces an observed denominator.
#' @param numerator_col Name of the column to use as \code{c_jt}. With \code{NULL}
#'   (default), use \code{c_jt} in a long table or the \verb{c_jt_*} columns
#'   in a wide table.
#' @param denominator_col Name of the column to map to \code{n_jt}.
#'   Leave \code{NULL} (default) to use the standard denominator columns.
#' @param indicator_col A single column name, or \code{NULL}
#'   (default). Maps long-form aggregate indicator labels to
#'   \code{indicator}; \code{NULL} uses that name if present.
#' @param subgroup_col A single column name, or \code{NULL}
#'   (default). This identifies the subgroup column, called \code{subgroup}
#'   by default. Before estimation, either select one subgroup and
#'   remove this column or use one of the two subgroup pivots.
#'   Naming the column does not perform the pivot.
#'
#' @return A \code{sitemix_estimates} tibble. Each row describes one
#'   indicator or category at a site in a given year. The first 18
#'   columns are present for every input.
#'
#' \describe{
#'   \item{\code{site_id}, \code{year}, \code{indicator}}{The site (character),
#'     year (integer) and indicator or category name (character).}
#'   \item{\code{theta_raw}, \code{se_raw}}{Observed proportion \eqn{C/n} and
#'     its SE on the proportion scale.}
#'   \item{\code{theta_hat}, \code{se}}{Estimate and SE on the selected scale.
#'     Both pairs are numeric. When the publisher suppresses a count,
#'     all four entries are missing, even for a sensitivity analysis.}
#'   \item{\code{n}}{Integer denominator. If the publisher withholds the
#'     denominator, this can be a recorded upper bound.}
#'   \item{\code{n_eff}}{Denominator for the transformed SE. With the
#'     Anscombe adjustment, this is \eqn{n+1/2}, although the point
#'     transformation uses \eqn{n+3/4}. Otherwise it equals \code{n}.
#'     The finite population correction leaves it unchanged.}
#'   \item{\code{estimate_scale}, \code{transform}}{The scale of \code{theta_hat}
#'     and \code{se} (\code{"none"}, \code{"arcsine"}, \code{"arcsine_anscombe"} or
#'     \code{"logit"}) and the name of the transformation.}
#'   \item{\code{var_method}}{The SE calculation used for the row.
#'     See the method labels in \emph{Details}.}
#'   \item{\code{flag_small_n}, \code{flag_below_accountability}}{Flags for the two
#'     size thresholds. Each is true below its threshold.}
#'   \item{\code{flag_zero_cell}}{\code{TRUE} for an observed zero or one,
#'     \code{FALSE} for an interior proportion and \code{NA} if the numerator
#'     is suppressed.}
#'   \item{\code{flag_suppressed}}{\code{TRUE} if the publisher suppressed this
#'     count. Always \code{FALSE} for student records and sufficient counts.}
#'   \item{\code{input_mode}, \code{framing}}{The input type and the
#'     subgroup arrangement, if specified. Input types are \code{"student_level"},
#'     \code{"counts_full_suff"} and \code{"aggregate"}.}
#' }
#'
#' Additional columns depend on the call.
#'
#' \describe{
#'   \item{Suppression}{If a published table contains suppressed rows,
#'     \code{estimate_status} distinguishes observed estimates, retained
#'     missing values and sensitivity analyses. To interpret a sensitivity analysis,
#'     use its assumed probability and denominator,
#'     \code{sensitivity_probability}, \code{sensitivity_n}, \code{sensitivity_var_raw}
#'     and \code{sensitivity_var}. With an observed denominator, probability
#'     0.5 gives raw variance \eqn{0.25/n}. With a hidden denominator
#'     the sensitivity denominator and variances are missing.
#'     \code{sensitivity_method} and \code{sensitivity_acknowledged} record the
#'     choice and its acknowledgement.}
#'   \item{Sampling without replacement}{With \code{fpc}, \code{population_size},
#'     \code{sampling_fraction} and \code{sampling_design} describe the sample.
#'     The conventional variance factor is
#'     \code{fpc_variance_multiplier}. Its square root is
#'     \code{fpc_se_multiplier}. Check \code{variance_rule} to identify the
#'     calculation.
#'     The factors applied to the variance and SE, relative to this rule
#'     without a correction, appear in \code{variance_multiplier_applied} and
#'     \code{se_multiplier_applied}.}
#'   \item{Covariances}{With \code{vjt = TRUE}, \code{V} is a list of
#'     [sm_vcov()] objects. A and D0 give a one-by-one matrix.
#'     B, C and D1 also have an integer column \code{K} giving the number
#'     of indicators or categories. Each matrix has \code{K} rows and
#'     \code{K} columns.}
#' }
#'
#' Use \code{attr(x, "family")} to see which family produced \code{x}.
#' Other attributes include the optional label \code{description} and
#' \code{sitemix_role} (normally \code{"summary_uncertainty"}).
#'
#' For published tables, \code{aggregate_case} gives D0 or D1 and
#' \code{suppression} records how suppressed rows and their denominators
#' were handled. For D1, \code{sampling_relation} records who contributed,
#' \code{denominator_pattern} describes the denominators (\code{"common"},
#' \code{"varying"}, \code{"incomplete"} or \code{"mixed"}) and \code{d1_regime} records
#' the case. Use \code{d1_regime_by_group} to see the number of indicators,
#' relation, pattern and case for each site and year. After smoothing,
#' \code{smoothing} describes the target, method, fit and relationship
#' to the original matrices.
#' @section Scale conventions:
#' For a single outcome (A or D0) and published margins (D1), the matrix
#' diagonal equals \code{se^2}. For example, with the default arcsine
#' transformation, \code{vcov_scale} is \code{"arcsine_delta"}.
#'
#' For overlapping indicators (B) and mutually exclusive categories (C),
#' use the matrix with \code{theta_raw}, even if you transformed the
#' individual estimates. The diagonal usually equals \code{se_raw^2}. In C
#' a category with proportion zero or one has a zero row and column.
#' Its separate Wilson SE can still be positive. This preserves the
#' constraint that the category proportions sum to one.
#'
#' To check which variance belongs on the diagonal, see \code{diag_contract}
#' in [sm_vcov()]. With \code{fpc} the matrix also records the population
#' size, sampling fraction, correction, applied multiplier and variance
#' rule. See \code{vignette("m8-output-contract", package = "sitemix")}.
#'
#' @section Using the estimates in other analyses:
#' Run [sm_diagnose()] before selecting rows. For inverse-variance
#' weighting, use identified, finite estimates with finite, strictly
#' positive SEs. A census with a zero SE has no ordinary inverse-variance
#' weight. Keep suppressed rows and sensitivity analyses separate.
#' \code{sensitivity_var} cannot serve as an SE.
#'
#' If you use a smoothed SE, keep \code{var_method_smoothed} and the original
#' SE and method. For a joint analysis, retain whole groups of indicators
#' for each site and year. Check the order (\code{indicator_order} and the
#' matrix dimension names) and scale (\code{vcov_scale}) against the estimates.
#' For a worked analysis, see
#' \code{vignette("a8-downstream-workflows", package = "sitemix")}.
#'
#' @references
#' Agresti, A. & Coull, B. A. (1998). Approximate is better than
#' "exact" for interval estimation of binomial proportions.
#' \emph{The American Statistician}, \bold{52}(2), 119--126.
#' \doi{10.1080/00031305.1998.10480550}
#'
#' Anscombe, F. J. (1948). The transformation of Poisson, binomial
#' and negative-binomial data. \emph{Biometrika}, \bold{35}(3/4),
#' 246--254. \ifelse{latex}{\verb{doi:10.1093/biomet/35.3-4.246}}{
#' \doi{10.1093/biomet/35.3-4.246}}
#'
#' Wilson, E. B. (1927). Probable inference, the law of succession,
#' and statistical inference. \emph{Journal of the American
#' Statistical Association}, \bold{22}(158), 209--212.
#'
#' @seealso
#' \itemize{
#'   \item \code{vignette("a1-getting-started", package = "sitemix")} for a first analysis.
#'   \item [sm_plot_estimates()], [sm_plot_se()] and [sm_plot_trends()] to plot
#'     the estimates and their standard errors.
#'   \item \code{vignette("m1-statistical-foundations", package = "sitemix")}
#'     for the sampling assumptions.
#'   \item [sm_pivot_subgroups_to_sites()] and
#'     [sm_pivot_subgroups_to_indicators()] for tables with subgroups.
#' }
#'
#' @section Saving estimates and preparing reports:
#' Use \code{saveRDS()} to keep a complete result. For a report, use
#' \code{as.data.frame(x)} and select the identifiers, an estimate and its
#' matching SE, scale, method and flags. Include \code{estimate_status} and
#' any \verb{sensitivity_*} columns needed to interpret the row. Converting
#' to a data frame does not check whether a row is suitable for analysis.
#'
#' Printing an estimate shows the number of sites, years and indicators
#' and whether the result includes matrices. Use \code{format(x)} for
#' a short description of its dimensions.
#'
#' A subset can retain the original student counts even after rows have
#' been removed. Keep the 18 required columns in order and all eight
#' design columns when you supplied \code{fpc}. Removing or renaming a required
#' column gives a plain table. Keep \code{V} and \code{K} together when both are
#' present. Renaming a matrix column or a linked smoothing column
#' can cause an error. Extracting one column with \code{drop = TRUE} returns its vector
#' or list. For example, \code{x[, "theta_raw", drop = TRUE]} extracts
#' the proportions.
#'
#' With \pkg{dplyr}, filtering a single indicator to one site can retain
#' the estimate class. Selecting only the site and proportion yields a
#' table for reporting. To analyze several sets of records together,
#' combine compatible inputs and estimate again. Binding results cannot
#' combine their sampling histories. For results saved by version 0.3.1,
#' repeat the estimation from the original inputs before further calculations.
#'
#' @examples
#' library(sitemix)
#' students <- subset(prek_sim, year == 2024)
#'
#' # What share of the students at each site is eligible for free or
#' # reduced-price meals, and how precisely do we know it?
#' est <- sm_estimate(students, family = "binomial", indicator = "frpm")
#' head(est[c("site_id", "n", "theta_raw", "se_raw")], 3)
#'
#' # The same estimates on the arcsine scale, the default for theta_hat and se
#' head(est[c("site_id", "n", "theta_hat", "se", "estimate_scale")], 3)
#'
#' # A student can be eligible for meals and enrolled in SNAP. The covariance
#' # matrix of the two proportions uses the number of students in both groups.
#' both <- sm_estimate(
#'   students,
#'   family = "multivariate",
#'   indicators = c("frpm", "snap"),
#'   vjt = TRUE
#' )
#' head(both[c("site_id", "indicator", "n", "theta_raw", "se_raw")], 2)
#' as.matrix(both$V[[1]])
#' @family estimation
#' @export
sm_estimate <- function(
  data,
  family,
  indicator = NULL,
  indicators = NULL,
  id_cols = c("site_id", "year"),
  vst = c("arcsine", "logit", "none"),
  boundary_method = c("wilson_floor", "agresti_coull", "none"),
  bias_correction = NULL,
  vjt = FALSE,
  min_n = 10L,
  accountability_n = 30L,
  fpc = NULL,
  anscombe = FALSE,
  from_counts = FALSE,
  na_action = c("drop_rows", "error"),
  description = NULL,
  from_aggregates = FALSE,
  aggregate_case = c("auto", "D0", "D1"),
  framing = NA_character_,
  sampling_relation = c("unknown", "same_units", "different_units"),
  suppression = c("drop", "upper_bound"),
  suppression_col = NULL,
  suppression_flag_value = NULL,
  suppression_when = NULL,
  suppressed_theta_hat = 0.5,
  suppression_sensitivity_acknowledge = FALSE,
  suppressed_n_strategy = c("observed_n", "worst_case_bound"),
  suppressed_n_bound = NULL,
  numerator_col = NULL,
  denominator_col = NULL,
  indicator_col = NULL,
  subgroup_col = NULL
) {
  if (missing(family)) {
    .sm_abort_missing_family()
  }

  family <- .sm_validate_family(family)
  .sm_validate_from_counts_arg(from_counts)
  .sm_validate_from_aggregates_arg(from_aggregates)
  if (isTRUE(from_counts) && isTRUE(from_aggregates)) {
    .sm_abort_aggregate(
      "`from_counts` and `from_aggregates` are mutually exclusive.",
      class = "sitemix_error_input_path_conflict",
      call = NULL,
      expected = "exactly one aggregate/count input path",
      actual = "both TRUE",
      fix = "Use `from_counts = TRUE` for full sufficient counts or `from_aggregates = TRUE` for published aggregate rows."
    )
  }
  vst <- .sm_public_choice(vst, c("arcsine", "logit", "none"), "vst", "sitemix_error_invalid_vst")
  boundary_method <- .sm_public_choice(
    boundary_method,
    c("wilson_floor", "agresti_coull", "none"),
    "boundary_method",
    "sitemix_error_invalid_boundary"
  )
  na_action <- .sm_public_choice(
    na_action,
    c("drop_rows", "error"),
    "na_action",
    "sitemix_error_invalid_na_action"
  )
  path_controls <- .sm_normalize_estimation_path_controls(
    aggregate_case = aggregate_case,
    framing = framing,
    sampling_relation = sampling_relation,
    suppression = suppression,
    suppression_col = suppression_col,
    suppression_flag_value = suppression_flag_value,
    suppression_when = suppression_when,
    suppressed_theta_hat = suppressed_theta_hat,
    suppressed_n_strategy = suppressed_n_strategy,
    suppressed_n_bound = suppressed_n_bound,
    numerator_col = numerator_col,
    denominator_col = denominator_col,
    indicator_col = indicator_col,
    subgroup_col = subgroup_col
  )
  aggregate_case <- path_controls$aggregate_case
  framing <- path_controls$framing
  sampling_relation <- path_controls$sampling_relation
  suppression <- path_controls$suppression
  suppressed_n_strategy <- path_controls$suppressed_n_strategy
  .sm_validate_suppression_sensitivity_acknowledge(suppression_sensitivity_acknowledge)

  if (isTRUE(from_aggregates)) {
    if (identical(family, "binomial")) {
      return(.sm_engine_aggregate_d0(
        data = data,
        indicator = indicator,
        indicators = indicators,
        id_cols = id_cols,
        numerator_col = numerator_col,
        denominator_col = denominator_col,
        indicator_col = indicator_col,
        subgroup_col = subgroup_col,
        aggregate_case = aggregate_case,
        framing = framing,
        vst = vst,
        boundary_method = boundary_method,
        bias_correction = bias_correction,
        vjt = vjt,
        min_n = min_n,
        accountability_n = accountability_n,
        fpc = fpc,
        anscombe = anscombe,
        suppression = suppression,
        suppression_col = suppression_col,
        suppression_flag_value = suppression_flag_value,
        suppression_when = suppression_when,
        suppressed_theta_hat = suppressed_theta_hat,
        suppression_sensitivity_acknowledge = suppression_sensitivity_acknowledge,
        suppressed_n_strategy = suppressed_n_strategy,
        suppressed_n_bound = suppressed_n_bound,
        description = description
      ))
    }
    if (identical(family, "multivariate")) {
      return(.sm_engine_aggregate_d1(
        data = data,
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
        vst = vst,
        boundary_method = boundary_method,
        bias_correction = bias_correction,
        vjt = vjt,
        min_n = min_n,
        accountability_n = accountability_n,
        fpc = fpc,
        anscombe = anscombe,
        suppression = suppression,
        suppression_col = suppression_col,
        suppression_flag_value = suppression_flag_value,
        suppression_when = suppression_when,
        suppressed_theta_hat = suppressed_theta_hat,
        suppression_sensitivity_acknowledge = suppression_sensitivity_acknowledge,
        suppressed_n_strategy = suppressed_n_strategy,
        suppressed_n_bound = suppressed_n_bound,
        description = description
      ))
    }
    if (identical(family, "multinomial")) {
      .sm_abort_aggregate(
        "Published aggregate-input dispatch does not implement multinomial composition estimation.",
        class = "sitemix_error_ambiguous_dispatch",
        call = NULL,
        expected = c("family = \"binomial\" for D0", "family = \"multivariate\" for D1"),
        actual = family,
        fix = "Use full sufficient counts for Scenario C, or keep aggregate marginals in the D0/D1 paths."
      )
    }
  }

  if (identical(family, "binomial")) {
    return(.sm_engine_binomial(
      data = data,
      indicator = indicator,
      indicators = indicators,
      id_cols = id_cols,
      vst = vst,
      boundary_method = boundary_method,
      bias_correction = bias_correction,
      vjt = vjt,
      min_n = min_n,
      accountability_n = accountability_n,
      fpc = fpc,
      anscombe = anscombe,
      from_counts = from_counts,
      na_action = na_action,
      description = description
    ))
  }

  if (identical(family, "multivariate")) {
    return(.sm_engine_multivariate(
      data = data,
      indicator = indicator,
      indicators = indicators,
      id_cols = id_cols,
      vst = vst,
      boundary_method = boundary_method,
      bias_correction = bias_correction,
      vjt = vjt,
      min_n = min_n,
      accountability_n = accountability_n,
      fpc = fpc,
      anscombe = anscombe,
      from_counts = from_counts,
      na_action = na_action,
      description = description
    ))
  }

  .sm_engine_multinomial(
    data = data,
    indicator = indicator,
    indicators = indicators,
    id_cols = id_cols,
    vst = vst,
    boundary_method = boundary_method,
    bias_correction = bias_correction,
    vjt = vjt,
    min_n = min_n,
    accountability_n = accountability_n,
    fpc = fpc,
    anscombe = anscombe,
    from_counts = from_counts,
    na_action = na_action,
    description = description
  )
}

# Check dots before evaluating them. In particular, do not put the data or a
# function body in the call attached to a misspelled-argument condition.
.sm_check_estimate_dots <- function(wrapper, controlled, supplied, n_dots) {
  if (!n_dots) return(invisible(NULL))
  # R 4.1.0-4.1.2 mark unnamed dots with NA rather than "" or NULL.
  named <- supplied[!is.na(supplied) & nzchar(supplied)]
  available <- setdiff(names(formals(sm_estimate)), c(names(formals(wrapper)), controlled))
  invalid <- unique(named[!named %in% available | duplicated(named)])
  if (length(invalid)) {
    .sm_abort_argument(
      paste0("Unknown or repeated argument: ", .sm_cli_collapse(invalid, quote = TRUE), "."),
      actual = invalid,
      fix = "Check the argument names in `sm_estimate()` and supply each once.",
      call = NULL
    )
  }
  if (n_dots > length(available)) {
    .sm_abort_argument(
      "Too many positional arguments for `sm_estimate()`.",
      actual = n_dots,
      fix = "Use named arguments and remove any extra values.",
      call = NULL
    )
  }
  # Match named arguments first. Reserve the former position of the other
  # input switch so old positional calls cannot silently change meaning.
  other <- setdiff(c("from_counts", "from_aggregates"), controlled)
  positional <- setdiff(available, named)[seq_len(n_dots - length(named))]
  if (other %in% c(named, positional)) {
    .sm_abort_aggregate(
      paste0("The wrapper controls the input path. Omit `", other, "`."),
      class = "sitemix_error_input_path_conflict",
      call = NULL,
      expected = paste0("omit `", other, "`"),
      actual = other,
      fix = "Name the remaining arguments or call `sm_estimate()` directly to set the input path."
    )
  }
  invisible(NULL)
}

.sm_abort_missing_family <- function() {
  .sm_abort_argument(
    "`family` is required.",
    class = "sitemix_error_invalid_family",
    expected = c("binomial", "multivariate", "multinomial"),
    actual = "missing",
    location = list(argument = "family"),
    fix = "Pass `family = \"binomial\"`, `\"multivariate\"`, or `\"multinomial\"`."
  )
}

.sm_normalize_estimation_path_controls <- function(
  aggregate_case,
  framing,
  sampling_relation,
  suppression,
  suppression_col,
  suppression_flag_value,
  suppression_when,
  suppressed_theta_hat,
  suppressed_n_strategy,
  suppressed_n_bound,
  numerator_col,
  denominator_col,
  indicator_col,
  subgroup_col
) {
  aggregate_case <- .sm_public_choice(
    aggregate_case,
    c("auto", "D0", "D1"),
    "aggregate_case",
    "sitemix_error_invalid_aggregate_case"
  )
  framing <- .sm_validate_aggregate_framing_arg(framing)
  sampling_relation <- .sm_validate_sampling_relation_arg(sampling_relation)
  suppression <- .sm_public_choice(
    suppression,
    c("drop", "upper_bound"),
    "suppression",
    "sitemix_error_invalid_suppression_mode"
  )
  suppressed_n_strategy <- .sm_public_choice(
    suppressed_n_strategy,
    c("observed_n", "worst_case_bound"),
    "suppressed_n_strategy",
    "sitemix_error_invalid_suppressed_n"
  )

  .sm_validate_optional_path_column(
    suppression_col,
    "suppression_col",
    class = "sitemix_error_invalid_suppression_col"
  )
  .sm_validate_suppression_flag_value(suppression_flag_value)
  .sm_validate_suppression_when_arg(suppression_when)
  .sm_validate_suppressed_theta_hat(suppressed_theta_hat)
  .sm_validate_optional_suppressed_n_bound(suppressed_n_bound)
  mapping_controls <- list(
    numerator_col = numerator_col,
    denominator_col = denominator_col,
    indicator_col = indicator_col,
    subgroup_col = subgroup_col
  )
  for (arg in names(mapping_controls)) {
    .sm_validate_optional_path_column(
      mapping_controls[[arg]],
      arg,
      class = "sitemix_error_invalid_aggregate_schema"
    )
  }

  list(
    aggregate_case = aggregate_case,
    framing = framing,
    sampling_relation = sampling_relation,
    suppression = suppression,
    suppressed_n_strategy = suppressed_n_strategy
  )
}

.sm_validate_optional_path_column <- function(x, arg, class) {
  if (!is.null(x) &&
      (!is.character(x) || length(x) != 1L || is.na(x) || !nzchar(x))) {
    abort <- if (identical(class, "sitemix_error_invalid_aggregate_schema")) {
      .sm_abort_aggregate
    } else {
      .sm_abort_argument
    }
    abort(
      paste0("`", arg, "` must be NULL or one non-empty column name."),
      class = class,
      expected = "NULL or one non-empty column name",
      actual = as.character(x),
      location = list(argument = arg),
      fix = "Pass a source column name only when the corresponding aggregate control is used."
    )
  }
  invisible(TRUE)
}

.sm_validate_optional_suppressed_n_bound <- function(x) {
  if (is.null(x)) {
    return(invisible(TRUE))
  }
  issue <- .sm_integer_scalar_issue(x)
  if (!is.null(issue)) {
    .sm_abort_aggregate(
      paste0("`suppressed_n_bound` must be NULL or one positive integer (", issue, ")."),
      class = "sitemix_error_invalid_suppressed_n",
      expected = "NULL or one positive integer",
      actual = .sm_integer_actual(x),
      location = list(argument = "suppressed_n_bound"),
      fix = "Use NULL unless a hidden-denominator sensitivity path needs an explicit operational bound."
    )
  }
  invisible(TRUE)
}

.sm_public_choice <- function(value, choices, arg, class) {
  if (is.character(value) && length(value) > 1L && identical(value, choices)) {
    value <- choices[[1]]
  }
  if (!is.character(value) || length(value) != 1L || is.na(value) || !value %in% choices) {
    .sm_abort_argument(
      paste0("`", arg, "` must be one supported value."),
      class = class,
      expected = choices,
      actual = as.character(value),
      fix = paste0("Use one of: ", paste(choices, collapse = ", "), ".")
    )
  }
  # c(a = "logit") and I("logit") are the same choice as "logit".
  choices[[match(value, choices)]]
}

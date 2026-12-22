#' sitemix: Site- and group-level proportions and sampling uncertainty
#'
#' @encoding UTF-8
#'
#' @description
#' Estimate a proportion and its standard error for each site and year.
#' For example, what proportion of the students at a site are eligible
#' for free or reduced-price meals? Choose a function based on the records
#' you have.
#'
#' @section Choosing a function:
#' \describe{
#'   \item{One row per student}{Use [sm_estimate()]. For a first analysis,
#'     try the simulated records for 50 sites in [prek_sim]. See
#'     \code{vignette("a1-getting-started", package = "sitemix")}.}
#'   \item{Counts for each site and year}{Use [sm_estimate_from_counts()]
#'     if you have all the counts needed for the analysis. For overlapping
#'     indicators, these include the number of students who meet both
#'     conditions for each pair. The examples in [prek_sim] show how to
#'     load the corresponding counts.}
#'   \item{A published table}{Use [sm_suppression_report()] to count the
#'     rows the publisher suppressed. Use [sm_estimate_from_aggregates()]
#'     for one numerator and denominator (D0) or several indicators with
#'     separate totals (D1).}
#' }
#'
#' @section Reading the estimates:
#' For a single binary indicator (A), report \code{theta_raw} with
#' \code{se_raw} on the proportion scale. To work on the analysis scale,
#' use \code{theta_hat} with \code{se}. Check \code{estimate_scale} to see
#' which transformation was used. [sm_diagnose()] summarizes the sample
#' sizes and flags estimates that warrant a closer look.
#'
#' What would vary if we sampled again? A standard error depends on the
#' population we want to describe and how we sampled it. See
#' \code{vignette("m1-statistical-foundations", package = "sitemix")}.
#' The formulas in the installed vignettes need an internet connection.
#' Without one they appear as LaTeX code.
#'
#' @section Plotting the results:
#' [sm_plot_estimates()] shows each proportion beside its standard error.
#' [sm_plot_trends()] follows a few sites over time, and [sm_plot_se()] shows
#' how the standard errors depend on the number of students. For a covariance
#' matrix, use [sm_plot_covariance()]. [sm_plot_smoothing()] and
#' [sm_plot_frechet()] show the results of [sm_smooth_variance()] and
#' [sm_frechet_envelope()]. Each function returns a \code{ggplot} object that
#' you can edit. These functions need the \pkg{ggplot2} package. The
#' estimation functions work without it.
#'
#' @section Several proportions at one site:
#' With \code{vjt = TRUE}, the result includes a covariance matrix for
#' each site and year. A single indicator gives a one-by-one matrix.
#' For overlapping indicators (B), joint counts tell us how often two
#' indicators occur together. For mutually exclusive categories (C),
#' the category counts must sum to the denominator. Since the proportions
#' sum to one, their covariance matrix is singular. See [sm_estimate()]
#' for the sampling assumptions and the effect of empty categories.
#'
#' Published totals for each indicator alone (D1) do not tell us who
#' meets both conditions. The optional matrix sets these covariances
#' to zero. Use [sm_frechet_envelope()] to examine how other assumptions
#' about overlap would affect the analysis.
#'
#' @section Citing sitemix:
#' \code{citation("sitemix")} gives separate entries for the installed
#' software and for Lee and Hooper (2026), \emph{SoftwareX} 36, 103131,
#' \doi{10.1016/j.softx.2026.103131}. The article used version 0.3.1.
#'
#' @author
#' \strong{Author and maintainer}: JoonHo Lee \email{jlee296@@ua.edu}
#' (ORCID: \href{https://orcid.org/0009-0006-4019-8703}{0009-0006-4019-8703}),
#' Assistant Professor, The University of Alabama.
#'
#' @seealso
#' [sm_vcov()] describes the objects in \code{V}. Use \code{as.matrix()}
#' to extract a matrix and check \code{vcov_scale} before using it.
#' [sm_smooth_variance()] fits a model across sites to estimate standard
#' errors. This feature is experimental.
#'
#' Repository: \url{https://github.com/joonho112/sitemix}
#'
#' Issues: \url{https://github.com/joonho112/sitemix/issues}.
#'
#' @keywords internal
"_PACKAGE"

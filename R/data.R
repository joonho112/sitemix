#' Simulated pre-kindergarten enrollment at 50 sites
#'
#' Each row represents one simulated student at a pre-kindergarten site in
#' one school year. The same 50 sites appear each year from 2021 through
#' 2025. Student identifiers are unique to each row, so the records cannot
#' be used to follow individual students over time.
#'
#' @format A tibble with 7,845 rows and 7 columns. The four indicators are
#'   integers coded 1 for yes and 0 for no. A student can belong to more
#'   than one group.
#' \describe{
#'   \item{student_id}{Student identifier, `"ST00001"` through `"ST07845"`.}
#'   \item{site_id}{Site identifier, `"S001"` through `"S050"`.}
#'   \item{year}{School year, 2021 through 2025.}
#'   \item{frpm}{Was the student eligible for free or reduced-price meals?}
#'   \item{snap}{Was the student enrolled in SNAP?}
#'   \item{wic}{Was the student enrolled in WIC?}
#'   \item{tanf}{Was the student enrolled in TANF?}
#' }
#'
#' @details
#' In 2024, one of the nine students at site S001 was eligible for free or
#' reduced-price meals. The data do not tell us whether that student
#' received meals.
#'
#' Enrollment ranges from 6 to 134 students per site and year. In 157 of
#' the 250 site-years, no student was enrolled in TANF. These examples
#' illustrate how site size and rare events affect estimation. All students
#' and sites are simulated. The proportions do not describe actual caseloads.
#'
#' The simulation assigns sites to three size groups and varies annual
#' enrollment around each site's typical size. Correlated site effects on
#' the logit scale and a Gaussian copula within each site and year generate
#' associations among the indicators. The `build_info` attribute records
#' the design targets, calibrated parameters, and a summary of the panel.
#'
#' Two files in `inst/extdata` contain the same data at different levels.
#' \itemize{
#'   \item `prek_sim.csv` contains the individual student records.
#'   \item `prek_sim_counts.rds` has one row per site and year. Its 13
#'     columns give the site, year, enrollment, four group counts, and
#'     the number of students in both groups for each of the six pairs.
#' }
#' Locate either file with [system.file()].
#'
#' The article by Lee and Hooper (2026), \doi{10.1016/j.softx.2026.103131},
#' uses the simulated panel with package version 0.3.1. For the article's
#' code and inputs, see the
#' \href{https://github.com/joonho112/sitemix/tree/0c8c22ce92850de9bc889b4f3e5295e4ed163dd7/paper}{archive}.
#' Use \code{citation("sitemix")} to identify the installed software.
#'
#' @source
#' `inst/scripts/build-prek-sim.R` generates the records without external
#' data.
#'
#' `inst/extdata/prek_sim_design.txt` describes the model
#' and summarizes the simulated panel.
#'
#' @seealso
#' \itemize{
#'   \item \code{\link[=sm_estimate]{sm_estimate()}} for estimating site-level
#'     proportions from the student rows.
#'   \item \code{\link[=sm_estimate_from_counts]{sm_estimate_from_counts()}}
#'     for estimation from the bundled count table.
#'   \item \code{vignette("a1-getting-started")} for the applied tutorial.
#' }
#'
#' @examples
#' library(sitemix)
#'
#' # One row for each student. All students and sites are simulated.
#' head(prek_sim)
#'
#' # How many students does each site have in each year?
#' head(table(prek_sim$site_id, prek_sim$year))
#'
#' # The same data as counts. Nine students at S001 in 2024, one eligible for meals.
#' counts <- readRDS(
#'   system.file("extdata", "prek_sim_counts.rds", package = "sitemix")
#' )
#' subset(counts, site_id == "S001" & year == 2024)
#' @docType data
#' @keywords datasets
#' @family datasets
#' @name prek_sim
"prek_sim"

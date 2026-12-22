#' Plot the covariance matrix for one site and year
#'
#' @encoding UTF-8
#'
#' @description
#' `sm_plot_covariance()` draws the covariance matrix stored in `V` for one
#' site and year, with the value printed in each cell. Blue cells are
#' positive and orange cells are negative.
#'
#' @details
#' \strong{Why does the covariance matter?} Suppose we compare two
#' proportions at the same site. The variance of their difference is
#' \eqn{V_{11}+V_{22}-2V_{12}}{V11 + V22 - 2 V12}. In the example, one of nine
#' students at S001 is eligible for free or reduced-price meals (`frpm`),
#' two others are enrolled in SNAP (`snap`), and no student is in both
#' groups. The covariance is negative, -0.00274, and so the difference is
#' less precise than it would be with a covariance of zero.
#'
#' \strong{Units.} `V` usually describes proportions between 0 and 1, and so
#' its values are small. Multiply a value by 10,000 for squared percentage
#' points. The variance of `frpm` at S001 is 0.0110, or 110 squared percentage
#' points, and its square root is the standard error of 10.5 percentage
#' points. If `V` describes transformed estimates instead, the heading says so.
#' On the arcsine scale, for example, each variance is about
#' \eqn{1/(4n)}{1/(4n)}, so two indicators with the same `n` have the same one.
#' The shading is relative to the largest value in the matrix shown. Compare
#' the numbers, not the colors, of two figures.
#'
#' \strong{Where the covariances come from.} A note under the figure gives the
#' source. With student records or complete counts for each pair, the
#' covariance uses the number of students in both groups. For mutually
#' exclusive categories, it follows from the proportions and cannot be
#' positive. Published counts without this overlap do not identify the
#' covariance. The package then stores zeros as an assumption, and the cells
#' read \dQuote{0 (assumed)}. A cell that reads \dQuote{0} was calculated.
#'
#' @param x A `sitemix_estimates` tibble with a `V` column, from
#'   [sm_estimate()] or one of its wrappers with `vjt = TRUE`.
#' @param site_id,year One site and one year. You can leave out either
#'   argument if `x` has a single value for it.
#' @param indicator Two or more indicators, in the order you want them. With
#'   `NULL` (default), all indicators in the matrix are shown.
#' @param digits Number of significant digits to print, from 1 to 6.
#'
#' @return A `ggplot` object, as for [sm_plot_estimates()]. It holds the matrix
#'   for the chosen site and year only.
#'
#' @seealso [sm_vcov()] for the matrix object, and [sm_plot_frechet()] for the
#'   covariances that published counts allow.
#'   \code{vignette("a4-multivariate-multinomial", package = "sitemix")} uses the
#'   covariance to compare two proportions.
#'
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' library(sitemix)
#' students <- subset(prek_sim, year == 2024)
#' est <- sm_estimate(
#'   students,
#'   family = "multivariate",
#'   indicators = c("frpm", "snap", "wic"),
#'   vjt = TRUE
#' )
#' sm_plot_covariance(est, site_id = "S001")
#'
#' # Two indicators, with more digits
#' sm_plot_covariance(
#'   est,
#'   site_id = "S001",
#'   indicator = c("frpm", "snap"),
#'   digits = 5
#' )
#'
#' @export
sm_plot_covariance <- function(x, site_id = NULL, year = NULL, indicator = NULL, digits = 3L) {
  digits <- .sm_plot_count(digits, "digits", most = 6L)
  shown <- .sm_plot_covariance_data(x, site_id, year, indicator, digits)
  .sm_plot_require_ggplot2("sm_plot_covariance")
  .sm_plot_covariance_draw(shown)
}

.sm_plot_one_matrix <- function(x, site_id, year) {
  .sm_plot_validate_x(x)
  if (!"V" %in% names(x)) {
    .sm_plot_abort_data(
      "`x` has no covariance matrices.",
      expected = "a `V` column", actual = names(x),
      fix = "Estimate the proportions again with `vjt = TRUE`."
    )
  }
  chosen <- .sm_plot_chosen_rows(x, site_id, year, NULL)
  group <- unique(paste(x$site_id[chosen$keep], x$year[chosen$keep], sep = ", "))
  if (length(group) != 1L) {
    .sm_plot_abort_selection(
      "Choose one site and one year. Each has its own covariance matrix.",
      actual = paste(length(group), "matrices selected"),
      fix = "Supply one value of `site_id` and one value of `year`."
    )
  }
  # The rows of a group hold the same matrix.
  first <- chosen$keep[1L]
  v <- x$V[[first]]
  .sm_plot_check_matrix_source(v, attr(x, "aggregate_case", exact = TRUE), x$estimate_scale[first])
  list(v = v, group = group)
}

# The heading and the word "assumed" depend on how `V` was made. Published
# counts without the overlap have zeros off the diagonal, on the scale of the
# estimates. Stop if a matrix was changed so that it no longer agrees.
.sm_plot_check_matrix_source <- function(v, aggregate_case, estimate_scale) {
  assumed <- identical(v$vcov_method, "working_independence")
  agrees <- assumed == identical(aggregate_case, "D1")
  if (assumed && agrees) {
    matrix <- as.matrix(v)
    agrees <- all(matrix[row(matrix) != col(matrix)] == 0) &&
      identical(v$vcov_scale, .sm_vcov_scale_from_estimate_scale(estimate_scale))
  }
  if (!agrees) {
    .sm_plot_abort_data(
      "The matrix in `V` does not agree with the way `x` was estimated.",
      expected = "the matrix returned by the estimation function",
      fix = "Estimate the proportions again and leave `V` unchanged."
    )
  }
  invisible(TRUE)
}

.sm_plot_covariance_data <- function(x, site_id, year, indicator, digits) {
  one <- .sm_plot_one_matrix(x, site_id, year)
  v <- one$v
  labels <- v$indicator_order
  chosen <- .sm_plot_select(labels, indicator, "indicator", sorted = FALSE)
  if (length(chosen) < 2L) {
    .sm_plot_abort_selection(
      "A covariance needs at least two indicators.",
      actual = chosen,
      fix = if (length(labels) > 1L) {
        "Name two or more, or leave out `indicator`."
      } else {
        "Estimate two or more indicators together with `family = \"multivariate\"`."
      }
    )
  }
  matrix <- as.matrix(v)[match(chosen, labels), match(chosen, labels), drop = FALSE]
  cells <- expand.grid(row = seq_along(chosen), column = seq_along(chosen), KEEP.OUT.ATTRS = FALSE)
  value <- matrix[cbind(cells$row, cells$column)]
  text <- formatC(value, digits = digits, format = "fg", flag = "#")
  text[value %in% 0] <- "0"
  assumed <- identical(v$vcov_method, "working_independence")
  if (assumed) text[cells$row != cells$column] <- "0\n(assumed)"
  what <- switch(v$vcov_scale,
    raw = "estimated proportions", arcsine_delta = "arcsine estimates",
    logit_delta = "logit estimates"
  )
  unit <- if (identical(v$vcov_scale, "raw")) {
    paste(
      "Variances are on the diagonal. Proportions run from 0 to 1, so multiply by",
      "10,000 for squared percentage points."
    )
  } else {
    "Variances are on the diagonal."
  }
  source <- switch(as.character(v$vcov_method),
    sur = "Covariances use the number of students in both groups.",
    multinomial = "Each student belongs to one category, so the covariances cannot be positive.",
    working_independence = paste0(
      "The published counts do not say how many students are in both groups.\n",
      "The covariances were set to 0, not estimated."
    )
  )
  list(
    cells = data.frame(
      row = chosen[cells$row], column = chosen[cells$column], value = value, text = text,
      stringsAsFactors = FALSE
    ),
    labels = chosen,
    title = paste0("Covariance matrix of the ", what, "\n", one$group),
    caption = .sm_plot_caption(unit, source),
    alt = paste0(
      "Covariance matrix for ", one$group, " with rows and columns ",
      paste(chosen, collapse = ", "), "."
    )
  )
}

.sm_plot_covariance_draw <- function(shown) {
  force(shown)
  cells <- shown$cells
  limit <- max(abs(cells$value))
  if (limit == 0) limit <- 1
  cells$row <- factor(cells$row, levels = rev(shown$labels))
  cells$column <- factor(cells$column, levels = shown$labels)
  cells$ink <- ifelse(abs(cells$value) > 0.62 * limit, "white", "#1A1A1A")
  ggplot2::ggplot(
    cells, ggplot2::aes(x = .data$column, y = .data$row, fill = .data$value)
  ) +
    ggplot2::geom_tile(colour = "white", linewidth = 1.2) +
    ggplot2::geom_text(
      ggplot2::aes(label = .data$text, colour = .data$ink), size = 3.6, lineheight = 0.95
    ) +
    ggplot2::scale_colour_identity() +
    ggplot2::scale_fill_gradient2(
      low = .sm_plot_colours[["orange"]], mid = "#F0F0F0", high = .sm_plot_colours[["blue"]],
      midpoint = 0, limits = c(-limit, limit), guide = "none"
    ) +
    ggplot2::scale_x_discrete(
      position = "top", expand = c(0, 0), labels = ggplot2::label_wrap_gen(16)
    ) +
    ggplot2::scale_y_discrete(expand = c(0, 0), labels = ggplot2::label_wrap_gen(20)) +
    ggplot2::labs(
      x = NULL, y = NULL, subtitle = shown$title, caption = shown$caption, alt = shown$alt
    ) +
    .sm_plot_theme() +
    ggplot2::theme(panel.grid.major = ggplot2::element_blank())
}

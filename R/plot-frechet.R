#' Plot the range of covariances that published counts allow
#'
#' @encoding UTF-8
#'
#' @description
#' `sm_plot_frechet()` draws the pairwise results of [sm_frechet_envelope()].
#' Each row is a site, and the line runs from the smallest to the largest
#' covariance.
#'
#' @details
#' \strong{What do two published counts tell us?} Suppose a school reports
#' that one of its nine students is eligible for free or reduced-price meals
#' and two are enrolled in SNAP. Zero or one student can be in both groups.
#' At S001 in the example, the covariance of the two proportions therefore
#' lies between -0.0027 and 0.0096. With more students, the range is
#' generally narrower. A line that crosses the dashed line at zero says that
#' the counts do not even determine the sign.
#'
#' \strong{Bounds and sensitivity ranges.} With `population_regime = "d1a"`,
#' both counts describe the same students, and the two ends are bounds for
#' those counts. They are drawn as solid blue lines. With
#' `population_regime = "d1b"`, the counts may describe different students.
#' Each end is then the product of the two standard errors and the smallest
#' or largest correlation that the two proportions allow. That correlation
#' reaches 1 only if the proportions are equal, and -1 only if they add to 1.
#' This is a sensitivity analysis and not a bound, and the lines are dashed
#' and orange. Neither is a confidence interval.
#'
#' \strong{Single points.} If one of the proportions is 0% or 100%, a range
#' shrinks to a point at zero. For the same students, the covariance of the
#' observed proportions then is zero. For different students, the correlation
#' is undefined and the package uses zero in its place. A range of the second
#' kind also shrinks to zero if one of the standard errors is 0. Notes under
#' the figure say which applies.
#'
#' \strong{Matrices for sensitivity analysis.} For three or more indicators,
#' the envelope also holds full matrices adjusted to be positive
#' semidefinite. The figure does not show them. It uses only
#' `raw_pairwise_intervals`.
#'
#' @param x The result of [sm_frechet_envelope()].
#' @param site_id,year Values to show. Each must match the column exactly. With
#'   `NULL` (default), all values are used.
#' @param indicator Indicators to show. Both members of a pair must be named.
#'   With `NULL` (default), every pair has its own panel.
#' @param show_names `TRUE` or `FALSE` to write the names of the sites. With
#'   `NULL` (default), names appear for up to 30 rows. More than three pairs
#'   need a second row of panels, and each row of panels lists the sites again.
#'
#' @return A `ggplot` object, as for [sm_plot_estimates()].
#'
#' @seealso [sm_frechet_envelope()] for the calculation and its conditions.
#'   [sm_plot_covariance()] shows a covariance estimated from the records.
#'   \code{vignette("a7-variance-smoothing-and-frechet", package = "sitemix")}
#'   gives a worked example.
#'
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' library(sitemix)
#' counts <- readRDS(
#'   system.file("extdata", "prek_sim_counts.rds", package = "sitemix")
#' )
#' published <- subset(
#'   counts,
#'   year == 2024,
#'   select = c(site_id, year, n_jt, c_jt_frpm, c_jt_snap)
#' )
#' # Students, those eligible for meals, and those enrolled in SNAP
#' head(published, 3)
#'
#' # The counts leave out how many students are in both groups. The call warns
#' # that it sets the covariances to zero.
#' est <- sm_estimate_from_aggregates(
#'   published,
#'   family = "multivariate",
#'   sampling_relation = "same_units",
#'   vjt = TRUE
#' )
#' envelope <- sm_frechet_envelope(est, population_regime = "d1a")
#' sm_plot_frechet(envelope, site_id = c("S001", "S031", "S037"))
#'
#' # All 50 sites
#' sm_plot_frechet(envelope)
#'
#' @export
sm_plot_frechet <- function(
  x,
  site_id = NULL,
  year = NULL,
  indicator = NULL,
  show_names = NULL
) {
  show_names <- .sm_plot_flag(show_names, "show_names", automatic = TRUE)
  if (!inherits(x, "sm_frechet_envelope")) {
    .sm_abort_input(
      "`x` must be the result of `sm_frechet_envelope()`.",
      class = "sitemix_error_input_class", call = NULL,
      expected = "sm_frechet_envelope", actual = paste(class(x), collapse = "/"),
      fix = "Pass the D1 estimates to `sm_frechet_envelope()` first."
    )
  }
  .sm_validate_frechet_envelope_object(x)
  shown <- .sm_plot_frechet_data(x, site_id, year, indicator, show_names)
  .sm_plot_require_ggplot2("sm_plot_frechet")
  .sm_plot_frechet_draw(shown)
}

.sm_plot_frechet_rows <- function(ranges, site_id, year, indicator) {
  chosen <- list(
    site_id = .sm_plot_select(ranges$site_id, site_id, "site_id"),
    year = .sm_plot_select(ranges$year, year, "year"),
    indicator = .sm_plot_select(
      c(ranges$indicator_1, ranges$indicator_2), indicator, "indicator", sorted = FALSE
    )
  )
  if (length(chosen$indicator) < 2L) {
    .sm_plot_abort_selection(
      "A covariance needs two indicators.",
      actual = chosen$indicator, fix = "Name both indicators of a pair."
    )
  }
  keep <- which(
    ranges$site_id %in% chosen$site_id & ranges$year %in% chosen$year &
      ranges$indicator_1 %in% chosen$indicator & ranges$indicator_2 %in% chosen$indicator
  )
  .sm_plot_check_matched(
    chosen,
    list(
      site_id = ranges$site_id[keep], year = ranges$year[keep],
      indicator = c(ranges$indicator_1[keep], ranges$indicator_2[keep])
    ),
    list(
      site_id = !is.null(site_id), year = !is.null(year), indicator = !is.null(indicator)
    )
  )
  keep <- keep[order(
    match(ranges$site_id[keep], chosen$site_id), match(ranges$year[keep], chosen$year)
  )]
  ranges[keep, , drop = FALSE]
}

# Names such as "a and b" could make two pairs look the same, so quote them.
.sm_plot_pair_names <- function(first, second) {
  names_shown <- paste(first, "and", second)
  if (anyDuplicated(names_shown) || any(grepl(" and ", c(first, second), fixed = TRUE))) {
    names_shown <- paste0("\"", first, "\" and \"", second, "\"")
  }
  names_shown
}

.sm_plot_frechet_words <- function(same, ranges) {
  collapsed <- ranges$pairwise_covariance_lower == ranges$pairwise_covariance_upper
  undefined <- collapsed & is.na(ranges$pairwise_correlation_lower)
  zero_se <- collapsed & !undefined
  which_ones <- function(chosen) {
    if (any(undefined) && any(zero_se)) {
      several_years <- length(unique(ranges$year)) > 1L
      place <- .sm_plot_place(ranges$site_id, ranges$year, several_years)
      # One site can have both kinds of zero, for different pairs.
      several <- any(place[undefined] %in% place[zero_se])
      if (several) {
        place <- paste0(place, ", ", .sm_plot_pair_names(ranges$indicator_1, ranges$indicator_2))
      }
      noun <- if (several) "range" else if (several_years) "site-year" else "site"
      paste0(" (", .sm_plot_name_or_count(unique(place[chosen]), noun), ")")
    }
  }
  if (same) {
    return(list(
      x_name = "Smallest and largest possible covariance (squared proportions)",
      notes = c(
        "The two counts describe the same students, but not how many are in both groups.",
        "Each line runs from the smallest to the largest covariance that the counts allow.",
        if (any(collapsed)) {
          "A single point: one of the proportions is 0% or 100%, so the covariance is 0."
        }
      )
    ))
  }
  list(
    x_name = "Sensitivity range for the covariance (squared proportions)",
    notes = c(
      "The two counts may describe different students. This is a sensitivity analysis, not a bound.",
      "Each end uses the two standard errors and the smallest or largest correlation the proportions allow.",
      if (any(undefined)) {
        paste0(
          "A single point", which_ones(undefined),
          ": a proportion is 0% or 100%. The correlation is undefined, and 0 is used."
        )
      },
      if (any(zero_se)) {
        paste0("A single point", which_ones(zero_se), ": one of the standard errors is 0.")
      }
    )
  )
}

.sm_plot_frechet_data <- function(x, site_id, year, indicator, show_names) {
  ranges <- .sm_plot_frechet_rows(x$raw_pairwise_intervals, site_id, year, indicator)
  same <- identical(x$population_regime, "d1a")
  several_years <- length(unique(ranges$year)) > 1L
  pair <- paste(ranges$indicator_1, ranges$indicator_2, sep = "\r")
  pairs <- unique(pair)
  first <- match(pairs, pair)
  place_id <- paste(ranges$site_id, ranges$year, sep = "\r")
  places <- unique(place_id)
  at <- match(places, place_id)
  row_labels <- .sm_plot_place(ranges$site_id[at], ranges$year[at], several_years)
  if (same) row_labels <- paste0(row_labels, " (n = ", ranges$n_common[at], ")")
  # Pairs sit side by side up to three. After that, they also stack.
  stacked <- length(places) * ceiling(length(pairs) / 3)
  if (is.null(show_names)) show_names <- stacked <= 30L
  marks <- data.frame(
    row = match(place_id, places), pair = match(pair, pairs),
    lower = ranges$pairwise_covariance_lower, upper = ranges$pairwise_covariance_upper,
    stringsAsFactors = FALSE
  )
  noun <- if (several_years) "site-year" else "site"
  pair_names <- .sm_plot_pair_names(ranges$indicator_1[first], ranges$indicator_2[first])
  words <- .sm_plot_frechet_words(same, ranges)
  heading <- c(
    if (length(pairs) == 1L) pair_names, if (!several_years) ranges$year[1L]
  )
  list(
    marks = marks, same = same, pair_names = pair_names,
    row_labels = if (show_names) .sm_plot_wrap(row_labels, 28L) else rep("", length(places)),
    row_title = if (!show_names) {
      paste0(
        .sm_plot_count_words(length(places), noun),
        if (is.null(site_id)) ", by site ID" else ", in the order given"
      )
    },
    x_name = words$x_name,
    subtitle = if (length(heading)) paste(heading, collapse = ", "),
    caption = .sm_plot_caption(words$notes),
    alt = paste0(
      "Horizontal segments showing a range of covariances for ",
      .sm_plot_count_words(length(places), noun), " and ",
      .sm_plot_count_words(length(pairs), "pair"), " of indicators. A vertical line marks zero."
    )
  )
}

.sm_plot_frechet_draw <- function(shown) {
  force(shown)
  marks <- shown$marks
  row_id <- seq_along(shown$row_labels)
  several <- length(shown$pair_names) > 1L
  named <- is.null(shown$row_title)
  marks$pair <- factor(marks$pair, levels = seq_along(shown$pair_names))
  marks$row <- factor(marks$row, levels = rev(row_id))
  colour <- if (shown$same) .sm_plot_colours[["blue"]] else .sm_plot_colours[["orange"]]
  ends <- data.frame(
    row = rep(marks$row, 2L), pair = rep(marks$pair, 2L), value = c(marks$lower, marks$upper)
  )
  plot <- ggplot2::ggplot(marks, ggplot2::aes(y = .data$row)) +
    ggplot2::geom_vline(
      xintercept = 0, linetype = "dashed", colour = "#6B6B6B", linewidth = 0.5
    ) +
    ggplot2::geom_segment(
      ggplot2::aes(x = .data$lower, xend = .data$upper, yend = .data$row),
      colour = colour, linewidth = if (named) 1 else 0.5,
      linetype = if (shown$same) "solid" else "22"
    ) +
    ggplot2::geom_point(
      data = ends, ggplot2::aes(x = .data$value), colour = colour, size = if (named) 2 else 1
    ) +
    ggplot2::scale_x_continuous(n.breaks = if (several) 4 else 6) +
    ggplot2::scale_y_discrete(
      labels = stats::setNames(shown$row_labels, row_id),
      breaks = if (named) ggplot2::waiver() else NULL
    ) +
    ggplot2::labs(
      x = shown$x_name, y = shown$row_title,
      subtitle = shown$subtitle, caption = shown$caption, alt = shown$alt
    ) +
    .sm_plot_theme() +
    ggplot2::theme(panel.spacing.x = ggplot2::unit(1.6, "lines"))
  if (several) {
    names_shown <- stats::setNames(.sm_plot_wrap(shown$pair_names, 24L), seq_along(shown$pair_names))
    plot <- plot + ggplot2::facet_wrap(
      ~pair, ncol = min(length(names_shown), 3L), labeller = ggplot2::as_labeller(names_shown)
    )
  }
  plot
}

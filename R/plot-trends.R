#' Plot estimates and standard errors by year
#'
#' @encoding UTF-8
#'
#' @description
#' `sm_plot_trends()` draws the estimates for a few sites over time, with
#' the standard errors (SE) in a second row of panels. You can then judge
#' whether a change from one year to the next is large relative to the SEs.
#'
#' @details
#' \strong{Reading a change.} The students at a site differ from year to
#' year, and so may the number of students. In the example, the proportion at
#' S001 rises from 11.1% in 2024 to 42.9% in 2025, but these come from 9 and
#' 7 students and the SEs are 10.5 and 18.7 percentage points. The figure
#' describes the observed proportions. It does not test whether the
#' underlying rate changed.
#'
#' \strong{Error bars.} `se_bars = TRUE` adds a bar that runs one SE to each
#' side of the estimate. It is not a confidence interval, and it can extend
#' below 0% or above 100%.
#'
#' \strong{Lines and gaps.} A line joins two points that are one step apart,
#' where a step is the shortest interval between the years shown. With data
#' collected every other year, a line therefore joins 2021 and 2023. If a
#' site has no estimate for one of the years shown, its line has a gap.
#'
#' \strong{Withheld counts.} A site keeps its panel even if the publisher
#' withheld all its counts. A note gives the number of missing estimates. If
#' none of the selected sites has an estimate, the call stops.
#'
#' @inheritParams sm_plot_estimates
#' @param site_id,year Values to show. Each must match the column exactly. The
#'   panels follow the order of `site_id`. With `NULL` (default), all values
#'   are used. If a value you name has no row that matches the other choices,
#'   the call stops and names it.
#' @param indicator Up to three indicators. Each has its own color, symbol
#'   and line type. With `NULL` (default), all are shown in sorted order.
#' @param show `"both"` (default) for the estimates above and the standard
#'   errors below, or `"estimate"` or `"se"` for one row of panels.
#' @param max_sites Largest number of sites to draw, one per panel. The
#'   default is `6L`. If you raise it, make the figure wider.
#'
#' @return A `ggplot` object, as for [sm_plot_estimates()].
#'
#' @seealso [sm_plot_estimates()] to compare sites in one year, or to list
#'   the years of one site with their numbers of students.
#'   \code{vignette("a9-case-study-end-to-end", package = "sitemix")} uses the
#'   figure in a full analysis.
#'
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' library(sitemix)
#' est <- sm_estimate(prek_sim, family = "binomial", indicator = "frpm")
#' sites <- c("S001", "S031", "S037")
#' sm_plot_trends(est, site_id = sites)
#' sm_plot_trends(est, site_id = sites, show = "estimate", se_bars = TRUE)
#'
#' # The same site, with the number of students in each year
#' sm_plot_estimates(est, site_id = "S001")
#'
#' @export
sm_plot_trends <- function(
  x,
  site_id = NULL,
  year = NULL,
  indicator = NULL,
  show = c("both", "estimate", "se"),
  scale = c("percent", "estimate_scale"),
  se_bars = FALSE,
  max_sites = 6L
) {
  show <- .sm_plot_choice(show, c("both", "estimate", "se"), "show")
  scale <- .sm_plot_choice(scale, c("percent", "estimate_scale"), "scale")
  se_bars <- .sm_plot_flag(se_bars, "se_bars")
  .sm_plot_check_bars(se_bars, show)
  max_sites <- .sm_plot_count(max_sites, "max_sites")
  selected <- .sm_plot_estimate_table(x, site_id, year, indicator, scale)
  .sm_plot_check_trends(selected, max_sites)
  shown <- .sm_plot_trends_data(selected, show, se_bars)
  .sm_plot_require_ggplot2("sm_plot_trends")
  .sm_plot_trends_draw(shown)
}

.sm_plot_check_trends <- function(selected, max_sites) {
  if (length(selected$years) < 2L) {
    .sm_plot_abort_selection(
      "A plot of trends needs estimates from at least two years.",
      actual = as.character(selected$years),
      fix = "Use `sm_plot_estimates()` for a single year."
    )
  }
  if (length(selected$sites) > max_sites) {
    .sm_plot_abort_selection(
      paste0(
        "This selection has ", length(selected$sites), " sites, more than `max_sites = ",
        max_sites, "`."
      ),
      fix = "Choose sites with `site_id`, or increase `max_sites` and the width of the figure."
    )
  }
  if (length(selected$indicators) > 3L) {
    .sm_plot_abort_selection(
      "One figure shows at most three indicators.",
      actual = selected$indicators, fix = "Choose up to three with `indicator`."
    )
  }
  if (!any(is.finite(selected$rows$estimate))) {
    .sm_plot_abort_selection(
      "None of the selected rows has an estimate.",
      actual = "the publisher withheld every selected count",
      fix = "Include a site with at least one published count."
    )
  }
  invisible(TRUE)
}

.sm_plot_trends_data <- function(selected, show, se_bars) {
  rows <- selected$rows
  quantities <- if (identical(show, "both")) c("estimate", "se") else show
  # A line joins two points one step apart. The step is the shortest interval
  # between the years shown, so a survey run every other year is joined as
  # usual. A site that lacks one of the years has a gap in its line.
  years <- sort(selected$years)
  step <- min(diff(years))
  series <- paste(rows$indicator, rows$site_id, sep = "\r")
  later <- match(paste(series, rows$year + step, sep = "\r"), paste(series, rows$year, sep = "\r"))
  marks <- do.call(rbind, lapply(quantities, function(quantity) {
    value <- rows[[quantity]]
    bars <- se_bars && identical(quantity, "estimate")
    data.frame(
      site_id = rows$site_id, year = rows$year, indicator = rows$indicator, quantity = quantity,
      value = value, next_year = rows$year[later], next_value = value[later],
      low = if (bars) value - rows$se else NA_real_,
      high = if (bars) value + rows$se else NA_real_, stringsAsFactors = FALSE
    )
  }))
  marks <- marks[is.finite(marks$value), , drop = FALSE]
  row.names(marks) <- NULL
  limits <- list(
    estimate = .sm_plot_estimate_limits(rows, selected$scale, FALSE),
    se = .sm_plot_se_limits(rows$se)
  )[quantities]
  # Every selected site keeps its panel, even if all its counts are withheld.
  frame <- expand.grid(
    end = 1:2, quantity = quantities, site_id = selected$sites,
    KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE
  )
  frame$value <- mapply(function(quantity, end) limits[[quantity]][end], frame$quantity, frame$end)
  frame$year <- range(years)[frame$end]
  empty <- setdiff(selected$sites, marks$site_id)
  blank <- expand.grid(
    quantity = quantities, site_id = empty, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE
  )
  blank$year <- rep(mean(range(years)), nrow(blank))
  blank$value <- vapply(blank$quantity, function(quantity) mean(limits[[quantity]]), numeric(1))
  show_se <- se_bars || "se" %in% quantities
  known <- rows[is.finite(rows$estimate), , drop = FALSE]
  gaps <- vapply(split(known$year, series[is.finite(rows$estimate)]), function(years) {
    any(diff(sort(years)) > step)
  }, logical(1))
  list(
    marks = marks, frame = frame, blank = blank,
    sites = selected$sites, years = years, indicators = selected$indicators,
    percent = identical(selected$scale, "percent"),
    quantity_names = .sm_plot_wrap_names(selected$names[quantities]),
    subtitle = if (length(selected$indicators) == 1L) selected$indicators,
    caption = .sm_plot_caption(
      if (se_bars) {
        .sm_plot_bars_note(
          marks$low, marks$high, selected$scale, if (identical(show, "both")) "in the top row " else ""
        )
      },
      if (show_se) .sm_plot_se_notes(rows, selected$scale),
      if (any(gaps)) "A gap in a line means that no estimate is shown for the years between.",
      .sm_plot_withheld_note(sum(!is.finite(rows$estimate)))
    ),
    alt = paste0(
      "Estimates by year, ", min(selected$years), " to ", max(selected$years), ", for ",
      .sm_plot_count_words(length(selected$sites), "site"),
      ". Rows of panels: ", paste(selected$names[quantities], collapse = "; "), "."
    )
  )
}

.sm_plot_trends_draw <- function(shown) {
  force(shown)
  names_shown <- shown$quantity_names
  as_ordered <- function(table) {
    table$quantity <- factor(table$quantity, levels = names(names_shown))
    table$site_id <- factor(table$site_id, levels = shown$sites)
    table
  }
  marks <- as_ordered(shown$marks)
  marks$indicator <- factor(marks$indicator, levels = shown$indicators)
  used <- seq_along(shown$indicators)
  several <- length(used) > 1L
  dodge <- if (several) (used - mean(used)) * 0.12 else 0
  marks$at <- marks$year + dodge[as.integer(marks$indicator)]
  marks$next_at <- marks$next_year + dodge[as.integer(marks$indicator)]
  legend <- if (several) ggplot2::guide_legend(keywidth = ggplot2::unit(2.2, "lines")) else "none"
  plot <- ggplot2::ggplot(
    marks,
    ggplot2::aes(x = .data$at, y = .data$value, colour = .data$indicator, shape = .data$indicator)
  ) +
    ggplot2::geom_blank(
      data = as_ordered(shown$frame), ggplot2::aes(x = .data$year, y = .data$value),
      inherit.aes = FALSE
    ) +
    ggplot2::geom_segment(
      ggplot2::aes(xend = .data$next_at, yend = .data$next_value, linetype = .data$indicator),
      linewidth = 0.6, na.rm = TRUE
    )
  if (any(is.finite(marks$low))) {
    plot <- plot + ggplot2::geom_linerange(
      ggplot2::aes(ymin = .data$low, ymax = .data$high),
      linewidth = 0.5, na.rm = TRUE, show.legend = FALSE
    )
  }
  if (nrow(shown$blank)) {
    plot <- plot + ggplot2::geom_text(
      data = as_ordered(shown$blank), ggplot2::aes(x = .data$year, y = .data$value),
      label = "withheld", inherit.aes = FALSE, size = 3.1, colour = "#1A1A1A"
    )
  }
  plot +
    ggplot2::geom_point(size = 2.4) +
    ggplot2::scale_colour_manual(
      values = unname(.sm_plot_colours[c("blue", "orange", "green")])[used],
      name = NULL, guide = legend
    ) +
    ggplot2::scale_shape_manual(values = c(16, 17, 15)[used], name = NULL, guide = legend) +
    ggplot2::scale_linetype_manual(
      values = c("solid", "42", "12")[used], name = NULL, guide = legend
    ) +
    ggplot2::scale_x_continuous(
      breaks = .sm_plot_year_breaks(shown$years, length(shown$sites)),
      expand = ggplot2::expansion(mult = 0.08),
      guide = ggplot2::guide_axis(check.overlap = TRUE)
    ) +
    ggplot2::scale_y_continuous(breaks = .sm_plot_trend_breaks(shown$percent)) +
    ggplot2::facet_grid(
      quantity ~ site_id, scales = "free_y", switch = "y",
      labeller = ggplot2::labeller(
        quantity = ggplot2::as_labeller(names_shown),
        site_id = ggplot2::label_wrap_gen(max(12, floor(66 / length(shown$sites))))
      )
    ) +
    ggplot2::labs(
      x = NULL, y = NULL, subtitle = shown$subtitle, caption = shown$caption, alt = shown$alt
    ) +
    .sm_plot_theme() +
    ggplot2::theme(
      strip.placement = "outside", strip.clip = "off",
      strip.text.y.left = ggplot2::element_text(angle = 90, hjust = 0.5, face = "plain"),
      panel.spacing = ggplot2::unit(1, "lines")
    )
}

# Label fewer years when many panels share the width of the figure.
.sm_plot_year_breaks <- function(years, panels) {
  labels <- min(length(years), max(2, floor(15 / panels)))
  years[unique(round(seq(1, length(years), length.out = labels)))]
}

.sm_plot_trend_breaks <- function(percent) {
  quarters <- .sm_plot_breaks(percent)
  function(limits) {
    marks <- quarters(limits)
    marks[marks >= 0 | !percent]
  }
}

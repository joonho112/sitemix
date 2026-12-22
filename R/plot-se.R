#' Plot standard errors against the number of students
#'
#' @encoding UTF-8
#'
#' @description
#' `sm_plot_se()` draws the standard error (SE) of each estimate against the
#' number of students it is based on. Color and shape show which estimates
#' fall below the sample-size thresholds chosen when `x` was estimated.
#'
#' @details
#' \strong{Do small sites always have larger standard errors?} On the
#' proportion scale, the binomial SE is \eqn{\sqrt{p(1-p)/n}}{sqrt(p(1 - p)/n)}.
#' It falls as `n` grows, but it also depends on the proportion. In the
#' example, S001 has 9 students and an SE of 10.5 percentage points. S031 has
#' 12 students and a larger SE, 14.2, because its proportion (58.3%) is
#' closer to one half than that of S001 (11.1%). On the arcsine scale, the
#' approximate SE is \eqn{1/(2\sqrt{n})}{1/(2 sqrt(n))} and depends on `n`
#' alone. It is measured in radians, so 0.05 there does not mean 5 percentage
#' points.
#'
#' \strong{Symbols.} An estimate is below the small-sample threshold if
#' `flag_small_n` is `TRUE` (`min_n`, 10 students by default) and below the
#' reporting threshold if `flag_below_accountability` is `TRUE`
#' (`accountability_n`, 30 by default). `x` keeps the flags but not the two
#' numbers, so the legend cannot print them. If you change a flag in `x`, the
#' symbol changes with it.
#'
#' An open symbol means that the estimate is 0% or 100%. Estimates with the
#' same `n` and SE share one symbol, and its area grows with their number. A
#' dot inside means that only some of them are 0% or 100%. The label
#' \dQuote{S004 (+1)} marks a symbol that S004 shares with one other estimate.
#'
#' \strong{Rows left out.} An estimate without an SE cannot be drawn. The same
#' holds if only an upper bound on `n` is known. A note gives the number left
#' out.
#'
#' @inheritParams sm_plot_estimates
#' @param label_sites Sites to name in the figure. Their symbols get a dark
#'   ring. With several years, a site is named once for each year. Choose one
#'   `year` and a few sites if the names crowd each other.
#'
#' @return A `ggplot` object, as for [sm_plot_estimates()].
#'
#' @seealso [sm_plot_estimates()] to read an estimate and its SE for each
#'   site, and [sm_diagnose()] for the number of flagged estimates.
#'   \code{vignette("a3-scenario-binomial", package = "sitemix")} explains the
#'   two scales.
#'
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' library(sitemix)
#' students <- subset(prek_sim, year == 2024)
#' est <- sm_estimate(students, family = "binomial", indicator = "frpm")
#' sm_plot_se(est, label_sites = c("S001", "S031", "S037"))
#'
#' # On the arcsine scale, the points follow a single curve
#' sm_plot_se(est, scale = "estimate_scale")
#'
#' @export
sm_plot_se <- function(
  x,
  site_id = NULL,
  year = NULL,
  indicator = NULL,
  scale = c("percent", "estimate_scale"),
  label_sites = NULL
) {
  scale <- .sm_plot_choice(scale, c("percent", "estimate_scale"), "scale")
  selected <- .sm_plot_estimate_table(x, site_id, year, indicator, scale)
  shown <- .sm_plot_se_data(selected, label_sites)
  .sm_plot_require_ggplot2("sm_plot_se")
  .sm_plot_se_draw(shown)
}

.sm_plot_se_groups <- c(
  both = "n below the small-sample and reporting thresholds",
  small = "n below the small-sample threshold only",
  reporting = "n below the reporting threshold only",
  neither = "n at or above both thresholds"
)

.sm_plot_se_data <- function(selected, label_sites) {
  rows <- selected$rows
  label_sites <- .sm_plot_label_sites(selected$sites, label_sites)
  plotted <- is.finite(rows$se) & !is.na(rows$n)
  left_out <- sum(!plotted)
  rows <- rows[plotted, , drop = FALSE]
  if (!nrow(rows)) {
    .sm_plot_abort_selection(
      "None of the selected rows has both a standard error and an observed denominator.",
      fix = "Select a site with a published count and denominator."
    )
  }
  rows$group <- ifelse(
    rows$small_n,
    ifelse(rows$below_reporting, "both", "small"),
    ifelse(rows$below_reporting, "reporting", "neither")
  )
  several_years <- length(selected$years) > 1L
  place <- .sm_plot_place(rows$site_id, rows$year, several_years)
  label <- ifelse(rows$site_id %in% label_sites, place, "")
  # One symbol for the estimates at the same coordinates. An open symbol means
  # that all of them are 0% or 100%, and a dot inside means that some are.
  spot <- paste(rows$indicator, rows$n, signif(rows$se, 10), rows$group, sep = "\r")
  marks <- .sm_plot_combine(rows[c("indicator", "n", "se", "group")], spot, label)
  at_boundary <- as.vector(tapply(rows$boundary, factor(spot, levels = unique(spot)), sum))
  marks$boundary <- ifelse(at_boundary == 0, "none", ifelse(at_boundary == marks$count, "all", "some"))
  marks$label <- .sm_plot_wrap(marks$label, 24L)
  # Larger symbols go underneath, in an order that does not depend on `x`.
  marks <- marks[order(-marks$count, marks$indicator, marks$n, marks$se, method = "radix"), ]
  row.names(marks) <- NULL
  proportion <- selected$scale %in% c("percent", "none")
  notes <- .sm_plot_se_notes(rows, selected$scale)
  open <- c(
    if (any(marks$boundary == "all")) "Open symbols: the estimate is 0% or 100%.",
    if (any(marks$boundary == "some")) {
      "Open symbols with a dot: some of the estimates at that point are 0% or 100%, others are not."
    }
  )
  list(
    marks = marks,
    indicators = selected$indicators,
    y_name = .sm_plot_wrap(selected$names[["se"]], 24L),
    size_name = paste("Number of", if (several_years) "site-years" else "sites", "at the same point"),
    subtitle = .sm_plot_heading(selected$indicators, selected$years),
    caption = .sm_plot_caption(open, notes, .sm_plot_withheld_note(left_out)),
    alt = paste0(
      "Scatterplot of the standard error against the number of students for ",
      .sm_plot_count_words(nrow(rows), "estimate"), ". The number of students runs from ",
      min(rows$n), " to ", max(rows$n), "."
    )
  )
}

.sm_plot_se_draw <- function(shown) {
  force(shown)
  marks <- shown$marks
  groups <- names(.sm_plot_se_groups)[names(.sm_plot_se_groups) %in% marks$group]
  colours <- c(
    both = .sm_plot_colours[["orange"]], small = .sm_plot_colours[["green"]],
    reporting = .sm_plot_colours[["blue"]], neither = .sm_plot_colours[["grey"]]
  )[groups]
  shapes <- c(both = 24, small = 23, reporting = 22, neither = 21)[groups]
  marks$group <- factor(marks$group, levels = groups)
  marks$indicator <- factor(marks$indicator, levels = shown$indicators)
  marks$fill <- ifelse(marks$boundary == "none", colours[as.character(marks$group)], "white")
  most <- max(marks$count)
  counts <- if (most <= 4L) seq_len(most) else unique(round(seq(1, most, length.out = 3)))
  aim <- ggplot2::aes(
    colour = .data$group, shape = .data$group, fill = .data$fill, size = .data$count
  )
  labelled <- marks[nzchar(marks$label), , drop = FALSE]
  labelled <- .sm_plot_place_names(labelled, max(marks$n), max(marks$se))
  plot <- ggplot2::ggplot(marks, ggplot2::aes(x = .data$n, y = .data$se)) +
    ggplot2::geom_point(aim, stroke = 0.7)
  if (nrow(labelled)) {
    # A dark ring behind the symbol shows which one a name belongs to. The
    # symbol keeps its own colour.
    plot <- plot +
      ggplot2::geom_point(
        data = labelled, ggplot2::aes(shape = .data$group, size = .data$count),
        colour = "#1A1A1A", fill = "#1A1A1A", stroke = 1.3, show.legend = FALSE
      ) +
      ggplot2::geom_point(data = labelled, aim, stroke = 0.7, show.legend = FALSE)
  }
  plot <- plot + ggplot2::geom_point(
    data = marks[marks$boundary == "some", , drop = FALSE],
    ggplot2::aes(colour = .data$group), size = 0.9, show.legend = FALSE
  )
  if (nrow(labelled)) {
    plot <- plot +
      ggplot2::geom_text(
        data = labelled,
        ggplot2::aes(label = .data$label, hjust = .data$side, vjust = .data$height),
        size = 3.1, lineheight = 0.9, colour = "#1A1A1A"
      )
  }
  key <- list(size = 2.6, fill = unname(colours))
  size_key <- list(shape = 21, colour = "#6B6B6B", fill = "#6B6B6B")
  plot <- plot +
    ggplot2::scale_colour_manual(values = colours, labels = .sm_plot_se_groups[groups], name = NULL) +
    ggplot2::scale_shape_manual(values = shapes, labels = .sm_plot_se_groups[groups], name = NULL) +
    ggplot2::scale_fill_identity() +
    # The area of a symbol, not its width, follows the number of estimates.
    ggplot2::scale_size_area(
      name = shown$size_name, max_size = min(7, 2 * sqrt(most)), breaks = counts,
      guide = if (most > 1L) ggplot2::guide_legend(override.aes = size_key, order = 2) else "none"
    ) +
    ggplot2::guides(
      colour = ggplot2::guide_legend(override.aes = key, order = 1, ncol = 2, byrow = TRUE),
      shape = ggplot2::guide_legend(order = 1, ncol = 2, byrow = TRUE)
    ) +
    ggplot2::scale_x_continuous(
      limits = c(0, NA), breaks = .sm_plot_whole_breaks,
      expand = ggplot2::expansion(mult = c(0.02, 0.06))
    ) +
    ggplot2::scale_y_continuous(
      limits = c(0, NA), expand = ggplot2::expansion(mult = c(0.02, 0.1))
    ) +
    # A symbol at 0 may extend over the edge of the panel.
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(
      x = "Number of students (n)", y = shown$y_name,
      subtitle = shown$subtitle, caption = shown$caption, alt = shown$alt
    ) +
    .sm_plot_theme() +
    ggplot2::theme(
      legend.box = "vertical", legend.box.just = "left",
      legend.spacing.y = ggplot2::unit(0.2, "lines")
    )
  if (length(shown$indicators) > 1L) {
    plot <- plot + ggplot2::facet_wrap(~indicator, labeller = ggplot2::label_wrap_gen(24))
  }
  plot
}

# A name goes above its symbol, or beside it near the top of the panel. In the
# right part of the panel it runs to the left. Spaces keep it off the symbol.
.sm_plot_place_names <- function(labelled, top_n, top_se) {
  left <- labelled$n > 0.6 * top_n
  beside <- labelled$se > 0.8 * top_se
  gap <- ifelse(beside, "   ", "")
  lines <- strsplit(labelled$label, "\n", fixed = TRUE)
  labelled$label <- vapply(seq_along(lines), function(i) {
    paste0(if (!left[i]) gap[i], lines[[i]], if (left[i]) gap[i], collapse = "\n")
  }, character(1))
  labelled$side <- ifelse(left, 1, 0)
  labelled$height <- ifelse(beside, 0.5, -1.1) + .sm_plot_name_shift(labelled, top_n, top_se)
  labelled
}

# The names of two symbols that lie close together move apart by one line.
.sm_plot_name_shift <- function(labelled, top_n, top_se) {
  row <- seq_len(nrow(labelled))
  vapply(row, function(i) {
    near <- row != i & labelled$indicator == labelled$indicator[i] &
      abs(labelled$n - labelled$n[i]) < 0.2 * top_n &
      abs(labelled$se - labelled$se[i]) < 0.08 * top_se
    higher <- labelled$se > labelled$se[i] | (labelled$se == labelled$se[i] & row < i)
    0.5 * any(near & higher) - 0.5 * any(near & !higher)
  }, numeric(1))
}

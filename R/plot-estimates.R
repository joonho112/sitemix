#' Plot estimates beside their standard errors
#'
#' @encoding UTF-8
#'
#' @description
#' `sm_plot_estimates()` gives each estimate one row, with the proportion
#' on the left and its standard error (SE) on the right. Sites with similar
#' proportions can have quite different SEs, and the two panels show both.
#'
#' @details
#' \strong{Why do two sites with the same proportion have different
#' standard errors?} In the example below, 58.3% of the students at S031
#' and at S037 are eligible for free or reduced-price meals. S031 has 12
#' students and an SE of 14.2 percentage points. S037 has 36 students and
#' an SE of 8.2 percentage points. Three times as many students divide the
#' SE by \eqn{\sqrt{3}}.
#'
#' \strong{Which columns are drawn?} With `scale = "percent"`, the figure
#' shows `theta_raw` and `se_raw`, each multiplied by 100. With
#' `scale = "estimate_scale"`, it shows `theta_hat` and `se` as they are,
#' and the headings name the scale. The two choices read different columns.
#' [sm_smooth_variance()] leaves both alone unless you set
#' `overwrite = TRUE`. One pair may then hold a smoothed SE while the other
#' still holds the original. A note under the
#' figure says which one you see. If only some of the SEs were smoothed, open
#' symbols mark SEs equal to the original values. To see all the smoothed SEs
#' after overwriting `se`, choose `scale = "estimate_scale"`.
#'
#' \strong{Error bars.} `se_bars = TRUE` adds a bar that runs one SE to each
#' side of the estimate. It is not a confidence interval. The bars are not
#' cut off, so they can extend below 0% or above 100%.
#'
#' \strong{Unusual values.} The SE can be zero if every student in the
#' population was observed, or if `boundary_method = "none"` was used at a
#' site with 0% or 100%. A note tells you which applies. If the figure has
#' zeros of both kinds, the note names the sites, or gives their number if
#' there are more than three. If the publisher withheld a count, the row
#' stays in the figure and is marked
#' \dQuote{withheld}. An SE of 0.04 percentage points is printed as
#' \dQuote{<0.1}. A printed zero is always exactly zero.
#'
#' \strong{Many sites.} Up to 30 rows are labeled with the site and the
#' number of students. With more rows, the figure keeps every estimate,
#' leaves out the names, and states the order of the rows. To learn which
#' sites have, say, the five largest SEs, filter the estimates with
#' `dplyr::slice_max(x, se_raw, n = 5)` and plot the result. If `x` has
#' several indicators, pass the sites to `site_id` instead. You can also set
#' `show_names = TRUE` and make the figure taller, allowing about 0.18
#' inches for each row. [sm_plot_se()] can label a few sites among many.
#'
#' @param x A `sitemix_estimates` tibble from [sm_estimate()] or one of its
#'   wrappers. Plot it before you convert it to a data frame.
#' @param site_id,year,indicator Values to show, in the order you want them.
#'   Each must match the column exactly. With `NULL` (default), all values
#'   are shown in sorted order. If a value you name has no row that matches
#'   the other choices, the call stops and names it.
#' @param show `"both"` (default) for two panels, or `"estimate"` or `"se"`
#'   for one.
#' @param scale `"percent"` (default) for percentages and percentage points,
#'   or `"estimate_scale"` for the scale named in the `estimate_scale`
#'   column of `x`, such as the arcsine scale.
#' @param sort_by Order of the rows: `"site"` (default), or the largest
#'   `"estimate"` or `"se"` first. Tied values follow the site ID and year.
#'   Sorting by a value needs a single indicator.
#' @param se_bars If `TRUE`, draw one SE on each side of the estimate.
#' @param show_names,show_values `TRUE` or `FALSE` to write the names of the
#'   sites and the numbers beside the points. With `NULL` (default), names
#'   appear for up to 30 rows and numbers for up to 12.
#'
#' @return A `ggplot` object. You can add layers, labels or a theme to it and
#'   save it with [ggplot2::ggsave()]. It holds only the values drawn, not
#'   the student counts or other sites in `x`.
#'
#' @seealso [sm_plot_se()] for standard errors and numbers of students,
#'   [sm_plot_trends()] for several years, and [sm_diagnose()] for counts of
#'   flagged estimates. \code{vignette("a1-getting-started", package = "sitemix")}
#'   reads this figure step by step.
#'
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' library(sitemix)
#' students <- subset(prek_sim, year == 2024)
#' est <- sm_estimate(students, family = "binomial", indicator = "frpm")
#'
#' # The same proportion, estimated from 12 and from 36 students
#' sm_plot_estimates(est, site_id = c("S031", "S037"))
#'
#' # All 50 sites from the highest to the lowest proportion
#' sm_plot_estimates(est, sort_by = "estimate", se_bars = TRUE)
#'
#' # Change the labels as in any other ggplot
#' sm_plot_estimates(est, site_id = c("S001", "S031", "S037")) +
#'   ggplot2::labs(subtitle = "Eligible for free or reduced-price meals")
#'
#' @export
sm_plot_estimates <- function(
  x,
  site_id = NULL,
  year = NULL,
  indicator = NULL,
  show = c("both", "estimate", "se"),
  scale = c("percent", "estimate_scale"),
  sort_by = c("site", "estimate", "se"),
  se_bars = FALSE,
  show_names = NULL,
  show_values = NULL
) {
  show <- .sm_plot_choice(show, c("both", "estimate", "se"), "show")
  scale <- .sm_plot_choice(scale, c("percent", "estimate_scale"), "scale")
  sort_by <- .sm_plot_choice(sort_by, c("site", "estimate", "se"), "sort_by")
  se_bars <- .sm_plot_flag(se_bars, "se_bars")
  .sm_plot_check_bars(se_bars, show)
  show_names <- .sm_plot_flag(show_names, "show_names", automatic = TRUE)
  show_values <- .sm_plot_flag(show_values, "show_values", automatic = TRUE)
  selected <- .sm_plot_estimate_table(x, site_id, year, indicator, scale)
  shown <- .sm_plot_estimates_data(selected, show, sort_by, se_bars, show_names, show_values)
  .sm_plot_require_ggplot2("sm_plot_estimates")
  .sm_plot_estimates_draw(shown)
}

.sm_plot_sort <- function(rows, sort_by) {
  if (identical(sort_by, "site")) return(rows)
  if (length(unique(rows$indicator)) > 1L) {
    .sm_plot_abort_option(
      "Sorting by `estimate` or `se` needs a single indicator.",
      actual = unique(rows$indicator), fix = "Choose one with `indicator`."
    )
  }
  # Largest first. Tied sites follow the order of their IDs and years.
  value <- signif(rows[[sort_by]], 10)
  rows[order(-value, rows$site_id, rows$year, na.last = TRUE, method = "radix"), , drop = FALSE]
}

# Axis limits include every bar, so nothing is cut off at 0% or 100%.
.sm_plot_estimate_limits <- function(rows, scale, se_bars) {
  anchor <- switch(scale,
    percent = c(0, 100), none = c(0, 1),
    arcsine = , arcsine_anscombe = c(0, pi / 2), NULL
  )
  limits <- range(
    anchor, rows$estimate, if (se_bars) c(rows$estimate - rows$se, rows$estimate + rows$se),
    na.rm = TRUE
  )
  if (diff(limits) == 0) limits + c(-0.1, 0.1) else limits
}

# A number goes to the right of its point, or above it when a bar is in the way.
# Near an end of the panel it turns inward, so that the edge does not cut it off.
.sm_plot_number_side <- function(value, limits, above) {
  place <- (value - limits[1L]) / diff(limits)
  inward <- ifelse(place > 0.85, 1, 0)
  ifelse(above & place > 0.12 & place <= 0.85, 0.5, inward)
}

.sm_plot_se_limits <- function(se) {
  top <- max(0, se, na.rm = TRUE)
  if (top == 0) c(0, 1) else c(0, max(pretty(c(0, top), n = 4)))
}

.sm_plot_estimates_data <- function(selected, show, sort_by, se_bars, show_names, show_values) {
  rows <- .sm_plot_sort(selected$rows, sort_by)
  if (!any(is.finite(rows$estimate))) {
    .sm_plot_abort_selection(
      "None of the selected rows has an estimate.",
      actual = "the publisher withheld every selected count",
      fix = "Select a site with a published count."
    )
  }
  if (is.null(show_names)) show_names <- nrow(rows) <= 30L
  # The word "withheld" starts at zero, or at the left end of a logit axis.
  from_zero <- !identical(selected$scale, "logit")
  if (is.null(show_values)) show_values <- nrow(rows) <= 12L
  several_years <- length(selected$years) > 1L
  row_id <- as.character(seq_len(nrow(rows)))
  size <- ifelse(is.na(rows$n), "n withheld", paste0("n = ", rows$n))
  row_labels <- paste0(.sm_plot_place(rows$site_id, rows$year, several_years), " (", size, ")")
  quantities <- if (identical(show, "both")) c("estimate", "se") else show
  # Tell smoothed and original standard errors apart when both are shown.
  from_model <- rows$smoothed[is.finite(rows$se)] == "yes"
  part_smoothed <- "se" %in% quantities && any(from_model) && !all(from_model)
  limits <- list(
    estimate = .sm_plot_estimate_limits(rows, selected$scale, se_bars),
    se = .sm_plot_se_limits(rows$se)
  )

  marks <- do.call(rbind, lapply(quantities, function(quantity) {
    value <- rows[[quantity]]
    bars <- se_bars && identical(quantity, "estimate")
    withheld <- !is.finite(value)
    number <- if (show_values) .sm_plot_number(value, selected$scale) else rep("", length(value))
    side <- .sm_plot_number_side(value, limits[[quantity]], bars)
    data.frame(
      row_id = row_id, indicator = rows$indicator, quantity = quantity, value = value,
      low = if (bars) value - rows$se else NA_real_,
      high = if (bars) value + rows$se else NA_real_,
      text_at = ifelse(
        withheld, max(if (from_zero || identical(quantity, "se")) 0, limits[[quantity]][1L]), value
      ),
      above = bars & !withheld,
      side = ifelse(withheld, 0, side),
      # Two spaces keep a number clear of the point beside it.
      text = ifelse(
        withheld, "withheld",
        if (bars) number else ifelse(side == 1, paste0(number, "  "), paste0("  ", number))
      ),
      withheld = withheld,
      open = part_smoothed & identical(quantity, "se") & rows$smoothed != "yes",
      stringsAsFactors = FALSE
    )
  }))
  frame <- do.call(rbind, lapply(quantities, function(quantity) {
    data.frame(quantity = quantity, value = limits[[quantity]])
  }))
  frame <- merge(frame, data.frame(indicator = selected$indicators, stringsAsFactors = FALSE))
  frame$row_id <- row_id[match(frame$indicator, rows$indicator)]

  show_se <- se_bars || "se" %in% quantities
  list(
    marks = marks, frame = frame,
    row_labels = stats::setNames(
      if (show_names) .sm_plot_wrap(row_labels, 28L) else rep("", nrow(rows)), row_id
    ),
    row_title = if (!show_names) {
      place <- unique(paste(rows$site_id, rows$year, sep = "\r"))
      order_words <- switch(sort_by,
        site = selected$site_order, estimate = "by estimate", se = "by standard error"
      )
      paste0(
        .sm_plot_count_words(length(place), if (several_years) "site-year" else "site"),
        ", ", order_words
      )
    },
    quantity_names = .sm_plot_wrap_names(selected$names[quantities]),
    indicators = selected$indicators,
    percent = identical(selected$scale, "percent"),
    subtitle = .sm_plot_heading(selected$indicators, selected$years),
    caption = .sm_plot_caption(
      if (se_bars) {
        .sm_plot_bars_note(
          rows$estimate - rows$se, rows$estimate + rows$se, selected$scale,
          if (identical(show, "both")) "on the left " else ""
        )
      },
      if (show_se) .sm_plot_se_notes(rows, selected$scale),
      if (part_smoothed) {
        if (any(rows$smoothed == "same")) {
          "Open symbols: standard errors equal to the original ones."
        } else {
          "Open symbols: original standard errors."
        }
      },
      if (any(marks$withheld)) "Withheld: the publisher did not report the count."
    ),
    alt = paste0(
      "Dot plot of ", .sm_plot_count_words(nrow(rows), "estimate"), ", one in each row. Panels: ",
      paste(selected$names[quantities], collapse = "; "), "."
    )
  )
}

.sm_plot_wrap_names <- function(names_shown) {
  stats::setNames(.sm_plot_wrap(names_shown, 24L), names(names_shown))
}

.sm_plot_estimates_draw <- function(shown) {
  force(shown)
  marks <- shown$marks
  frame <- shown$frame
  names_shown <- shown$quantity_names
  colours <- c(estimate = .sm_plot_colours[["blue"]], se = .sm_plot_colours[["orange"]])
  # The first row of the table goes at the top.
  row_order <- rev(names(shown$row_labels))
  as_ordered <- function(table) {
    table$quantity <- factor(table$quantity, levels = names(names_shown))
    table$row_id <- factor(table$row_id, levels = row_order)
    table$indicator <- factor(table$indicator, levels = shown$indicators)
    table
  }
  marks <- as_ordered(marks)
  frame <- as_ordered(frame)
  named <- is.null(shown$row_title)
  plot <- ggplot2::ggplot(
    marks, ggplot2::aes(x = .data$value, y = .data$row_id, colour = .data$quantity)
  ) +
    ggplot2::geom_blank(data = frame) +
    ggplot2::geom_segment(
      ggplot2::aes(x = .data$low, xend = .data$high, yend = .data$row_id),
      linewidth = if (named) 0.7 else 0.4, na.rm = TRUE
    ) +
    ggplot2::geom_point(
      ggplot2::aes(shape = .data$open), size = if (named) 2.6 else 1.5, stroke = 0.8,
      fill = "white", na.rm = TRUE
    ) +
    ggplot2::geom_text(
      ggplot2::aes(
        x = .data$text_at, label = .data$text,
        hjust = .data$side, vjust = ifelse(.data$above, -0.8, 0.5)
      ),
      size = 3.1, colour = "#1A1A1A"
    ) +
    ggplot2::scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 21), guide = "none") +
    ggplot2::scale_colour_manual(values = colours, guide = "none") +
    ggplot2::scale_y_discrete(
      limits = function(found) row_order[row_order %in% found],
      labels = shown$row_labels, breaks = if (named) ggplot2::waiver() else NULL
    ) +
    ggplot2::scale_x_continuous(
      breaks = .sm_plot_breaks(shown$percent), expand = ggplot2::expansion(mult = 0.03)
    ) +
    ggplot2::labs(
      x = NULL, y = shown$row_title,
      subtitle = shown$subtitle, caption = shown$caption, alt = shown$alt
    ) +
    .sm_plot_theme() +
    ggplot2::theme(
      panel.spacing.x = ggplot2::unit(1.4, "lines"),
      strip.text.y.right = ggplot2::element_text(angle = 0, hjust = 0, vjust = 1)
    )
  quantity_label <- ggplot2::as_labeller(names_shown)
  if (length(shown$indicators) > 1L) {
    plot + ggplot2::facet_grid(
      indicator ~ quantity, scales = "free", space = "free_y",
      labeller = ggplot2::labeller(
        quantity = quantity_label, indicator = ggplot2::label_wrap_gen(14)
      )
    )
  } else {
    plot + ggplot2::facet_wrap(~quantity, scales = "free_x", labeller = quantity_label)
  }
}

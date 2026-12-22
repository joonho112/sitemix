#' Plot smoothed against original standard errors
#'
#' @encoding UTF-8
#'
#' @description
#' `sm_plot_smoothing()` compares the standard errors (SE) before and after
#' [sm_smooth_variance()]. Points above the dashed line are SEs that the
#' variance model raised. Points below it are SEs that the model lowered.
#'
#' @details
#' \strong{Which SEs change most?} The model predicts the SE from the number
#' of students. In the example, S003 and S005 each have eight students, and
#' so both receive a smoothed SE of 16.0 percentage points. The original SEs
#' were 17.7 at S003, where half of the students are eligible, and 11.7 at
#' S005, where seven of eight are. The model has removed the part of the SE
#' that depends on the proportion. The figure shows the size of each change.
#' It cannot show whether the smoothed SEs are more accurate.
#'
#' \strong{Arcsine scale.} By default, [sm_estimate()] puts the estimates on
#' the arcsine scale (`vst = "arcsine"`). Without a finite population
#' correction, the approximate SE there already depends on `n` alone, and the
#' points lie on the dashed line. The example uses `vst = "none"`, which keeps
#' the proportions. Sites of the same size then have different SEs.
#'
#' \strong{Estimates outside the model.} With `scope = "tier2"`, only sites
#' with 11 to 29 students enter the model. An SE of 0 never does. The SEs left
#' out do not change, and their symbols are open. This says nothing about the
#' quality of the data at those sites.
#'
#' \strong{More than one fit.} The figure describes the latest fit. If the SEs
#' had already been replaced by an earlier one, the horizontal axis reads
#' \dQuote{Standard error before the latest fit}.
#'
#' @param x The result of [sm_smooth_variance()]. The fit must have been
#'   completed. If it was skipped, the call stops and tells you where to find
#'   the reason.
#' @param site_id,year,indicator Values to show. Each must match the column
#'   exactly. With `NULL` (default), all values are used. If a value you name
#'   has no row that matches the other choices, the call stops and names it.
#'   At least one of the selected rows must have entered the variance model.
#' @param label_sites Sites to name in the figure. \dQuote{S004 (+1)} marks a
#'   point that S004 shares with one other estimate.
#'
#' @return A `ggplot` object, as for [sm_plot_estimates()]. The axes are in
#'   percentage points if the smoothed SEs describe proportions, and on the
#'   transformed scale otherwise.
#'
#' @seealso [sm_smooth_variance()] for the models and the rows they use.
#'   \code{vignette("a7-variance-smoothing-and-frechet", package = "sitemix")}
#'   gives a worked example.
#'
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' library(sitemix)
#' est <- sm_estimate(
#'   subset(prek_sim, year == 2024),
#'   family = "binomial",
#'   indicator = "frpm",
#'   vst = "none"
#' )
#' smoothed <- sm_smooth_variance(est)
#' sm_plot_smoothing(smoothed, label_sites = c("S003", "S005"))
#'
#' @export
sm_plot_smoothing <- function(
  x,
  site_id = NULL,
  year = NULL,
  indicator = NULL,
  label_sites = NULL
) {
  shown <- .sm_plot_smoothing_data(x, site_id, year, indicator, label_sites)
  .sm_plot_require_ggplot2("sm_plot_smoothing")
  .sm_plot_smoothing_draw(shown)
}

# The standard errors that entered the latest fit, those that came out of it,
# and the column they belong to.
.sm_plot_smoothing_values <- function(x) {
  settings <- attr(x, "smoothing", exact = TRUE)
  target <- if (is.list(settings)) settings$target_column
  if (is.null(target) || !target %in% names(x)) {
    .sm_plot_abort_data(
      "`x` has no smoothed standard errors.",
      expected = "a completed fit from `sm_smooth_variance()`",
      fix = "Run `sm_smooth_variance()` and plot its result."
    )
  }
  if (!identical(settings$status, "fit")) {
    .sm_plot_abort_data(
      "The variance model was not fitted, so there is nothing to compare.",
      expected = "a completed fit from `sm_smooth_variance()`", actual = settings$status,
      fix = "See `attr(x, \"smoother_fit_summary\")` for the reason."
    )
  }
  columns <- .sm_smoothing_columns(x)
  if (!.sm_smoothing_settings_agree(x, columns)) {
    .sm_plot_abort_data(
      "The record of the variance model does not match the columns of `x`.",
      expected = paste0("the columns written by `sm_smooth_variance(scale = \"", settings$scale, "\")`"),
      actual = target,
      fix = "Run `sm_smooth_variance()` again and plot its result."
    )
  }
  # An earlier fit may have used other rows, so take the rows of the latest one.
  fitted <- seq_len(nrow(x)) %in% settings$eligible_rows
  first <- columns$record[[paste0(columns$column, "_issued")]]
  list(
    column = columns$column, before = columns$before, smoothed = columns$after, fitted = fitted,
    repeated = !is.null(first) && !identical(columns$before, first)
  )
}

.sm_plot_smoothing_data <- function(x, site_id, year, indicator, label_sites) {
  .sm_plot_validate_x(x)
  values <- .sm_plot_smoothing_values(x)
  chosen <- .sm_plot_chosen_rows(x, site_id, year, indicator)
  keep <- chosen$keep
  scales <- unique(x$estimate_scale[keep])
  raw <- identical(values$column, "se_raw") || identical(scales, "none")
  if (!raw && length(scales) != 1L) {
    .sm_plot_abort_selection(
      "The selected standard errors are on different scales.",
      expected = "one value of `estimate_scale`", actual = scales,
      fix = "Select rows with the same `estimate_scale`."
    )
  }
  unit <- if (raw) 100 else 1
  rows <- data.frame(
    site_id = x$site_id[keep], year = x$year[keep], indicator = x$indicator[keep],
    original = unit * values$before[keep],
    smoothed = unit * values$smoothed[keep],
    fitted = values$fitted[keep],
    stringsAsFactors = FALSE
  )
  label_sites <- .sm_plot_label_sites(unique(rows$site_id), label_sites)
  plotted <- is.finite(rows$original) & is.finite(rows$smoothed)
  if (!any(plotted & rows$fitted)) {
    .sm_plot_abort_data(
      "None of the selected rows entered the variance model.",
      fix = "Select other sites or years."
    )
  }
  several_years <- length(unique(rows$year)) > 1L
  label <- ifelse(
    rows$site_id %in% label_sites, .sm_plot_place(rows$site_id, rows$year, several_years), ""
  )
  rows <- rows[plotted, , drop = FALSE]
  spot <- paste(
    rows$indicator, signif(rows$original, 10), signif(rows$smoothed, 10), rows$fitted, sep = "\r"
  )
  marks <- .sm_plot_combine(
    rows[c("indicator", "original", "smoothed", "fitted")], spot, label[plotted]
  )
  marks$label <- .sm_plot_wrap(marks$label, 24L)
  name <- .sm_plot_quantity_names(if (raw) "percent" else scales)[["se"]]
  name <- sub("Standard error ", "", name, fixed = TRUE)
  indicators <- chosen$indicator[chosen$indicator %in% marks$indicator]
  zero <- sum(rows$original == 0 & !rows$fitted)
  list(
    marks = marks, indicators = indicators,
    x_name = if (values$repeated) {
      paste("Standard error before the latest fit", name)
    } else {
      paste("Original standard error", name)
    },
    y_name = .sm_plot_wrap(paste("Smoothed standard error", name), 24L),
    subtitle = .sm_plot_heading(indicators, unique(rows$year)),
    caption = .sm_plot_caption(
      "On the dashed line, the two standard errors are equal.",
      if (!all(marks$fitted)) {
        "Open symbols: left out of the variance model. These standard errors did not change."
      },
      if (zero) {
        paste0(
          .sm_plot_count_words(zero, "standard error"), if (zero == 1L) " is" else " are",
          " 0 and cannot enter the model, which uses their logarithm."
        )
      },
      .sm_plot_withheld_note(sum(!plotted))
    ),
    alt = paste0(
      "Scatterplot of smoothed standard errors against ",
      if (values$repeated) "those before the latest fit" else "the original ones", " for ",
      .sm_plot_count_words(nrow(rows), "estimate"), ", with a dashed line where the two are equal."
    )
  )
}

.sm_plot_smoothing_draw <- function(shown) {
  force(shown)
  marks <- shown$marks
  marks$indicator <- factor(marks$indicator, levels = shown$indicators)
  marks$fill <- ifelse(marks$fitted, .sm_plot_colours[["blue"]], "white")
  top <- max(marks$original, marks$smoothed)
  labelled <- marks[nzchar(marks$label), , drop = FALSE]
  # Names go on the side away from the dashed line.
  labelled$below <- labelled$smoothed < labelled$original
  plot <- ggplot2::ggplot(marks, ggplot2::aes(x = .data$original, y = .data$smoothed)) +
    ggplot2::geom_abline(
      slope = 1, intercept = 0, linetype = "dashed", colour = "#6B6B6B", linewidth = 0.5
    ) +
    ggplot2::geom_point(
      ggplot2::aes(fill = .data$fill), shape = 21, colour = .sm_plot_colours[["blue"]],
      size = 2.3, stroke = 0.6, alpha = 0.8
    )
  if (nrow(labelled)) {
    plot <- plot +
      ggplot2::geom_point(
        data = labelled, ggplot2::aes(fill = .data$fill), shape = 21, colour = "#1A1A1A",
        size = 2.3, stroke = 1
      ) +
      ggplot2::geom_text(
        data = labelled,
        ggplot2::aes(label = .data$label, vjust = ifelse(.data$below, 1.9, -0.9)),
        size = 3.1, lineheight = 0.9, colour = "#1A1A1A"
      )
  }
  plot <- plot +
    ggplot2::scale_fill_identity() +
    ggplot2::coord_equal(xlim = c(0, top), ylim = c(0, top), clip = "off") +
    ggplot2::labs(
      x = shown$x_name, y = shown$y_name,
      subtitle = shown$subtitle, caption = shown$caption, alt = shown$alt
    ) +
    .sm_plot_theme()
  if (length(shown$indicators) > 1L) {
    plot <- plot + ggplot2::facet_wrap(~indicator, labeller = ggplot2::label_wrap_gen(24))
  }
  plot
}

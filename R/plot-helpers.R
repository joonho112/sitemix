#' @importFrom rlang .data
NULL

# Shared pieces of the sm_plot_*() functions --------------------------------
#
# Each exported function works in two steps. A `*_data()` helper checks the
# input and returns a small table holding only the values to be drawn. It never
# needs ggplot2. A `*_draw()` helper then builds the figure from that table. A
# ggplot object keeps the environment it was made in, so the drawing helpers
# must not see the original estimates.

.sm_plot_colours <- c(blue = "#1F6FB5", orange = "#D55E1E", green = "#00A08A", grey = "#6B6B6B")

.sm_plot_ggplot2_version <- function() {
  if (!requireNamespace("ggplot2", quietly = TRUE)) return(NULL)
  utils::packageVersion("ggplot2")
}

.sm_plot_require_ggplot2 <- function(fun) {
  version <- .sm_plot_ggplot2_version()
  if (is.null(version) || version < "3.4.0") {
    .sm_abort_argument(
      paste0("`", fun, "()` needs the ggplot2 package."),
      class = "sitemix_error_plot_ggplot2_unavailable",
      call = NULL,
      expected = "ggplot2 3.4.0 or later",
      actual = if (is.null(version)) "not installed" else as.character(version),
      fix = "Run `install.packages(\"ggplot2\")`."
    )
  }
  invisible(TRUE)
}

# Errors ---------------------------------------------------------------------

.sm_plot_abort_selection <- function(message, expected = NULL, actual = NULL, fix = NULL) {
  .sm_abort_argument(
    message,
    class = "sitemix_error_invalid_plot_selection",
    call = NULL, expected = expected, actual = actual, fix = fix
  )
}

.sm_plot_abort_option <- function(message, expected = NULL, actual = NULL, fix = NULL) {
  .sm_abort_argument(
    message,
    class = "sitemix_error_invalid_plot_option",
    call = NULL, expected = expected, actual = actual, fix = fix
  )
}

.sm_plot_abort_data <- function(message, expected = NULL, actual = NULL, fix = NULL) {
  .sm_abort_argument(
    message,
    class = "sitemix_error_plot_data_unavailable",
    call = NULL, expected = expected, actual = actual, fix = fix
  )
}

# Options --------------------------------------------------------------------

.sm_plot_choice <- function(value, choices, name) {
  .sm_public_choice(value, choices, name, "sitemix_error_invalid_plot_option")
}

.sm_plot_flag <- function(value, name, automatic = FALSE) {
  if (automatic && is.null(value)) return(NULL)
  if (!is.logical(value) || length(value) != 1L || is.na(value)) {
    .sm_plot_abort_option(
      paste0("`", name, "` must be `TRUE` or `FALSE`", if (automatic) ", or `NULL`", "."),
      expected = "one logical value", actual = paste(as.character(value), collapse = ", ")
    )
  }
  value
}

.sm_plot_count <- function(value, name, most = Inf) {
  whole <- is.numeric(value) && length(value) == 1L && is.finite(value) && value == round(value)
  if (!whole || value < 1 || value > most) {
    allowed <- if (is.finite(most)) paste("from 1 to", most) else "of at least 1"
    .sm_plot_abort_option(
      paste0("`", name, "` must be one whole number ", allowed, "."),
      expected = paste("one whole number", allowed),
      actual = paste(as.character(value), collapse = ", ")
    )
  }
  as.integer(value)
}

.sm_plot_check_bars <- function(se_bars, show) {
  if (se_bars && identical(show, "se")) {
    .sm_plot_abort_option(
      "`se_bars = TRUE` adds bars to the estimates, but `show = \"se\"` leaves the estimates out.",
      expected = "`show = \"both\"` or `show = \"estimate\"`", actual = "show = \"se\"",
      fix = "Remove `se_bars`, or show the estimates."
    )
  }
  invisible(TRUE)
}

# Choosing rows --------------------------------------------------------------

.sm_plot_validate_x <- function(x) {
  if (!inherits(x, "sitemix_estimates")) {
    .sm_abort_input(
      "`x` must be a `sitemix_estimates` object.",
      class = "sitemix_error_input_class",
      call = NULL,
      expected = "sitemix_estimates",
      actual = paste(class(x), collapse = "/"),
      fix = "Plot the result of an estimation function before converting it to a data frame."
    )
  }
  validate.sitemix_estimates(x)
  if (!nrow(x)) .sm_plot_abort_selection("`x` has no rows to plot.", actual = "0 rows")
  invisible(TRUE)
}

# Return the requested values in the order supplied. With NULL, keep them all.
.sm_plot_select <- function(available, wanted, name, sorted = TRUE) {
  available <- unique(available)
  if (is.null(wanted)) {
    return(if (sorted) available[order(available, method = "radix")] else available)
  }
  if (!is.atomic(wanted) || !length(wanted) || anyNA(wanted)) {
    .sm_plot_abort_selection(
      paste0("`", name, "` must name at least one value and contain no missing values."),
      expected = paste0("values found in the `", name, "` column")
    )
  }
  wanted <- unique(as.character(wanted))
  found <- match(wanted, as.character(available))
  if (anyNA(found)) {
    .sm_plot_abort_selection(
      paste0("`", name, "` includes a value that is not in `x`."),
      expected = paste0("values found in the `", name, "` column"),
      actual = wanted[is.na(found)],
      fix = paste0("Run `unique(x$", name, ")` to see the choices.")
    )
  }
  available[found]
}

# A value named by the caller must appear in the figure. Stop if the other
# choices leave it without a row, so that it cannot disappear unnoticed.
.sm_plot_check_matched <- function(chosen, matched, asked) {
  if (!any(lengths(matched))) {
    .sm_plot_abort_selection(
      "No row of `x` matches this combination of site, year and indicator.",
      fix = "Check which years and indicators are available for these sites."
    )
  }
  for (name in names(chosen)) {
    absent <- setdiff(as.character(chosen[[name]]), as.character(matched[[name]]))
    if (asked[[name]] && length(absent)) {
      .sm_plot_abort_selection(
        paste0("A value in `", name, "` has no row that matches the other choices."),
        actual = absent,
        fix = paste0("Remove it from `", name, "`, or change the other choices.")
      )
    }
  }
  invisible(TRUE)
}

.sm_plot_chosen_rows <- function(x, site_id, year, indicator) {
  chosen <- list(
    site_id = .sm_plot_select(x$site_id, site_id, "site_id"),
    year = .sm_plot_select(x$year, year, "year"),
    indicator = .sm_plot_select(x$indicator, indicator, "indicator")
  )
  keep <- which(
    x$site_id %in% chosen$site_id & x$year %in% chosen$year & x$indicator %in% chosen$indicator
  )
  .sm_plot_check_matched(
    chosen,
    list(site_id = x$site_id[keep], year = x$year[keep], indicator = x$indicator[keep]),
    list(
      site_id = !is.null(site_id), year = !is.null(year), indicator = !is.null(indicator)
    )
  )
  chosen$keep <- keep[order(
    match(x$indicator[keep], chosen$indicator),
    match(x$site_id[keep], chosen$site_id),
    match(x$year[keep], chosen$year)
  )]
  chosen
}

# One row per selected estimate, with plain vectors and no other information
# from the original object.
.sm_plot_estimate_table <- function(x, site_id, year, indicator, scale) {
  .sm_plot_validate_x(x)
  chosen <- .sm_plot_chosen_rows(x, site_id, year, indicator)
  keep <- chosen$keep
  percent <- identical(scale, "percent")
  estimate_scale <- unique(x$estimate_scale[keep])
  if (!percent && length(estimate_scale) != 1L) {
    .sm_plot_abort_selection(
      "The selected estimates are on different scales.",
      expected = "one value of `estimate_scale`", actual = estimate_scale,
      fix = "Use `scale = \"percent\"` or select rows with the same `estimate_scale`."
    )
  }
  hidden_n <- rep(FALSE, length(keep))
  if ("sensitivity_method" %in% names(x)) {
    hidden_n <- x$sensitivity_method[keep] %in% "unquantified_hidden_denominator"
  }
  census <- rep(FALSE, length(keep))
  if ("fpc_variance_multiplier" %in% names(x)) {
    census <- x$fpc_variance_multiplier[keep] %in% 0
  }
  rows <- data.frame(
    site_id = x$site_id[keep],
    year = x$year[keep],
    indicator = x$indicator[keep],
    n = ifelse(hidden_n, NA_integer_, x$n[keep]),
    estimate = if (percent) 100 * x$theta_raw[keep] else x$theta_hat[keep],
    se = if (percent) 100 * x$se_raw[keep] else x$se[keep],
    census = census,
    boundary = x$theta_raw[keep] %in% c(0, 1),
    smoothed = .sm_plot_smoothed_rows(x, if (percent) "se_raw" else "se")[keep],
    small_n = x$flag_small_n[keep],
    below_reporting = x$flag_below_accountability[keep],
    stringsAsFactors = FALSE
  )
  list(
    rows = rows,
    sites = chosen$site_id[chosen$site_id %in% rows$site_id],
    years = chosen$year[chosen$year %in% rows$year],
    site_order = if (is.null(site_id)) "by site ID" else "in the order given",
    indicators = chosen$indicator[chosen$indicator %in% rows$indicator],
    scale = if (percent) "percent" else estimate_scale,
    names = .sm_plot_quantity_names(if (percent) "percent" else estimate_scale)
  )
}

.sm_plot_fitted_rows <- function(record) {
  if (is.null(record$var_method_smoothed)) return(rep(FALSE, nrow(record)))
  .sm_var_method_has_smoothing_suffix(record$var_method_smoothed)
}

# "yes": the variance model replaced this standard error. "no": the model used
# the row, but `column` still holds the original value. "": not in the model.
# "same": the value equals the original one, but `column` was overwritten at
# least once. The model may have replaced this value with the same number.
.sm_plot_smoothed_rows <- function(x, column) {
  record <- .sm_estimate_record(x)
  fitted <- .sm_plot_fitted_rows(record)
  unsure <- FALSE
  replaced <- if (identical(column, "se")) {
    .sm_var_method_has_smoothing_suffix(record$var_method)
  } else {
    # `var_method` describes `se` only. A value that differs from the first one
    # was replaced. The latest fit may also have returned the value it was given.
    first <- record$se_raw_issued %||% record$se_raw_pre_smoothing %||% record$se_raw
    settings <- attr(x, "smoothing", exact = TRUE)
    latest <- identical(settings$status, "fit") && isTRUE(settings$overwrite) &&
      identical(as.vector(settings$scale), "se_raw")
    # These columns appear with the first overwrite of `se_raw`. The record does
    # not say how many followed, so an equal value may also have been replaced.
    unsure <- !is.null(record$se_raw_issued %||% record$se_raw_pre_smoothing)
    record$se_raw != first | (latest & seq_len(nrow(record)) %in% settings$eligible_rows)
  }
  replaced <- replaced %in% TRUE
  ifelse(replaced, "yes", if (unsure) "same" else ifelse(fitted, "no", ""))
}

# Words and numbers ----------------------------------------------------------

.sm_plot_quantity_names <- function(scale) {
  if (identical(scale, "percent")) {
    return(c(estimate = "Estimate (%)", se = "Standard error (percentage points)"))
  }
  unit <- switch(scale,
    none = "proportion", arcsine = "arcsine scale",
    arcsine_anscombe = "Anscombe arcsine scale", logit = "logit scale"
  )
  c(estimate = paste0("Estimate (", unit, ")"), se = paste0("Standard error (", unit, ")"))
}

# Print 0 (or 100) only for values that are exactly 0 (or 100). Operating systems
# round a value halfway to the next digit differently, so 0.05 counts as "<0.1".
.sm_plot_number <- function(value, scale) {
  percent <- identical(scale, "percent")
  digits <- if (percent) 1L else 3L
  least <- if (percent) "0.1" else "0.001"
  text <- formatC(value, digits = digits, format = "f")
  half <- 0.5 * 10^-digits * (1 + 1e-8)
  tiny <- is.finite(value) & value != 0 & abs(value) <= half
  text[tiny] <- ifelse(value[tiny] > 0, paste0("<", least), paste0(">-", least))
  top <- if (percent) 100 else if (identical(scale, "none")) 1 else Inf
  near_top <- is.finite(value) & value < top & value >= top - half
  text[near_top] <- if (percent) ">99.9" else ">0.999"
  text
}

.sm_plot_count_words <- function(count, noun) {
  paste0(count, " ", noun, if (count != 1L) "s")
}

# Up to three items by name, otherwise their number.
.sm_plot_name_or_count <- function(items, noun = "estimate") {
  if (length(items) > 3L) return(.sm_plot_count_words(length(items), noun))
  paste(items, collapse = "; ")
}

# The site, with the year or indicator if the figure shows more than one.
.sm_plot_row_names <- function(rows) {
  several <- vapply(rows[c("year", "indicator")], function(value) length(unique(value)) > 1L, logical(1))
  do.call(paste, c(rows[c("site_id", names(several)[several])], sep = ", "))
}

.sm_plot_withheld_note <- function(count) {
  if (!count) return(NULL)
  paste0(
    .sm_plot_count_words(count, "estimate"), if (count == 1L) " is" else " are",
    " not shown because the publisher withheld the count."
  )
}

# Say where a standard error comes from when a reader could misjudge it. Call
# this only when the figure shows standard errors. If the zeros have different
# causes, say which sites have which.
.sm_plot_se_notes <- function(rows, scale) {
  shown <- is.finite(rows$se)
  proportion <- scale %in% c("percent", "none")
  zero <- shown & rows$se %in% 0
  census <- zero & rows$census
  formula <- zero & !rows$census & rows$boundary
  adjusted <- proportion & shown & !zero & rows$boundary
  from_model <- sum(shown & rows$smoothed == "yes")
  unsure <- any(shown & rows$smoothed == "same")
  which_ones <- function(chosen) {
    if (any(census) && any(formula)) {
      paste0(" (", .sm_plot_name_or_count(.sm_plot_row_names(rows)[chosen]), ")")
    }
  }
  c(
    if (any(census)) {
      paste0("Standard error of 0", which_ones(census), ": every student in the population was observed.")
    },
    if (any(formula)) {
      paste0(
        "Standard error of 0 at 0% or 100%", which_ones(formula),
        ": the formula sqrt(p(1 - p)/n) gives 0 there."
      )
    },
    if (any(adjusted & rows$smoothed != "yes")) {
      paste0(
        "At 0% or 100%, the standard error has a boundary adjustment",
        if (any(adjusted & rows$smoothed == "yes")) " unless it was smoothed",
        ". sqrt(p(1 - p)/n) would be 0."
      )
    },
    if (from_model) {
      if (from_model == sum(shown)) {
        "The standard errors shown are smoothed values from the variance model."
      } else {
        paste0(
          "Smoothed values from the variance model: ", if (unsure) "at least ", from_model,
          " of the ", sum(shown), " standard errors shown."
        )
      }
    },
    if (unsure) {
      paste(
        if (from_model) "The others" else "The standard errors shown",
        "equal the original values, before smoothing."
      )
    },
    if (any(shown & rows$smoothed == "no")) {
      if (from_model) {
        "The others are the original values, before smoothing."
      } else {
        "The standard errors shown are the original values, before smoothing."
      }
    }
  )
}

.sm_plot_bars_note <- function(low, high, scale, where = "") {
  top <- switch(scale, percent = 100, none = 1, Inf)
  outside <- is.finite(top) && any(low < 0 | high > top, na.rm = TRUE)
  unit <- if (identical(scale, "percent")) "%"
  paste0(
    "Bars ", where, "show one standard error on each side of the estimate, not a confidence interval.",
    if (outside) paste0("\nThey can extend below 0", unit, " or above ", top, unit, ".")
  )
}

.sm_plot_caption <- function(...) {
  notes <- c(...)
  if (length(notes)) paste(notes, collapse = "\n") else NULL
}

.sm_plot_place <- function(site_id, year, several_years) {
  if (several_years) paste0(site_id, ", ", year) else as.character(site_id)
}

.sm_plot_heading <- function(indicators, years) {
  parts <- c(if (length(indicators) == 1L) indicators, if (length(years) == 1L) years)
  if (length(parts)) paste(parts, collapse = ", ") else NULL
}

.sm_plot_wrap <- function(text, width) {
  vapply(as.character(text), function(one) {
    paste(strwrap(one, width = width), collapse = "\n")
  }, character(1), USE.NAMES = FALSE)
}

# Check `label_sites` against the sites already chosen for the figure.
.sm_plot_label_sites <- function(sites, label_sites) {
  if (is.null(label_sites)) return(character())
  .sm_plot_select(sites, label_sites, "label_sites", sorted = FALSE)
}

# Points with the same coordinates cover one another. Keep one row for each
# spot, with the number of estimates there and the labels of the chosen sites.
# "S004 (+1)" is S004 with one more estimate at the same place.
.sm_plot_combine <- function(rows, spot, label) {
  first <- !duplicated(spot)
  marks <- rows[first, , drop = FALSE]
  marks$count <- as.vector(table(factor(spot, levels = spot[first])))
  marks$label <- vapply(spot[first], function(key) {
    named <- label[spot == key & nzchar(label)]
    others <- sum(spot == key) - length(named)
    paste0(
      paste(named, collapse = ", "), if (length(named) && others) paste0(" (+", others, ")")
    )
  }, character(1), USE.NAMES = FALSE)
  row.names(marks) <- NULL
  marks
}

# Drawing --------------------------------------------------------------------

# On a percent axis that runs from 0 to 100, mark the quarters.
.sm_plot_breaks <- function(percent) {
  force(percent)
  function(limits) {
    if (percent && limits[2L] >= 95) return(seq(0, 100, by = 25))
    marks <- pretty(limits, n = 4)
    marks[marks >= limits[1L] & marks <= limits[2L]]
  }
}

# A number of students is always whole.
.sm_plot_whole_breaks <- function(limits) {
  marks <- pretty(limits, n = 5)
  marks[marks == round(marks) & marks >= limits[1L] & marks <= limits[2L]]
}

.sm_plot_theme <- function() {
  ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = "#E4E4E4", linewidth = 0.3),
      axis.title = ggplot2::element_text(size = ggplot2::rel(0.9), colour = "#1A1A1A"),
      axis.text = ggplot2::element_text(colour = "#333333"),
      strip.text = ggplot2::element_text(colour = "#1A1A1A", face = "bold", hjust = 0),
      strip.text.x = ggplot2::element_text(vjust = 0),
      plot.subtitle = ggplot2::element_text(colour = "#333333"),
      plot.caption = ggplot2::element_text(colour = "#4D4D4D", hjust = 0),
      plot.caption.position = "plot",
      plot.title.position = "plot",
      plot.margin = ggplot2::margin(6, 14, 6, 6),
      legend.title = ggplot2::element_text(size = ggplot2::rel(0.85)),
      legend.margin = ggplot2::margin(),
      legend.box.spacing = ggplot2::unit(0.6, "lines"),
      legend.key.size = ggplot2::unit(1, "lines"),
      legend.position = "bottom",
      legend.justification = "left"
    )
}

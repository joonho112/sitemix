# Aggregate suppression detection ------------------------------------------

#' Count suppressed values and small denominators in a published table
#'
#' @encoding UTF-8
#'
#' @description
#' `sm_suppression_report()` counts how often a publisher withheld a
#' value and how often an observed group fell below a reporting threshold.
#' Use it before [sm_estimate_from_aggregates()] to see which counts
#' and denominators are available. It does not fill in hidden values.
#'
#' @details
#' Suppose a site reports that 1 of 9 students was eligible for free or
#' reduced-price meals. At the default threshold of 30, this row falls
#' in Tier 2. If the publisher withholds the 1 but reports the 9, the
#' row falls in Tier 1 alone. The denominator is the same in both cases.
#'
#' \describe{
#'   \item{Tier 1}{The publisher flagged the count as suppressed or
#'     the numerator is missing and the denominator is positive. A
#'     function supplied in `suppression_when` replaces this rule.}
#'   \item{Tier 2}{The count is available and the observed denominator
#'     is smaller than `accountability_n`.}
#'   \item{Tier 3}{The count is available and the observed denominator
#'     is at least `accountability_n`.}
#' }
#'
#' An observed numerator, including zero, requires a denominator. When
#' both counts are missing, the row counts toward `n_denominator_missing`.
#' It enters Tier 1 only if a flag or your rule marks it as suppressed.
#' Otherwise it belongs to no tier. The three tier counts can therefore
#' sum to less than `n_rows`.
#'
#' The size flags in [sm_diagnose()] can overlap. Here, changing
#' `accountability_n` moves rows with observed counts between Tiers 2 and 3.
#' It has no effect on the fixed range of 11 to 29 students used by
#' `sm_smooth_variance(scope = "tier2")`.
#'
#' \strong{When the denominator is hidden.} A bound on the denominator
#' does not tell us how many students contributed. Keep the denominator
#' missing in the report. At estimation, `suppression = "drop"` retains
#' missing estimates for suppressed rows with observed denominators.
#' First exclude rows with hidden denominators, including the entire
#' affected site-year when estimating several indicators together (D1).
#'
#' For a sensitivity analysis with a hidden denominator, verify suppression
#' and explicitly mark the row. In [sm_estimate_from_aggregates()],
#' set these options together.
#' \itemize{
#'   \item \code{suppression = "upper_bound"}
#'   \item \code{suppression_sensitivity_acknowledge = TRUE}
#'   \item \code{suppressed_n_strategy = "worst_case_bound"}
#'   \item \code{suppressed_n_bound} equal to a justified positive integer
#'     no larger than \code{min_n}.
#' }
#' With suppressed
#' rows this analysis uses `vst = "arcsine"` and `anscombe = FALSE`.
#' The estimate and SE stay missing. A separate variance calculation
#' at probability 0.5 is possible only with an observed denominator.
#'
#' @param x A data frame or tibble with site and year identifiers.
#'   In a long table use `c_jt` and `n_jt` for the numerator and
#'   denominator. In a wide table use \verb{c_jt_<indicator>} with
#'   either a common `n_jt` or matching \verb{n_jt_<indicator>} columns.
#'   Keep the two layouts separate, including after renaming columns.
#' @param by Distinct names of columns to group by after mapping the
#'   names and expanding wide rows. The default is `c("subgroup", "year")`.
#'   Use `NULL` for one overall row.
#' @param id_cols Two column names, site followed by year. Defaults to
#'   `c("site_id", "year")`.
#' @param numerator_col Name of the column to use as `c_jt`. Leave
#'   `NULL` (default) for the standard names in `x`.
#' @param denominator_col Name of the column to use as `n_jt`. Leave
#'   `NULL` (default) for the standard names in `x`.
#' @param indicator_col Name of the indicator column in a long table.
#'   With `NULL` (default), use `indicator` if present. A long table
#'   without this column gets the label `"aggregate"`.
#' @param subgroup_col Name of the subgroup column. With `NULL`
#'   (default), use `subgroup` if present.
#' @param suppression_col Name of the publisher's suppression flag.
#'   With `NULL` (default), use `suppression_flag` if present. In a wide
#'   table the flag applies to every indicator in the row.
#' @param suppression_flag_value One or more markers for suppression.
#'   Each must have a value. For a logical flag, `TRUE` means suppressed. Leave
#'   the default `NULL` or supply a single `TRUE`. Negate a column that
#'   marks observed rows. For a character or factor flag, specify the
#'   marker, for example `"*"` for an asterisk or `""` for a blank.
#'   Missing flags alone do not indicate suppression.
#' @param suppression_when A function of the numerators `C`, denominators
#'   `N` and optionally the logical `flag`. The default (`NULL`) uses
#'   the Tier 1 rule above. Return \code{TRUE} or \code{FALSE} for each expanded
#'   row or a single logical value for all rows. Do not return \code{NA}. Always mark a missing
#'   numerator with a positive denominator. For example,
#'   `function(C, N, flag) is.na(C) | flag` also marks rows with both
#'   counts missing. A function of counts alone can omit the marker
#'   for a text or factor flag. Supply the marker when using `flag`,
#'   `suppression_flag`, or `...` in the function, or when grouping
#'   by `suppression_flag`.
#' @param min_n Positive whole number (default `10L`) saved in the
#'   `min_n` attribute. Changing it alone leaves the tier counts unchanged.
#' @param accountability_n Positive whole number (default `30L`) setting
#'   the smallest denominator for Tier 3.
#'
#' @return A `sitemix_suppression_report` tibble with one row for each
#'   combination of the `by` columns. A wide input row contributes once
#'   per indicator. The grouping columns are followed by these results.
#'   \describe{
#'     \item{\code{n_rows}, \code{n_tier1}, \code{n_tier2}, \code{n_tier3}}{
#'       Integer counts of all rows in the group and those in each tier.}
#'     \item{\code{pct_suppressed}, \code{pct_below_accountability}}{
#'       Proportions from 0 to 1. Both use `n_rows` as the denominator.
#'       The first counts Tier 1 alone. The second counts Tiers 1 and 2
#'       together, including suppressed rows with large or hidden
#'       denominators.}
#'     \item{\code{n_denominator_missing}, \code{n_suppressed_hidden_denominator}}{
#'       Integer counts of all rows missing a denominator and the subset
#'       in Tier 1, respectively.}
#'     \item{\code{median_n_suppressed}}{Median of observed denominators
#'       in Tier 1, or `NA` if none are observed.}
#'     \item{\code{denominator_observed_on_suppressed}}{`TRUE` if every
#'       Tier 1 denominator is observed, including when Tier 1 is empty.}
#'     \item{\code{suppression_sources}}{Comma-separated reasons for
#'       suppression in the group. The attribute `suppression_detection_path`
#'       records the rule used for the table as a whole.}
#'     \item{\code{recommended_action}}{A suggested action for the group. When a
#'       denominator is hidden on a suppressed row, exclude the row before
#'       estimation or consider the sensitivity analysis in \emph{Details}.
#'       The label for that choice is
#'       `"drop_or_acknowledge_unquantified_sensitivity"`.}
#'     \item{\code{sensitivity_role}}{`"none"` if Tier 1 is empty and
#'       `"nonidentified_variance_sensitivity"` otherwise. The published
#'       counts do not identify the suppressed proportion.}
#'     \item{\code{sensitivity_numeric_variance_available}}{`TRUE` if
#'       there is at least one Tier 1 row and every Tier 1 denominator
#'       is observed.}
#'     \item{\code{sensitivity_requires_acknowledgement}}{`TRUE` if
#'       there is at least one Tier 1 row. A sensitivity analysis then
#'       requires explicit acknowledgement.}
#'     \item{\code{upper_bound_role}}{Older name for `sensitivity_role`.
#'       It uses `"not_applicable"` when Tier 1 is empty.}
#'   }
#'
#' Two older column names give the same information.
#' \itemize{
#'   \item \code{upper_bound_numeric_variance_available} indicates whether a
#'     variance can be calculated. The current name is
#'     \code{sensitivity_numeric_variance_available}.
#'   \item \code{upper_bound_requires_acknowledgement} indicates whether
#'     the analyst must acknowledge the sensitivity assumption. This is also
#'     recorded in \code{sensitivity_requires_acknowledgement}.
#' }
#'
#' @seealso
#' \itemize{
#'   \item \code{\link[=sm_estimate_from_aggregates]{sm_estimate_from_aggregates()}}
#'     for estimating proportions and handling suppressed input rows.
#'   \item \code{\link[=sm_diagnose]{sm_diagnose()}} for the post-estimation
#'     diagnostics.
#'   \item \code{\link[=sm_pivot_subgroups_to_sites]{sm_pivot_subgroups_to_sites()}}
#'     and \code{\link[=sm_pivot_subgroups_to_indicators]{sm_pivot_subgroups_to_indicators()}}
#'     for reshaping subgroup data after checking the original table.
#'     The second function can drop an entire site and year when a
#'     subgroup count is suppressed.
#'   \item \code{vignette("a5-published-aggregates")} and
#'     \code{vignette("a6-diagnostics-and-suppression")} for the applied
#'     walkthroughs.
#' }
#'
#' @examples
#' library(sitemix)
#'
#' # How many of the 50 sites have fewer than 30 students in each year?
#' counts <- readRDS(
#'   system.file("extdata", "prek_sim_counts.rds", package = "sitemix")
#' )
#' published <- subset(
#'   counts,
#'   select = c(site_id, year, n_jt, c_jt_frpm)
#' )
#' published$indicator <- "frpm"
#' report <- sm_suppression_report(
#'   published,
#'   by = "year",
#'   numerator_col = "c_jt_frpm"
#' )
#' report[c("year", "n_rows", "n_tier1", "n_tier2", "n_tier3")]
#' @family audit
#' @export
sm_suppression_report <- function(
  x,
  by = c("subgroup", "year"),
  id_cols = c("site_id", "year"),
  numerator_col = NULL,
  denominator_col = NULL,
  indicator_col = NULL,
  subgroup_col = NULL,
  suppression_col = NULL,
  suppression_flag_value = NULL,
  suppression_when = NULL,
  min_n = 10L,
  accountability_n = 30L
) {
  .sm_validate_data_frame(x)
  .sm_validate_aggregate_id_cols(id_cols)
  .sm_validate_min_n(min_n)
  .sm_validate_accountability_n(accountability_n)
  by <- .sm_validate_suppression_report_by(by)
  .sm_validate_suppression_flag_value(suppression_flag_value)

  normalized <- .sm_suppression_report_normalize(
    data = x,
    id_cols = id_cols,
    numerator_col = numerator_col,
    denominator_col = denominator_col,
    indicator_col = indicator_col,
    subgroup_col = subgroup_col,
    suppression_col = suppression_col,
    suppression_flag_value = suppression_flag_value,
    decode_flag = .sm_needs_publisher_flag(suppression_when) || "suppression_flag" %in% by
  )
  .sm_validate_suppression_report_by_columns(by, normalized)

  detection <- .sm_detect_aggregate_suppression(
    normalized,
    suppression_when = suppression_when,
    has_publisher_flag = isTRUE(attr(normalized, "has_publisher_flag", exact = TRUE))
  )
  normalized$flag_suppressed <- detection$flag_suppressed
  normalized$suppression_source <- detection$suppression_source

  report <- .sm_build_suppression_report(
    normalized,
    by = by,
    min_n = as.integer(min_n),
    accountability_n = as.integer(accountability_n)
  )
  attr(report, "suppression_detection_path") <- detection$suppression_detection_path
  attr(report, "min_n") <- as.integer(min_n)
  attr(report, "accountability_n") <- as.integer(accountability_n)
  class(report) <- c("sitemix_suppression_report", class(report))
  report
}

.sm_suppression_report_normalize <- function(
  data,
  id_cols,
  numerator_col,
  denominator_col,
  indicator_col,
  subgroup_col,
  suppression_col,
  suppression_flag_value,
  decode_flag = TRUE
) {
  mapped <- .sm_aggregate_apply_column_mapping(
    data = data,
    id_cols = id_cols,
    numerator_col = numerator_col,
    denominator_col = denominator_col,
    indicator_col = indicator_col,
    subgroup_col = subgroup_col,
    suppression_col = suppression_col
  )
  if (!"indicator" %in% names(mapped) &&
      all(c("c_jt", "n_jt") %in% names(mapped)) &&
      !any(grepl("^c_jt_", names(mapped)))) {
    mapped$indicator <- rep("aggregate", nrow(mapped))
  }
  form <- .sm_detect_aggregate_form(mapped)
  out <- if (identical(form, "long")) {
    .sm_aggregate_normalize_long(mapped, indicator = NULL)
  } else {
    .sm_aggregate_normalize_wide(mapped, indicators = NULL)
  }
  .sm_validate_observed_counts(out)
  out <- .sm_suppression_report_preserve_columns(mapped, out)
  has_publisher_flag <- "suppression_flag" %in% names(mapped)
  out$suppression_flag <- .sm_aggregate_suppression_flag(
    mapped = mapped,
    out = out,
    suppression_flag_value = suppression_flag_value,
    decode_flag = decode_flag
  )
  out$denominator_observed <- !is.na(out$n_jt)
  attr(out, "has_publisher_flag") <- has_publisher_flag
  out
}

.sm_suppression_report_preserve_columns <- function(mapped, out) {
  # Normalization sorts and expands rows. Retain the publisher's levels
  # when an explicit factor, rather than a generated label, defines a key.
  for (column in c("indicator", "subgroup")) {
    if (is.factor(mapped[[column]])) {
      out[[column]] <- mapped[[column]][out$.aggregate_input_row]
    }
  }
  keep <- setdiff(
    names(mapped),
    c("site_id", "year", "indicator", "subgroup", "c_jt", "n_jt", "suppression_flag")
  )
  keep <- keep[!grepl("^c_jt_", keep) & !grepl("^n_jt_", keep)]
  if (length(keep) == 0L || !".aggregate_input_row" %in% names(out)) {
    return(out)
  }
  for (column in keep) {
    if (!column %in% names(out) && length(mapped[[column]]) == nrow(mapped)) {
      out[[column]] <- mapped[[column]][out$.aggregate_input_row]
    }
  }
  out
}

.sm_validate_suppression_report_by <- function(by) {
  if (is.null(by)) {
    return(character())
  }
  if (!is.character(by) || anyNA(by) || any(by == "") || anyDuplicated(by)) {
    .sm_abort_argument(
      "`by` must be NULL or distinct report column names.",
      class = "sitemix_error_invalid_id_cols",
      expected = "NULL or distinct column names",
      actual = as.character(by),
      fix = "Use columns in the normalized aggregate input, such as `subgroup`, `indicator`, or `year`."
    )
  }
  by
}

.sm_validate_suppression_report_by_columns <- function(by, x) {
  missing <- setdiff(by, names(x))
  if (length(missing) > 0L) {
    .sm_abort_argument(
      "`by` columns must exist after aggregate normalization.",
      class = "sitemix_error_invalid_id_cols",
      expected = names(x),
      actual = by,
      fix = paste0("Missing: ", .sm_cli_collapse(missing, quote = TRUE), ".")
    )
  }
  invisible(TRUE)
}

.sm_build_suppression_report <- function(x, by, min_n, accountability_n) {
  groups <- .sm_report_groups(x, by)
  rows <- vector("list", length(groups))
  for (i in seq_along(groups)) {
    idx <- groups[[i]]
    group <- x[idx, , drop = FALSE]
    tier1 <- group$flag_suppressed
    tier2 <- !tier1 & !is.na(group$n_jt) & group$n_jt < accountability_n
    tier3 <- !tier1 & !is.na(group$n_jt) & group$n_jt >= accountability_n
    denom_suppressed <- group$n_jt[tier1]
    observed_suppressed <- !is.na(denom_suppressed)
    n_tier1 <- sum(tier1)
    n_tier2 <- sum(tier2)
    n_tier3 <- sum(tier3)
    n_rows <- nrow(group)
    sensitivity_role <- if (n_tier1 == 0L) {
      "none"
    } else {
      "nonidentified_variance_sensitivity"
    }
    sensitivity_numeric_variance_available <-
      n_tier1 > 0L && all(observed_suppressed)
    sensitivity_requires_acknowledgement <- n_tier1 > 0L
    stats <- data.frame(
        n_rows = as.integer(n_rows),
        n_tier1 = as.integer(n_tier1),
        n_tier2 = as.integer(n_tier2),
        n_tier3 = as.integer(n_tier3),
        n_suppressed_hidden_denominator = as.integer(sum(tier1 & is.na(group$n_jt))),
        n_denominator_missing = as.integer(sum(is.na(group$n_jt))),
        pct_suppressed = if (n_rows > 0L) n_tier1 / n_rows else NA_real_,
        pct_below_accountability = if (n_rows > 0L) (n_tier1 + n_tier2) / n_rows else NA_real_,
        median_n_suppressed = if (any(tier1 & !is.na(group$n_jt))) stats::median(group$n_jt[tier1 & !is.na(group$n_jt)]) else NA_real_,
        denominator_observed_on_suppressed = if (n_tier1 == 0L) TRUE else all(observed_suppressed),
        suppression_sources = paste(sort(unique(group$suppression_source[tier1])), collapse = ","),
        recommended_action = .sm_suppression_recommended_action(
          n_tier1 = n_tier1,
          denominator_observed_on_suppressed = if (n_tier1 == 0L) TRUE else all(observed_suppressed)
        ),
        sensitivity_role = sensitivity_role,
        sensitivity_numeric_variance_available = sensitivity_numeric_variance_available,
        sensitivity_requires_acknowledgement = sensitivity_requires_acknowledgement,
        upper_bound_role = if (n_tier1 == 0L) "not_applicable" else sensitivity_role,
        upper_bound_numeric_variance_available = sensitivity_numeric_variance_available,
        upper_bound_requires_acknowledgement = sensitivity_requires_acknowledgement,
        stringsAsFactors = FALSE
    )
    rows[[i]] <- stats
  }
  out <- do.call(rbind, rows)
  if (length(by) > 0L) {
    # Binding one-row factors can turn missing codes into a declared NA
    # level. Slice all keys together to preserve both kinds of missingness.
    first <- vapply(groups, function(idx) idx[[1L]], integer(1L))
    out <- cbind(x[first, by, drop = FALSE], out)
  }
  tibble::as_tibble(out)
}

.sm_report_groups <- function(x, by) {
  if (length(by) == 0L) {
    return(list(seq_len(nrow(x))))
  }
  .sm_ordered_groups(x[by])
}

.sm_site_year_groups <- function(x) {
  # Extract vectors to avoid dispatching a column subset on estimates.
  .sm_ordered_groups(data.frame(site_id = x$site_id, year = x$year))
}

.sm_ordered_groups <- function(keys) {
  # Compare the original typed tuples. Neither delimiters nor printed NA
  # labels (nor rounded printed doubles) should participate in equality.
  groups <- vctrs::vec_group_loc(keys)
  groups$loc[.sm_order_group_keys(groups$key)]
}

.sm_order_group_keys <- function(keys) {
  # Assign byte-order ranks only for character labels. Factor levels, numeric
  # precision and other typed keys retain their own ordering; NA sorts last.
  for (i in seq_along(keys)) {
    if (is.character(keys[[i]])) {
      labels <- enc2utf8(keys[[i]])
      keys[[i]] <- match(labels, sort(unique(labels), method = "radix"))
    }
  }
  vctrs::vec_order(keys)
}

.sm_suppression_recommended_action <- function(n_tier1, denominator_observed_on_suppressed) {
  if (n_tier1 == 0L) {
    return("no_suppression_detected")
  }
  if (isTRUE(denominator_observed_on_suppressed)) {
    "drop_or_acknowledge_variance_sensitivity"
  } else {
    "drop_or_acknowledge_unquantified_sensitivity"
  }
}

.sm_detect_aggregate_suppression <- function(
  x,
  suppression_when = NULL,
  has_publisher_flag = "suppression_flag" %in% names(x)
) {
  .sm_validate_suppression_when_arg(suppression_when)
  structural_flag <- is.na(x$c_jt) & !is.na(x$n_jt) & x$n_jt > 0L

  if (!is.null(suppression_when)) {
    flag <- .sm_call_suppression_when(suppression_when, x)
    path <- "user_predicate"
    flag <- .sm_validate_suppression_result(flag, nrow(x), path)
    # The predicate may replace a publisher rule. It cannot turn a
    # missing numerator into an observed rate for estimation or reporting.
    if (any(structural_flag & !flag)) {
      .sm_abort_argument(
        "`suppression_when` left a missing numerator with a positive denominator unsuppressed.",
        class = "sitemix_error_invalid_suppression_when",
        expected = "TRUE for every missing numerator with a positive denominator",
        actual = paste(sum(structural_flag & !flag), "unclassified missing numerator(s)"),
        fix = paste0(
          "Exclude incomplete records first or account for them in `suppression_when`. ",
          "For missing counts and publisher flags use `function(C, N, flag) is.na(C) | flag`."
        )
      )
    }
    source <- ifelse(flag, "user_predicate", "none")
  } else if (isTRUE(has_publisher_flag)) {
    publisher_flag <- x$suppression_flag
    flag <- publisher_flag | structural_flag
    path <- "publisher_flag"
    source <- ifelse(
      publisher_flag,
      "publisher_flag",
      ifelse(structural_flag, "structural_na", "none")
    )
  } else {
    flag <- structural_flag
    path <- "structural"
    source <- ifelse(flag, "structural_na", "none")
  }

  flag <- .sm_validate_suppression_result(flag, nrow(x), path)
  flag <- as.logical(flag)
  denominator_observed <- !is.na(x$n_jt)
  suppressed_n <- denominator_observed[flag]

  list(
    flag_suppressed = flag,
    suppression_source = as.character(source),
    suppression_detection_path = path,
    n_suppressed = as.integer(sum(flag)),
    denominator_observed_on_suppressed = if (length(suppressed_n) == 0L) TRUE else all(suppressed_n)
  )
}

.sm_validate_suppression_when_arg <- function(suppression_when) {
  if (is.null(suppression_when)) {
    return(invisible(TRUE))
  }
  if (!is.function(suppression_when)) {
    .sm_abort_argument(
      "`suppression_when` must be NULL or a predicate function.",
      class = "sitemix_error_invalid_suppression_when",
      expected = "NULL or function",
      actual = paste(class(suppression_when), collapse = "/"),
      fix = "Pass a function returning one logical value per aggregate row."
    )
  }
  invisible(TRUE)
}

.sm_call_suppression_when <- function(suppression_when, x) {
  args <- list(
    C = x$c_jt,
    N = x$n_jt,
    flag = x$suppression_flag,
    c_jt = x$c_jt,
    n_jt = x$n_jt,
    suppression_flag = x$suppression_flag
  )
  formals_names <- names(formals(suppression_when))

  result <- tryCatch(
    {
      if ("..." %in% formals_names) {
        do.call(suppression_when, args)
      } else {
        matched <- intersect(formals_names, names(args))
        if (length(matched) > 0L) {
          do.call(suppression_when, args[matched])
        } else {
          suppression_when(x$c_jt, x$n_jt)
        }
      }
    },
    error = function(err) {
      .sm_abort_argument(
        "`suppression_when` failed while evaluating aggregate rows.",
        class = "sitemix_error_invalid_suppression_when",
        expected = "a predicate returning logical values",
        actual = conditionMessage(err),
        fix = "Use a vectorized predicate over `C`, `N`, and optionally `flag`."
      )
    }
  )
  result
}

.sm_validate_suppression_result <- function(flag, n, path) {
  if (!is.logical(flag) || !(length(flag) %in% c(1L, n)) || anyNA(flag)) {
    .sm_abort_argument(
      "`suppression_when` must return non-missing logical values.",
      class = "sitemix_error_invalid_suppression_when",
      expected = paste0("logical scalar or logical vector of length ", n),
      actual = paste0("type ", paste(class(flag), collapse = "/"), ", length ", length(flag)),
      fix = "Return TRUE for Tier-1 suppressed rows and FALSE otherwise."
    )
  }
  if (length(flag) == 1L && n != 1L) {
    flag <- rep(flag, n)
  }
  if (!identical(path, "user_predicate") && length(flag) != n) {
    .sm_abort_argument(
      "Suppression detector returned an invalid length.",
      class = "sitemix_error_invalid_suppression_when",
      expected = paste0("length ", n),
      actual = paste0("length ", length(flag)),
      fix = "Report this as an internal aggregate suppression bug."
    )
  }
  as.logical(flag)
}

.sm_validate_suppression_flag_value <- function(suppression_flag_value) {
  x <- suppression_flag_value
  if (is.null(x)) return(invisible(TRUE))
  if (!is.atomic(x) || !is.null(dim(x)) || length(x) == 0L || anyNA(x)) {
    .sm_abort_argument(
      "`suppression_flag_value` must be NULL or a non-empty atomic vector without missing values.",
      class = "sitemix_error_invalid_suppression_col",
      expected = "NULL or a non-missing scalar or vector",
      actual = paste(class(suppression_flag_value), collapse = "/"),
      fix = "Use the publisher value or values that mark Tier-1 suppression."
    )
  }
  invisible(TRUE)
}

.sm_validate_suppression_flag_col <- function(flag) {
  if (!is.null(dim(flag)) || !(is.logical(flag) || is.character(flag) || is.factor(flag))) {
    .sm_abort_argument(
      "`suppression_col` must be logical, character, or factor.",
      class = "sitemix_error_invalid_suppression_col",
      expected = "logical/character/factor publisher flag column",
      actual = paste(class(flag), collapse = "/"),
      fix = "Convert the publisher suppression flag to logical or character labels."
    )
  }
  invisible(TRUE)
}

# Count-only predicates need no publisher marker. Grouping the report by
# the normalized flag still requires decoding it, regardless of the predicate.
.sm_needs_publisher_flag <- function(suppression_when) {
  .sm_validate_suppression_when_arg(suppression_when)
  is.null(suppression_when) ||
    any(c("flag", "suppression_flag", "...") %in% names(formals(suppression_when)))
}

# Publisher flags are separate from missing numerators. A pivot returns the
# former; estimation and reporting combine both after normalization.
.sm_publisher_flag <- function(data, suppression_col, suppression_flag_value, decode = TRUE) {
  .sm_validate_suppression_flag_value(suppression_flag_value)
  if (is.null(suppression_col)) {
    if (!"suppression_flag" %in% names(data)) return(rep(FALSE, nrow(data)))
    suppression_col <- "suppression_flag"
  }
  flag <- data[[suppression_col]]
  .sm_validate_suppression_flag_col(flag)
  if (!decode) return(rep(FALSE, nrow(data)))
  if (is.logical(flag)) {
    if (!is.null(suppression_flag_value) && !isTRUE(suppression_flag_value)) {
      .sm_abort_argument(
        "For a logical suppression column, `suppression_flag_value` must be NULL or TRUE.",
        class = "sitemix_error_invalid_suppression_col",
        expected = "`suppression_flag_value = NULL` or a single logical TRUE",
        actual = paste0(typeof(suppression_flag_value), " of length ", length(suppression_flag_value)),
        fix = paste0(
          "Recode the column so TRUE means suppressed, then omit `suppression_flag_value`. ",
          "If TRUE means observed, negate the logical column first."
        )
      )
    }
    return(!is.na(flag) & flag)
  }
  if (is.null(suppression_flag_value)) {
    .sm_abort_argument(
      "`suppression_flag_value` is required to interpret a character or factor suppression flag.",
      class = "sitemix_error_invalid_suppression_col",
      expected = "one or more publisher suppression markers",
      actual = "NULL",
      fix = "Set `suppression_flag_value` to the publisher marker. Use an empty string only for a blank marker."
    )
  }
  !is.na(flag) & as.character(flag) %in% as.character(suppression_flag_value)
}

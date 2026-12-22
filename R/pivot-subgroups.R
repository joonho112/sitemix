# Subgroup aggregate pivot helpers -----------------------------------------

#' Arrange published counts for subgroup rates or shares of a site total
#'
#' @encoding UTF-8
#'
#' @description
#' To estimate a rate within each subgroup, give each site-subgroup
#' pair its own \code{site_id}. By default, this function keeps the year
#' and both subgroup counts (Framing X). To keep the original site ID
#' and label each subgroup as an indicator, use
#' [sm_pivot_subgroups_to_indicators()].
#'
#' To estimate each subgroup's share of a common total, choose one of
#' the two composition options below. The function prepares counts for
#' estimation. It does not calculate rates or standard errors.
#'
#' @details
#' \strong{Which denominator?} In the simulated example, S001 reports 8 cases
#' among 12 students in \code{frpm_yes} and 3 among 7 in \code{frpm_no}.
#' With the default \code{partition_target = "none"}, the two rates
#' of interest are 8/12 and 3/7. Use [sm_estimate_from_aggregates()] with
#' \code{family = "binomial"} and \code{framing = "subgroup_as_site"}
#' for these rates (D0).
#'
#' The first group becomes \code{S001_frpm_yes} in 2024. If the publisher
#' marks that row with \code{"*"}, naming the flag column and setting
#' \code{suppression_flag_value = "*"} keeps the row and sets
#' \code{suppression_flag = TRUE}.
#'
#' Suppose the two groups divide the students into mutually exclusive
#' categories and the school also reports an \code{ALL} row with 11 cases
#' among 19 students. The first group's share depends on whom we count.
#' \describe{
#'   \item{\code{"denominator_composition"}}{Of the 19 students, 12 are
#'     in the first group. Use the subgroup denominators as category counts
#'     and check their sum against the \code{ALL} denominator. Suppressed
#'     numerators are allowed. The function checks the type of the flag
#'     column but does not decode the markers for this option.}
#'   \item{\code{"case_composition"}}{Of the 11 cases, 8 are in the first
#'     group. Use the subgroup numerators as category counts and check their
#'     sum against the \code{ALL} numerator. All numerators, including the
#'     total, must be observed and free of suppression flags.}
#' }
#' For either composition, every site-year needs exactly one total row
#' and the same set of at least two categories. Include a row with zero
#' for each empty category. The selected counts must be observed and
#' nonnegative. Their sum and the reported total must both be positive
#' and agree within \code{partition_tolerance}. Check that the groups
#' cover everyone counted exactly once. Agreement of the totals alone
#' cannot rule out overlap.
#'
#' \strong{Site and subgroup labels.} The function treats \code{"ALL"},
#' \code{"ALL STUDENT"}, \code{"ALL STUDENTS"}, \code{"TOTAL"} and
#' \code{"OVERALL"} as \code{"ALL"}. It accepts differences in case,
#' surrounding spaces and punctuation between words, as well as
#' \code{"ALLSTUDENT"}, \code{"ALLSTUDENTS"} and \code{"OVER ALL"}.
#' Two total rows for one site-year give an error.
#'
#' Choose a separator that distinguishes the pairs across all years.
#' For example, site \code{A_B} with subgroup \code{C} and site \code{A}
#' with subgroup \code{B_C} would both yield \code{A_B_C}. The function
#' stops in this case. Try \code{separator = "|"} and supply all years
#' together so that the function can check the combined IDs.
#'
#' @param data A data frame or tibble with one row per site, year and
#'   subgroup. If a file reports schools, districts and states together,
#'   split it by reporting level before calling either subgroup function.
#' @param site_col Name of the character or factor column of site IDs.
#'   The default is \code{"site_id"}. Keep leading zeros in the IDs.
#' @param year_col Name of the column of whole-number years. The
#'   default is \code{"year"}. Each row needs a site ID and a year.
#' @param subgroup_col Name of the required character or factor column
#'   of subgroup labels. Labels cannot be empty or missing.
#' @param numerator_col Name of the required column of case counts.
#'   Use whole numbers or \code{NA} for missing counts.
#' @param denominator_col Name of the required column of subgroup sizes.
#'   Use whole numbers or \code{NA} for missing sizes.
#' @param indicator One nonempty label for the rate in all subgroups.
#'   The default is \code{"subgroup_rate"}.
#' @param separator One nonempty string joining site and subgroup labels
#'   for subgroup rates. The default is \code{"_"}.
#' @param level_override Leave at \code{NULL}. Any other value stops the
#'   call (\code{sitemix_error_invalid_level_override}).
#' @param rtype_col Leave at \code{NULL}. Any other value stops the call
#'   (\code{sitemix_error_invalid_level_override}). Split the file by
#'   reporting level before calling this function.
#' @param partition_target Use \code{"none"} (default) for rates within
#'   groups, \code{"denominator_composition"} for shares of the population
#'   or \code{"case_composition"} for shares of the cases.
#' @param partition_tolerance Largest absolute difference allowed between
#'   the sum of the category counts and the corresponding \code{ALL}
#'   count. Supply one finite, nonnegative number. The default of
#'   \code{0.5} requires equality for whole-number counts.
#' @param suppression_col Name of a logical, character or factor column
#'   marking suppressed counts. With \code{NULL} (default), the function
#'   uses \code{suppression_flag} if present. If the column is absent or
#'   the flag is missing, the row has no suppression flag.
#' @param suppression_flag_value The value or values that mark suppression.
#'   For a logical flag, leave this at \code{NULL} (default) or supply a
#'   single logical \code{TRUE}. If \code{TRUE} means observed, reverse
#'   the flag first. To read character or factor flags, supply one or more
#'   exact markers without missing values, for example \code{"*"} or
#'   \code{c("*", "")} if a blank also means suppressed.
#'
#' @return For subgroup rates, a tibble with one row per site, year and
#'   subgroup. It retains rows with missing counts or suppression flags.
#'   \describe{
#'     \item{\code{site_id}, \code{year}}{The combined ID and integer year.
#'       A recognized total uses \code{"ALL"} in the ID.}
#'     \item{\code{source_site_id}, \code{source_subgroup}}{The original
#'       site ID and the publisher's spelling of the subgroup label.}
#'     \item{\code{indicator}, \code{framing}}{The supplied rate label
#'       and \code{"subgroup_as_site"}.}
#'     \item{\code{c_jt}, \code{n_jt}}{The subgroup's case count and
#'       denominator.}
#'     \item{\code{suppression_flag}}{Logical. Only a publisher flag
#'       sets this to \code{TRUE}. A missing count alone leaves it
#'       \code{FALSE}.}
#'   }
#'
#'   For a composition, a tibble with one row per original \code{site_id}
#'   and \code{year}. Each \verb{c_jt_<category>} column holds a category
#'   count. Their sum gives the common denominator \code{n_jt}. The
#'   \code{ALL} row serves only to check the sum. The attributes
#'   \code{partition_categories} and \code{indicator_order} give the
#'   category order. Pass this order as \code{indicators} to
#'   [sm_estimate_from_counts()] with \code{family = "multinomial"}
#'   (Scenario C).
#'
#' @seealso
#' \itemize{
#'   \item [sm_pivot_subgroups_to_indicators()] for subgroup rates within
#'     the original site (Framing Y).
#'   \item [sm_estimate_from_aggregates()] for rates within groups and
#'     [sm_estimate_from_counts()] for shares of a common total.
#'   \item [sm_suppression_report()] to check flags in the source file.
#'   \item \code{vignette("a5-published-aggregates", package = "sitemix")}
#'     for an example with published counts.
#' }
#'
#' @examples
#' library(sitemix)
#'
#' # How many students in each of two groups took up a benefit?
#' subgroups <- data.frame(
#'   site_id = c("S001", "S001", "S002", "S002"),
#'   year = 2024L,
#'   subgroup = c("ell", "non_ell", "ell", "non_ell"),
#'   c_jt = c(8, 3, 4, 10),
#'   n_jt = c(12, 7, 6, 15)
#' )
#'
#' # Each school and group becomes a site of its own.
#' as_sites <- sm_pivot_subgroups_to_sites(
#'   subgroups,
#'   subgroup_col = "subgroup",
#'   numerator_col = "c_jt",
#'   denominator_col = "n_jt",
#'   indicator = "take_up"
#' )
#' as_sites
#'
#' est <- sm_estimate_from_aggregates(
#'   as_sites,
#'   family = "binomial",
#'   framing = "subgroup_as_site"
#' )
#' est[c("site_id", "n", "theta_raw", "se_raw")]
#' @family reshape
#' @export
sm_pivot_subgroups_to_sites <- function(
  data,
  site_col = "site_id",
  year_col = "year",
  subgroup_col,
  numerator_col,
  denominator_col,
  indicator = "subgroup_rate",
  separator = "_",
  level_override = NULL,
  rtype_col = NULL,
  partition_target = c("none", "denominator_composition", "case_composition"),
  partition_tolerance = 0.5,
  suppression_col = NULL,
  suppression_flag_value = NULL
) {
  .sm_validate_data_frame(data)
  .sm_validate_pivot_column_arg(site_col, "site_col")
  .sm_validate_pivot_column_arg(year_col, "year_col")
  .sm_validate_pivot_column_arg(subgroup_col, "subgroup_col")
  .sm_validate_pivot_column_arg(numerator_col, "numerator_col")
  .sm_validate_pivot_column_arg(denominator_col, "denominator_col")
  .sm_validate_pivot_indicator_label(indicator)
  .sm_validate_pivot_separator(separator)
  .sm_validate_partition_tolerance(partition_tolerance)
  partition_target <- .sm_public_choice(
    partition_target,
    c("none", "denominator_composition", "case_composition"),
    "partition_target",
    "sitemix_error_invalid_partition_target"
  )
  if (!is.null(level_override) || !is.null(rtype_col)) {
    supplied <- c(
      if (!is.null(level_override)) "level_override" else character(),
      if (!is.null(rtype_col)) "rtype_col" else character()
    )
    .sm_abort_argument(
      "Mixed-level pivot routing is not supported.",
      class = "sitemix_error_invalid_level_override",
      call = NULL,
      expected = "`level_override = NULL` and `rtype_col = NULL`",
      actual = paste0("supplied: ", paste(supplied, collapse = ", ")),
      fix = "Split publisher rows into one homogeneous reporting level, then call the pivot helper separately."
    )
  }
  if (!is.null(suppression_col)) {
    .sm_validate_pivot_column_arg(suppression_col, "suppression_col")
  }

  required <- c(site_col, year_col, subgroup_col, numerator_col, denominator_col)
  if (!is.null(suppression_col)) {
    required <- c(required, suppression_col)
  }
  .sm_require_columns(data, required)
  .sm_validate_suppression_flag_value(suppression_flag_value)
  .sm_require_input_rows(data)

  source_site_id <- .sm_aggregate_site_id(data[[site_col]])
  year <- .sm_aggregate_year(data[[year_col]])
  source_subgroup <- .sm_aggregate_chr(data[[subgroup_col]], subgroup_col)
  canonical_subgroup <- .sm_normalize_pivot_subgroup_aliases(source_subgroup)
  c_jt <- .sm_aggregate_integerish(data[[numerator_col]], numerator_col, allow_na = TRUE)
  n_jt <- .sm_aggregate_integerish(data[[denominator_col]], denominator_col, allow_na = TRUE)
  suppression_flag <- .sm_publisher_flag(
    data = data,
    suppression_col = suppression_col,
    suppression_flag_value = suppression_flag_value,
    decode = !identical(partition_target, "denominator_composition")
  )

  source <- tibble::tibble(
    site_id = source_site_id,
    year = year,
    subgroup = canonical_subgroup,
    source_subgroup = source_subgroup,
    c_jt = c_jt,
    n_jt = n_jt,
    suppression_flag = suppression_flag
  )

  if (!identical(partition_target, "none")) {
    return(.sm_pivot_subgroups_to_composition_counts(
      source = source,
      subgroup_order = .sm_pivot_subgroup_order(canonical_subgroup, data[[subgroup_col]]),
      partition_target = partition_target,
      partition_tolerance = partition_tolerance
    ))
  }

  out <- tibble::tibble(
    site_id = paste(source_site_id, canonical_subgroup, sep = separator),
    year = year,
    indicator = indicator,
    c_jt = c_jt,
    n_jt = n_jt,
    suppression_flag = suppression_flag,
    framing = "subgroup_as_site",
    source_site_id = source_site_id,
    source_subgroup = source_subgroup
  )
  .sm_validate_pivot_site_duplicates(out, canonical_subgroup)
  out <- out[.sm_order_group_keys(out[c("site_id", "year", "indicator")]), , drop = FALSE]
  attr(out, "framing") <- "subgroup_as_site"
  attr(out, "partition_target") <- partition_target
  attr(out, "site_id_separator") <- separator
  attr(out, "indicator") <- indicator
  out
}

.sm_pivot_subgroup_order <- function(labels, subgroup) {
  # Keep first appearance for character labels and used levels for factors.
  if (is.factor(subgroup)) {
    labels <- labels[order(as.integer(subgroup))]
  }
  unique(labels)
}

.sm_pivot_all_alias_keys <- c(
  "ALL",
  "ALL_STUDENT",
  "ALL_STUDENTS",
  "ALLSTUDENT",
  "ALLSTUDENTS",
  "TOTAL",
  "OVER_ALL",
  "OVERALL"
)

.sm_pivot_subgroup_alias_key <- function(x) {
  key <- toupper(trimws(x))
  key <- gsub("[^[:alnum:]]+", "_", key)
  gsub("^_+|_+$", "", key)
}

.sm_normalize_pivot_subgroup_aliases <- function(x) {
  key <- .sm_pivot_subgroup_alias_key(x)
  x[key %in% .sm_pivot_all_alias_keys] <- "ALL"
  x
}

.sm_validate_pivot_column_arg <- function(x, arg) {
  if (!is.character(x) || length(x) != 1L || is.na(x) || x == "") {
    .sm_abort_argument(
      paste0("`", arg, "` must be one non-empty column name."),
      class = "sitemix_error_invalid_subgroup_col",
      expected = "one column name",
      actual = as.character(x),
      fix = "Pass the publisher column name as a string."
    )
  }
  invisible(TRUE)
}

.sm_validate_pivot_indicator_label <- function(indicator) {
  if (!is.character(indicator) || length(indicator) != 1L || is.na(indicator) || indicator == "") {
    .sm_abort_argument(
      "`indicator` must be one non-empty output indicator label.",
      class = "sitemix_error_invalid_indicator",
      expected = "one label",
      actual = as.character(indicator),
      fix = "Use a label such as `\"chronic_absence\"`."
    )
  }
  invisible(TRUE)
}

.sm_validate_pivot_separator <- function(separator) {
  if (!is.character(separator) || length(separator) != 1L || is.na(separator) || separator == "") {
    .sm_abort_argument(
      "`separator` must be one non-empty string.",
      class = "sitemix_error_invalid_id_cols",
      expected = "one separator string",
      actual = as.character(separator),
      fix = "Use a stable separator for composite subgroup-as-site IDs."
    )
  }
  invisible(TRUE)
}

.sm_validate_partition_tolerance <- function(partition_tolerance) {
  if (!is.numeric(partition_tolerance) ||
      length(partition_tolerance) != 1L ||
      is.na(partition_tolerance) ||
      !is.finite(partition_tolerance) ||
      partition_tolerance < 0) {
    .sm_abort_argument(
      "`partition_tolerance` must be a non-negative finite scalar.",
      class = "sitemix_error_invalid_partition_target",
      expected = "non-negative finite scalar",
      actual = as.character(partition_tolerance),
      fix = "Use a non-negative tolerance for explicit composition checks."
    )
  }
  invisible(TRUE)
}

.sm_validate_pivot_site_duplicates <- function(x, canonical_subgroup) {
  # A site ID must identify the same source pair across all years. Compare
  # the two fields directly so a delimiter inside either cannot hide a clash.
  first <- match(x$site_id, x$site_id)
  different <- x$source_site_id != x$source_site_id[first] | canonical_subgroup != canonical_subgroup[first]
  i <- match(TRUE, different, nomatch = 0L)
  if (i != 0L) {
    j <- first[[i]]
    .sm_abort_aggregate(
      "Composite `site_id` collision between distinct site and subgroup pairs.",
      class = "sitemix_error_invalid_aggregate_row",
      expected = "one source site and normalized subgroup per composite ID across all years",
      actual = x$site_id[[i]],
      row_identity = list(
        site_id = x$source_site_id[[i]],
        subgroup = x$source_subgroup[[i]],
        year = x$year[[i]],
        row_index = i
      ),
      location = list(
        first_site_id = x$source_site_id[[j]],
        first_subgroup = x$source_subgroup[[j]],
        first_year = x$year[[j]],
        first_row_index = j
      ),
      fix = "Choose a different `separator` and pivot all years together."
    )
  }

  i <- anyDuplicated(x[c("site_id", "year", "indicator")])
  if (i != 0L) {
    .sm_abort_aggregate(
      "Subgroup-as-site pivot output must be unique by `(site_id, year, indicator)`.",
      class = "sitemix_error_invalid_aggregate_row",
      expected = "unique composite site-year rows",
      actual = paste(x$site_id[[i]], x$year[[i]], x$indicator[[i]], sep = " / "),
      row_identity = list(
        site_id = x$source_site_id[[i]],
        year = x$year[[i]],
        indicator = x$source_subgroup[[i]],
        row_index = i
      ),
      fix = "Remove duplicate source `(site, year, subgroup)` rows before pivoting."
    )
  }
  invisible(TRUE)
}

.sm_pivot_subgroups_to_composition_counts <- function(
  source,
  subgroup_order,
  partition_target,
  partition_tolerance
) {
  .sm_validate_pivot_source_duplicates(source)
  value_col <- if (identical(partition_target, "denominator_composition")) "n_jt" else "c_jt"
  total_kind <- if (identical(partition_target, "denominator_composition")) "denominator" else "case"

  categories <- subgroup_order[subgroup_order != "ALL"]
  if (length(categories) < 2L) {
    .sm_abort_argument(
      "Composition partition targets require at least two non-ALL categories.",
      class = "sitemix_error_invalid_partition_target",
      expected = "two or more partition categories",
      actual = categories,
      fix = "Filter to the partition categories before requesting a composition target."
    )
  }

  groups <- unique(source[c("site_id", "year")])
  rows <- vector("list", nrow(groups))
  for (i in seq_len(nrow(groups))) {
    group <- groups[i, , drop = FALSE]
    current <- source[source$site_id == group$site_id[[1]] & source$year == group$year[[1]], , drop = FALSE]
    current_category <- current[toupper(current$subgroup) != "ALL", , drop = FALSE]
    all_row <- current[toupper(current$subgroup) == "ALL", , drop = FALSE]
    .sm_validate_partition_all_row(
      all_row = all_row,
      group = group,
      total_kind = total_kind
    )
    .sm_validate_partition_category_grid(
      current_category = current_category,
      categories = categories,
      group = group
    )

    counts <- rep.int(0L, length(categories))
    names(counts) <- categories
    matched <- match(current_category$subgroup, categories)
    counts[matched] <- current_category[[value_col]]
    .sm_validate_partition_count_vector(
      counts,
      source = current_category,
      value_col = value_col,
      total_kind = total_kind
    )

    reference_total <- all_row[[value_col]][[1]]
    .sm_validate_partition_reference_total(
      reference_total,
      source = all_row,
      value_col = value_col,
      total_kind = total_kind
    )
    total <- sum(as.double(counts))
    residual <- abs(total - reference_total)
    if (residual > partition_tolerance) {
      .sm_abort_argument(
        "Composition counts do not match the `ALL` total within `partition_tolerance`.",
        class = "sitemix_error_invalid_partition_target",
        expected = paste0("absolute residual <= ", partition_tolerance),
        actual = paste0(
          "site_id = ", group$site_id[[1]],
          ", year = ", group$year[[1]],
          ", sum(categories) = ", total,
          ", ALL ", total_kind, " = ", reference_total,
          ", residual = ", residual
        ),
        row_identity = list(site_id = group$site_id[[1]], year = group$year[[1]]),
        fix = "Use `partition_target = \"none\"` for conditional rates, or filter to a complete partition."
      )
    }

    if (total > .Machine$integer.max) {
      .sm_abort_argument(
        "Composition count total exceeds the integer range for `n_jt`.",
        class = "sitemix_error_invalid_partition_target",
        expected = "at most 2147483647",
        actual = total,
        row_identity = list(site_id = group$site_id[[1]], year = group$year[[1]]),
        fix = "Check the category counts and tolerance before constructing a partition."
      )
    }
    n_total <- as.integer(total)
    if (n_total <= 0L) {
      .sm_abort_argument(
        "Composition count totals must be positive.",
        class = "sitemix_error_invalid_partition_target",
        expected = "positive composition total",
        actual = paste0("site_id = ", group$site_id[[1]], ", year = ", group$year[[1]], ", total = ", n_total),
        row_identity = list(site_id = group$site_id[[1]], year = group$year[[1]]),
        fix = "Composition targets are undefined for empty denominator/case partitions."
      )
    }

    row <- data.frame(
      site_id = group$site_id[[1]],
      year = group$year[[1]],
      n_jt = n_total,
      stringsAsFactors = FALSE
    )
    for (category in categories) {
      row[[paste0("c_jt_", category)]] <- as.integer(counts[[category]])
    }
    rows[[i]] <- row
  }

  out <- tibble::as_tibble(do.call(rbind, rows))
  out <- out[.sm_order_group_keys(out[c("site_id", "year")]), , drop = FALSE]
  attr(out, "partition_target") <- partition_target
  attr(out, "partition_tolerance") <- partition_tolerance
  attr(out, "partition_categories") <- categories
  attr(out, "composition_count_source") <- total_kind
  attr(out, "composition_count_column") <- value_col
  attr(out, "indicator_order") <- categories
  attr(out, "partition_reference") <- "ALL"
  attr(out, "framing") <- "subgroup_as_site"
  out
}

.sm_validate_partition_category_grid <- function(
  current_category,
  categories,
  group
) {
  observed <- unique(current_category$subgroup)
  missing <- setdiff(categories, observed)
  extra <- setdiff(observed, categories)
  if (length(missing) > 0L || length(extra) > 0L) {
    actual_parts <- c(
      if (length(missing) > 0L) {
        paste0("missing = ", paste(missing, collapse = ", "))
      } else {
        character()
      },
      if (length(extra) > 0L) {
        paste0("extra = ", paste(extra, collapse = ", "))
      } else {
        character()
      }
    )
    .sm_abort_argument(
      "Composition targets require the same complete category grid in every site-year.",
      class = "sitemix_error_invalid_partition_target",
      expected = paste0("categories = ", paste(categories, collapse = ", ")),
      actual = paste0(
        "site_id = ", group$site_id[[1]],
        ", year = ", group$year[[1]],
        ", ", paste(actual_parts, collapse = "; ")
      ),
      row_identity = list(site_id = group$site_id[[1]], year = group$year[[1]]),
      fix = "Add the missing category rows explicitly; do not encode an absent row as a zero count."
    )
  }
  invisible(TRUE)
}

.sm_validate_pivot_source_duplicates <- function(source) {
  i <- anyDuplicated(source[c("site_id", "year", "subgroup")])
  if (i != 0L) {
    .sm_abort_aggregate(
      "Subgroup pivot input must be unique by `(site_id, year, subgroup)`.",
      class = "sitemix_error_invalid_aggregate_row",
      expected = "unique source subgroup rows",
      actual = paste(source$site_id[[i]], source$year[[i]], source$subgroup[[i]], sep = " / "),
      row_identity = list(
        site_id = source$site_id[[i]],
        year = source$year[[i]],
        indicator = source$subgroup[[i]],
        row_index = i
      ),
      fix = "Remove duplicate source subgroup rows before pivoting."
    )
  }
  invisible(TRUE)
}

.sm_validate_partition_all_row <- function(
  all_row,
  group,
  total_kind
) {
  if (nrow(all_row) != 1L) {
    .sm_abort_argument(
      "Composition partition targets require exactly one `ALL` row per site-year.",
      class = "sitemix_error_invalid_partition_target",
      expected = "one `ALL` row",
      actual = paste0(
        "site_id = ", group$site_id[[1]],
        ", year = ", group$year[[1]],
        ", ALL rows = ", nrow(all_row)
      ),
      row_identity = list(site_id = group$site_id[[1]], year = group$year[[1]]),
      fix = paste0("Provide the `ALL` ", total_kind, " total before requesting a composition target.")
    )
  }
  invisible(TRUE)
}

.sm_validate_partition_count_vector <- function(
  counts,
  source,
  value_col,
  total_kind
) {
  if (identical(value_col, "c_jt") && any(source$suppression_flag)) {
    first <- which(source$suppression_flag)[[1]]
    .sm_abort_argument(
      "Case-composition targets cannot use publisher-suppressed numerators.",
      class = "sitemix_error_invalid_partition_target",
      expected = "unsuppressed category numerators",
      actual = paste(source$site_id[[first]], source$year[[first]], source$subgroup[[first]], sep = " / "),
      row_identity = list(
        site_id = source$site_id[[first]],
        year = source$year[[first]],
        indicator = source$subgroup[[first]]
      ),
      fix = "Use `partition_target = \"none\"`, denominator composition, or a source with unsuppressed case counts."
    )
  }
  bad <- is.na(counts)
  if (any(bad)) {
    first_category <- names(counts)[which(bad)[[1]]]
    .sm_abort_argument(
      "Composition category counts must be observed.",
      class = "sitemix_error_invalid_partition_target",
      expected = "non-missing category counts",
      actual = paste0("missing ", total_kind, " count for `", first_category, "`"),
      fix = paste0(
        "Use `partition_target = \"none\"` or provide observed ",
        total_kind,
        " counts for every category."
      )
    )
  }
  if (any(counts < 0L)) {
    first <- which(counts < 0L)[[1L]]
    .sm_abort_argument(
      paste0("Composition category `", total_kind, "` counts must be non-negative."),
      class = "sitemix_error_invalid_partition_target",
      expected = "non-negative category counts",
      actual = counts[[first]],
      row_identity = list(
        site_id = source$site_id[[1L]], year = source$year[[1L]],
        indicator = names(counts)[[first]]
      ),
      fix = "Check each category count before comparing the sum with the `ALL` total."
    )
  }
  invisible(TRUE)
}

.sm_validate_partition_reference_total <- function(
  reference_total,
  source,
  value_col,
  total_kind
) {
  if (identical(value_col, "c_jt") && isTRUE(source$suppression_flag[[1]])) {
    .sm_abort_argument(
      "Case-composition targets require an unsuppressed `ALL` numerator.",
      class = "sitemix_error_invalid_partition_target",
      expected = "unsuppressed `ALL` case total",
      actual = paste(source$site_id[[1]], source$year[[1]], source$subgroup[[1]], sep = " / "),
      row_identity = list(
        site_id = source$site_id[[1]],
        year = source$year[[1]],
        indicator = source$subgroup[[1]]
      ),
      fix = "Use denominator composition or a source with an observed case total."
    )
  }
  if (is.na(reference_total)) {
    .sm_abort_argument(
      "Composition `ALL` totals must be observed.",
      class = "sitemix_error_invalid_partition_target",
      expected = "non-missing `ALL` total",
      actual = paste0("missing `ALL` ", total_kind, " count"),
      row_identity = list(
        site_id = source$site_id[[1]],
        year = source$year[[1]],
        indicator = source$subgroup[[1]]
      ),
      fix = paste0(
        "Use `partition_target = \"none\"` or provide the `ALL` ",
        total_kind,
        " count."
      )
    )
  }
  if (reference_total <= 0L) {
    .sm_abort_argument(
      "Composition `ALL` totals must be positive.",
      class = "sitemix_error_invalid_partition_target",
      expected = "positive `ALL` total",
      actual = paste0("ALL ", total_kind, " count = ", reference_total),
      row_identity = list(
        site_id = source$site_id[[1]],
        year = source$year[[1]],
        indicator = source$subgroup[[1]]
      ),
      fix = "Composition targets are undefined for empty denominator/case partitions."
    )
  }
  invisible(TRUE)
}

#' Arrange subgroup counts as separate indicators at the same site
#'
#' @encoding UTF-8
#'
#' @description
#' Keep each site's ID and use the subgroup names as indicators
#' (Framing Y). Each indicator keeps its own numerator and denominator.
#' In the simulated example, site S001 has two rows for 2024. The rate
#' for \code{frpm_yes} is based on 8 cases among 12 students and that
#' for \code{frpm_no} on 3 among 7.
#'
#' Use [sm_pivot_subgroups_to_sites()] to give each group its own
#' site ID (Framing X) or to prepare counts for shares of a common total.
#' Both functions reshape counts. Neither estimates rates, standard errors
#' or dependence between groups.
#'
#' @details
#' \strong{Who contributes to each rate?} Two groups of 12 students
#' can have the same denominator even if no student belongs to both.
#' Groups may also overlap. The published counts alone generally cannot
#' tell us how many students belong to both groups.
#'
#' For the table \code{pivoted_y} below, call [sm_estimate_from_aggregates()]
#' with \code{family = "multivariate"} (D1),
#' \code{framing = "subgroup_as_indicator"} and
#' \code{indicators = attr(pivoted_y, "indicator_set")} to keep the
#' subgroup order. Choose \code{sampling_relation} from what the source
#' tells you about the students. Use \code{"same_units"} only if all the
#' rates describe the same observed students, \code{"different_units"}
#' if the sets of students differ and \code{"unknown"} (default) when
#' the source does not say. The pivot makes no such choice.
#'
#' The first D1 fit warns about working independence even if you omit
#' the covariance matrix. With \code{vjt = TRUE}, the zeros off the
#' diagonal express this assumption. See [sm_frechet_envelope()] for
#' conditions on pairwise covariance bounds on the original scale and
#' for projected sensitivity scenarios.
#'
#' \strong{Missing and suppressed counts.} If the publisher withholds the
#' count for one of the two groups at S001, the default drops both rows
#' for that year. Use \code{na_action = "keep_na"} to inspect them.
#' A site-year with none of the selected labels is absent in either case.
#'
#' When estimating from this table, \code{suppression = "drop"} requires
#' observed denominators. Exclude site-years with hidden denominators
#' first. For a sensitivity analysis with a justified denominator bound,
#' use \code{suppression = "upper_bound"},
#' \code{suppression_sensitivity_acknowledge = TRUE},
#' \code{suppressed_n_strategy = "worst_case_bound"} and
#' \code{suppressed_n_bound}. An absent row supplies no such bound.
#' With the denominator hidden, the bound alone gives no numerical
#' variance estimate. When keeping suppressed rows for estimation, leave
#' \code{vjt = FALSE} and \code{fpc = NULL}.
#'
#' @inheritParams sm_pivot_subgroups_to_sites
#' @param indicator_set A character vector of at least two distinct
#'   subgroup labels in the desired order. Each must occur in the data.
#'   The default, \code{NULL}, selects all observed labels in order of
#'   first appearance for characters or in order of used factor levels.
#'   The total labels listed in [sm_pivot_subgroups_to_sites()] become
#'   \code{"ALL"} before checking for duplicate rows or labels. Two
#'   labels that then coincide cannot be separate indicators.
#' @param na_action With \code{"drop_row"} (default), remove the whole
#'   site-year if any selected group is absent, has a missing count
#'   (numerator or denominator) or carries a suppression flag.
#'   With \code{"keep_na"}, keep these site-years and add a row for
#'   each absent group.
#'
#' @return A tibble with one row per selected subgroup in each retained
#'   site-year, ordered by site, year and \code{indicator_set}. Every
#'   site-year has the same indicators. The function stops if no site-years
#'   remain or if there are fewer than two indicators.
#'   \describe{
#'     \item{\code{site_id}, \code{year}}{The original site ID and the
#'       integer year.}
#'     \item{\code{indicator}, \code{source_subgroup}}{The subgroup label
#'       used for estimation and the publisher's original spelling.}
#'     \item{\code{c_jt}, \code{n_jt}}{Case count and denominator for
#'       this subgroup at this site in this year.}
#'     \item{\code{suppression_flag}}{Logical. On a source row this records
#'       the publisher's flag. An inserted row has \code{TRUE}, with
#'       \code{NA} for both counts and \code{NA_character_} for
#'       \code{source_subgroup}.}
#'     \item{\code{framing}}{The label \code{"subgroup_as_indicator"}.}
#'   }
#'
#'   The \code{indicator_set} attribute gives the selected subgroup order.
#'   The \code{framing} and \code{na_action} attributes record the choices
#'   used to prepare the table for \code{aggregate_case = "D1"}.
#'
#' @seealso
#' \itemize{
#'   \item [sm_pivot_subgroups_to_sites()] for separate site IDs or
#'     shares of a common total.
#'   \item [sm_estimate_from_aggregates()] for subgroup rates and
#'     [sm_frechet_envelope()] for sensitivity to dependence.
#'   \item [sm_suppression_report()] to check flags in the source file.
#'   \item \code{vignette("a5-published-aggregates", package = "sitemix")}
#'     for an example with published counts.
#' }
#'
#' @examples
#' library(sitemix)
#'
#' # How many students in each of two groups took up a benefit?
#' subgroups <- data.frame(
#'   site_id = c("S001", "S001", "S002", "S002"),
#'   year = 2024L,
#'   subgroup = c("ell", "non_ell", "ell", "non_ell"),
#'   c_jt = c(8, 3, 4, 10),
#'   n_jt = c(12, 7, 6, 15)
#' )
#'
#' # The schools stay as they are and each group becomes an indicator.
#' sm_pivot_subgroups_to_indicators(
#'   subgroups,
#'   subgroup_col = "subgroup",
#'   numerator_col = "c_jt",
#'   denominator_col = "n_jt"
#' )
#' @family reshape
#' @export
sm_pivot_subgroups_to_indicators <- function(
  data,
  site_col = "site_id",
  year_col = "year",
  subgroup_col,
  numerator_col,
  denominator_col,
  indicator_set = NULL,
  na_action = c("drop_row", "keep_na"),
  suppression_col = NULL,
  suppression_flag_value = NULL
) {
  .sm_validate_data_frame(data)
  .sm_validate_pivot_column_arg(site_col, "site_col")
  .sm_validate_pivot_column_arg(year_col, "year_col")
  .sm_validate_pivot_column_arg(subgroup_col, "subgroup_col")
  .sm_validate_pivot_column_arg(numerator_col, "numerator_col")
  .sm_validate_pivot_column_arg(denominator_col, "denominator_col")
  if (!is.null(suppression_col)) {
    .sm_validate_pivot_column_arg(suppression_col, "suppression_col")
  }
  na_action <- .sm_public_choice(
    na_action,
    c("drop_row", "keep_na"),
    "na_action",
    "sitemix_error_invalid_na_action"
  )

  required <- c(site_col, year_col, subgroup_col, numerator_col, denominator_col)
  if (!is.null(suppression_col)) {
    required <- c(required, suppression_col)
  }
  .sm_require_columns(data, required)
  .sm_validate_suppression_flag_value(suppression_flag_value)
  .sm_require_input_rows(data)

  source_subgroup <- .sm_aggregate_chr(data[[subgroup_col]], subgroup_col)
  source <- tibble::tibble(
    site_id = .sm_aggregate_site_id(data[[site_col]]),
    year = .sm_aggregate_year(data[[year_col]]),
    indicator = .sm_normalize_pivot_subgroup_aliases(source_subgroup),
    source_subgroup = source_subgroup,
    c_jt = .sm_aggregate_integerish(data[[numerator_col]], numerator_col, allow_na = TRUE),
    n_jt = .sm_aggregate_integerish(data[[denominator_col]], denominator_col, allow_na = TRUE),
    suppression_flag = .sm_publisher_flag(
      data = data,
      suppression_col = suppression_col,
      suppression_flag_value = suppression_flag_value
    )
  )
  .sm_validate_pivot_indicator_duplicates(source)
  observed <- .sm_pivot_subgroup_order(source$indicator, data[[subgroup_col]])
  indicator_set <- .sm_resolve_pivot_indicator_set(observed, indicator_set)

  source <- source[source$indicator %in% indicator_set, , drop = FALSE]
  source <- .sm_pivot_complete_indicator_grid(source, indicator_set = indicator_set)
  if (identical(na_action, "drop_row")) {
    source <- .sm_pivot_drop_incomplete_d1_groups(source)
  }
  .sm_validate_pivot_d1_groups(source)

  source$indicator <- factor(source$indicator, levels = indicator_set)
  source <- source[.sm_order_group_keys(source[c("site_id", "year", "indicator")]), , drop = FALSE]
  source$indicator <- as.character(source$indicator)

  out <- tibble::as_tibble(source)
  out$framing <- "subgroup_as_indicator"
  attr(out, "framing") <- "subgroup_as_indicator"
  attr(out, "indicator_set") <- indicator_set
  attr(out, "na_action") <- na_action
  out
}

.sm_validate_pivot_indicator_duplicates <- function(x) {
  i <- anyDuplicated(x[c("site_id", "year", "indicator")])
  if (i != 0L) {
    .sm_abort_aggregate(
      "Subgroup-as-indicator pivot input must be unique by `(site_id, year, subgroup)`.",
      class = "sitemix_error_invalid_aggregate_row",
      expected = "unique source subgroup rows",
      actual = paste(x$site_id[[i]], x$year[[i]], x$indicator[[i]], sep = " / "),
      row_identity = list(
        site_id = x$site_id[[i]],
        year = x$year[[i]],
        indicator = x$indicator[[i]],
        row_index = i
      ),
      fix = "Remove duplicate source subgroup rows before pivoting."
    )
  }
  invisible(TRUE)
}

.sm_resolve_pivot_indicator_set <- function(observed, indicator_set) {
  if (is.null(indicator_set)) {
    return(observed)
  }
  if (!is.character(indicator_set) ||
      length(indicator_set) < 2L ||
      anyNA(indicator_set) ||
      any(indicator_set == "")) {
    .sm_abort_argument(
      "`indicator_set` must be NULL or at least two distinct subgroup labels.",
      class = "sitemix_error_invalid_indicators",
      expected = "NULL or two or more distinct labels",
      actual = as.character(indicator_set),
      fix = "Pass subgroup labels in the intended D1 coordinate order."
    )
  }
  publisher_indicator_set <- indicator_set
  indicator_set <- .sm_normalize_pivot_subgroup_aliases(indicator_set)
  if (anyDuplicated(indicator_set)) {
    .sm_abort_argument(
      "`indicator_set` contains labels that collapse to one canonical subgroup.",
      class = "sitemix_error_invalid_indicators",
      expected = "distinct labels after total-alias normalization",
      actual = publisher_indicator_set,
      fix = "Keep one total label; recognized publisher total aliases all normalize to `ALL`."
    )
  }
  missing <- setdiff(indicator_set, observed)
  if (length(missing) > 0L) {
    .sm_abort_argument(
      "`indicator_set` contains subgroup labels not present in `data`.",
      class = "sitemix_error_invalid_indicators",
      expected = observed,
      actual = indicator_set,
      fix = paste0("Missing: ", .sm_cli_collapse(missing, quote = TRUE), ".")
    )
  }
  indicator_set
}

.sm_pivot_complete_indicator_grid <- function(source, indicator_set) {
  groups <- unique(source[c("site_id", "year")])
  rows <- vector("list", nrow(groups))
  for (i in seq_len(nrow(groups))) {
    group <- groups[i, , drop = FALSE]
    current <- source[source$site_id == group$site_id[[1]] & source$year == group$year[[1]], , drop = FALSE]
    current$indicator <- factor(current$indicator, levels = indicator_set)
    current <- current[order(current$indicator), , drop = FALSE]
    missing <- setdiff(indicator_set, as.character(current$indicator))
    if (length(missing) > 0L) {
      fill <- tibble::tibble(
        site_id = rep(group$site_id[[1]], length(missing)),
        year = rep(group$year[[1]], length(missing)),
        indicator = missing,
        source_subgroup = rep(NA_character_, length(missing)),
        c_jt = rep(NA_integer_, length(missing)),
        n_jt = rep(NA_integer_, length(missing)),
        suppression_flag = rep(TRUE, length(missing))
      )
      current$indicator <- as.character(current$indicator)
      current <- vctrs::vec_rbind(current, fill)
    } else {
      current$indicator <- as.character(current$indicator)
    }
    rows[[i]] <- current
  }
  vctrs::vec_rbind(!!!rows)
}

.sm_pivot_drop_incomplete_d1_groups <- function(source) {
  key <- vctrs::vec_group_id(source[c("site_id", "year")])
  incomplete <- source$suppression_flag | is.na(source$c_jt) | is.na(source$n_jt)
  drop_keys <- unique(key[incomplete])
  if (length(drop_keys) == 0L) {
    return(source)
  }
  source[!key %in% drop_keys, , drop = FALSE]
}

.sm_validate_pivot_d1_groups <- function(x) {
  if (nrow(x) == 0L) {
    .sm_abort_aggregate(
      "Subgroup-as-indicator pivot produced no retained rows.",
      class = "sitemix_error_ambiguous_dispatch",
      expected = "two or more subgroup indicators per site-year",
      actual = "zero rows",
      fix = "Check subgroup coverage and suppression. Use `na_action = \"keep_na\"` for inspection before estimation."
    )
  }
  groups <- .sm_site_year_groups(x)
  group_k <- vapply(groups, function(idx) length(unique(x$indicator[idx])), integer(1))
  if (any(group_k < 2L)) {
    first_group <- which(group_k < 2L)[[1]]
    first_row <- groups[[first_group]][[1]]
    .sm_abort_aggregate(
      "Subgroup-as-indicator pivot requires at least two retained indicators in every site-year group.",
      class = "sitemix_error_ambiguous_dispatch",
      expected = "K >= 2 after pivot filtering",
      actual = paste0("K = ", group_k[[first_group]]),
      row_identity = list(
        site_id = x$site_id[[first_row]],
        year = x$year[[first_row]],
        indicator = x$indicator[[first_row]],
        row_index = first_row
      ),
      fix = "Use Framing X for single retained subgroup groups, or keep additional subgroups."
    )
  }
  invisible(TRUE)
}

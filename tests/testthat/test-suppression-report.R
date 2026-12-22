suppression_report_rows <- function() {
  data.frame(
    site_id = c("S1", "S2", "S3", "S4"),
    year = c(2025L, 2025L, 2025L, 2025L),
    subgroup = c("ALL", "ALL", "ALL", "ALL"),
    c_jt = c(NA_integer_, 4L, 20L, 8L),
    n_jt = c(8L, 20L, 40L, 25L),
    stringsAsFactors = FALSE
  )
}

test_that("sm_suppression_report is exported with the report signature", {
  expect_true("sm_suppression_report" %in% getNamespaceExports("sitemix"))
  expect_equal(
    names(formals(sitemix::sm_suppression_report)),
    c(
      "x", "by", "id_cols", "numerator_col", "denominator_col",
      "indicator_col", "subgroup_col", "suppression_col",
      "suppression_flag_value", "suppression_when", "min_n",
      "accountability_n"
    )
  )
})

test_that("sm_suppression_report counts the three denominator tiers", {
  report <- sitemix::sm_suppression_report(
    suppression_report_rows(),
    by = c("subgroup", "year"),
    indicator_col = NULL
  )

  expect_s3_class(report, "sitemix_suppression_report")
  expect_equal(nrow(report), 1L)
  expect_equal(report$n_rows, 4L)
  expect_equal(report$n_tier1, 1L)
  expect_equal(report$n_tier2, 2L)
  expect_equal(report$n_tier3, 1L)
  expect_equal(report$pct_suppressed, 0.25)
  expect_equal(report$pct_below_accountability, 0.75)
  expect_equal(report$median_n_suppressed, 8)
  expect_true(report$denominator_observed_on_suppressed)
  expect_equal(report$recommended_action, "drop_or_acknowledge_variance_sensitivity")
  expect_equal(attr(report, "suppression_detection_path"), "structural")
})

test_that("sm_suppression_report supports publisher flags and structural fallback", {
  x <- data.frame(
    site_id = c("S1", "S2", "S3"),
    year = c(2025L, 2025L, 2025L),
    indicator = c("absent", "absent", "absent"),
    c_jt = c(2L, NA_integer_, 12L),
    n_jt = c(50L, 8L, 80L),
    sup = c("Y", "", ""),
    stringsAsFactors = FALSE
  )

  report <- sitemix::sm_suppression_report(
    x,
    by = "indicator",
    suppression_col = "sup",
    suppression_flag_value = "Y"
  )

  expect_equal(report$n_tier1, 2L)
  expect_equal(report$n_tier3, 1L)
  expect_equal(report$suppression_sources, "publisher_flag,structural_na")
  expect_equal(attr(report, "suppression_detection_path"), "publisher_flag")
})

test_that("sm_suppression_report audits hidden denominators without estimation errors", {
  hidden <- data.frame(
    site_id = c("S1", "S2"),
    year = c(2025L, 2025L),
    indicator = c("absent", "absent"),
    c_jt = c(NA_integer_, 12L),
    n_jt = c(NA_integer_, 80L),
    suppressed = c(TRUE, FALSE),
    stringsAsFactors = FALSE
  )

  report <- sitemix::sm_suppression_report(
    hidden,
    by = NULL,
    suppression_col = "suppressed"
  )

  expect_equal(report$n_tier1, 1L)
  expect_equal(report$n_suppressed_hidden_denominator, 1L)
  expect_false(report$denominator_observed_on_suppressed)
  expect_equal(report$recommended_action, "drop_or_acknowledge_unquantified_sensitivity")
})

test_that("sm_suppression_report works after subgroup-as-site pivoting", {
  x <- data.frame(
    cds = c("S1", "S1", "S2"),
    year = c(2025L, 2025L, 2025L),
    studentgroup = c("ALL", "FOS", "ALL"),
    currnumer = c(10L, NA_integer_, 12L),
    currdenom = c(100L, 8L, 80L),
    small_cell = c("", "Y", ""),
    stringsAsFactors = FALSE
  )
  pivoted <- sitemix::sm_pivot_subgroups_to_sites(
    x,
    site_col = "cds",
    year_col = "year",
    subgroup_col = "studentgroup",
    numerator_col = "currnumer",
    denominator_col = "currdenom",
    indicator = "chronic_absence",
    suppression_col = "small_cell",
    suppression_flag_value = "Y"
  )

  report <- sitemix::sm_suppression_report(
    pivoted,
    by = "source_subgroup",
    suppression_flag_value = TRUE
  )

  expect_equal(report$n_tier1[report$source_subgroup == "FOS"], 1L)
  expect_equal(report$n_tier3[report$source_subgroup == "ALL"], 2L)
  expect_true(report$denominator_observed_on_suppressed[report$source_subgroup == "FOS"])
})

test_that("sm_suppression_report distinguishes indicator pivot keep_na and drop_row", {
  x <- data.frame(
    cds = c("S1", "S1", "S1", "S2", "S2", "S2"),
    year = rep(2025L, 6L),
    studentgroup = c("ALL", "EL", "FOS", "ALL", "EL", "FOS"),
    currnumer = c(10L, 4L, 2L, 12L, 5L, NA_integer_),
    currdenom = c(100L, 40L, 20L, 80L, 30L, 8L),
    small_cell = c("", "", "", "", "", "Y"),
    stringsAsFactors = FALSE
  )
  kept <- sitemix::sm_pivot_subgroups_to_indicators(
    x,
    site_col = "cds",
    year_col = "year",
    subgroup_col = "studentgroup",
    numerator_col = "currnumer",
    denominator_col = "currdenom",
    indicator_set = c("ALL", "EL", "FOS"),
    na_action = "keep_na",
    suppression_col = "small_cell",
    suppression_flag_value = "Y"
  )
  dropped <- sitemix::sm_pivot_subgroups_to_indicators(
    x,
    site_col = "cds",
    year_col = "year",
    subgroup_col = "studentgroup",
    numerator_col = "currnumer",
    denominator_col = "currdenom",
    indicator_set = c("ALL", "EL", "FOS"),
    na_action = "drop_row",
    suppression_col = "small_cell",
    suppression_flag_value = "Y"
  )

  kept_report <- sitemix::sm_suppression_report(kept, by = "indicator", suppression_flag_value = TRUE)
  dropped_report <- sitemix::sm_suppression_report(dropped, by = "indicator", suppression_flag_value = TRUE)

  expect_equal(kept_report$n_tier1[kept_report$indicator == "FOS"], 1L)
  expect_equal(sum(kept_report$n_rows), 6L)
  expect_equal(sum(dropped_report$n_rows), 3L)
  expect_equal(sum(dropped_report$n_tier1), 0L)
})

test_that("missing report keys are distinct from a literal missing-value label", {
  x <- suppression_report_rows()
  x$code <- c(NA_character_, "<NA>", "<NA>", NA_character_)
  x$c_jt[4L] <- NA_integer_
  for (key in list(x$code, factor(x$code, levels = c("unused", "<NA>")))) {
    x$code <- key
    report <- sm_suppression_report(x, by = "code")
    expect_identical(report$code, key[c(2L, 1L)])
    expect_identical(is.na(report$code), c(FALSE, TRUE))
    expect_identical(report$n_rows, c(2L, 2L))
    expect_identical(report$n_tier1, c(0L, 2L))
    expect_identical(report$n_tier2, c(1L, 0L))
    expect_identical(report$n_tier3, c(1L, 0L))
    expect_equal(report$pct_suppressed, c(0, 1))
  }
})

test_that("canonical report columns retain missing subgroups and declared levels", {
  x <- suppression_report_rows()
  x$subgroup <- c(NA_character_, "<NA>", "<NA>", NA_character_)
  wide <- transform(x, c_jt_x = c_jt, c_jt = NULL)
  for (input in list(x, wide)) {
    out <- sm_suppression_report(input)
    expect_identical(out$subgroup, c("<NA>", NA_character_))
    expect_identical(out$n_rows, c(2L, 2L))
    expect_identical(out$n_tier1, c(0L, 1L))
  }

  # The literal "<NA>", an NA level and a missing factor code are three keys.
  key <- factor(x$subgroup, levels = c("<NA>", NA_character_, "unused"), exclude = NULL)
  is.na(key)[4L] <- TRUE
  for (column in c("subgroup", "code")) {
    wide[[column]] <- key
    out <- sm_suppression_report(wide, by = column)
    expect_identical(out[[column]], key[c(2L, 1L, 4L)])
    expect_identical(out$n_rows, c(2L, 1L, 1L))
    expect_identical(out$n_tier1, c(0L, 1L, 0L))
  }

  x$subgroup <- ordered(c("a", "b", "b", "a"), levels = c("b", "unused", "a"))
  x$indicator <- factor(c("c", "c", "d", "d"), levels = c("d", "c"))
  out <- sm_suppression_report(x, by = c("subgroup", "indicator"))
  idx <- c(3L, 2L, 4L, 1L)
  expect_identical(out$subgroup, x$subgroup[idx])
  expect_identical(out$indicator, x$indicator[idx])
  expect_identical(out$n_tier1, c(0L, 0L, 0L, 1L))
})

test_that("multi-column keys cannot collide with separators or argument names", {
  x <- suppression_report_rows()
  x$method <- c("A\rB", "A", "A", "A\rB")
  x$na.last <- c("C", "B\rC", "B\rC", "C")
  for (input in list(x, x[4:1, ])) {
    out <- sm_suppression_report(input, by = c("method", "na.last"))
    expect_identical(out$method, c("A", "A\rB"))
    expect_identical(out$na.last, c("B\rC", "C"))
    expect_identical(out$n_rows, c(2L, 2L))
    expect_equal(out$pct_suppressed, c(0, 0.5))
  }
})

test_that("report keys retain numeric precision and use typed ordering", {
  x <- suppression_report_rows()
  high <- 1 + .Machine$double.eps
  x$score <- c(10, high, 1, 2)
  x$region <- c(10L, NA_integer_, 2L, 2L)
  out <- sm_suppression_report(x, by = "score")
  expect_identical(out$score, c(1, high, 2, 10))
  expect_identical(out$n_rows, rep(1L, 4L))
  expect_identical(out$n_tier1, c(0L, 0L, 0L, 1L))
  out <- sm_suppression_report(x, by = "region")
  expect_identical(out$region, c(2L, 10L, NA_integer_))
  expect_identical(out$n_rows, c(2L, 1L, 1L))
})

test_that("report label ordering uses UTF-8 bytes or explicit factor levels", {
  x <- suppression_report_rows()
  labels <- c("\uac00", "\u00e4", "Z", "a")
  x$code <- labels
  out <- sm_suppression_report(x, by = "code")
  expect_identical(enc2utf8(out$code), labels[c(3L, 4L, 2L, 1L)])
  x$code <- ordered(labels, levels = labels[c(4L, 2L, 1L, 3L)])
  out <- sm_suppression_report(x, by = "code")
  expect_identical(out$code, x$code[c(4L, 2L, 1L, 3L)])
})

test_that("only predicates accepting flags require a publisher marker", {
  d <- data.frame(
    site_id = c("A", "B", "C"), year = 2024L, indicator = "x",
    c_jt = 1:3, n_jt = 10L, suppression_flag = factor(c("", NA, "*"))
  )
  paths <- list(
    function(...) sm_estimate(d, "binomial", from_aggregates = TRUE, ...)$flag_suppressed,
    function(...) sm_estimate_from_aggregates(d, "binomial", ...)$flag_suppressed,
    function(...) as.logical(sm_suppression_report(d, by = "site_id", ...)$n_tier1)
  )
  for (run in paths) {
    counts <- function(C, N) C == 1L & N == 10L
    expect_identical(run(suppression_when = counts), c(TRUE, FALSE, FALSE))
    expect_identical(
      run(suppression_when = function(c_jt, n_jt) c_jt == 1L & n_jt == 10L, suppression_flag_value = NULL),
      c(TRUE, FALSE, FALSE)
    )
    predicates <- list(
      function(flag) flag,
      function(suppression_flag) suppression_flag,
      function(...) list(...)$flag
    )
    for (predicate in predicates) {
      expect_error(
        run(suppression_when = predicate),
        class = "sitemix_error_invalid_suppression_col"
      )
      expect_identical(run(suppression_when = predicate, suppression_flag_value = "*"), c(FALSE, FALSE, TRUE))
    }
  }
})

test_that("grouping by the normalized flag survives a count-only predicate", {
  d <- data.frame(
    site_id = c("A", "B", "C"), year = 2024L, indicator = "x",
    c_jt = 1:3, n_jt = 10L, suppression_flag = c("", "", "*")
  )
  report <- function(x, ...) {
    sm_suppression_report(x, by = "suppression_flag", suppression_when = function(C, N) C == 1L, ...)
  }
  expect_error(report(d), class = "sitemix_error_invalid_suppression_col")
  out <- report(d, suppression_flag_value = "*")
  expect_identical(out$suppression_flag, c(FALSE, TRUE))
  expect_identical(out$n_rows, c(2L, 1L))
  expect_identical(out$n_tier1, c(1L, 0L))
  d$suppression_flag <- c(FALSE, FALSE, TRUE)
  expect_identical(report(d), out)
})

test_that("reports retain hidden pairs but reject observed counts with missing denominators", {
  x <- data.frame(
    site_id = "S", year = 2024L, indicator = "x",
    c_jt = NA_integer_, n_jt = NA_integer_, suppression_flag = FALSE
  )
  unflagged <- sm_suppression_report(x)
  expect_identical(unflagged$n_denominator_missing, 1L)
  expect_identical(unflagged$n_tier1, 0L)
  x$suppression_flag <- TRUE
  expect_identical(sm_suppression_report(x)$n_suppressed_hidden_denominator, 1L)
  for (count in c(0L, 5L)) {
    x$c_jt <- count
    wide <- data.frame(site_id = "S", year = 2024L, c_jt_x = count, n_jt_x = NA_integer_)
    for (input in list(x, wide)) {
      err <- tryCatch(sm_suppression_report(input), error = identity)
      expect_s3_class(err, "sitemix_error_invalid_aggregate_row")
      expect_identical(err$row_identity$indicator, "x")
      expect_match(err$actual, "n_jt", fixed = TRUE)
    }
  }
})

test_that("invalid marker syntax takes precedence over empty aggregate input", {
  x <- data.frame(
    site_id = character(), year = integer(), subgroup = character(),
    indicator = character(), c_jt = integer(), n_jt = integer()
  )
  for (fn in list(sm_suppression_report, sm_pivot_subgroups_to_sites, sm_pivot_subgroups_to_indicators)) {
    run <- function(marker) {
      fn(x, subgroup_col = "subgroup", numerator_col = "c_jt", denominator_col = "n_jt",
         suppression_flag_value = marker)
    }
    expect_error(run(NA), class = "sitemix_error_invalid_suppression_col")
    expect_error(run(""), class = "sitemix_error_input_empty")
  }
})

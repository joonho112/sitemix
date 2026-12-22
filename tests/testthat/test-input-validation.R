student_data <- function() {
  data.frame(
    site_id = c("S1", "S1", "S2", "S2"),
    year = c(2024L, 2024L, 2024L, 2024L),
    absent = c(0L, 1L, 1L, 0L),
    snap = c(TRUE, FALSE, TRUE, FALSE),
    frpm = c(1, 1, 0, 0),
    wic = c(0, 1, 1, 0),
    category = c("A", "B", "A", "B")
  )
}

test_that("argument validators accept valid defaults", {
  df <- student_data()
  expect_true(sitemix:::.sm_validate_arguments(df, family = "binomial", indicator = "absent"))
  expect_true(sitemix:::.sm_validate_arguments(df, family = "multivariate", indicators = c("snap", "frpm")))
  expect_true(sitemix:::.sm_validate_arguments(df, family = "multinomial", indicator = "category"))
})

test_that("argument validators raise exact leaf classes", {
  df <- student_data()

  expect_error(sitemix:::.sm_validate_family("D0"), class = "sitemix_error_invalid_family")
  expect_error(sitemix:::.sm_validate_indicator_args(df, "binomial", indicator = NULL), class = "sitemix_error_invalid_indicator")
  expect_error(sitemix:::.sm_validate_indicator_args(df, "multivariate", indicators = "snap"), class = "sitemix_error_invalid_indicators")
  expect_error(sitemix:::.sm_validate_indicator_args(df, "multivariate", indicator = "snap", indicators = c("snap", "frpm")), class = "sitemix_error_invalid_indicator")
  expect_error(sitemix:::.sm_validate_id_cols(df, "site_id"), class = "sitemix_error_invalid_id_cols")
  expect_error(sitemix:::.sm_validate_vst("identity"), class = "sitemix_error_invalid_vst")
  expect_error(sitemix:::.sm_validate_boundary_method("jeffreys"), class = "sitemix_error_invalid_boundary")
  expect_error(sitemix:::.sm_validate_bias_correction("plus_four"), class = "sitemix_error_invalid_bias")
  expect_error(sitemix:::.sm_validate_vjt(c(TRUE, FALSE)), class = "sitemix_error_invalid_vjt")
  expect_error(sitemix:::.sm_validate_min_n(0), class = "sitemix_error_invalid_min_n")
  expect_true(sitemix:::.sm_validate_fpc_arg(c(100, 200)))
  expect_error(sitemix:::.sm_validate_fpc_arg(c(100, 200.5)), class = "sitemix_error_invalid_fpc")
  expect_error(sitemix:::.sm_validate_anscombe_arg(TRUE, "logit"), class = "sitemix_error_anscombe_requires_arcsine")
  expect_error(sitemix:::.sm_validate_from_counts_arg(NA), class = "sitemix_error_invalid_from_counts")
  expect_error(sitemix:::.sm_validate_na_action("omit"), class = "sitemix_error_invalid_na_action")
  expect_error(sitemix:::.sm_validate_description(c("a", "b")), class = "sitemix_error_invalid_description")
})

test_that("id column validation does not require student_id", {
  df <- student_data()[c("site_id", "year", "absent")]
  expect_true(sitemix:::.sm_validate_id_cols(df, c("site_id", "year")))

  missing_site <- df
  missing_site$site_id <- NULL
  expect_error(sitemix:::.sm_validate_id_cols(missing_site, c("site_id", "year")), class = "sitemix_error_input_columns")

  bad_site <- df
  bad_site$site_id <- c(1L, 1L, 2L, 2L)
  expect_error(sitemix:::.sm_validate_id_cols(bad_site, c("site_id", "year")), class = "sitemix_error_input_type")

  for (label in list("", factor(""), factor(NA_character_, exclude = NULL))) {
    bad_site$site_id <- rep(label, nrow(df))
    expect_error(sm_estimate(bad_site, "binomial", "absent"), class = "sitemix_error_input_type")
    bad_counts <- data.frame(site_id = label, year = 2024L, n_jt = 10L, c_jt_a = 1L)
    expect_error(
      sm_estimate_from_counts(bad_counts, "binomial", "a"), class = "sitemix_error_input_type"
    )
  }

  numeric_year <- df
  numeric_year$year <- c(2024, 2024, 2024, 2024)
  expect_true(sitemix:::.sm_validate_id_cols(numeric_year, c("site_id", "year")))

  fractional_year <- df
  fractional_year$year <- c(2024.5, 2024, 2024, 2024)
  expect_error(sitemix:::.sm_validate_id_cols(fractional_year, c("site_id", "year")), class = "sitemix_error_input_type")
})

test_that("binary indicator validation accepts logical and numeric 0/1 only", {
  df <- student_data()
  expect_equal(sitemix:::.sm_validate_binary_column(df, "absent"), rep(TRUE, 4))
  expect_equal(sitemix:::.sm_validate_binary_column(df, "snap"), rep(TRUE, 4))

  bad <- df
  bad$absent[[1]] <- 2L
  expect_error(sitemix:::.sm_validate_binary_column(bad, "absent"), class = "sitemix_error_input_type")

  factor_bad <- df
  factor_bad$absent <- factor(factor_bad$absent)
  expect_error(sitemix:::.sm_validate_binary_column(factor_bad, "absent"), class = "sitemix_error_input_type")
})

test_that("NA policy errors or warns with classed conditions", {
  df <- student_data()
  df$absent[[1]] <- NA_integer_

  expect_error(
    sitemix:::.sm_validate_binary_column(df, "absent", na_action = "error"),
    class = "sitemix_error_input_missing"
  )
  expect_warning(
    mask <- sitemix:::.sm_validate_binary_column(df, "absent", na_action = "drop_rows"),
    class = "sitemix_warning_dropped_rows"
  )
  expect_equal(mask, c(FALSE, TRUE, TRUE, TRUE))
})

test_that("multivariate binary validator is listwise across indicators", {
  df <- student_data()
  df$snap[[1]] <- NA

  expect_warning(
    mask <- sitemix:::.sm_validate_binary_indicators(df, c("snap", "frpm"), na_action = "drop_rows"),
    class = "sitemix_warning_dropped_rows"
  )
  expect_equal(mask, c(FALSE, TRUE, TRUE, TRUE))

  bad <- student_data()
  bad$frpm[[2]] <- 2
  expect_error(
    sitemix:::.sm_validate_binary_indicators(bad, c("snap", "frpm"), na_action = "drop_rows"),
    class = "sitemix_error_input_type"
  )
})

test_that("multinomial validator accepts character/factor with K >= 2", {
  df <- student_data()
  expect_equal(sitemix:::.sm_validate_multinomial_column(df, "category"), rep(TRUE, 4))

  blank <- c("a", "b", "", "a")
  for (labels in list(blank, factor(blank))) {
    bad <- transform(df, category = labels)
    expect_error(sm_estimate(bad, "multinomial", "category"), class = "sitemix_error_input_type")
  }
  missing <- transform(df, category = factor(c("a", "b", NA, "a"), exclude = NULL))
  expect_error(
    sm_estimate(missing, "multinomial", "category", na_action = "error"),
    class = "sitemix_error_input_missing"
  )
  kept <- expect_warning(
    sm_estimate(missing, "multinomial", "category"), class = "sitemix_warning_dropped_rows"
  )
  expect_true(all(!is.na(kept$indicator)))

  one_level <- df
  one_level$category <- "A"
  expect_error(
    sitemix:::.sm_validate_multinomial_column(one_level, "category"),
    class = "sitemix_error_input_indicator_count"
  )

  numeric_bad <- df
  numeric_bad$category <- c(1L, 2L, 1L, 2L)
  expect_error(
    sitemix:::.sm_validate_multinomial_column(numeric_bad, "category"),
    class = "sitemix_error_input_type"
  )
})

test_that("from_counts binomial validates count columns and invariants", {
  counts <- data.frame(site_id = "S1", year = 2024L, n_jt = 10L, c_jt_absent = 3L)
  expect_error(
    sm_estimate_from_counts(transform(counts, c_jt_ = 2L), "binomial", indicator = ""),
    class = "sitemix_error_invalid_indicator"
  )
  schema <- sitemix:::.sm_validate_counts_input(counts, "binomial", indicator = "absent")
  expect_equal(schema$count_cols, "c_jt_absent")
  expect_equal(schema$pair_cols, character())

  missing <- counts
  missing$c_jt_absent <- NULL
  expect_error(
    sitemix:::.sm_validate_counts_input(missing, "binomial", indicator = "absent"),
    class = "sitemix_error_input_columns"
  )

  bad <- counts
  bad$c_jt_absent <- 11L
  expect_error(
    sitemix:::.sm_validate_counts_input(bad, "binomial", indicator = "absent"),
    class = "sitemix_error_input_indicator_count"
  )
})

test_that("from_counts multivariate requires supplied-order pairwise counts", {
  counts <- data.frame(
    site_id = "S1",
    year = 2024L,
    n_jt = 10L,
    c_jt_snap = 6L,
    c_jt_frpm = 7L,
    c_jt_wic = 4L,
    c_jt_snap_frpm = 5L,
    c_jt_snap_wic = 3L,
    c_jt_frpm_wic = 2L
  )
  expect_error(
    sm_estimate_from_counts(counts, "multivariate", indicators = c("", "snap")),
    class = "sitemix_error_invalid_indicators"
  )
  expected_pairs <- c("c_jt_snap_frpm", "c_jt_snap_wic", "c_jt_frpm_wic")
  expect_equal(sitemix:::.sm_pairwise_count_cols(c("snap", "frpm", "wic")), expected_pairs)
  schema <- sitemix:::.sm_validate_counts_input(counts, "multivariate", indicators = c("snap", "frpm", "wic"))
  expect_equal(schema$count_cols, c("c_jt_snap", "c_jt_frpm", "c_jt_wic"))
  expect_equal(schema$pair_cols, expected_pairs)

  alphabetical_only <- counts
  alphabetical_only$c_jt_snap_frpm <- NULL
  alphabetical_only$c_jt_frpm_snap <- 5L
  expect_error(
    sitemix:::.sm_validate_counts_input(alphabetical_only, "multivariate", indicators = c("snap", "frpm", "wic")),
    class = "sitemix_error_input_columns"
  )

  too_high <- counts
  too_high$c_jt_snap_wic <- 5L
  expect_error(
    sitemix:::.sm_validate_counts_input(too_high, "multivariate", indicators = c("snap", "frpm", "wic")),
    class = "sitemix_error_input_indicator_count"
  )

  too_low <- counts
  too_low$c_jt_snap_frpm <- 2L
  expect_error(
    sitemix:::.sm_validate_counts_input(too_low, "multivariate", indicators = c("snap", "frpm", "wic")),
    class = "sitemix_error_input_indicator_count"
  )
})

test_that("from_counts multinomial enforces category sum equals n_jt", {
  counts <- data.frame(site_id = "S1", year = 2024L, n_jt = 10L, c_jt_A = 4L, c_jt_B = 6L)
  blank <- counts
  names(blank)[4L] <- "c_jt_"
  expect_error(sm_estimate_from_counts(blank, "multinomial"), class = "sitemix_error_input_columns")
  for (labels in list("", c("", "B"), character())) {
    err <- rlang::catch_cnd(sm_estimate_from_counts(counts, "multinomial", indicators = labels))
    expect_s3_class(err, "sitemix_error_input_columns")
    expect_match(err$fix, "indicators")
  }
  schema <- sitemix:::.sm_validate_counts_input(counts, "multinomial")
  expect_equal(schema$count_cols, c("c_jt_A", "c_jt_B"))
  expect_equal(schema$pair_cols, character())

  bad <- counts
  bad$c_jt_B <- 5L
  expect_error(
    sitemix:::.sm_validate_counts_input(bad, "multinomial"),
    class = "sitemix_error_input_indicator_count"
  )

  one_col <- counts
  one_col$c_jt_B <- NULL
  expect_error(
    sitemix:::.sm_validate_counts_input(one_col, "multinomial"),
    class = "sitemix_error_input_columns"
  )
})

expect_input_name_error <- function(expr, field, reason) {
  err <- rlang::catch_cnd(expr, classes = "error")
  testthat::expect_identical(class(err)[[1L]], "sitemix_error_input_columns")
  if (!inherits(err, "sitemix_error_input_columns")) return(invisible(NULL))
  testthat::expect_s3_class(err, "sitemix_error")
  testthat::expect_identical(err$actual, field)
  headline <- strsplit(err$message, "\n", fixed = TRUE)[[1L]][[1L]]
  testthat::expect_match(headline, reason, fixed = TRUE)
  testthat::expect_match(headline, paste0("`", field, "`"), fixed = TRUE)
  testthat::expect_true(is.character(err$fix) && length(err$fix) == 1L && nzchar(err$fix))
}

test_that("duplicate input names are rejected before any value is selected", {
  d <- data.frame(site_id = "S", year = 2024L, x = 0:1, y = 0L)
  expect_equal(sm_estimate(d, "binomial", indicator = "x")$theta_raw, 0.5)
  for (col in c("x", "dup_col")) {
    names(d)[3:4] <- col
    expect_input_name_error(sm_estimate(d, "binomial", indicator = col), col, "duplicate")
  }

  counts <- data.frame(site_id = "S", year = 2024L, n_jt = 4L, c_jt_x = 5L, copy = 2L)
  names(counts)[[5L]] <- "c_jt_x"
  expect_input_name_error(sm_estimate_from_counts(counts, "binomial", indicator = "x"), "c_jt_x", "duplicate")
})

test_that("a marginal cannot double as a joint count in any indicator order", {
  counts <- data.frame(
    site_id = "S", year = 2024L, n_jt = 4L, c_jt_a = 2L, c_jt_b = 2L,
    c_jt_a_b = 1L, c_jt_a_a_b = 1L, c_jt_b_a_b = 1L
  )
  for (vjt in c(FALSE, TRUE)) {
    for (ids in indicator_orders(c("a", "b", "a_b"))) {
      expect_input_name_error(
        sm_estimate_from_counts(counts, "multivariate", indicators = ids, vjt = vjt),
        "c_jt_a_b", "ambiguous"
      )
    }
    valid <- sm_estimate_from_counts(counts, "multivariate", indicators = c("a", "b"), vjt = vjt)
    expect_equal(valid$theta_raw, c(0.5, 0.5))
  }
})

test_that("two different pairs cannot share a joint count column", {
  counts <- data.frame(
    site_id = "S", year = 2024L, n_jt = 8L, c_jt_a = 4L, c_jt_b_c = 4L, c_jt_a_b = 4L, c_jt_c = 4L,
    c_jt_a_b_c = 2L, c_jt_a_a_b = 2L, c_jt_a_c = 2L, c_jt_b_c_a_b = 2L, c_jt_b_c_c = 2L
  )
  ids <- c("a", "b_c", "a_b", "c")
  for (vjt in c(FALSE, TRUE)) {
    for (order_ids in list(ids, rev(ids))) {
      expect_input_name_error(
        sm_estimate_from_counts(counts, "multivariate", indicators = order_ids, vjt = vjt),
        "c_jt_a_b_c", "ambiguous"
      )
    }
  }
})

test_that("underscores and symmetric spellings of a single pair are valid", {
  counts <- data.frame(
    site_id = "S", year = 2024L, n_jt = 4L, c_jt_a = 2L, c_jt_a_a = 2L, c_jt_a_a_a = 1L
  )
  for (ids in indicator_orders(c("a", "a_a"))) {
    out <- sm_estimate_from_counts(counts, "multivariate", indicators = ids, vjt = TRUE, vst = "none")
    expect_identical(out$indicator, ids)
    expect_equal(out$theta_raw, c(0.5, 0.5))
    expect_equal(as.matrix(out$V[[1L]])[1L, 2L], 0)
  }
})

test_that("reversing indicator order cannot select a different joint count", {
  counts <- data.frame(
    site_id = c("A", "B"), year = 2024L, n_jt = 10L, c_jt_a = 4L, c_jt_b = 6L,
    c_jt_a_b = 1L, c_jt_b_a = c(1, 4)
  )
  for (labels in list(c("a", "b"), c("x_1", "y"))) {
    pairs <- paste0("c_jt_", c(paste(labels, collapse = "_"), paste(rev(labels), collapse = "_")))
    names(counts)[4:7] <- c(paste0("c_jt_", labels), pairs)
    equal <- counts
    equal[[pairs[2L]]] <- c(1, 1)
    for (ids in list(labels, rev(labels))) {
      for (v in c(FALSE, TRUE)) {
        err <- rlang::catch_cnd(
          sm_estimate_from_counts(counts, "multivariate", indicators = ids, vst = "none", vjt = v),
          classes = "error"
        )
        expect_s3_class(err, "sitemix_error_input_columns")
        expect_s3_class(err, "sitemix_error")
        expect_setequal(err$actual, pairs)
        expect_match(strsplit(err$message, "\n", fixed = TRUE)[[1L]][1L], "ambiguous")
        expect_true(is.character(err$fix) && nzchar(err$fix))
        fit <- sm_estimate_from_counts(equal, "multivariate", indicators = ids, vst = "none", vjt = v)
        expect_equal(fit$theta_raw[match(labels, fit$indicator)], c(0.4, 0.6))
        if (v) expect_equal(as.matrix(fit$V[[1L]])[1L, 2L], -0.014)
      }
    }
  }
})

test_that("years and sufficient counts are representable before domain checks", {
  student <- student_data()
  counts <- data.frame(site_id = "S", year = 2024L, n_jt = 10L, c_jt_x = 2L)
  pair <- transform(counts, c_jt_y = 6L, c_jt_x_y = 1L)
  for (value in c(2^31, -(2^31), 1e10, 2.5, NA_real_, NaN, Inf)) {
    student$year <- value
    err <- rlang::catch_cnd(sm_estimate(student, "binomial", indicator = "absent"))
    expect_identical(class(err)[1L], "sitemix_error_input_type")
    expect_match(err$message, "`year`", fixed = TRUE)
    for (field in c("year", "n_jt", "c_jt_x", "c_jt_x_y")) {
      bad <- pair
      bad[[field]] <- value
      err <- rlang::catch_cnd(sm_estimate_from_counts(bad, "multivariate", indicators = c("x", "y")))
      expect_identical(class(err)[1L], "sitemix_error_input_type")
      expect_s3_class(err, "sitemix_error")
      expect_match(err$message, paste0("`", field, "`"), fixed = TRUE)
      expect_true(nzchar(err$fix))
    }
  }
  for (field in c("n_jt", "c_jt_x")) {
    for (v in if (field == "n_jt") c(0, -5) else c(-1, 12)) {
      bad <- counts
      bad[[field]] <- v
      err <- rlang::catch_cnd(sm_estimate_from_counts(bad, "binomial", indicator = "x"))
      expect_identical(class(err)[1L], "sitemix_error_input_indicator_count")
      expect_match(err$message, paste0("`", field, "`"), fixed = TRUE)
    }
  }
  counts$n_jt <- counts$c_jt_x <- 2^31 - 1
  counts$year <- -(2^31 - 1)
  out <- sm_estimate_from_counts(counts, "binomial", indicator = "x")
  expect_identical(out$year, -.Machine$integer.max)
  expect_equal(out$n, .Machine$integer.max)
  expect_equal(out$theta_raw, 1)
})

test_that("thresholds require scalar whole numbers in range before casting", {
  x <- student_data()
  for (value in list(2^31, 1e10, 2.5, Inf, NA_real_, numeric(), c(1, 2))) {
    errors <- list(
      min_n = rlang::catch_cnd(sm_estimate(x, "binomial", "absent", min_n = value)),
      accountability_n = rlang::catch_cnd(sm_estimate(x, "binomial", "absent", accountability_n = value))
    )
    for (arg in names(errors)) {
      err <- errors[[arg]]
      expect_identical(class(err)[1L], paste0("sitemix_error_invalid_", arg))
      expect_match(err$message, paste0("`", arg, "`"), fixed = TRUE)
      expect_true(length(err$actual) > 0L && nzchar(err$fix))
      if (identical(value, 2^31)) expect_match(err$message, "integer range")
      if (identical(value, 2.5)) expect_match(err$message, "fractional")
    }
  }
  out <- sm_estimate(x, "binomial", "absent", min_n = 2^31 - 1, accountability_n = 2^31 - 1)
  expect_true(all(out$flag_below_accountability))
})

test_that("student and count selectors cannot be silently discarded or coerced", {
  d <- data.frame(site_id = "S", year = 2024L, n_jt = 10L, c_jt_x = 4L, c_jt_y = 6L)
  b <- transform(d, c_jt_x_y = 3L)
  students <- data.frame(site_id = "S", year = 2024L, x = 0:1)
  expect_error(sm_estimate(students, "binomial", "x", c("a", "b")), class = "sitemix_error_invalid_indicators")
  expect_error(sm_estimate(students, "binomial", "x", 123), class = "sitemix_error_invalid_indicators")
  expect_error(sm_estimate(students, "binomial", "x", 123, vst = "bogus"), class = "sitemix_error_invalid_vst")
  for (estimate in list(sm_estimate_from_counts, function(...) sm_estimate(..., from_counts = TRUE))) {
    expect_error(estimate(d, "binomial", indicator = "x", indicators = "y"), class = "sitemix_error_invalid_indicators")
    expect_error(estimate(b, "multivariate", "x", c("x", "y")), class = "sitemix_error_invalid_indicator")
    expect_error(estimate(d, "multinomial", indicator = 1L), class = "sitemix_error_invalid_indicator")
    for (bad in list(123, c("x", NA_character_), matrix(c("x", "y")), factor(c("x", "y")))) {
      expect_error(estimate(d, "multinomial", indicators = bad), class = "sitemix_error_invalid_indicators")
    }
    expect_identical(estimate(d, "multinomial", indicators = c("y", "x"))$indicator, c("y", "x"))
    expect_equal(estimate(b, "multivariate", indicators = c("x", "y"))$theta_raw, c(.4, .6))
  }
})

test_that("a missing site or year column leads to id_cols", {
  students <- data.frame(school = c("A", "A"), term = 2024L, x = 0:1)
  message_of <- function(code) conditionMessage(expect_error(code, class = "sitemix_error"))
  advice <- "Give the names of your site and year columns in `id_cols`"
  expect_match(message_of(sm_estimate(students, "binomial", indicator = "x")), advice, fixed = TRUE)
  published <- data.frame(school = "A", term = 2024L, indicator = "x", c_jt = 1, n_jt = 2)
  expect_match(message_of(sm_estimate_from_aggregates(published, "binomial")), advice, fixed = TRUE)
  expect_no_error(sm_estimate(students, "binomial", indicator = "x", id_cols = c("school", "term")))
  # Another missing column is named, without the advice on IDs.
  other <- message_of(sm_estimate(students, "binomial", indicator = "y", id_cols = c("school", "term")))
  expect_match(other, "Add missing columns: `y`", fixed = TRUE)
  expect_no_match(other, "id_cols", fixed = TRUE)
})

test_that("messages about missing values quote the columns once", {
  students <- data.frame(site_id = "A", year = 2024L, x = c(0L, 1L, NA), y = c(1L, 0L, 1L))
  dropped <- expect_warning(
    sm_estimate(students, "multivariate", indicators = c("x", "y")), class = "sitemix_warning_dropped_rows"
  )
  expect_match(conditionMessage(dropped), "`1 missing in x, y`", fixed = TRUE)
  stopped <- expect_error(
    sm_estimate(students, "binomial", indicator = "x", na_action = "error"), class = "sitemix_error_input_missing"
  )
  expect_match(conditionMessage(stopped), "`1 missing in x`", fixed = TRUE)
})

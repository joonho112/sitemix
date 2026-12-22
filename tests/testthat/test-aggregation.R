aggregation_data <- function() {
  data.frame(
    site_id = c("S1", "S1", "S1", "S1", "S1", "S2", "S2"),
    year = c(2024L, 2024L, 2024L, 2025L, 2025L, 2024L, 2024L),
    absent = c(1L, 0L, 1L, 0L, 0L, 1L, 0L),
    snap = c(1L, 1L, 0L, 0L, 1L, 1L, 0L),
    frpm = c(1L, 0L, 1L, 1L, 1L, 1L, 0L),
    wic = c(0L, 1L, 1L, 0L, 1L, 1L, 0L),
    category = c("eng", "spa", "eng", "oth", "spa", "eng", "oth"),
    stringsAsFactors = FALSE
  )
}

test_that("binomial aggregation groups by site and year without pooling years", {
  counts <- sitemix:::.sm_prepare_counts(
    aggregation_data(),
    family = "binomial",
    indicator = "absent"
  )

  expect_s3_class(counts, "tbl_df")
  expect_equal(names(counts), c("site_id", "year", "n_jt", "c_jt_absent"))
  expect_equal(counts$site_id, c("S1", "S1", "S2"))
  expect_equal(counts$year, c(2024L, 2025L, 2024L))
  expect_equal(counts$n_jt, c(3L, 2L, 2L))
  expect_equal(counts$c_jt_absent, c(2L, 0L, 1L))
  expect_equal(attr(counts, "input_mode"), "student_level")
  expect_equal(attr(counts, "indicator_order"), "absent")
})

test_that("binomial student and counts_full_suff paths share one substrate", {
  student <- sitemix:::.sm_prepare_counts(
    aggregation_data(),
    family = "binomial",
    indicator = "absent"
  )
  supplied <- data.frame(
    site_id = c("S1", "S1", "S2"),
    year = c(2024L, 2025L, 2024L),
    n_jt = c(3L, 2L, 2L),
    c_jt_absent = c(2L, 0L, 1L)
  )
  counts <- sitemix:::.sm_prepare_counts(
    supplied,
    family = "binomial",
    indicator = "absent",
    from_counts = TRUE
  )

  expect_equal(as.data.frame(student), as.data.frame(counts), ignore_attr = TRUE)
  expect_equal(attr(counts, "input_mode"), "counts_full_suff")
})

test_that("multivariate aggregation preserves supplied indicator and pairwise order", {
  indicators <- c("wic", "snap", "frpm")
  counts <- sitemix:::.sm_prepare_counts(
    aggregation_data(),
    family = "multivariate",
    indicators = indicators
  )

  expected_pairs <- c("c_jt_wic_snap", "c_jt_wic_frpm", "c_jt_snap_frpm")
  expect_equal(attr(counts, "indicator_order"), indicators)
  expect_equal(attr(counts, "count_cols"), paste0("c_jt_", indicators))
  expect_equal(attr(counts, "pair_cols"), expected_pairs)
  expect_equal(
    names(counts),
    c("site_id", "year", "n_jt", "c_jt_wic", "c_jt_snap", "c_jt_frpm", expected_pairs)
  )

  s1_2024 <- counts[counts$site_id == "S1" & counts$year == 2024L, ]
  expect_equal(s1_2024$n_jt, 3L)
  expect_equal(s1_2024$c_jt_wic, 2L)
  expect_equal(s1_2024$c_jt_snap, 2L)
  expect_equal(s1_2024$c_jt_frpm, 2L)
  expect_equal(s1_2024$c_jt_wic_snap, 1L)
  expect_equal(s1_2024$c_jt_wic_frpm, 1L)
  expect_equal(s1_2024$c_jt_snap_frpm, 1L)
})

test_that("multivariate counts_full_suff is equivalent to student aggregation", {
  indicators <- c("wic", "snap", "frpm")
  student <- sitemix:::.sm_prepare_counts(
    aggregation_data(),
    family = "multivariate",
    indicators = indicators
  )
  supplied <- as.data.frame(student)
  counts <- sitemix:::.sm_prepare_counts(
    supplied,
    family = "multivariate",
    indicators = indicators,
    from_counts = TRUE
  )

  expect_equal(as.data.frame(student), as.data.frame(counts), ignore_attr = TRUE)
  expect_equal(attr(counts, "pair_cols"), c("c_jt_wic_snap", "c_jt_wic_frpm", "c_jt_snap_frpm"))
})

test_that("multinomial aggregation emits sorted observed category levels per site-year", {
  counts <- sitemix:::.sm_prepare_counts(
    aggregation_data(),
    family = "multinomial",
    indicator = "category"
  )

  expect_equal(attr(counts, "indicator_order"), c("eng", "oth", "spa"))
  expect_equal(names(counts), c("site_id", "year", "n_jt", "c_jt_eng", "c_jt_oth", "c_jt_spa"))

  s1_2024 <- counts[counts$site_id == "S1" & counts$year == 2024L, ]
  expect_equal(s1_2024$n_jt, 3L)
  expect_equal(s1_2024$c_jt_eng, 2L)
  expect_equal(s1_2024$c_jt_oth, 0L)
  expect_equal(s1_2024$c_jt_spa, 1L)
})

test_that("multinomial aggregation respects observed factor level order", {
  df <- aggregation_data()
  df$category <- factor(df$category, levels = c("spa", "eng", "oth", "unused"))

  counts <- sitemix:::.sm_prepare_counts(
    df,
    family = "multinomial",
    indicator = "category"
  )

  expect_equal(attr(counts, "indicator_order"), c("spa", "eng", "oth"))
  expect_equal(names(counts), c("site_id", "year", "n_jt", "c_jt_spa", "c_jt_eng", "c_jt_oth"))

  s1_2024 <- counts[counts$site_id == "S1" & counts$year == 2024L, ]
  expect_equal(s1_2024$c_jt_spa, 1L)
  expect_equal(s1_2024$c_jt_eng, 2L)
  expect_equal(s1_2024$c_jt_oth, 0L)
})

test_that("multinomial counts_full_suff preserves count-column category order including underscores", {
  supplied <- data.frame(
    site_id = c("S1", "S2"),
    year = c(2024L, 2024L),
    n_jt = c(5L, 4L),
    c_jt_home_lang_eng = c(3L, 1L),
    c_jt_home_lang_spa = c(2L, 3L)
  )

  counts <- sitemix:::.sm_prepare_counts(
    supplied,
    family = "multinomial",
    from_counts = TRUE
  )

  expect_equal(names(counts), names(supplied))
  expect_equal(attr(counts, "indicator_order"), c("home_lang_eng", "home_lang_spa"))

  reordered <- sitemix:::.sm_prepare_counts(
    supplied,
    family = "multinomial",
    indicators = c("home_lang_spa", "home_lang_eng"),
    from_counts = TRUE
  )
  expect_equal(
    names(reordered),
    c("site_id", "year", "n_jt", "c_jt_home_lang_spa", "c_jt_home_lang_eng")
  )
  expect_equal(attr(reordered, "indicator_order"), c("home_lang_spa", "home_lang_eng"))

  extra_category <- data.frame(site_id = "S1", year = 2024L, n_jt = 10L, c_jt_A = 4L, c_jt_B = 5L, c_jt_C = 1L)
  expect_error(
    sitemix:::.sm_prepare_counts(extra_category, family = "multinomial", indicators = c("A", "B"), from_counts = TRUE),
    class = "sitemix_error_input_indicator_count"
  )
})

test_that("NA policy changes retained denominators and keeps exact missing class", {
  df <- aggregation_data()
  df$absent[[1]] <- NA_integer_

  expect_warning(
    counts <- sitemix:::.sm_prepare_counts(df, family = "binomial", indicator = "absent"),
    class = "sitemix_warning_dropped_rows"
  )
  s1_2024 <- counts[counts$site_id == "S1" & counts$year == 2024L, ]
  expect_equal(s1_2024$n_jt, 2L)
  expect_equal(s1_2024$c_jt_absent, 1L)

  expect_error(
    sitemix:::.sm_prepare_counts(df, family = "binomial", indicator = "absent", na_action = "error"),
    class = "sitemix_error_input_missing"
  )
})

test_that("multivariate NA dropping is listwise across indicators", {
  df <- aggregation_data()
  df$snap[[1]] <- NA_integer_
  df$frpm[[2]] <- NA_integer_

  expect_warning(
    counts <- sitemix:::.sm_prepare_counts(df, family = "multivariate", indicators = c("snap", "frpm", "wic")),
    class = "sitemix_warning_dropped_rows"
  )
  s1_2024 <- counts[counts$site_id == "S1" & counts$year == 2024L, ]
  expect_equal(s1_2024$n_jt, 1L)
  expect_equal(s1_2024$c_jt_snap, 0L)
  expect_equal(s1_2024$c_jt_frpm, 1L)
  expect_equal(s1_2024$c_jt_wic, 1L)
})

test_that("multinomial NA policy changes retained denominators", {
  df <- aggregation_data()
  df$category[[1]] <- NA_character_

  expect_warning(
    counts <- sitemix:::.sm_prepare_counts(df, family = "multinomial", indicator = "category"),
    class = "sitemix_warning_dropped_rows"
  )
  s1_2024 <- counts[counts$site_id == "S1" & counts$year == 2024L, ]
  expect_equal(s1_2024$n_jt, 2L)
  expect_equal(s1_2024$c_jt_eng, 1L)
  expect_equal(s1_2024$c_jt_spa, 1L)

  expect_error(
    sitemix:::.sm_prepare_counts(df, family = "multinomial", indicator = "category", na_action = "error"),
    class = "sitemix_error_input_missing"
  )
})

test_that("aggregation substrate raises exact classes on invalid inputs", {
  bad_binary <- aggregation_data()
  bad_binary$snap[[1]] <- 2L
  expect_error(
    sitemix:::.sm_prepare_counts(bad_binary, family = "multivariate", indicators = c("snap", "frpm")),
    class = "sitemix_error_input_type"
  )

  duplicate_counts <- data.frame(
    site_id = c("S1", "S1"),
    year = c(2024L, 2024L),
    n_jt = c(2L, 3L),
    c_jt_absent = c(1L, 2L)
  )
  expect_error(
    sitemix:::.sm_prepare_counts(duplicate_counts, family = "binomial", indicator = "absent", from_counts = TRUE),
    class = "sitemix_error_input_indicator_count"
  )

  bad_pair <- data.frame(
    site_id = "S1",
    year = 2024L,
    n_jt = 10L,
    c_jt_snap = 6L,
    c_jt_frpm = 7L,
    c_jt_snap_frpm = 2L
  )
  expect_error(
    sitemix:::.sm_prepare_counts(bad_pair, family = "multivariate", indicators = c("snap", "frpm"), from_counts = TRUE),
    class = "sitemix_error_input_indicator_count"
  )

  bad_binomial_count <- data.frame(site_id = "S1", year = 2024L, n_jt = 2L, c_jt_absent = 3L)
  expect_error(
    sitemix:::.sm_prepare_counts(bad_binomial_count, family = "binomial", indicator = "absent", from_counts = TRUE),
    class = "sitemix_error_input_indicator_count"
  )

  bad_multinomial_sum <- data.frame(site_id = "S1", year = 2024L, n_jt = 5L, c_jt_A = 2L, c_jt_B = 2L)
  expect_error(
    sitemix:::.sm_prepare_counts(bad_multinomial_sum, family = "multinomial", from_counts = TRUE),
    class = "sitemix_error_input_indicator_count"
  )
})

test_that("a marginal cannot be overwritten by a pair of other indicators", {
  orders <- indicator_orders(c("a", "b", "a_b"))
  expect_length(orders, 6L)
  for (third in list(c(1, 0, 0, 1), c(1, 1, 1, 0))) {
    x <- data.frame(
      site_id = "S", year = 2024L,
      a = c(1, 1, 0, 0), b = c(1, 0, 1, 0), a_b = third
    )
    for (labels in orders) {
      expect_record_moments(x, labels, FALSE)
      expect_record_moments(x, labels, TRUE)
    }
    names(x)[5L] <- "alt"
    expect_record_moments(x, c("a", "b", "alt"), TRUE)
  }
})

test_that("a single observed category cannot use an unused factor level as its second count", {
  x <- data.frame(site_id = "S", year = 2024L, group = factor("r", levels = c("r", "s")))
  expect_error(
    sm_estimate(x, "multinomial", indicator = "group", vjt = TRUE, bias_correction = "binomial_bc", fpc = 1),
    regexp = "observed categories", class = "sitemix_error_input_indicator_count"
  )
  paired <- rbind(x, transform(x, site_id = "T", group = factor("s", levels = c("r", "s"))))
  out <- sm_estimate(paired, "multinomial", indicator = "group", vjt = TRUE, bias_correction = "binomial_bc", fpc = 1)
  expect_identical(out$indicator, c("r", "s", "r", "s"))
  expect_equal(out$theta_raw, c(1, 0, 0, 1))
  expect_equal(out$se_raw, rep(0, 4L))
})

test_that("the observed factor union preserves common multinomial coordinates across sites", {
  data <- data.frame(
    site_id = rep(c("S", "T"), each = 10L), year = 2024L,
    group = factor(rep(c("r", "s", "r", "u"), c(6, 4, 9, 1)), levels = c("w", "s", "u", "r"))
  )
  fit <- function(x) sm_estimate(x, "multinomial", indicator = "group", vjt = TRUE)
  alone <- fit(data[data$site_id == "S", ])
  both <- fit(data)
  expect_identical(alone$indicator, c("s", "r"))
  expect_identical(both$indicator, rep(c("s", "u", "r"), 2L))
  expect_equal(both$theta_raw[both$site_id == "S"], c(0.4, 0, 0.6))
  idx <- match(alone$indicator, both$indicator)
  expect_equal(both$se_raw[idx], alone$se_raw, tolerance = 1e-12)
  expect_equal(as.matrix(both$V[[1L]])[idx, idx], as.matrix(alone$V[[1L]]), tolerance = 1e-12)
  data$group[data$group == "u"] <- NA
  expect_warning(reduced <- fit(data), class = "sitemix_warning_dropped_rows")
  expect_identical(reduced$indicator, rep(c("s", "r"), 2L))
})

test_that("complete-case exclusion of every student is distinct from an empty input table", {
  data <- data.frame(site_id = "S", year = 2024L, x = c(0, NA), y = c(NA, 1), z = NA_character_)
  for (family in c("binomial", "multivariate", "multinomial")) {
    expect_warning(
      err <- tryCatch(
        switch(
          family,
          binomial = sm_estimate(data[2L, ], family, indicator = "x"),
          multivariate = sm_estimate(data, family, indicators = c("x", "y")),
          multinomial = sm_estimate(data, family, indicator = "z")
        ),
        error = identity
      ),
      class = "sitemix_warning_dropped_rows"
    )
    expect_s3_class(err, "sitemix_error_input_missing")
    expect_match(conditionMessage(err), "No complete input rows")
    expect_identical(err$actual, "zero complete rows")
    expect_true(nzchar(err$fix))
  }
})

test_that("character coordinates use UTF-8 byte order while explicit count columns keep their order", {
  labels <- c("Z", "a", "\u00e4", "\uac00")
  data <- data.frame(
    site_id = rep(rev(labels), each = 10L), year = 2024L,
    group = rep(labels[c(4, 1, 2, 3)], c(4, 1, 3, 2))
  )
  fit <- sm_estimate(data, "multinomial", indicator = "group", vjt = TRUE)
  expect_identical(unique(fit$site_id), labels)
  expect_identical(fit$indicator, rep(labels, 4L))
  expect_identical(dimnames(fit$V[[1L]]$matrix), list(labels, labels))
  p <- c(.1, .3, .2, .4)
  expect_equal(fit$theta_raw, rep(p, 4L))
  expect_equal(unname(fit$V[[1L]]$matrix), (diag(p) - tcrossprod(p)) / 10)
  reversed <- data[rev(seq_len(nrow(data))), ]
  expect_identical(fit, sm_estimate(reversed, "multinomial", indicator = "group", vjt = TRUE))

  counts <- data.frame(site_id = rev(labels), year = 2024L, n_jt = 10L, c_jt_z = 6L, c_jt_a = 4L, c_jt_b = 0L)
  counted <- sm_estimate_from_counts(counts, "multinomial", vjt = TRUE)
  expect_identical(unique(counted$site_id), labels)
  expect_identical(unique(counted$indicator), c("z", "a", "b"))
  expect_identical(counted$theta_raw[counted$indicator == "b"], rep(0, 4L))
})

test_that("site and integer period grouping preserves row order and uses distinct keys", {
  sites <- c("S\r", "S", "S", "S\r", "S", "S\r", "S")
  year <- c(9L, 10L, 9L, 9L, 10L, -1L, 9L)
  expected <- list(c(3L, 7L), c(2L, 5L), 6L, c(1L, 4L))
  expect_identical(sitemix:::.sm_group_slices(sites, year), expected)
  expect_identical(sitemix:::.sm_group_slices(character(), integer()), list())
})

test_that("explicit multinomial count columns are checked even on an empty input", {
  x <- data.frame(site_id = "S", year = 2024L, n_jt = 10L, c_jt_x = 6L, c_jt_y = 4L)
  fit <- function(input, labels) sm_estimate_from_counts(input, "multinomial", indicators = labels)
  empty <- x[0L, ]
  for (input in list(x, empty)) {
    expect_error(fit(input, c("x", "z")), class = "sitemix_error_input_columns")
    expect_error(fit(input, "x"), class = "sitemix_error_input_indicator_count")
    expect_error(fit(input, c("x", "y", "x")), class = "sitemix_error_input_indicator_count")
  }
  expect_error(fit(empty, c("y", "x")), class = "sitemix_error_input_empty")
  expect_identical(fit(x, c("y", "x"))$indicator, c("y", "x"))
})

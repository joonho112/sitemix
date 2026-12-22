pivot_subgroup_data <- function() {
  data.frame(
    cds = c("S1", "S1", "S2"),
    year = c(2025L, 2025L, 2025L),
    studentgroup = c("ALL", "LTEL", "ALL"),
    currnumer = c(10L, 2L, 12L),
    currdenom = c(100L, 20L, 80L),
    stringsAsFactors = FALSE
  )
}

race_partition_data <- function() {
  data.frame(
    cds = rep("S1", 9L),
    year = rep(2025L, 9L),
    studentgroup = c("ALL", "AA", "AI", "AS", "FI", "HI", "MR", "PI", "WH"),
    currnumer = c(20L, 4L, 1L, 2L, 1L, 8L, 2L, 1L, 1L),
    currdenom = c(100L, 20L, 5L, 10L, 5L, 40L, 10L, 5L, 5L),
    stringsAsFactors = FALSE
  )
}

test_that("subgroup-as-site pivot returns D0-ready aggregate rows", {
  out <- sitemix::sm_pivot_subgroups_to_sites(
    pivot_subgroup_data(),
    site_col = "cds",
    year_col = "year",
    subgroup_col = "studentgroup",
    numerator_col = "currnumer",
    denominator_col = "currdenom",
    indicator = "chronic_absence"
  )

  expect_s3_class(out, "tbl_df")
  expect_true(all(c("site_id", "year", "indicator", "c_jt", "n_jt", "suppression_flag") %in% names(out)))
  expect_false("subgroup" %in% names(out))
  expect_equal(out$indicator, rep("chronic_absence", 3L))
  expect_equal(sort(out$site_id), c("S1_ALL", "S1_LTEL", "S2_ALL"))
  expect_equal(out$source_subgroup[out$site_id == "S1_LTEL"], "LTEL")
  expect_equal(attr(out, "framing"), "subgroup_as_site")
  expect_equal(attr(out, "partition_target"), "none")
})

test_that("subgroup-as-site pivot feeds D0 estimation with framing populated", {
  pivoted <- sitemix::sm_pivot_subgroups_to_sites(
    pivot_subgroup_data(),
    site_col = "cds",
    year_col = "year",
    subgroup_col = "studentgroup",
    numerator_col = "currnumer",
    denominator_col = "currdenom",
    indicator = "chronic_absence"
  )

  out <- sitemix::sm_estimate_from_aggregates(
    pivoted,
    family = "binomial",
    indicator = "chronic_absence",
    aggregate_case = "D0",
    framing = "subgroup_as_site",
    min_n = 1L
  )

  expect_s3_class(out, "sitemix_estimates")
  expect_equal(out$input_mode, rep("aggregate", 3L))
  expect_equal(out$framing, rep("subgroup_as_site", 3L))
  expect_false("V" %in% names(out))
  expect_false("K" %in% names(out))
  expect_true(validate.sitemix_estimates(out))
})

test_that("subgroup-as-site pivot preserves suppression evidence for D0", {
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

  expect_true(pivoted$suppression_flag[pivoted$source_subgroup == "FOS"])

  out <- sitemix::sm_estimate_from_aggregates(
    pivoted,
    family = "binomial",
    indicator = "chronic_absence",
    aggregate_case = "D0",
    framing = "subgroup_as_site",
    suppression = "drop"
  )
  suppressed <- out[out$site_id == "S1_FOS", ]
  expect_true(suppressed$flag_suppressed)
  expect_equal(suppressed$var_method, "suppressed_drop")
  expect_true(all(is.na(unlist(suppressed[c("theta_raw", "theta_hat", "se_raw", "se")]))))
})

test_that("subgroup-as-site pivot validates duplicate and colliding keys", {
  dup <- data.frame(
    cds = c("S1", "S1"),
    year = c(2025L, 2025L),
    studentgroup = c("ALL", "ALL"),
    currnumer = c(10L, 11L),
    currdenom = c(100L, 100L),
    stringsAsFactors = FALSE
  )
  expect_error(
    sitemix::sm_pivot_subgroups_to_sites(
      dup,
      site_col = "cds",
      year_col = "year",
      subgroup_col = "studentgroup",
      numerator_col = "currnumer",
      denominator_col = "currdenom",
      indicator = "chronic_absence"
    ),
    class = "sitemix_error_invalid_aggregate_row"
  )

  collide <- data.frame(
    cds = c("A_B", "A"),
    year = c(2025L, 2025L),
    studentgroup = c("C", "B_C"),
    currnumer = c(1L, 2L),
    currdenom = c(10L, 10L),
    stringsAsFactors = FALSE
  )
  expect_error(
    sitemix::sm_pivot_subgroups_to_sites(
      collide,
      site_col = "cds",
      year_col = "year",
      subgroup_col = "studentgroup",
      numerator_col = "currnumer",
      denominator_col = "currdenom",
      indicator = "chronic_absence"
    ),
    class = "sitemix_error_invalid_aggregate_row"
  )

  expect_error(
    sitemix::sm_pivot_subgroups_to_sites(
      pivot_subgroup_data(),
      site_col = "cds",
      year_col = "year",
      subgroup_col = "studentgroup",
      numerator_col = "currnumer",
      denominator_col = "currdenom",
      indicator = ""
    ),
    class = "sitemix_error_invalid_indicator"
  )

  expect_error(
    sitemix::sm_pivot_subgroups_to_sites(
      pivot_subgroup_data(),
      site_col = "cds",
      year_col = "year",
      subgroup_col = "studentgroup",
      numerator_col = "currnumer",
      denominator_col = "currdenom",
      indicator = "chronic_absence",
      separator = ""
    ),
    class = "sitemix_error_invalid_id_cols"
  )

  expect_error(
    sitemix::sm_pivot_subgroups_to_sites(
      race_partition_data(),
      site_col = "cds",
      year_col = "year",
      subgroup_col = "studentgroup",
      numerator_col = "currnumer",
      denominator_col = "currdenom",
      partition_target = "denominator_composition",
      partition_tolerance = Inf
    ),
    class = "sitemix_error_invalid_partition_target"
  )
})

test_that("subgroup-as-site pivot does not auto-promote exact race partitions", {
  out <- sitemix::sm_pivot_subgroups_to_sites(
    race_partition_data(),
    site_col = "cds",
    year_col = "year",
    subgroup_col = "studentgroup",
    numerator_col = "currnumer",
    denominator_col = "currdenom",
    indicator = "chronic_absence"
  )

  expect_equal(attr(out, "partition_target"), "none")
  expect_equal(nrow(out), 9L)
  expect_true(all(out$framing == "subgroup_as_site"))
  expect_true(all(grepl("^S1_", out$site_id)))
  expect_false(any(grepl("^c_jt_", names(out))))
})

test_that("denominator composition emits Scenario C count input", {
  pivoted <- sitemix::sm_pivot_subgroups_to_sites(
    race_partition_data(),
    site_col = "cds",
    year_col = "year",
    subgroup_col = "studentgroup",
    numerator_col = "currnumer",
    denominator_col = "currdenom",
    partition_target = "denominator_composition"
  )
  categories <- attr(pivoted, "indicator_order")
  expected <- c(AA = 20L, AI = 5L, AS = 10L, FI = 5L, HI = 40L, MR = 10L, PI = 5L, WH = 5L)

  expect_equal(names(pivoted), c("site_id", "year", "n_jt", paste0("c_jt_", names(expected))))
  expect_equal(pivoted$n_jt, 100L)
  expect_false("c_jt_ALL" %in% names(pivoted))
  expect_equal(categories, names(expected))
  expect_equal(attr(pivoted, "partition_target"), "denominator_composition")
  expect_equal(attr(pivoted, "composition_count_source"), "denominator")
  expect_equal(attr(pivoted, "framing"), "subgroup_as_site")

  out <- sitemix::sm_estimate_from_counts(
    pivoted,
    family = "multinomial",
    indicators = categories,
    vjt = TRUE,
    min_n = 1L
  )
  expect_equal(out$indicator, names(expected))
  expect_equal(out$theta_raw, unname(expected / 100), tolerance = 1e-12)
  expect_equal(out$input_mode, rep("counts_full_suff", length(expected)))
  expect_equal(out$V[[1]]$indicator_order, names(expected))
})

test_that("case composition emits Scenario C count input", {
  pivoted <- sitemix::sm_pivot_subgroups_to_sites(
    race_partition_data(),
    site_col = "cds",
    year_col = "year",
    subgroup_col = "studentgroup",
    numerator_col = "currnumer",
    denominator_col = "currdenom",
    partition_target = "case_composition"
  )
  categories <- attr(pivoted, "indicator_order")
  expected <- c(AA = 4L, AI = 1L, AS = 2L, FI = 1L, HI = 8L, MR = 2L, PI = 1L, WH = 1L)

  expect_equal(pivoted$n_jt, 20L)
  expect_equal(attr(pivoted, "partition_target"), "case_composition")
  expect_equal(attr(pivoted, "composition_count_source"), "case")

  out <- sitemix::sm_estimate_from_counts(
    pivoted,
    family = "multinomial",
    indicators = categories,
    min_n = 1L
  )
  expect_equal(out$indicator, names(expected))
  expect_equal(out$theta_raw, unname(expected / 20), tolerance = 1e-12)
})

test_that("composition partition routing validates explicit opt-in data", {
  bad_denominator <- race_partition_data()
  bad_denominator$currdenom[bad_denominator$studentgroup == "WH"] <- 4L
  expect_error(
    sitemix::sm_pivot_subgroups_to_sites(
      bad_denominator,
      site_col = "cds",
      year_col = "year",
      subgroup_col = "studentgroup",
      numerator_col = "currnumer",
      denominator_col = "currdenom",
      partition_target = "denominator_composition"
    ),
    class = "sitemix_error_invalid_partition_target"
  )

  no_all <- subset(race_partition_data(), studentgroup != "ALL")
  expect_error(
    sitemix::sm_pivot_subgroups_to_sites(
      no_all,
      site_col = "cds",
      year_col = "year",
      subgroup_col = "studentgroup",
      numerator_col = "currnumer",
      denominator_col = "currdenom",
      partition_target = "case_composition"
    ),
    class = "sitemix_error_invalid_partition_target"
  )

  suppressed_case <- race_partition_data()
  suppressed_case$currnumer[suppressed_case$studentgroup == "AI"] <- NA_integer_
  suppressed_case$small_cell <- ifelse(suppressed_case$studentgroup == "AI", "Y", "")
  expect_error(
    sitemix::sm_pivot_subgroups_to_sites(
      suppressed_case,
      site_col = "cds",
      year_col = "year",
      subgroup_col = "studentgroup",
      numerator_col = "currnumer",
      denominator_col = "currdenom",
      partition_target = "case_composition",
      suppression_col = "small_cell",
      suppression_flag_value = "Y"
    ),
    class = "sitemix_error_invalid_partition_target"
  )

  denominator_ok <- sitemix::sm_pivot_subgroups_to_sites(
    suppressed_case,
    site_col = "cds",
    year_col = "year",
    subgroup_col = "studentgroup",
    numerator_col = "currnumer",
    denominator_col = "currdenom",
    partition_target = "denominator_composition",
    suppression_col = "small_cell",
    suppression_flag_value = "Y"
  )
  expect_equal(denominator_ok$n_jt, 100L)

  missing_all <- race_partition_data()
  missing_all$currdenom[missing_all$studentgroup == "ALL"] <- NA_integer_
  missing_condition <- expect_error(
    sitemix::sm_pivot_subgroups_to_sites(
      missing_all,
      site_col = "cds",
      year_col = "year",
      subgroup_col = "studentgroup",
      numerator_col = "currnumer",
      denominator_col = "currdenom",
      partition_target = "denominator_composition"
    ),
    "totals must be observed",
    class = "sitemix_error_invalid_partition_target"
  )
  expect_identical(
    missing_condition$row_identity,
    list(site_id = "S1", year = 2025L, indicator = "ALL")
  )

  nonpositive_all <- race_partition_data()
  nonpositive_all$currdenom[nonpositive_all$studentgroup == "ALL"] <- 0L
  nonpositive_condition <- expect_error(
    sitemix::sm_pivot_subgroups_to_sites(
      nonpositive_all,
      site_col = "cds",
      year_col = "year",
      subgroup_col = "studentgroup",
      numerator_col = "currnumer",
      denominator_col = "currdenom",
      partition_target = "denominator_composition"
    ),
    "totals must be positive",
    class = "sitemix_error_invalid_partition_target"
  )
  expect_identical(
    nonpositive_condition$row_identity,
    list(site_id = "S1", year = 2025L, indicator = "ALL")
  )
})

test_that("composition count output is not multinomial aggregate input", {
  pivoted <- sitemix::sm_pivot_subgroups_to_sites(
    race_partition_data(),
    site_col = "cds",
    year_col = "year",
    subgroup_col = "studentgroup",
    numerator_col = "currnumer",
    denominator_col = "currdenom",
    partition_target = "denominator_composition"
  )
  expect_error(
    sitemix::sm_estimate_from_aggregates(
      pivoted,
      family = "multinomial",
      indicators = attr(pivoted, "indicator_order")
    ),
    class = "sitemix_error_ambiguous_dispatch"
  )
})

test_that("subgroup-as-site pivot still defers mixed-level mode", {
  expect_error(
    sitemix::sm_pivot_subgroups_to_sites(
      pivot_subgroup_data(),
      site_col = "cds",
      year_col = "year",
      subgroup_col = "studentgroup",
      numerator_col = "currnumer",
      denominator_col = "currdenom",
      level_override = list(school = "ALL")
    ),
    class = "sitemix_error_invalid_level_override"
  )
})

pivot_site_keys <- function(x, separator = "_") {
  sm_pivot_subgroups_to_sites(
    x, subgroup_col = "group", numerator_col = "count", denominator_col = "n",
    separator = separator
  )
}

test_that("one composite site ID cannot join distinct source keys across years", {
  x <- data.frame(
    site_id = c("A_B", "A"), year = c(2024L, 2025L), group = c("C", "B_C"),
    count = 1:2, n = 10L
  )
  for (d in list(x, transform(x, year = 2024L), x[2:1, ])) {
    err <- rlang::catch_cnd(pivot_site_keys(d), classes = "error")
    expect_identical(class(err)[[1L]], "sitemix_error_invalid_aggregate_row")
    if (!inherits(err, "sitemix_error_invalid_aggregate_row")) next
    expect_s3_class(err, "sitemix_error")
    expect_match(err$message, "`site_id` collision", fixed = TRUE)
    expect_identical(err$actual, "A_B_C")
    expect_identical(err$location$first_site_id, d$site_id[[1L]])
    expect_identical(err$location$first_subgroup, d$group[[1L]])
    expect_identical(err$location$first_year, d$year[[1L]])
    expect_identical(err$row_identity$site_id, d$site_id[[2L]])
    expect_identical(err$row_identity$subgroup, d$group[[2L]])
    expect_identical(err$row_identity$year, d$year[[2L]])
    expect_match(err$fix, "separator", fixed = TRUE)

    safe <- pivot_site_keys(d, "|")
    pos <- match(d$site_id, safe$source_site_id)
    expect_identical(safe$site_id[pos], paste(d$site_id, d$group, sep = "|"))
    expect_identical(safe$source_subgroup[pos], d$group)
    expect_identical(safe$year[pos], d$year)
    expect_identical(safe$c_jt[pos], d$count)
  }
})

test_that("repeated site keys and canonical total aliases span different years", {
  x <- data.frame(
    site_id = factor(c("001", "001", "001", "001")),
    year = c(2024L, 2025L, 2024L, 2025L),
    group = factor(c("TOTAL", "ALL", "X_Y", "X_Y")),
    count = 1:4, n = 10L
  )
  out <- pivot_site_keys(x)
  pos <- match(x$count, out$c_jt)
  expect_identical(out$site_id[pos], rep(c("001_ALL", "001_X_Y"), each = 2L))
  expect_identical(out$source_subgroup[pos], as.character(x$group))
  expect_identical(out$year[pos], x$year)
  expect_error(pivot_site_keys(transform(x, year = 2024L)), class = "sitemix_error_invalid_aggregate_row")
})

test_that("source keys are compared as fields even with embedded delimiters", {
  x <- data.frame(
    site_id = c("A\rB", "A"), year = 2024:2025, group = c("C", "B\rC"),
    count = 1:2, n = 10L
  )
  expect_error(pivot_site_keys(x, "\r"), class = "sitemix_error_invalid_aggregate_row")
  expect_setequal(pivot_site_keys(x, "::")$site_id, c("A\rB::C", "A::B\rC"))
})

test_that("composition pivots compare site, year and subgroup as distinct fields", {
  d <- data.frame(
    site_id = rep(c("A\r2024", "A"), each = 3L),
    year = rep(2025:2024, each = 3L),
    group = rep(c("ALL", "X", "2025\rX"), 2L),
    count = c(3L, 1L, 2L, 7L, 3L, 4L),
    n = c(10L, 4L, 6L, 20L, 8L, 12L)
  )
  compose <- function(x, target) {
    sm_pivot_subgroups_to_sites(
      x, subgroup_col = "group", numerator_col = "count", denominator_col = "n",
      partition_target = target
    )
  }
  for (target in c("denominator_composition", "case_composition")) {
    expect_error(compose(rbind(d, d[1L, ]), target), class = "sitemix_error_invalid_aggregate_row")
    out <- compose(d, target)
    pos <- match(c("A\r2024", "A"), out$site_id)
    values <- if (target == "case_composition") d$count else d$n
    expect_identical(out$year[pos], 2025:2024)
    expect_identical(out$n_jt[pos], values[c(1L, 4L)])
    expect_identical(out$c_jt_X[pos], values[c(2L, 5L)])
    expect_identical(out[["c_jt_2025\rX"]][pos], values[c(3L, 6L)])
  }
})

test_that("only case composition interprets suppression labels", {
  d <- data.frame(
    site_id = "S", year = 2024L, group = c("ALL", "X", "Y"),
    c_jt = c(5L, 2L, 3L), n_jt = c(10L, 4L, 6L), pub = c("", "", "*")
  )
  counts <- function(x, target, ...) {
    sm_pivot_subgroups_to_sites(
      x, subgroup_col = "group", numerator_col = "c_jt", denominator_col = "n_jt",
      partition_target = target, suppression_col = "pub", ...
    )
  }
  den <- counts(d, "denominator_composition")
  expect_identical(c(den$n_jt, den$c_jt_X, den$c_jt_Y), c(10L, 4L, 6L))
  expect_identical(counts(d, "denominator_composition", suppression_flag_value = NULL), den)
  expect_error(
    counts(d, "denominator_composition", suppression_flag_value = character()),
    class = "sitemix_error_invalid_suppression_col"
  )
  expect_error(
    counts(transform(d, pub = 1L), "denominator_composition"),
    class = "sitemix_error_invalid_suppression_col"
  )
  expect_error(counts(d, "case_composition"), class = "sitemix_error_invalid_suppression_col")
  for (markers in list(c("", "", "*"), c("*", "", ""))) {
    d$pub <- markers
    expect_error(
      counts(d, "case_composition", suppression_flag_value = "*"),
      "suppressed",
      class = "sitemix_error_invalid_partition_target"
    )
  }
  observed <- counts(d, "case_composition", suppression_flag_value = "S")
  expect_identical(c(observed$n_jt, observed$c_jt_X, observed$c_jt_Y), c(5L, 2L, 3L))
})

test_that("composition tolerance cannot promote an unrepresentable category sum", {
  limit <- .Machine$integer.max
  d <- data.frame(
    site_id = "S", year = 2024L, subgroup = c("ALL", "A", "B"),
    n_jt = c(limit, limit, 1L), c_jt = 0L
  )
  pivot <- function(data) {
    sm_pivot_subgroups_to_sites(
      data, subgroup_col = "subgroup", numerator_col = "c_jt", denominator_col = "n_jt",
      partition_target = "denominator_composition", partition_tolerance = 1
    )
  }
  err <- tryCatch(pivot(d), error = identity)
  expect_identical(class(err)[1L], "sitemix_error_invalid_partition_target")
  expect_identical(err$actual, 2^31)
  expect_match(conditionMessage(err), "integer range")
  d$n_jt[2L] <- limit - 1L
  expect_identical(pivot(d)$n_jt, limit)
})

test_that("partition totals cannot mask negative category counts", {
  x <- data.frame(
    site_id = "S", year = 2024L, group = c("ALL", "X", "Y"),
    n_jt = c(10L, 12L, -2L), c_jt = c(5L, 7L, -2L)
  )
  pivot <- function(input, target) {
    sm_pivot_subgroups_to_sites(
      input, subgroup_col = "group", numerator_col = "c_jt", denominator_col = "n_jt",
      partition_target = target
    )
  }
  zero <- x
  zero$n_jt <- c(10L, 10L, 0L)
  zero$c_jt <- c(5L, 5L, 0L)
  for (target in c("denominator_composition", "case_composition")) {
    err <- tryCatch(pivot(x, target), error = identity)
    expect_s3_class(err, "sitemix_error_invalid_partition_target")
    expect_identical(err$row_identity$indicator, "Y")
    expect_identical(err$actual, -2L)
    expect_identical(pivot(zero, target)$c_jt_Y, 0L)
  }
})

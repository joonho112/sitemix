test_that("structural aggregate suppression detection flags NA numerator rows", {
  x <- data.frame(
    site_id = c("A", "B", "C"),
    year = c(2025, 2025, 2025),
    indicator = c("snap", "snap", "snap"),
    c_jt = c(NA, 0, 4),
    n_jt = c(8, 8, 20),
    stringsAsFactors = FALSE
  )

  out <- sitemix:::.sm_prepare_aggregate_input(x)

  expect_equal(out$flag_suppressed, c(TRUE, FALSE, FALSE))
  expect_equal(out$suppression_source, c("structural_na", "none", "none"))
  expect_equal(attr(out, "suppression_detection_path"), "structural")
  expect_equal(attr(out, "n_suppressed"), 1L)
  expect_true(attr(out, "denominator_observed_on_suppressed"))
})

test_that("publisher flag marks observed rows and keeps structural NA fallback", {
  x <- data.frame(
    site_id = c("A", "B", "C"),
    year = c(2025, 2025, 2025),
    indicator = c("snap", "snap", "snap"),
    c_jt = c(2, NA, 4),
    n_jt = c(8, 8, 20),
    sup = c("Y", NA, ""),
    stringsAsFactors = FALSE
  )

  out <- sitemix:::.sm_prepare_aggregate_input(
    x,
    suppression_col = "sup",
    suppression_flag_value = "Y"
  )

  expect_equal(out$flag_suppressed, c(TRUE, TRUE, FALSE))
  expect_equal(out$suppression_source, c("publisher_flag", "structural_na", "none"))
  expect_equal(attr(out, "suppression_detection_path"), "publisher_flag")
})

test_that("suppression_when predicate has highest priority", {
  x <- data.frame(
    site_id = c("A", "B", "C"),
    year = c(2025, 2025, 2025),
    indicator = c("snap", "snap", "snap"),
    c_jt = c(2, NA, 4),
    n_jt = c(50, 8, 20),
    sup = c("", "Y", ""),
    quality = c("low", "ok", "ok"),
    stringsAsFactors = FALSE
  )

  classify <- function(d, predicate, fn) {
    fn(d, suppression_col = "sup", suppression_flag_value = "Y", suppression_when = predicate)
  }
  for (fn in list(
    function(d, ...) sm_estimate_from_aggregates(d, "binomial", ...)$flag_suppressed,
    function(d, ...) as.logical(sm_suppression_report(d, by = "site_id", ...)$n_tier1)
  )) {
    expect_error(
      classify(x, function(C, N, flag) C == 2L & N == 50L, fn),
      class = "sitemix_error_invalid_suppression_when"
    )
    expect_identical(classify(x, function(C, N, flag) is.na(C) | flag, fn), c(FALSE, TRUE, FALSE))
  }
  # With observed counts, a predicate may still override a publisher flag.
  x$c_jt[2L] <- 1L
  out <- sitemix:::.sm_prepare_aggregate_input(
    x,
    suppression_col = "sup",
    suppression_flag_value = "Y",
    suppression_when = function(C, N, flag) C == 2L & N == 50L
  )

  expect_equal(out$flag_suppressed, c(TRUE, FALSE, FALSE))
  expect_equal(out$suppression_source, c("user_predicate", "none", "none"))
  expect_equal(attr(out, "suppression_detection_path"), "user_predicate")
})

test_that("suppression_when validates type, length, and missingness", {
  x <- data.frame(
    site_id = c("A", "B"),
    year = c(2025, 2025),
    indicator = c("snap", "snap"),
    c_jt = c(1, 2),
    n_jt = c(10, 10),
    stringsAsFactors = FALSE
  )

  expect_error(
    sitemix:::.sm_prepare_aggregate_input(x, suppression_when = "bad"),
    class = "sitemix_error_invalid_suppression_when"
  )
  expect_error(
    sitemix:::.sm_prepare_aggregate_input(x, suppression_when = function(C, N) c(TRUE, FALSE, TRUE)),
    class = "sitemix_error_invalid_suppression_when"
  )
  expect_error(
    sitemix:::.sm_prepare_aggregate_input(x, suppression_when = function(C, N) c(TRUE, NA)),
    class = "sitemix_error_invalid_suppression_when"
  )

  all_suppressed <- sitemix:::.sm_prepare_aggregate_input(
    x,
    suppression_when = function(C, N) TRUE
  )
  expect_equal(all_suppressed$flag_suppressed, c(TRUE, TRUE))
})

test_that("suppression_col validates flag types and values", {
  x <- data.frame(
    site_id = "A",
    year = 2025,
    indicator = "snap",
    c_jt = 1,
    n_jt = 10,
    sup = 1,
    stringsAsFactors = FALSE
  )

  expect_error(
    sitemix:::.sm_prepare_aggregate_input(x, suppression_col = "sup"),
    class = "sitemix_error_invalid_suppression_col"
  )

  x$sup <- "Y"
  expect_error(
    sitemix:::.sm_prepare_aggregate_input(
      x,
      suppression_col = "sup",
      suppression_flag_value = NULL
    ),
    class = "sitemix_error_invalid_suppression_col"
  )
})

test_that("hidden denominator requires final suppression flag and conservative bound", {
  hidden <- data.frame(
    site_id = "A",
    year = 2025,
    indicator = "snap",
    c_jt = NA_integer_,
    n_jt = NA_integer_,
    hidden = TRUE,
    stringsAsFactors = FALSE
  )

  expect_error(
    sitemix:::.sm_prepare_aggregate_input(hidden),
    class = "sitemix_error_invalid_aggregate_row"
  )
  expect_error(
    sitemix:::.sm_prepare_aggregate_input(
      hidden,
      suppression_when = function(C, N) TRUE,
      suppression = "upper_bound",
      suppressed_n_strategy = "observed_n"
    ),
    class = "sitemix_error_invalid_suppressed_n"
  )
  expect_error(
    sitemix:::.sm_prepare_aggregate_input(
      hidden,
      suppression_when = function(C, N) TRUE,
      suppression = "upper_bound",
      suppressed_n_strategy = "worst_case_bound",
      suppressed_n_bound = 11,
      min_n = 10
    ),
    class = "sitemix_error_invalid_suppressed_n"
  )

  out <- sitemix:::.sm_prepare_aggregate_input(
    hidden,
    suppression_when = function(C, N) TRUE,
    suppression = "upper_bound",
    suppressed_n_strategy = "worst_case_bound",
    suppressed_n_bound = 1,
    min_n = 10
  )
  expect_true(out$flag_suppressed[[1]])
  expect_false(out$denominator_observed[[1]])
  expect_false(attr(out, "denominator_observed_on_suppressed"))
  expect_true(attr(out, "has_hidden_denominator"))
})

test_that("wide structural suppression detection is per pivoted indicator", {
  x <- data.frame(
    site_id = "A",
    year = 2025,
    c_jt_a = NA_integer_,
    c_jt_b = 3L,
    n_jt = 8L,
    stringsAsFactors = FALSE
  )

  out <- sitemix:::.sm_prepare_aggregate_input(x)

  expect_equal(out$indicator, c("a", "b"))
  expect_equal(out$flag_suppressed, c(TRUE, FALSE))
  expect_equal(out$suppression_source, c("structural_na", "none"))
})

test_that("all five paths distinguish publisher markers from missing numerators", {
  csv <- paste(
    "site_id,year,indicator,c_jt,n_jt,suppression_flag",
    "A,2025,rate,2,11,",
    "B,2025,rate,4,40,",
    "C,2025,rate,NA,5,*",
    sep = "\n"
  )
  d <- utils::read.csv(text = csv, na.strings = "NA", stringsAsFactors = FALSE)
  blanks_as_na <- utils::read.csv(text = csv, na.strings = c("NA", ""), stringsAsFactors = FALSE)
  expect_identical(d$suppression_flag, c("", "", "*"))
  expect_identical(blanks_as_na$suppression_flag, c(NA_character_, NA_character_, "*"))

  pivot <- function(x, fn, ...) {
    x$group <- x$site_id
    x$site_id <- "S"
    out <- fn(x, subgroup_col = "group", numerator_col = "c_jt", denominator_col = "n_jt", ...)
    testthat::expect_type(out$suppression_flag, "logical")
    testthat::expect_false(anyNA(out$suppression_flag))
    as.logical(sm_suppression_report(out, by = "source_subgroup")$n_tier1)
  }
  paths <- list(
    function(x, ...) sm_estimate(x, "binomial", from_aggregates = TRUE, ...)$flag_suppressed,
    function(x, ...) sm_estimate_from_aggregates(x, "binomial", ...)$flag_suppressed,
    function(x, ...) as.logical(sm_suppression_report(x, by = "site_id", ...)$n_tier1),
    function(x, ...) pivot(x, sm_pivot_subgroups_to_sites, ...),
    function(x, ...) pivot(x, sm_pivot_subgroups_to_indicators, na_action = "keep_na", ...)
  )
  for (run in paths) {
    marked <- c(FALSE, FALSE, TRUE)
    expect_identical(run(d, suppression_flag_value = "*"), marked)
    expect_identical(run(d, suppression_flag_value = ""), rep(TRUE, 3))
    expect_identical(run(blanks_as_na, suppression_flag_value = ""), marked)
    expect_identical(run(d[names(d) != "suppression_flag"]), marked)
    flags <- d
    flags$suppression_flag <- c(NA, TRUE, FALSE)
    expect_identical(run(flags, suppression_flag_value = TRUE), c(FALSE, TRUE, TRUE))
    expect_identical(run(flags), c(FALSE, TRUE, TRUE))
    for (invalid in list(FALSE, "*", 1L, c(TRUE, FALSE))) {
      expect_error(
        run(flags, suppression_flag_value = invalid),
        class = "sitemix_error_invalid_suppression_col"
      )
    }
    observed <- transform(d, c_jt = 1:3, suppression_flag = !c(TRUE, TRUE, FALSE))
    expect_identical(run(observed), marked)
    flags$pub <- factor(c("S", NA, ""))
    expect_identical(run(flags, suppression_col = "pub", suppression_flag_value = c("*", "S")), c(TRUE, FALSE, TRUE))
    for (values in list(d$suppression_flag, factor(d$suppression_flag), rep(NA_character_, 3))) {
      flags$suppression_flag <- values
      err <- expect_error(run(flags), class = "sitemix_error_invalid_suppression_col")
      expect_identical(class(err)[1], "sitemix_error_invalid_suppression_col")
      expect_s3_class(err, "sitemix_error")
      expect_match(strsplit(conditionMessage(err), "\n")[[1]][1], "`suppression_flag_value`", fixed = TRUE)
      expect_true(is.character(err$fix) && nzchar(err$fix))
      expect_error(run(flags, suppression_flag_value = NULL), class = "sitemix_error_invalid_suppression_col")
      expect_error(run(flags, suppression_col = "pub"), class = "sitemix_error_invalid_suppression_col")
    }
    expect_error(
      run(d[names(d) != "suppression_flag"], suppression_flag_value = NA_character_),
      class = "sitemix_error_invalid_suppression_col"
    )
  }
  single <- sm_suppression_report(d, by = NULL, suppression_flag_value = "*")
  expect_identical(c(single$n_tier1, single$n_tier2, single$n_tier3), c(1L, 1L, 1L))
})

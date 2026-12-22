# Values prepared for the plots. These tests do not need ggplot2.

site_counts <- function(site_id, indicator = "frpm", year = 2024L) {
  records <- plot_students(year)
  value <- lapply(site_id, function(site) records[[indicator]][records$site_id == site])
  data.frame(yes = vapply(value, sum, numeric(1)), n = lengths(value))
}

estimates_data <- function(x, site_id = NULL, year = NULL, indicator = NULL, show = "both",
                           scale = "percent", sort_by = "site", se_bars = FALSE,
                           show_names = NULL, show_values = NULL) {
  selected <- .sm_plot_estimate_table(x, site_id, year, indicator, scale)
  .sm_plot_estimates_data(selected, show, sort_by, se_bars, show_names, show_values)
}

se_data <- function(x, site_id = NULL, year = NULL, indicator = NULL, scale = "percent",
                    label_sites = NULL) {
  .sm_plot_se_data(.sm_plot_estimate_table(x, site_id, year, indicator, scale), label_sites)
}

trends_data <- function(x, site_id = NULL, year = NULL, indicator = NULL, show = "both",
                        scale = "percent", se_bars = FALSE, max_sites = 6L) {
  selected <- .sm_plot_estimate_table(x, site_id, year, indicator, scale)
  .sm_plot_check_trends(selected, max_sites)
  .sm_plot_trends_data(selected, show, se_bars)
}

published_counts <- function(yes, n, site_id = LETTERS[seq_along(yes)], year = 2024L) {
  data.frame(site_id = site_id, year = year, indicator = "p", c_jt = yes, n_jt = n)
}

test_that("the selection is checked before ggplot2 is needed", {
  local_mocked_bindings(.sm_plot_ggplot2_version = function() NULL)
  est <- plot_estimates(family = "binomial", indicator = "frpm")
  selection <- "sitemix_error_invalid_plot_selection"
  missing <- "sitemix_error_plot_ggplot2_unavailable"
  expect_error(sm_plot_estimates(est, "S999"), class = selection)
  expect_error(sm_plot_estimates(est, "S001"), class = missing)
  expect_error(sm_plot_se(est, "S999"), class = selection)
  expect_error(sm_plot_se(est, "S001"), class = missing)
  expect_error(sm_plot_trends(est, "S001"), "at least two years", class = selection)
  every_year <- plot_estimates(year = 2021:2025, family = "binomial", indicator = "frpm")
  expect_error(sm_plot_trends(every_year, "S001"), class = missing)
})

test_that("each row holds one estimate with its own standard error", {
  est <- plot_estimates(family = "binomial", indicator = "frpm")
  sites <- c("S037", "S031", "S001")
  shown <- estimates_data(est, sites)
  counts <- site_counts(sites)
  p <- counts$yes / counts$n
  estimate <- shown$marks[shown$marks$quantity == "estimate", ]
  se <- shown$marks[shown$marks$quantity == "se", ]
  expect_identical(estimate$row_id, se$row_id)
  expect_equal(estimate$value, 100 * p)
  expect_equal(se$value, 100 * sqrt(p * (1 - p) / counts$n))
  expect_equal(p[1:2], c(7, 7) / 12)
  expect_identical(trimws(estimate$text), c("58.3", "58.3", "11.1"))
  expect_identical(trimws(se$text), c("8.2", "14.2", "10.5"))
  expect_identical(unname(shown$row_labels), paste0(sites, " (n = ", counts$n, ")"))
  expect_identical(shown$subtitle, "frpm, 2024")
  expect_match(shown$alt, "3 estimates", fixed = TRUE)

  arcsine <- estimates_data(est, sites, scale = "estimate_scale", show = "estimate")
  expect_equal(arcsine$marks$value, asin(sqrt(p)))
  expect_identical(unname(arcsine$quantity_names), "Estimate (arcsine\nscale)")
})

test_that("rows can be sorted, and ties follow the site and year", {
  est <- plot_estimates(family = "binomial", indicator = "frpm")
  first <- function(shown) sub(" .*", "", unname(shown$row_labels))
  expect_identical(
    first(estimates_data(est, c("S037", "S001", "S031"), sort_by = "estimate")),
    c("S031", "S037", "S001")
  )
  expect_identical(
    first(estimates_data(est, c("S037", "S001", "S031"), sort_by = "se")),
    c("S031", "S001", "S037")
  )
  two <- plot_estimates(
    family = "multivariate", indicators = c("frpm", "snap"), vjt = FALSE
  )
  expect_error(
    estimates_data(two, "S001", sort_by = "se"), "single indicator",
    class = "sitemix_error_invalid_plot_option"
  )
})

test_that("bars run one standard error to each side and stay on the axis", {
  est <- sm_estimate_from_aggregates(
    published_counts(c(0L, 5L, 8L), c(8L, 10L, 8L)), family = "binomial"
  )
  shown <- estimates_data(est, se_bars = TRUE)
  estimate <- shown$marks[shown$marks$quantity == "estimate", ]
  expect_equal(estimate$high - estimate$value, 100 * est$se_raw)
  expect_equal(estimate$value - estimate$low, 100 * est$se_raw)
  expect_true(all(is.na(shown$marks$low[shown$marks$quantity == "se"])))
  axis <- range(shown$frame$value[shown$frame$quantity == "estimate"])
  expect_lte(axis[1], min(estimate$low))
  expect_gte(axis[2], max(estimate$high))
  expect_match(shown$caption, "not a confidence interval", fixed = TRUE)
  expect_match(shown$caption, "below 0% or above 100%", fixed = TRUE)
  # Numbers above the bars point inward at both ends.
  expect_identical(estimate$side, c(0, 0.5, 1))
  expect_identical(estimate$above, rep(TRUE, 3))
})

test_that("numbers near the right edge go to the left of their points", {
  est <- sm_estimate_from_aggregates(
    published_counts(c(1L, 5000L, 9999L), rep(10000L, 3)), family = "binomial"
  )
  estimate <- estimates_data(est, show = "estimate")$marks
  expect_identical(estimate$side, c(0, 0, 1))
  expect_identical(estimate$text, c("  <0.1", "  50.0", ">99.9  "))
})

test_that("names and numbers depend on the number of rows", {
  est <- plot_estimates(family = "binomial", indicator = "frpm")
  site <- sprintf("S%03d", 1:31)
  has_names <- function(...) any(nzchar(estimates_data(est, ...)$row_labels))
  has_numbers <- function(...) any(nzchar(trimws(estimates_data(est, ...)$marks$text)))
  expect_true(has_names(site[1:30]))
  expect_false(has_names(site))
  expect_true(has_names(site, show_names = TRUE))
  expect_true(has_numbers(site[1:12]))
  expect_false(has_numbers(site[1:13]))
  expect_true(has_numbers(site[1:13], show_values = TRUE))
  expect_null(estimates_data(est, site[1:30])$row_title)
  expect_identical(estimates_data(est)$row_title, "50 sites, by site ID")
  expect_identical(estimates_data(est, sort_by = "se")$row_title, "50 sites, by standard error")
  expect_identical(estimates_data(est, rev(site))$row_title, "31 sites, in the order given")

  # The panels need not have the same sites.
  two <- plot_estimates(
    family = "multivariate", indicators = c("frpm", "wic"), vjt = FALSE
  )
  part <- two[(two$indicator == "frpm" & two$site_id %in% site[1:20]) |
                (two$indicator == "wic" & two$site_id %in% site[21:31]), ]
  expect_identical(estimates_data(part)$row_title, "31 sites, by site ID")
  every_year <- plot_estimates(year = 2021:2025, family = "binomial", indicator = "frpm")
  expect_identical(estimates_data(every_year)$row_title, "250 site-years, by site ID")
})

test_that("withheld counts keep their rows", {
  table <- published_counts(c(0L, 12L, NA, NA), c(8L, 40L, 9L, NA))
  table$suppression_flag <- is.na(table$c_jt)
  est <- suppressWarnings(sm_estimate_from_aggregates(
    table, family = "binomial", suppression = "upper_bound",
    suppression_sensitivity_acknowledge = TRUE,
    suppressed_n_strategy = "worst_case_bound", suppressed_n_bound = 10
  ))
  shown <- estimates_data(est)
  expect_identical(
    unname(shown$row_labels), c("A (n = 8)", "B (n = 40)", "C (n = 9)", "D (n withheld)")
  )
  expect_identical(shown$marks$withheld, rep(c(FALSE, FALSE, TRUE, TRUE), 2))
  expect_identical(shown$marks$text[3:4], rep("withheld", 2))
  expect_true(all(is.na(shown$marks$value[shown$marks$withheld])))
  expect_match(shown$caption, "publisher did not report", fixed = TRUE)

  scatter <- se_data(est)
  expect_identical(scatter$marks$n, c(8L, 40L))
  expect_match(scatter$caption, "2 estimates are not shown", fixed = TRUE)
  expect_error(estimates_data(est, c("C", "D")), class = "sitemix_error_invalid_plot_selection")
  expect_error(se_data(est, "D"), class = "sitemix_error_invalid_plot_selection")
})

test_that("a standard error of zero is explained by its cause", {
  one <- plot_students()
  one <- one[one$site_id %in% c("S001", "S003"), ]
  # S001 has nine students, so it is a census. S003 has eight.
  est <- sm_estimate(
    one, family = "binomial", indicator = "tanf", fpc = 9L, boundary_method = "none"
  )
  expect_identical(est$se_raw, c(0, 0))
  both <- estimates_data(est)$caption
  expect_match(both, "Standard error of 0 (S001): every student", fixed = TRUE)
  expect_match(both, "0% or 100% (S003): the formula", fixed = TRUE)
  expect_match(se_data(est)$caption, "Standard error of 0 (S001): every student", fixed = TRUE)
  expect_match(estimates_data(est, "S001")$caption, "^Standard error of 0: every student")
  expect_match(estimates_data(est, "S003")$caption, "^Standard error of 0 at 0% or 100%: the")
  expect_null(estimates_data(est, show = "estimate")$caption)
  adjusted <- sm_estimate(one, family = "binomial", indicator = "tanf")
  expect_match(estimates_data(adjusted)$caption, "has a boundary adjustment.", fixed = TRUE)
})

test_that("smoothed and original standard errors can be told apart", {
  est <- plot_estimates(family = "binomial", indicator = "frpm", vst = "none")
  smoothed <- sm_smooth_variance(est, scope = "tier2", min_rows = 20, overwrite = TRUE)
  shown <- estimates_data(smoothed, c("S003", "S013"), scale = "estimate_scale")
  se <- shown$marks$quantity == "se"
  expect_identical(shown$marks$open[se], c(TRUE, FALSE))
  expect_false(any(shown$marks$open[!se]))
  at <- match(c("S003", "S013"), smoothed$site_id)
  expect_equal(shown$marks$value[se], smoothed$se[at])
  expect_equal(smoothed$se[at[1]], est$se[at[1]])
  expect_false(isTRUE(all.equal(smoothed$se[at[2]], est$se[at[2]])))
  expect_match(shown$caption, "Open symbols: original standard errors.", fixed = TRUE)
  percent <- estimates_data(smoothed, c("S003", "S013"))
  expect_false(any(percent$marks$open))
  expect_match(percent$caption, "before smoothing", fixed = TRUE)
})

test_that("points at the same place are counted once", {
  est <- plot_estimates(family = "binomial", indicator = "frpm")
  shown <- se_data(est)
  expect_identical(sum(shown$marks$count), nrow(est))
  expect_identical(anyDuplicated(shown$marks[c("n", "se")]), 0L)
  small <- est$n < 10
  expect_identical(sum(shown$marks$count[shown$marks$group == "both"]), sum(small))
  expect_identical(
    sum(shown$marks$count[shown$marks$group == "reporting"]), sum(est$n < 30 & !small)
  )
  # On the arcsine scale, the SE depends on n alone. One of these two sites
  # has 0% and the other does not.
  tanf <- plot_estimates(family = "binomial", indicator = "tanf")
  pair <- se_data(tanf, c("S011", "S012"), scale = "estimate_scale", label_sites = "S012")
  expect_identical(nrow(pair$marks), 1L)
  expect_equal(pair$marks$se, 1 / (2 * sqrt(12)))
  expect_identical(pair$marks$count, 2L)
  expect_identical(pair$marks$boundary, "some")
  # The name says that one more site stands at the same point.
  expect_identical(pair$marks$label, "S012 (+1)")
  expect_identical(
    se_data(tanf, c("S011", "S012"), scale = "estimate_scale", label_sites = c("S011", "S012"))$marks$label,
    "S011, S012"
  )
  reversed <- se_data(tanf, c("S012", "S011"), scale = "estimate_scale", label_sites = "S012")
  expect_identical(pair$marks, reversed$marks)
  expect_match(pair$caption, "Open symbols with a dot", fixed = TRUE)
  apart <- se_data(tanf, c("S011", "S012"))
  expect_setequal(apart$marks$boundary, c("all", "none"))
})

test_that("names of neighboring symbols do not cover each other", {
  marks <- data.frame(
    indicator = c("a", "a", "a", "b"), n = c(8, 11, 60, 9), se = c(8.3, 8.7, 8.5, 8.4),
    label = c("S001", "S005", "S040", "S001")
  )
  placed <- .sm_plot_place_names(marks, top_n = 100, top_se = 10)
  # A larger value moves a name down.
  expect_identical(placed$height, c(1, 0, 0.5, 0.5))
  expect_identical(.sm_plot_name_shift(marks[0, ], 100, 10), numeric())
})

test_that("a line joins only neighboring years", {
  est <- plot_estimates(year = 2021:2025, family = "binomial", indicator = "frpm")
  shown <- trends_data(est, "S001", show = "estimate")
  counts <- do.call(rbind, lapply(2021:2025, function(year) site_counts("S001", year = year)))
  expect_equal(shown$marks$value, 100 * counts$yes / counts$n)
  expect_identical(shown$marks$next_year, c(2022:2025, NA))
  expect_null(shown$caption)

  gap <- est[!(est$site_id == "S031" & est$year == 2023L), ]
  broken <- trends_data(gap, c("S001", "S031"), show = "estimate")
  last <- broken$marks[broken$marks$site_id == "S031", ]
  expect_identical(last$next_year, c(2022L, NA, 2025L, NA))
  expect_match(broken$caption, "A gap in a line", fixed = TRUE)

  # Every other year is one step. Years that other sites have do not matter.
  biennial <- est$site_id == "S001" & est$year %in% c(2021L, 2023L, 2025L)
  mixed <- est[biennial | (est$site_id == "S002" & est$year == 2022L), ]
  one <- trends_data(mixed, "S001")
  expect_identical(one, trends_data(est[biennial, ], "S001"))
  expect_identical(one$years, c(2021L, 2023L, 2025L))
  expect_identical(one$marks$next_year[1:3], c(2023L, 2025L, NA))
})

test_that("a site whose counts are all withheld keeps its panel", {
  table <- published_counts(
    c(2L, 6L, NA, NA), 12L, site_id = rep(c("A", "B"), each = 2), year = rep(2023:2024, 2)
  )
  est <- suppressWarnings(sm_estimate_from_aggregates(table, family = "binomial"))
  for (sites in list(c("A", "B"), c("B", "A"))) {
    shown <- trends_data(est, sites)
    expect_identical(shown$sites, sites)
    expect_identical(unique(shown$blank$site_id), "B")
    expect_false("B" %in% shown$marks$site_id)
    expect_match(shown$caption, "2 estimates are not shown", fixed = TRUE)
  }
  expect_error(
    trends_data(est, "B"), "at least one published count",
    fixed = TRUE, class = "sitemix_error_invalid_plot_selection"
  )
})

test_that("a crowded plot of trends is refused with advice", {
  est <- plot_estimates(year = 2021:2025, family = "binomial", indicator = "frpm")
  selection <- "sitemix_error_invalid_plot_selection"
  expect_error(trends_data(est), "50 sites, more than `max_sites = 6`", fixed = TRUE, class = selection)
  expect_length(trends_data(est, sprintf("S%03d", 1:7), max_sites = 7L)$sites, 7L)
  four <- plot_estimates(
    year = 2021:2025, sites = few_sites,
    family = "multivariate", indicators = c("frpm", "snap", "tanf", "wic"), vjt = FALSE
  )
  expect_error(trends_data(four, "S001"), "at most three", class = selection)
  expect_identical(.sm_plot_year_breaks(2021:2025, 3L), 2021:2025)
  expect_identical(.sm_plot_year_breaks(2021:2025, 6L), c(2021L, 2025L))
})

# Two published counts for each site, with the overlap left out.
published_pair <- function(indicators = c("frpm", "snap")) {
  counts <- readRDS(system.file("extdata", "prek_sim_counts.rds", package = "sitemix"))
  counts[counts$year == 2024L, c("site_id", "year", "n_jt", paste0("c_jt_", indicators))]
}

test_that("the matrix of the chosen site and year is shown", {
  every_year <- plot_estimates(
    year = 2021:2025, sites = few_sites,
    family = "multivariate", indicators = c("frpm", "snap"), vjt = TRUE
  )
  shown <- .sm_plot_covariance_data(every_year, "S031", 2023, NULL, 3L)
  records <- plot_students(2023L)
  records <- records[records$site_id == "S031", ]
  n <- nrow(records)
  p <- colMeans(records[c("frpm", "snap")])
  both <- mean(records$frpm == 1 & records$snap == 1)
  expect_identical(shown$cells$row, c("frpm", "snap", "frpm", "snap"))
  expect_identical(shown$cells$column, c("frpm", "frpm", "snap", "snap"))
  covariance <- (both - p[["frpm"]] * p[["snap"]]) / n
  expect_equal(
    shown$cells$value,
    c(p[["frpm"]] * (1 - p[["frpm"]]), n * covariance, n * covariance, p[["snap"]] * (1 - p[["snap"]])) / n
  )
  expect_match(shown$title, "estimated proportions\nS031, 2023", fixed = TRUE)
  expect_match(shown$caption, "multiply by 10,000", fixed = TRUE)
  expect_match(shown$caption, "in both groups", fixed = TRUE)

  # The sites and years may come in any order.
  turned <- every_year[order(-every_year$year, rev(every_year$site_id), every_year$indicator), ]
  expect_equal(.sm_plot_covariance_data(turned, "S031", 2023, NULL, 3L), shown)
  swapped <- .sm_plot_covariance_data(every_year, "S031", 2023, c("snap", "frpm"), 3L)
  expect_identical(swapped$labels, c("snap", "frpm"))
  expect_equal(swapped$cells$value, rev(shown$cells$value))

  selection <- "sitemix_error_invalid_plot_selection"
  expect_error(sm_plot_covariance(every_year, "S031"), "5 matrices selected", class = selection)
  expect_error(sm_plot_covariance(every_year, "S031", 2023, "frpm"), "two indicators", class = selection)
  expect_error(sm_plot_covariance(every_year, "S031", 2023, c("frpm", "wic")), class = selection)
  expect_error(
    sm_plot_covariance(every_year, "S031", 2023, digits = 0),
    class = "sitemix_error_invalid_plot_option"
  )
  without <- plot_estimates(family = "binomial", indicator = "frpm")
  expect_error(sm_plot_covariance(without, "S001"), class = "sitemix_error_plot_data_unavailable")
})

test_that("an assumed zero is told apart from a calculated one", {
  assumed <- suppressWarnings(sm_estimate_from_aggregates(
    published_pair(), family = "multivariate", sampling_relation = "same_units", vjt = TRUE
  ))
  shown <- .sm_plot_covariance_data(assumed, "S001", 2024, NULL, 3L)
  expect_identical(shown$cells$text[2:3], rep("0\n(assumed)", 2))
  expect_match(shown$caption, "were set to 0, not estimated", fixed = TRUE)
  expect_match(shown$title, "arcsine estimates", fixed = TRUE)
  expect_no_match(shown$caption, "10,000", fixed = TRUE)

  # 1 of 4 in one group, 2 of 4 in the other, and nobody or one in both.
  exact <- sm_estimate(
    data.frame(site_id = "A", year = 2024L, a = c(1L, 1L, 0L, 0L), b = c(1L, 0L, 1L, 0L)),
    family = "multivariate", indicators = c("a", "b"), vjt = TRUE
  )
  shown <- .sm_plot_covariance_data(exact, NULL, NULL, NULL, 3L)
  expect_identical(shown$cells$value[2], 0)
  expect_identical(shown$cells$text, c("0.0625", "0", "0", "0.0625"))
})

test_that("a covariance matrix must agree with its estimates", {
  data <- "sitemix_error_plot_data_unavailable"
  draw <- function(x) .sm_plot_covariance_data(x, "S001", 2024, NULL, 3L)
  assumed <- suppressWarnings(sm_estimate_from_aggregates(
    published_pair(), family = "multivariate", sampling_relation = "same_units", vjt = TRUE
  ))
  records <- plot_estimates(
    family = "multivariate", indicators = c("frpm", "snap"), vjt = TRUE
  )
  changed <- function(x, change) {
    rows <- which(x$site_id == "S001")
    x$V[rows] <- list(change(x$V[[rows[1L]]]))
    x
  }
  scale <- changed(assumed, function(v) {
    v$vcov_scale <- "raw"
    v
  })
  expect_error(draw(scale), "does not agree", class = data)
  method <- changed(assumed, function(v) {
    v$vcov_method <- "sur"
    v
  })
  expect_error(draw(method), "does not agree", class = data)
  method <- changed(records, function(v) {
    v$vcov_method <- "working_independence"
    v
  })
  expect_error(draw(method), class = "sitemix_error")
  zero <- changed(assumed, function(v) {
    v$matrix[1, 2] <- v$matrix[2, 1] <- 0.001
    v
  })
  expect_error(draw(zero), "does not agree", class = data)

  one <- plot_estimates(family = "binomial", indicator = "frpm", vjt = TRUE)
  expect_error(
    draw(one), "Estimate two or more indicators",
    fixed = TRUE, class = "sitemix_error_invalid_plot_selection"
  )
})

test_that("exclusive categories use the stored matrix, not the reported SE", {
  # Nobody at site A is in category z.
  records <- data.frame(
    site_id = rep(c("A", "B"), c(8, 3)), year = 2024L,
    group = c(rep(c("x", "y"), c(3, 5)), "x", "y", "z")
  )
  est <- sm_estimate(records, family = "multinomial", indicator = "group", vjt = TRUE)
  shown <- .sm_plot_covariance_data(est, "A", NULL, NULL, 3L)
  p <- c(3, 5, 0) / 8
  expect_equal(shown$cells$value, as.vector(diag(p) - p %o% p) / 8)
  # The Wilson floor gives the empty category a positive SE outside `V`.
  expect_gt(est$se_raw[est$site_id == "A" & est$indicator == "z"], 0)
  expect_match(shown$caption, "cannot be positive", fixed = TRUE)
})

test_that("original and smoothed standard errors are paired by row", {
  est <- plot_estimates(family = "binomial", indicator = "frpm", vst = "none")
  kept <- sm_smooth_variance(est)
  sites <- c("S003", "S005")
  shown <- .sm_plot_smoothing_data(kept, NULL, NULL, NULL, sites)
  expect_identical(nrow(shown$marks), nrow(unique(cbind(signif(kept$se, 10), signif(kept$se_smoothed, 10)))))
  at <- match(sites, est$site_id)
  mark <- shown$marks[match(sites, shown$marks$label), ]
  expect_equal(mark$original, 100 * est$se[at])
  expect_equal(mark$smoothed, 100 * kept$se_smoothed[at])
  expect_equal(round(mark$original, 1), c(17.7, 11.7))
  expect_equal(round(mark$smoothed, 1), c(16.0, 16.0))
  expect_match(shown$x_name, "percentage points", fixed = TRUE)

  # Overwriting moves the values between columns. The figure stays the same.
  replaced <- sm_smooth_variance(est, overwrite = TRUE)
  expect_equal(.sm_plot_smoothing_data(replaced, NULL, NULL, NULL, sites), shown)

  part <- sm_smooth_variance(est, scope = "tier2", min_rows = 20)
  outside <- .sm_plot_smoothing_data(part, NULL, NULL, NULL, NULL)
  left_out <- !outside$marks$fitted
  expect_true(any(left_out) && !all(left_out))
  expect_equal(outside$marks$original[left_out], outside$marks$smoothed[left_out])
  expect_match(outside$caption, "left out of the variance model", fixed = TRUE)
  expect_error(
    sm_plot_smoothing(part, "S003"), "entered the variance model",
    class = "sitemix_error_plot_data_unavailable"
  )

  arcsine <- sm_smooth_variance(plot_estimates(family = "binomial", indicator = "frpm"))
  transformed <- .sm_plot_smoothing_data(arcsine, "S001", NULL, NULL, NULL)
  expect_equal(transformed$marks$original, 1 / 6)
  expect_match(transformed$x_name, "arcsine scale", fixed = TRUE)
})

test_that("a figure of smoothed values does not depend on spare columns", {
  est <- plot_estimates(family = "binomial", indicator = "frpm", vst = "none")
  replaced <- sm_smooth_variance(est, overwrite = TRUE)
  whole <- .sm_plot_smoothing_data(replaced, "S001", NULL, NULL, NULL)
  expect_equal(whole$marks$original, 100 * est$se[est$site_id == "S001"])
  for (column in c("se_pre_smoothing", "var_method_smoothed")) {
    less <- replaced[setdiff(names(replaced), column)]
    expect_s3_class(less, "sitemix_estimates")
    expect_identical(.sm_plot_smoothing_data(less, "S001", NULL, NULL, NULL), whole)
    expect_match(
      estimates_data(less, "S001", scale = "estimate_scale")$caption, "are smoothed values",
      fixed = TRUE
    )
  }
  # Without the column of smoothed values there is nothing to compare, but
  # `se` still holds what the model returned.
  core <- replaced[setdiff(names(replaced), "se_smoothed")]
  expect_error(sm_plot_smoothing(core), "no smoothed standard errors")
  expect_identical(unique(.sm_plot_smoothed_rows(core, "se")), "yes")
})

test_that("a second fit is compared with the values it was given", {
  est <- plot_estimates(family = "binomial", indicator = "frpm", vst = "none")
  first <- sm_smooth_variance(est, scope = "tier2", min_rows = 20, overwrite = TRUE)
  second <- sm_smooth_variance(first)
  shown <- .sm_plot_smoothing_data(second, "S013", NULL, NULL, NULL)
  at <- which(est$site_id == "S013")
  expect_equal(shown$marks$original, 100 * first$se[at])
  expect_equal(shown$marks$smoothed, 100 * second$se_smoothed[at])
  expect_match(shown$x_name, "before the latest fit", fixed = TRUE)
  expect_match(.sm_plot_smoothing_data(first, NULL, NULL, NULL, NULL)$x_name, "Original", fixed = TRUE)
  again <- sm_smooth_variance(first, overwrite = TRUE)
  expect_equal(.sm_plot_smoothing_data(again, "S013", NULL, NULL, NULL), shown)
})

test_that("only the rows of the latest fit are drawn as fitted", {
  est <- plot_estimates(family = "binomial", indicator = "frpm", vst = "none")
  first <- sm_smooth_variance(est, overwrite = TRUE)
  tier2 <- est$n >= 11 & est$n <= 29
  for (overwrite in c(FALSE, TRUE)) {
    second <- sm_smooth_variance(first, scope = "tier2", min_rows = 20, overwrite = overwrite)
    shown <- .sm_plot_smoothing_data(second, NULL, NULL, NULL, NULL)
    expect_identical(sum(shown$marks$count[shown$marks$fitted]), sum(tier2))
    expect_identical(sum(shown$marks$count[!shown$marks$fitted]), sum(!tier2))
    # S001 has nine students, so the second fit left it out.
    expect_error(sm_plot_smoothing(second, "S001"), "entered the variance model")
    expect_error(
      sm_plot_smoothing(second[second$site_id == "S001", ]), "entered the variance model"
    )
    # The rows stay matched after sorting and filtering.
    sorted <- second[order(-second$n), ]
    sorted <- sorted[sorted$site_id == "S013", ]
    expect_equal(
      .sm_plot_smoothing_data(sorted, NULL, NULL, NULL, NULL)$marks,
      .sm_plot_smoothing_data(second, "S013", NULL, NULL, NULL)$marks
    )
  }
})

test_that("smoothed values must match the record of the fit", {
  logit <- plot_estimates(family = "binomial", indicator = "frpm", vst = "logit") |>
    sm_smooth_variance()
  logit$se_raw_smoothed <- logit$se_smoothed
  settings <- attr(logit, "smoothing")
  settings$target_column <- "se_raw_smoothed"
  attr(logit, "smoothing") <- settings
  expect_error(
    sm_plot_smoothing(logit), "does not match the columns",
    class = "sitemix_error_plot_data_unavailable"
  )
})

test_that("a standard error of zero stays outside the variance model", {
  est <- plot_estimates(
    family = "binomial", indicator = "tanf", vst = "none", boundary_method = "none"
  )
  fit <- sm_smooth_variance(est, min_rows = 10)
  shown <- .sm_plot_smoothing_data(fit, NULL, NULL, NULL, NULL)
  zero <- shown$marks$original == 0
  expect_identical(shown$marks$smoothed[zero], 0)
  expect_false(shown$marks$fitted[zero])
  expect_identical(shown$marks$count[zero], sum(est$se == 0))
  expect_match(shown$caption, paste(sum(est$se == 0), "standard errors are 0 and cannot enter"), fixed = TRUE)
})

test_that("a plot of smoothing needs a completed fit", {
  est <- plot_estimates(family = "binomial", indicator = "frpm", vst = "none")
  data <- "sitemix_error_plot_data_unavailable"
  expect_error(sm_plot_smoothing(est), "no smoothed standard errors", class = data)
  few <- suppressWarnings(sm_smooth_variance(est[1:2, ]))
  expect_error(sm_plot_smoothing(few), "not fitted", class = data)
})

test_that("the ends of each line follow from the two published counts", {
  pair <- published_pair()
  est <- suppressWarnings(sm_estimate_from_aggregates(
    pair, family = "multivariate", sampling_relation = "same_units", vjt = TRUE
  ))
  envelope <- sm_frechet_envelope(est, population_regime = "d1a")
  shown <- .sm_plot_frechet_data(envelope, NULL, NULL, NULL, NULL)
  n <- pair$n_jt
  first <- pair$c_jt_frpm / n
  second <- pair$c_jt_snap / n
  expect_equal(shown$marks$lower, (pmax(0, first + second - 1) - first * second) / n)
  expect_equal(shown$marks$upper, (pmin(first, second) - first * second) / n)
  expect_identical(shown$subtitle, "frpm and snap, 2024")
  expect_identical(shown$row_title, "50 sites, by site ID")
  expect_match(shown$caption, "describe the same students", fixed = TRUE)

  few <- .sm_plot_frechet_data(envelope, c("S031", "S001"), NULL, NULL, NULL)
  expect_identical(few$row_labels, c("S031 (n = 12)", "S001 (n = 9)"))
  expect_equal(few$marks$lower[2], -2 / 729)
  expect_equal(few$marks$upper[2], 7 / 729)
  selection <- "sitemix_error_invalid_plot_selection"
  expect_error(sm_plot_frechet(envelope, "S999"), class = selection)
  expect_error(sm_plot_frechet(envelope, indicator = "frpm"), "two indicators", class = selection)
  expect_error(sm_plot_frechet(est), class = "sitemix_error_input_class")
})

test_that("an altered table of ranges is refused", {
  # The same check as in summary().
  object <- "sitemix_error_frechet_envelope_missing"
  same <- suppressWarnings(sm_estimate_from_aggregates(
    published_pair(), family = "multivariate", sampling_relation = "same_units", vjt = TRUE
  ))
  envelope <- sm_frechet_envelope(same, population_regime = "d1a")
  changed <- function(change) {
    envelope$raw_pairwise_intervals <- change(envelope$raw_pairwise_intervals)
    envelope
  }
  expect_error(sm_plot_frechet(changed(function(ranges) rbind(ranges, ranges[1, ]))), class = object)
  expect_error(sm_plot_frechet(changed(function(ranges) {
    ranges$pairwise_covariance_lower <- ranges$pairwise_correlation_lower
    ranges
  })), class = object)
  expect_error(sm_plot_frechet(changed(function(ranges) {
    ranges[names(ranges) != "pairwise_covariance_upper"]
  })), class = object)
})

test_that("the figure uses pairwise ranges and not the adjusted matrices", {
  est <- suppressWarnings(sm_estimate_from_aggregates(
    published_pair(c("frpm", "snap", "wic")),
    family = "multivariate", sampling_relation = "same_units", vjt = TRUE
  ))
  envelope <- suppressWarnings(sm_frechet_envelope(est, population_regime = "d1a"))
  shown <- .sm_plot_frechet_data(envelope, "S001", NULL, NULL, NULL)
  expect_identical(shown$pair_names, c("frpm and snap", "frpm and wic", "snap and wic"))
  # One, two and one of the nine students at S001.
  p <- c(1, 2, 1) / 9
  lower <- function(i, j) (max(0, p[i] + p[j] - 1) - p[i] * p[j]) / 9
  expect_equal(shown$marks$lower, c(lower(1, 2), lower(1, 3), lower(2, 3)))
  one <- .sm_plot_frechet_data(envelope, "S001", NULL, c("wic", "frpm"), NULL)
  expect_identical(one$pair_names, "frpm and wic")
})

test_that("counts of different students give a sensitivity range", {
  table <- data.frame(
    site_id = rep(c("A", "B"), each = 2), year = 2024L, indicator = rep(c("a", "b"), 2),
    c_jt = c(5L, 5L, 0L, 4L), n_jt = c(10L, 15L, 8L, 20L)
  )
  est <- suppressWarnings(sm_estimate_from_aggregates(
    table, family = "multivariate", sampling_relation = "different_units", vjt = TRUE
  ))
  envelope <- suppressWarnings(sm_frechet_envelope(est, population_regime = "d1b"))
  shown <- .sm_plot_frechet_data(envelope, NULL, NULL, NULL, NULL)
  expect_false(shown$same)
  p <- c(1 / 2, 1 / 3)
  se <- sqrt(p * (1 - p) / c(10, 15))
  correlation <- (c(max(0, sum(p) - 1), min(p)) - prod(p)) / prod(sqrt(p * (1 - p)))
  expect_equal(c(shown$marks$lower[1], shown$marks$upper[1]), prod(se) * correlation)
  expect_equal(c(shown$marks$lower[2], shown$marks$upper[2]), c(0, 0))
  expect_identical(shown$row_labels, c("A", "B"))
  expect_match(shown$x_name, "Sensitivity range", fixed = TRUE)
  expect_match(shown$caption, "not a bound", fixed = TRUE)
  expect_match(shown$caption, "undefined, and 0 is used", fixed = TRUE)
})

test_that("the source of each SE column follows the fits that replaced it", {
  est <- plot_estimates(family = "binomial", indicator = "frpm", vst = "none")
  model <- log_var ~ log_n
  first <- suppressWarnings(sm_smooth_variance(
    est, scale = "se_raw", scope = "tier2", min_rows = 20, overwrite = TRUE, formula = model
  ))
  second <- sm_smooth_variance(first)
  replaced <- second$se_raw != est$se_raw
  expect_identical(sum(replaced), 27L)
  # The record does not say how many times `se_raw` was replaced. A value equal
  # to the original one may have been replaced by the same number or not at all.
  expect_identical(.sm_plot_smoothed_rows(first, "se_raw"), ifelse(replaced, "yes", "same"))
  whole <- suppressWarnings(sm_smooth_variance(est, scale = "se_raw", overwrite = TRUE))
  part <- suppressWarnings(sm_smooth_variance(
    whole, scale = "se_raw", scope = "tier2", min_rows = 20, overwrite = TRUE, formula = model
  ))
  later <- list(first, second, sm_smooth_variance(whole), part)
  for (fit in later) {
    source <- .sm_plot_smoothed_rows(fit, "se_raw")
    expect_setequal(source, c("yes", "same"))
    expect_identical(fit$se_raw[source == "same"], est$se_raw[source == "same"])
    caption <- se_data(fit)$caption
    expect_match(caption, paste("at least", sum(source == "yes"), "of the 50"), fixed = TRUE)
    expect_match(caption, "The others equal the original values", fixed = TRUE)
    expect_match(estimates_data(fit)$caption, "Open symbols: standard errors equal to the", fixed = TRUE)
  }
  # The same holds for a few sites taken from the result.
  third <- suppressWarnings(sm_smooth_variance(
    sm_smooth_variance(whole, overwrite = TRUE),
    scale = "se_raw", scope = "tier2", min_rows = 20, overwrite = TRUE, formula = model
  ))
  changed <- third$se_raw != est$se_raw
  equal_site <- est$site_id[!changed][1L]
  two <- c(est$site_id[changed][1L], equal_site)
  taken <- third[third$site_id %in% two, ]
  expect_identical(se_data(taken)$caption, se_data(third, two)$caption)
  expect_match(se_data(taken)$caption, "at least 1 of the 2", fixed = TRUE)
  # If all of them equal the original values, the note says only that.
  expect_identical(
    se_data(third, equal_site)$caption, "The standard errors shown equal the original values, before smoothing."
  )
  # The model can return the values it was given.
  expect_true(any(whole$se_raw == est$se_raw))
  expect_identical(unique(.sm_plot_smoothed_rows(whole, "se_raw")), "yes")
  shown <- .sm_plot_smoothing_data(second, NULL, NULL, NULL, NULL)
  expect_match(shown$alt, "against those before the latest fit", fixed = TRUE)
  expect_match(.sm_plot_smoothing_data(first, NULL, NULL, NULL, NULL)$alt, "against the original ones", fixed = TRUE)
})

test_that("the smoothed column must be the one the model wrote", {
  est <- plot_estimates(family = "binomial", indicator = "frpm", vst = "none")
  fit <- sm_smooth_variance(est)
  attr(fit, "smoothing")$target_column <- "se"
  expect_error(sm_plot_smoothing(fit), "does not match the columns")
  # So must the other settings that decide what the figure shows.
  fit <- sm_smooth_variance(est, overwrite = TRUE)
  attr(fit, "smoothing")$overwrite <- FALSE
  expect_error(sm_plot_smoothing(fit), "does not match the columns")
  fit <- sm_smooth_variance(est, scope = "tier2", min_rows = 20)
  left_out <- which(est$site_id == "S001")
  expect_false(left_out %in% attr(fit, "smoothing")$eligible_rows)
  attr(fit, "smoothing")$eligible_rows[1L] <- left_out
  expect_error(sm_plot_smoothing(fit), "does not match the columns")
  # After an earlier fit, every row has a label. The rule for the model still tells.
  twice <- sm_smooth_variance(
    sm_smooth_variance(est, overwrite = TRUE), scope = "tier2", min_rows = 20, formula = log_var ~ 1
  )
  expect_gt(nrow(.sm_plot_smoothing_data(twice, NULL, NULL, NULL, NULL)$marks), 0L)
  changed <- added <- twice
  attr(changed, "smoothing")$eligible_rows[1L] <- left_out
  expect_error(sm_plot_smoothing(changed), "does not match the columns")
  attr(added, "smoothing")$eligible_rows <- c(left_out, attr(twice, "smoothing")$eligible_rows)
  expect_error(sm_plot_smoothing(added), "does not match the columns")
  # So it does if the model returned the values it was given.
  equal <- twice
  attr(equal, "smoothing")$eligible_rows <- c(left_out, attr(twice, "smoothing")$eligible_rows[-1L])
  agrees <- function(x, before, after) {
    columns <- list(column = "se", record = .sm_estimate_record(x), before = before, after = after)
    .sm_smoothing_settings_agree(x, columns)
  }
  expect_false(agrees(equal, before = equal$se, after = equal$se))
  expect_true(agrees(twice, before = twice$se, after = twice$se))
  # The summary of the fit keeps the scope as well.
  wider <- twice
  attr(wider, "smoothing")$scope <- "all"
  attr(wider, "smoothing")$eligible_rows <- which(est$se > 0)
  expect_false(agrees(wider, before = est$se, after = est$se))
  # If the rule itself was changed in both records, the label or the value of a
  # row shows it.
  set_scope <- function(fit, scope, rows) {
    attr(fit, "smoothing")$scope <- attr(fit, "smoother_fit_summary")$scope <- scope
    attr(fit, "smoothing")$eligible_rows <- which(rows)
    fit
  }
  part <- sm_smooth_variance(est, scope = "tier2", min_rows = 20)
  expect_error(sm_plot_smoothing(set_scope(part, "all", est$se > 0)), "does not match the columns")
  whole <- sm_smooth_variance(est, formula = log_var ~ 1)
  expect_error(sm_plot_smoothing(set_scope(whole, "tier2", est$n %in% 11:29)), "does not match the columns")
  # The form in which `overwrite` was given does not matter.
  expect_equal(
    .sm_plot_smoothing_data(sm_smooth_variance(est, overwrite = matrix(TRUE)), NULL, NULL, NULL, NULL)$marks,
    .sm_plot_smoothing_data(sm_smooth_variance(est, overwrite = TRUE), NULL, NULL, NULL, NULL)$marks
  )
  named <- sm_smooth_variance(est, scale = c(raw = "se_raw"), formula = log_var ~ log_n)
  plain <- sm_smooth_variance(est, scale = "se_raw", formula = log_var ~ log_n)
  expect_equal(
    .sm_plot_smoothing_data(named, NULL, NULL, NULL, NULL)$marks,
    .sm_plot_smoothing_data(plain, NULL, NULL, NULL, NULL)$marks
  )
})

test_that("two reasons for a range of zero are matched to their sites", {
  words <- .sm_plot_frechet_words(FALSE, data.frame(
    site_id = c("A", "B", "C"), year = 2024L,
    pairwise_covariance_lower = c(0, 0, -1), pairwise_covariance_upper = c(0, 0, 1),
    pairwise_correlation_lower = c(NA, -0.5, -0.5)
  ))$notes
  expect_true(any(grepl("A single point (A): a proportion is 0% or 100%.", words, fixed = TRUE)))
  expect_true(any(grepl("A single point (B): one of the standard errors is 0.", words, fixed = TRUE)))
})

test_that("one site over several years is not counted as several sites", {
  words <- .sm_plot_frechet_words(FALSE, data.frame(
    site_id = "A", year = 2021:2025, indicator_1 = "a", indicator_2 = "b",
    pairwise_covariance_lower = 0, pairwise_covariance_upper = 0,
    pairwise_correlation_lower = c(NA, NA, NA, NA, -0.5)
  ))$notes
  expect_true(any(grepl("A single point (4 site-years): a proportion is 0% or 100%.", words, fixed = TRUE)))
  expect_true(any(grepl("A single point (A, 2025): one of the standard errors is 0.", words, fixed = TRUE)))
})

test_that("two reasons for a range of zero at one site are matched to their pairs", {
  table <- data.frame(
    site_id = "A", year = 2024L, indicator = c("a", "b", "c"), c_jt = c(0L, 5L, 10L), n_jt = c(8L, 10L, 20L)
  )
  est <- suppressWarnings(sm_estimate_from_aggregates(
    table, family = "multivariate", sampling_relation = "different_units", fpc = 20, vjt = TRUE
  ))
  envelope <- suppressWarnings(sm_frechet_envelope(est, population_regime = "d1b"))
  caption <- .sm_plot_frechet_data(envelope, NULL, NULL, NULL, NULL)$caption
  expect_match(caption, "A single point (A, a and b; A, a and c): a proportion is 0% or 100%.", fixed = TRUE)
  expect_match(caption, "A single point (A, b and c): one of the standard errors is 0.", fixed = TRUE)
  # More than three are counted, and they are ranges at one site.
  table <- rbind(table, data.frame(site_id = "A", year = 2024L, indicator = "d", c_jt = 0L, n_jt = 12L))
  est <- suppressWarnings(sm_estimate_from_aggregates(
    table, family = "multivariate", sampling_relation = "different_units", fpc = 20, vjt = TRUE
  ))
  envelope <- suppressWarnings(sm_frechet_envelope(est, population_regime = "d1b"))
  caption <- .sm_plot_frechet_data(envelope, NULL, NULL, NULL, NULL)$caption
  expect_match(caption, "A single point (5 ranges): a proportion is 0% or 100%.", fixed = TRUE)
})

test_that("pairs of indicators keep distinct names", {
  expect_identical(.sm_plot_pair_names("a", "b"), "a and b")
  expect_identical(
    .sm_plot_pair_names(c("a", "a and b"), c("b and c", "c")),
    c("\"a\" and \"b and c\"", "\"a and b\" and \"c\"")
  )
})

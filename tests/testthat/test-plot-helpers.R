frpm_2024 <- function(...) {
  sm_estimate(plot_students(), family = "binomial", indicator = "frpm", ...)
}

test_that("a missing or old ggplot2 gives an installation message", {
  local_mocked_bindings(.sm_plot_ggplot2_version = function() NULL)
  error <- expect_error(
    .sm_plot_require_ggplot2("sm_plot_estimates"),
    class = "sitemix_error_plot_ggplot2_unavailable"
  )
  expect_s3_class(error, "sitemix_error_argument")
  expect_match(conditionMessage(error), "`sm_plot_estimates()` needs the ggplot2 package", fixed = TRUE)
  expect_match(conditionMessage(error), "install.packages", fixed = TRUE)
  expect_match(conditionMessage(error), "not installed", fixed = TRUE)

  local_mocked_bindings(.sm_plot_ggplot2_version = function() package_version("3.3.6"))
  expect_error(
    .sm_plot_require_ggplot2("sm_plot_se"), "3.3.6",
    class = "sitemix_error_plot_ggplot2_unavailable"
  )
  local_mocked_bindings(.sm_plot_ggplot2_version = function() package_version("3.4.0"))
  expect_true(.sm_plot_require_ggplot2("sm_plot_se"))
})

test_that("values are selected exactly and in the order supplied", {
  expect_identical(.sm_plot_select(c("b", "a", "b"), NULL, "site_id"), c("a", "b"))
  expect_identical(.sm_plot_select(c("b", "a"), NULL, "site_id", sorted = FALSE), c("b", "a"))
  expect_identical(.sm_plot_select(c("1", "01", "001"), c("01", "1"), "site_id"), c("01", "1"))
  expect_identical(.sm_plot_select(2021:2024, c("2024", "2022"), "year"), c(2024L, 2022L))
  expect_error(
    .sm_plot_select(c("S001", "S002"), c("S001", "S00"), "site_id"), "S00",
    class = "sitemix_error_invalid_plot_selection"
  )
  for (value in list(character(), NA_character_, list("a"))) {
    expect_error(
      .sm_plot_select(c("a", "b"), value, "site_id"),
      class = "sitemix_error_invalid_plot_selection"
    )
  }
})

test_that("a value named by the reader cannot disappear", {
  est <- sm_estimate(plot_students(2023:2024), family = "binomial", indicator = "frpm")
  est <- est[!(est$site_id == "S031" & est$year == 2023L), ]
  selection <- "sitemix_error_invalid_plot_selection"
  expect_error(
    .sm_plot_chosen_rows(est, c("S001", "S031"), 2023, NULL), "S031", class = selection
  )
  expect_error(.sm_plot_chosen_rows(est, "S031", c(2023, 2024), NULL), "2023", class = selection)
  expect_error(.sm_plot_chosen_rows(est, "S031", 2023, NULL), "combination", class = selection)
  # Without `year`, a site may lack some of the years.
  expect_identical(est$year[.sm_plot_chosen_rows(est, "S031", NULL, NULL)$keep], 2024L)
})

test_that("options are checked before anything is drawn", {
  option <- "sitemix_error_invalid_plot_option"
  expect_identical(.sm_plot_choice(c("both", "se"), c("both", "se"), "show"), "both")
  expect_identical(.sm_plot_choice(c(a = "se"), c("both", "se"), "show"), "se")
  expect_error(.sm_plot_choice("s", c("both", "se"), "show"), class = option)
  expect_true(.sm_plot_flag(TRUE, "se_bars"))
  expect_null(.sm_plot_flag(NULL, "show_names", automatic = TRUE))
  for (value in list(NA, "yes", c(TRUE, FALSE), NULL)) {
    expect_error(.sm_plot_flag(value, "se_bars"), class = option)
  }
  expect_identical(.sm_plot_count(3, "digits", most = 6L), 3L)
  for (value in list(0, 1.5, Inf, NA_real_, "3", 1:2, 7)) {
    expect_error(.sm_plot_count(value, "digits", most = 6L), class = option)
  }
  expect_error(.sm_plot_check_bars(TRUE, "se"), class = option)
  expect_true(.sm_plot_check_bars(TRUE, "both"))
})

test_that("only estimates that keep their design are accepted", {
  est <- frpm_2024()
  expect_true(.sm_plot_validate_x(est))
  expect_error(.sm_plot_validate_x(as.data.frame(est)), class = "sitemix_error_input_class")
  expect_error(
    .sm_plot_validate_x(est[0, ]), class = "sitemix_error_invalid_plot_selection"
  )
})

test_that("percent and transformed values use matching columns", {
  est <- frpm_2024()
  percent <- .sm_plot_estimate_table(est, c("S037", "S001"), NULL, NULL, "percent")
  at <- match(c("S037", "S001"), est$site_id)
  expect_identical(percent$rows$site_id, c("S037", "S001"))
  expect_equal(percent$rows$estimate, 100 * est$theta_raw[at])
  expect_equal(percent$rows$se, 100 * est$se_raw[at])
  expect_identical(percent$rows$n, est$n[at])
  expect_identical(
    unname(percent$names), c("Estimate (%)", "Standard error (percentage points)")
  )
  arcsine <- .sm_plot_estimate_table(est, c("S037", "S001"), NULL, NULL, "estimate_scale")
  expect_equal(arcsine$rows$estimate, est$theta_hat[at])
  expect_equal(arcsine$rows$se, est$se[at])
  expect_identical(
    unname(arcsine$names), c("Estimate (arcsine scale)", "Standard error (arcsine scale)")
  )
  # The table is plain: no design, student counts or other sites.
  expect_setequal(names(attributes(percent$rows)), c("names", "row.names", "class"))
  expect_false(any(grepl("S002", unlist(percent))))
})

test_that("numbers are rounded without turning into 0 or 100", {
  value <- c(0, 0.04, 0.05, 0.051, 58.333, 99.94, 99.95, 99.96, 100)
  expect_identical(
    .sm_plot_number(value, "percent"),
    c("0.0", "<0.1", "<0.1", "0.1", "58.3", "99.9", ">99.9", ">99.9", "100.0")
  )
  expect_identical(.sm_plot_number(c(0, 0.0005, 0.9995, 1), "none"), c("0.000", "<0.001", ">0.999", "1.000"))
  expect_identical(.sm_plot_number(c(-2.0794, -0.0004, 1.2), "logit"), c("-2.079", ">-0.001", "1.200"))
})

test_that("notes describe the standard errors that are drawn", {
  rows <- function(se, boundary = FALSE, census = FALSE, smoothed = "") {
    data.frame(
      site_id = LETTERS[seq_along(se)], year = 2024L, indicator = "p",
      se = se, boundary = boundary, census = census, smoothed = smoothed
    )
  }
  expect_null(.sm_plot_se_notes(rows(5), "percent"))
  expect_match(.sm_plot_se_notes(rows(0, census = TRUE), "percent"), "every student")
  expect_match(.sm_plot_se_notes(rows(0, boundary = TRUE), "percent"), "gives 0 there")
  expect_match(.sm_plot_se_notes(rows(8, boundary = TRUE), "percent"), "boundary adjustment")
  expect_null(.sm_plot_se_notes(rows(0.1, boundary = TRUE), "arcsine"))
  expect_null(.sm_plot_se_notes(rows(NA_real_, smoothed = "yes"), "percent"))
  expect_match(.sm_plot_se_notes(rows(5, smoothed = "no"), "percent"), "before smoothing")
  expect_match(.sm_plot_se_notes(rows(c(5, 6), smoothed = c("yes", "")), "none"), "1 of the 2")
  mixed <- .sm_plot_se_notes(rows(rep(0, 6), boundary = TRUE, census = c(TRUE, rep(FALSE, 5))), "percent")
  expect_match(mixed[1], "0 (A): every student", fixed = TRUE)
  expect_match(mixed[2], "(5 estimates): the formula", fixed = TRUE)
  expect_match(.sm_plot_bars_note(-3, 12, "percent"), "below 0%")
  expect_no_match(.sm_plot_bars_note(3, 12, "percent"), "below 0%")
  expect_match(.sm_plot_withheld_note(1L), "1 estimate is not shown")
  expect_match(.sm_plot_withheld_note(2L), "2 estimates are not shown")
  expect_null(.sm_plot_withheld_note(0L))
})

test_that("0% and 100% are recognized from the proportion", {
  est <- frpm_2024()
  changed <- est
  changed$flag_zero_cell <- !est$flag_zero_cell
  whole <- .sm_plot_estimate_table(est, NULL, NULL, NULL, "percent")$rows
  expect_identical(whole$boundary, est$theta_raw %in% c(0, 1))
  expect_identical(.sm_plot_estimate_table(changed, NULL, NULL, NULL, "percent")$rows, whole)
})

test_that("the source of each standard error follows the smoothing record", {
  est <- frpm_2024(vst = "none")
  only_se <- sm_smooth_variance(est, scope = "tier2", min_rows = 20, overwrite = TRUE)
  fitted <- only_se$var_method_smoothed != est$var_method
  expect_gt(sum(fitted), 0L)
  expect_lt(sum(fitted), nrow(est))
  expect_identical(.sm_plot_smoothed_rows(est, "se"), rep("", nrow(est)))
  expect_identical(.sm_plot_smoothed_rows(only_se, "se"), ifelse(fitted, "yes", ""))
  expect_identical(.sm_plot_smoothed_rows(only_se, "se_raw"), ifelse(fitted, "no", ""))
  kept <- sm_smooth_variance(est)
  expect_identical(unique(.sm_plot_smoothed_rows(kept, "se")), "no")
  # Some values come from the first model, and the second one changed none.
  table <- .sm_plot_estimate_table(sm_smooth_variance(only_se), NULL, NULL, NULL, "estimate_scale")
  mixed <- paste(.sm_plot_se_notes(table$rows, table$scale), collapse = " ")
  expect_match(mixed, "27 of the 50 standard errors shown.", fixed = TRUE)
  expect_match(mixed, "The others are the original values", fixed = TRUE)
  expect_no_match(mixed, "The standard errors shown are the original", fixed = TRUE)
  both <- suppressWarnings(sm_smooth_variance(est, scale = "se_raw", overwrite = TRUE))
  expect_identical(unique(.sm_plot_smoothed_rows(both, "se")), "yes")
  expect_identical(unique(.sm_plot_smoothed_rows(both, "se_raw")), "yes")
})

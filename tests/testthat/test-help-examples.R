# Two checks that the help example of sm_estimate_from_aggregates() used to
# show its readers.

test_that("published totals give the same rates in wide and long form", {
  counts <- readRDS(system.file("extdata", "prek_sim_counts.rds", package = "sitemix"))
  wide <- counts[counts$year == 2024, c("site_id", "year", "n_jt", "c_jt_frpm", "c_jt_snap")]
  meals <- sm_estimate_from_aggregates(wide, "binomial", indicator = "frpm")

  ids <- wide[c("site_id", "year", "n_jt")]
  long <- rbind(
    data.frame(ids, indicator = "meals", c_jt = wide$c_jt_frpm),
    data.frame(ids, indicator = "snap", c_jt = wide$c_jt_snap)
  )
  chosen <- long[long$indicator == "meals", ]
  est <- sm_estimate_from_aggregates(chosen, "binomial", indicator = "frpm")

  expect_length(est$theta_raw, 50L)
  expect_identical(est$theta_raw, meals$theta_raw)
})

test_that("an asterisk marks the one suppressed count", {
  published <- data.frame(
    site_id = c("S", "T", "U"), year = 2024L, indicator = "a",
    cases = c(1L, 2L, NA_integer_), total = 10L, flag = c("", "", "*")
  )
  rates <- sm_estimate_from_aggregates(
    published, "binomial",
    numerator_col = "cases", denominator_col = "total",
    suppression_col = "flag", suppression_flag_value = "*"
  )
  expect_identical(sum(rates$flag_suppressed), 1L)
  expect_identical(rates$site_id[rates$flag_suppressed], "U")
})

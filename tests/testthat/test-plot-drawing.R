# Finished figures: positions on the panels, text, and saved files.

drawn_y <- function(plot, layer) {
  labels <- plot_built(plot)$layout$panel_params[[1L]]$y$get_labels()
  labels[as.integer(layer$y)]
}

test_that("estimates and standard errors are drawn in the same row", {
  skip_if_not_installed("ggplot2", "3.4.0")
  est <- plot_estimates(family = "binomial", indicator = "frpm")
  sites <- c("S031", "S037", "S001")
  plot <- sm_plot_estimates(est, site_id = sites)
  expect_s3_class(plot, "ggplot")
  points <- plot_layer(plot, "GeomPoint")
  at <- match(sites, est$site_id)
  estimate <- points[points$quantity == "estimate", ]
  se <- points[points$quantity == "se", ]
  expect_equal(estimate$x, 100 * est$theta_raw[at])
  expect_equal(se$x, 100 * est$se_raw[at])
  expect_identical(estimate$y, se$y)
  # The first site is at the top.
  expect_identical(as.integer(estimate$y), 3:1)
  expect_identical(
    drawn_y(plot, estimate), c("S031 (n = 12)", "S037 (n = 36)", "S001 (n = 9)")
  )
  # The percent axis runs from 0 to 100. The SE axis starts at 0.
  expect_identical(plot_axis_breaks(plot, 1L), c(0, 25, 50, 75, 100))
  expect_identical(plot_axis_breaks(plot, 2L)[1L], 0)
  expect_plot_saves(plot)
})

test_that("a named choice draws the same figure as a plain one", {
  skip_if_not_installed("ggplot2", "3.4.0")
  est <- plot_estimates(year = 2021:2025, family = "binomial", indicator = "frpm")
  for (scale in c("percent", "estimate_scale")) {
    named <- c(choice = scale)
    pairs <- list(
      list(sm_plot_estimates(est, "S001", scale = named), sm_plot_estimates(est, "S001", scale = scale)),
      list(sm_plot_se(est, year = 2024, scale = named), sm_plot_se(est, year = 2024, scale = scale)),
      list(sm_plot_trends(est, "S001", scale = named), sm_plot_trends(est, "S001", scale = scale))
    )
    for (pair in pairs) {
      expect_identical(plot_built(pair[[1L]])$data, plot_built(pair[[2L]])$data)
      expect_identical(pair[[1L]]$labels, pair[[2L]]$labels)
    }
  }
  plain <- plot_layer(sm_plot_estimates(est, "S001", scale = "percent"), "GeomText")$label
  for (same in list(I(c(choice = "percent")), matrix("percent"))) {
    expect_identical(plot_layer(sm_plot_estimates(est, "S001", scale = same), "GeomText")$label, plain)
  }
})

test_that("a standard error equal to the original one has an open symbol", {
  skip_if_not_installed("ggplot2", "3.4.0")
  est <- plot_estimates(family = "binomial", indicator = "frpm")
  first <- suppressWarnings(sm_smooth_variance(est, scale = "se_raw", overwrite = TRUE))
  plot <- sm_plot_estimates(sm_smooth_variance(first), show = "se")
  equal <- first$se_raw == est$se_raw
  points <- plot_layer(plot, "GeomPoint")
  expect_length(unique(points$shape), 2L)
  expect_identical(sum(points$shape == 21), sum(equal))
  expect_gt(sum(equal), 0L)
  expect_match(plot_note(plot), "Open symbols: standard errors equal to the original ones.", fixed = TRUE)
})

test_that("a withheld count is marked in both panels", {
  skip_if_not_installed("ggplot2", "3.4.0")
  table <- data.frame(
    site_id = c("A", "B", "C"), year = 2024L, indicator = "p", c_jt = c(1L, 2L, NA), n_jt = 12L
  )
  for (vst in c("none", "logit")) {
    est <- suppressWarnings(sm_estimate_from_aggregates(table, family = "binomial", vst = vst))
    for (bars in c(FALSE, TRUE)) {
      plot <- sm_plot_estimates(est, scale = "estimate_scale", se_bars = bars)
      text <- plot_layer(plot, "GeomText")
      text <- text[text$label == "withheld", ]
      expect_identical(as.character(text$quantity), c("estimate", "se"))
      expect_identical(drawn_y(plot, text), rep("C (n = 12)", 2L))
      # The word starts at zero. A logit axis need not contain zero, so there
      # the word starts at the left end and has the whole panel to itself.
      range <- plot_built(plot)$layout$panel_params[[1L]]$x.range
      place <- (text$x[1L] - range[1L]) / diff(range)
      if (vst == "logit") expect_lt(place, 0.1) else expect_identical(text$x[1L], 0)
      expect_identical(text$x[2L], 0)
      expect_identical(text$hjust, c(0, 0))
    }
  }
})

test_that("each indicator has its own rows", {
  skip_if_not_installed("ggplot2", "3.4.0")
  est <- plot_estimates(
    family = "multivariate", indicators = c("frpm", "snap"), vjt = FALSE
  )
  plot <- sm_plot_estimates(est, c("S001", "S031"), indicator = c("snap", "frpm"), se_bars = TRUE)
  points <- plot_layer(plot, "GeomPoint")
  expect_identical(levels(points$indicator), c("snap", "frpm"))
  for (name in c("snap", "frpm")) {
    rows <- est[est$indicator == name & est$site_id %in% c("S001", "S031"), ]
    shown <- points$indicator == name & points$quantity == "estimate"
    expect_equal(points$x[shown], 100 * rows$theta_raw)
  }
  bars <- plot_layer(plot, "GeomSegment")
  bars <- bars[!is.na(bars$x) & bars$indicator == "snap", ]
  rows <- est[est$indicator == "snap" & est$site_id %in% c("S001", "S031"), ]
  expect_equal((bars$xend - bars$x) / 2, 100 * rows$se_raw)
  expect_plot_saves(plot)
})

test_that("a returned plot can be changed like any other", {
  skip_if_not_installed("ggplot2", "3.4.0")
  est <- plot_estimates(family = "binomial", indicator = "frpm")
  plot <- sm_plot_estimates(est, site_id = c("S001", "S031"))
  changed <- plot + ggplot2::labs(subtitle = "Two sites") + ggplot2::theme_bw()
  expect_identical(changed$labels$subtitle, "Two sites")
  expect_equal(plot_layer(changed, "GeomPoint")$x, plot_layer(plot, "GeomPoint")$x)
  expect_plot_saves(changed)
})

test_that("plots do not carry the other sites or the source attributes", {
  skip_if_not_installed("ggplot2", "3.4.0")
  est <- sm_estimate(plot_students_marked(2021:2025), family = "binomial", indicator = "frpm")
  attr(est, "note") <- "SOURCE-ATTRIBUTE"
  before <- est
  sites <- c("S001", "S031")
  hidden <- c("LEFT-OUT-SITE", "SOURCE-ATTRIBUTE")
  expect_plot_omits(sm_plot_estimates(est, sites, year = 2024), hidden)
  expect_plot_omits(sm_plot_se(est, sites, year = 2024, label_sites = "S001"), hidden)
  expect_plot_omits(sm_plot_trends(est, sites, se_bars = TRUE), hidden)
  expect_identical(est, before)

  # Without names, the names of the sites shown stay out as well.
  one_year <- est[est$year == 2024L, ]
  expect_plot_omits(sm_plot_estimates(one_year, show_names = FALSE), hidden)
  expect_plot_omits(sm_plot_se(one_year), hidden)
})

test_that("plots do not carry the numbers behind a withheld row", {
  skip_if_not_installed("ggplot2", "3.4.0")
  bound <- 654321987L
  size <- 543219876L
  table <- data.frame(
    site_id = c("A", "B", "C", "D"), indicator = "p", c_jt = c(3L, 5L, NA, NA),
    n_jt = c(12L, 10L, NA, size), suppression_flag = c(FALSE, FALSE, TRUE, TRUE)
  )
  table <- rbind(cbind(table, year = 2023L), cbind(table, year = 2024L))
  est <- suppressWarnings(sm_estimate_from_aggregates(
    table, family = "binomial", suppression = "upper_bound",
    suppression_sensitivity_acknowledge = TRUE, min_n = 987654321L,
    suppressed_n_strategy = "worst_case_bound", suppressed_n_bound = bound
  ))
  expect_true(bound %in% est$n)
  expect_true(size %in% est$sensitivity_n)
  # The size of D is published, so it may appear only if D is drawn. The bound
  # for C is an assumption of the analyst and never appears.
  for (sites in list(c("A", "B"), c("A", "C"))) {
    expect_plot_omits(sm_plot_estimates(est, sites), c(bound, size))
    expect_plot_omits(sm_plot_se(est, sites), c(bound, size))
    expect_plot_omits(sm_plot_trends(est, sites), c(bound, size))
  }
})

test_that("standard errors are drawn against the number of students", {
  skip_if_not_installed("ggplot2", "3.4.0")
  est <- plot_estimates(family = "binomial", indicator = "frpm")
  plot <- sm_plot_se(est, label_sites = c("S001", "S037"))
  layers <- plot_layer(plot, "GeomPoint")
  points <- layers[[1L]]
  expect_setequal(
    paste(points$x, signif(points$y, 8)), paste(est$n, signif(100 * est$se_raw, 8))
  )
  expect_identical(plot_axis_breaks(plot)[1L], 0)
  expect_true(all(plot_axis_breaks(plot) %% 1 == 0))
  labels <- plot_layer(plot, "GeomText")
  at <- match(trimws(labels$label), est$site_id)
  expect_identical(sort(est$site_id[at]), c("S001", "S037"))
  expect_equal(labels$y, 100 * est$se_raw[at])
  # A labelled symbol keeps the colour of its group.
  ring <- layers[[2L]]
  symbol <- layers[[3L]]
  expect_identical(ring[c("x", "y")], symbol[c("x", "y")])
  same <- match(paste(symbol$x, symbol$y), paste(points$x, points$y))
  expect_identical(symbol$colour, points$colour[same])
  expect_plot_saves(plot)
})

test_that("symbol area follows the number of sites at a point", {
  skip_if_not_installed("ggplot2", "3.4.0")
  est <- plot_estimates(family = "binomial", indicator = "tanf")
  plot <- sm_plot_se(est, scale = "estimate_scale", label_sites = "S012")
  points <- plot_layer(plot, "GeomPoint")[[1L]]
  shown <- .sm_plot_se_data(
    .sm_plot_estimate_table(est, NULL, NULL, NULL, "estimate_scale"), "S012"
  )$marks
  expect_equal(points$size^2 / points$size[1]^2, shown$count / shown$count[1])
  # Open symbols for 0% and 100%. A dot is added where only some are.
  expect_identical(points$fill == "white", shown$boundary != "none")
  # A name says how many other sites share its symbol.
  at <- which(startsWith(shown$label, "S012"))
  expect_identical(shown$label[at], paste0("S012 (+", shown$count[at] - 1L, ")"))
  expect_match(plot_layer(plot, "GeomText")$label, "S012 (+", fixed = TRUE)
  dots <- plot_layer(plot, "GeomPoint")[[4L]]
  expect_identical(nrow(dots), sum(shown$boundary == "some"))
  expect_plot_saves(plot)
})

test_that("each site has its own panel of years", {
  skip_if_not_installed("ggplot2", "3.4.0")
  est <- plot_estimates(
    year = 2021:2025, sites = few_sites,
    family = "multivariate", indicators = c("frpm", "snap"), vjt = FALSE
  )
  sites <- c("S031", "S001")
  plot <- sm_plot_trends(est, site_id = sites, indicator = c("snap", "frpm"), se_bars = TRUE)
  points <- plot_layer(plot, "GeomPoint")
  expect_identical(levels(points$site_id), sites)
  for (site in sites) {
    rows <- est[est$site_id == site & est$indicator == "snap", ]
    shown <- points$site_id == site & points$colour == .sm_plot_colours[["blue"]]
    expect_equal(points$y[shown & points$quantity == "estimate"], 100 * rows$theta_raw)
    expect_equal(points$y[shown & points$quantity == "se"], 100 * rows$se_raw)
    # The two indicators stand slightly to each side of the year.
    expect_identical(round(points$x[shown & points$quantity == "se"]), as.numeric(rows$year))
  }
  bars <- plot_layer(plot, "GeomLinerange")
  expect_equal(sum(bars$ymax - bars$ymin, na.rm = TRUE), 2 * 100 * sum(est$se_raw[est$site_id %in% sites]))
  # The middle of each bar is the estimate drawn at the same place.
  place <- function(table) paste(table$site_id, table$quantity, table$colour, signif(table$x, 8))
  bars <- bars[!is.na(bars$ymin), ]
  expect_equal((bars$ymin + bars$ymax) / 2, points$y[match(place(bars), place(points))])
  expect_plot_saves(plot)

  # Every line ends at the next point of the same site, indicator and panel.
  expect_joined <- function(plot) {
    points <- plot_layer(plot, "GeomPoint")
    lines <- plot_layer(plot, "GeomSegment")
    lines <- lines[!is.na(lines$xend), ]
    key <- function(table) paste(table$site_id, table$quantity, table$colour)
    for (i in seq_len(nrow(lines))) {
      later <- points[key(points) == key(lines)[i] & points$x > lines$x[i] + 0.5, ]
      later <- later[which.min(later$x), ]
      expect_equal(c(lines$xend[i], lines$yend[i]), c(later$x, later$y))
    }
    expect_gt(length(unique(lines$yend)), 1L)
    nrow(lines)
  }
  # Two sites, two indicators, two quantities and four steps.
  expect_identical(expect_joined(plot), 32L)

  gap <- est[!(est$site_id == "S031" & est$year == 2023L), ]
  expect_identical(expect_joined(sm_plot_trends(gap, sites, indicator = "frpm", show = "se")), 6L)
  lines <- plot_layer(sm_plot_trends(gap, sites, indicator = "frpm", show = "se"), "GeomSegment")
  lines <- lines[!is.na(lines$xend), ]
  expect_true(all(lines$xend - lines$x == 1))
  expect_identical(as.vector(table(lines$site_id)[sites]), c(2L, 4L))
})

test_that("the covariance matrix reads like a table", {
  skip_if_not_installed("ggplot2", "3.4.0")
  est <- sm_estimate(
    plot_students_marked(), family = "multivariate", indicators = c("frpm", "snap", "wic"), vjt = TRUE
  )
  plot <- sm_plot_covariance(est, site_id = "S001")
  text <- plot_layer(plot, "GeomText")
  matrix <- as.matrix(est$V[[which(est$site_id == "S001")[1L]]])
  # The first indicator is in the top row and in the left column.
  shown <- matrix(NA_character_, 3, 3)
  shown[cbind(4L - as.integer(text$y), as.integer(text$x))] <- text$label
  expect_identical(as.vector(shown), formatC(as.vector(matrix), digits = 3, format = "fg", flag = "#"))
  # One color for each sign, equally strong for equal sizes.
  fill <- grDevices::col2rgb(plot_layer(plot, "GeomTile")$fill)
  value <- matrix[cbind(4L - as.integer(text$y), as.integer(text$x))]
  expect_true(all(fill["blue", value > 0] > fill["red", value > 0]))
  expect_true(all(fill["blue", value < 0] < fill["red", value < 0]))
  expect_plot_saves(plot)
  expect_plot_omits(plot, "LEFT-OUT-SITE")
})

test_that("smoothed standard errors are drawn against the originals", {
  skip_if_not_installed("ggplot2", "3.4.0")
  est <- sm_estimate(plot_students_marked(), family = "binomial", indicator = "frpm", vst = "none")
  smoothed <- sm_smooth_variance(est)
  plot <- sm_plot_smoothing(smoothed, label_sites = "S003")
  points <- plot_layer(plot, "GeomPoint")[[1L]]
  # Each original value stays with its own smoothed value.
  expect_setequal(
    paste(signif(points$x, 8), signif(points$y, 8)),
    paste(signif(100 * est$se, 8), signif(100 * smoothed$se_smoothed, 8))
  )
  line <- plot_layer(plot, "GeomAbline")
  expect_identical(unique(c(line$slope, 1)), 1)
  expect_identical(unique(c(line$intercept, 0)), 0)
  label <- plot_layer(plot, "GeomText")
  at <- match("S003", est$site_id)
  expect_equal(c(label$x, label$y), 100 * c(est$se[at], smoothed$se_smoothed[at]))
  # Equal axes, so that the dashed line has a slope of 45 degrees.
  range <- plot_built(plot)$layout$panel_params[[1L]]
  expect_equal(range$x.range, range$y.range)
  expect_plot_saves(plot)
  expect_plot_omits(sm_plot_smoothing(smoothed, c("S001", "S003")), "LEFT-OUT-SITE")
})

test_that("site names appear for up to 30 rows, counting stacked panels", {
  skip_if_not_installed("ggplot2", "3.4.0")
  envelope <- function(indicators, sites) {
    table <- expand.grid(site_id = sprintf("S%02d", seq_len(sites)), indicator = letters[seq_len(indicators)])
    table[] <- lapply(table, as.character)
    table <- cbind(table, year = 2024L, c_jt = 4L + seq_len(nrow(table)) %% 9L, n_jt = 20L)
    est <- suppressWarnings(sm_estimate_from_aggregates(
      table, family = "multivariate", sampling_relation = "same_units", vjt = TRUE
    ))
    suppressWarnings(sm_frechet_envelope(est, population_regime = "d1a"))
  }
  panels <- function(plot) plot_built(plot)$layout$layout
  # Ten pairs fill four rows of three panels, so seven sites make 28 rows.
  few <- sm_plot_frechet(envelope(5L, 7L))
  expect_identical(c(max(panels(few)$ROW), max(panels(few)$COL)), c(4L, 3L))
  expect_false(is.null(few$scales$get_scales("y")$breaks))
  expect_null(sm_plot_frechet(envelope(5L, 8L))$scales$get_scales("y")$breaks)
  expect_identical(max(panels(sm_plot_frechet(envelope(3L, 4L)))$COL), 3L)
})

test_that("bounds and sensitivity ranges look different", {
  skip_if_not_installed("ggplot2", "3.4.0")
  table <- data.frame(
    site_id = rep(c("A", "LEFT-OUT-SITE"), each = 2), year = 2024L, indicator = rep(c("a", "b"), 2),
    c_jt = c(3L, 6L, 2L, 5L), n_jt = 12L
  )
  envelope <- function(relation, regime) {
    est <- suppressWarnings(sm_estimate_from_aggregates(
      table, family = "multivariate", sampling_relation = relation, vjt = TRUE
    ))
    suppressWarnings(sm_frechet_envelope(est, population_regime = regime))
  }
  same <- sm_plot_frechet(envelope("same_units", "d1a"), "A")
  different <- sm_plot_frechet(envelope("different_units", "d1b"), "A")
  line <- plot_layer(same, "GeomSegment")
  # Nobody up to three students can be in both groups.
  expect_equal(c(line$x, line$xend), c(0 - 1 / 8, 1 / 4 - 1 / 8) / 12)
  other <- plot_layer(different, "GeomSegment")
  expect_false(line$colour == other$colour)
  expect_false(line$linetype == other$linetype)
  expect_equal(plot_layer(same, "GeomVline")$xintercept, 0)
  for (plot in list(same, different)) {
    line <- plot_layer(plot, "GeomSegment")
    expect_equal(sort(plot_layer(plot, "GeomPoint")$x), c(line$x, line$xend))
    expect_plot_saves(plot)
    expect_plot_omits(plot, "LEFT-OUT-SITE")
  }
})

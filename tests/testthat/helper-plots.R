# Tools for the tests of sm_plot_*().

plot_students <- function(year = 2024L) {
  records <- prek_sim
  records[records$year %in% year, , drop = FALSE]
}

# The same records with one site renamed. An attribute of the estimates, such as
# `student_counts`, or an unused matrix would bring the new name into a plot.
plot_students_marked <- function(year = 2024L) {
  records <- plot_students(year)
  records$site_id[records$site_id == "S002"] <- "LEFT-OUT-SITE"
  records
}

# Estimates from those records. Many tests start from the same estimates, so each
# set is calculated once and kept. `sites` limits the records to a few sites.
plot_estimates <- local({
  kept <- list()
  function(..., year = 2024L, sites = NULL) {
    key <- paste(deparse(list(year, sites, ...)), collapse = " ")
    if (is.null(kept[[key]])) {
      records <- plot_students(year)
      if (!is.null(sites)) records <- records[records$site_id %in% sites, , drop = FALSE]
      kept[[key]] <<- sm_estimate(records, ...)
    }
    kept[[key]]
  }
})

few_sites <- c("S001", "S002", "S031", "S050")

# The built plot. A test often reads several layers of one plot, so the last plot
# is built only once. Nothing is opened on screen and no file is left behind.
plot_built <- local({
  last <- NULL
  function(plot) {
    if (is.null(last) || !identical(last$plot, plot)) {
      grDevices::pdf(NULL)
      on.exit(grDevices::dev.off(), add = TRUE)
      last <<- list(plot = plot, built = ggplot2::ggplot_build(plot))
    }
    last$built
  }
})

# Values drawn by one layer, with the panel each belongs to.
plot_layer <- function(plot, geom) {
  built <- plot_built(plot)
  is_geom <- vapply(plot$layers, function(layer) inherits(layer$geom, geom), logical(1))
  panels <- built$layout$layout
  keep <- setdiff(names(panels), c("PANEL", "ROW", "COL", "SCALE_X", "SCALE_Y", "COORD"))
  tables <- lapply(built$data[is_geom], function(data) {
    cbind(data, panels[match(data$PANEL, panels$PANEL), keep, drop = FALSE])
  })
  if (length(tables) == 1L) tables[[1L]] else tables
}

plot_axis_breaks <- function(plot, panel = 1L) {
  axis <- plot_built(plot)$layout$panel_params[[panel]]$x
  marks <- axis$breaks
  marks[!is.na(marks)]
}

plot_note <- function(plot) {
  if (is.null(plot$labels$caption)) "" else plot$labels$caption
}

# Write the plot to both formats. The open devices, options, random seed and
# working directory must be the same afterwards.
expect_plot_saves <- function(plot, width = 7, height = 4.5) {
  folder <- withr::local_tempdir()
  before <- list(
    devices = grDevices::dev.list(), options = options(), here = dir(),
    theme = ggplot2::theme_get(), seed = globalenv()$.Random.seed
  )
  png <- file.path(folder, "plot.png")
  pdf <- file.path(folder, "plot.pdf")
  grDevices::png(png, width = width, height = height, units = "in", res = 72)
  print(plot)
  grDevices::dev.off()
  grDevices::pdf(pdf, width = width, height = height)
  print(plot)
  grDevices::dev.off()
  after <- list(
    devices = grDevices::dev.list(), options = options(), here = dir(),
    theme = ggplot2::theme_get(), seed = globalenv()$.Random.seed
  )
  testthat::expect_identical(readBin(png, "raw", 4L), as.raw(c(0x89, 0x50, 0x4e, 0x47)))
  testthat::expect_identical(readBin(pdf, "raw", 4L), charToRaw("%PDF"))
  testthat::expect_gt(file.size(png), 2000)
  testthat::expect_identical(after, before)
}

# Text that must not travel with a plot the reader shares. Search for data and
# not for the names of attributes. If the package keeps its source, as it does
# when coverage is measured, those names are in the functions of the plot.
expect_plot_omits <- function(plot, text) {
  held <- serialize(list(plot, plot_built(plot)$data), NULL)
  for (one in text) {
    # A number can be stored as an integer or as a double.
    looks <- if (is.character(one)) {
      list(charToRaw(one))
    } else {
      list(
        utils::tail(serialize(as.integer(one), NULL), 4L),
        utils::tail(serialize(as.numeric(one), NULL), 8L)
      )
    }
    found <- vapply(looks, function(look) length(grepRaw(look, held, fixed = TRUE)) > 0L, logical(1))
    testthat::expect_false(any(found), label = paste0("the plot holds \"", one, "\""))
  }
}

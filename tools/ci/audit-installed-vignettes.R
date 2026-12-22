#!/usr/bin/env Rscript
# Run from the repository root. Arguments: installed library directory, TSV path.
# Each child starts without sitemix attached, as a reader would.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(2L, 5L))
lib <- normalizePath(args[[1L]], mustWork = TRUE)
.libPaths(c(lib, .libPaths()))
pkg <- normalizePath(file.path(lib, "sitemix"), mustWork = TRUE)
stopifnot(identical(normalizePath(find.package("sitemix")), pkg))
doc <- file.path(pkg, "doc")
source("tools/ci/audit-vignette-reproducibility.R", local = TRUE)

if (length(args) == 2L) {
  expected <- sub("[.]Rmd$", ".html", .vignette_expected_files)
  files <- list.files(doc, pattern = "^[am][0-9].*[.]html$")
  stopifnot(setequal(files, expected))
  vignette_check_software_citation(lib, doc, "vignettes/references.bib")
  # Each call that draws must leave a figure with a text alternative in the page.
  for (page in files) {
    script <- readLines(file.path(doc, sub("[.]html$", ".R", page)), warn = FALSE)
    draws <- sum(grepl("(^|[^[:alnum:]_.])(sm_plot_[a-z]+|ggplot)\\(", sub("#.*", "", script)))
    figures <- xml2::xml_find_all(xml2::read_html(file.path(doc, page)), "//img[starts-with(@src, 'data:image/')]")
    if (length(figures) < draws) {
      stop(page, ": ", draws, " plot calls but ", length(figures), " figures.", call. = FALSE)
    }
    if (any(!nzchar(trimws(xml2::xml_attr(figures, "alt", default = ""))))) {
      stop(page, ": a figure has no alternative text.", call. = FALSE)
    }
  }
  # This warning appears once per session, and R CMD build knits all vignettes in
  # one session. These articles discuss it, so each page must show it.
  for (page in grep("^(a5|a7|m5|m7|m8)-", files, value = TRUE)) {
    text <- xml2::xml_text(xml2::read_html(file.path(doc, page)))
    if (!grepl("Working-independence default selected", text, fixed = TRUE)) {
      stop(page, ": the warning about working independence is missing.", call. = FALSE)
    }
  }
  destination <- args[[2L]]
  dir.create(dirname(destination), recursive = TRUE, showWarnings = FALSE)
  if (file.exists(destination)) stop("Choose a new reader log.", call. = FALSE)
  jobs <- expand.grid(
    file = expected, mode = c("visible", "companion"),
    profile = c("default", "strict", "abort", "strict-abort"),
    stringsAsFactors = FALSE
  )
  run_one <- function(index) {
    job <- jobs[index, ]
    path <- tempfile("reader-", fileext = ".tsv")
    on.exit(unlink(path))
    status <- system2(
      file.path(R.home("bin"), "Rscript"),
      c("--vanilla", "tools/ci/audit-installed-vignettes.R",
        shQuote(lib), shQuote(path), job$file, job$mode, job$profile)
    )
    if (status != 0L || !file.exists(path)) stop("Reader failed to run: ", job$file, call. = FALSE)
    utils::read.delim(
      path, stringsAsFactors = FALSE, na.strings = character(),
      colClasses = c(warnings = "character", termination = "character")
    )
  }
  results <- do.call(rbind, parallel::mclapply(
    seq_len(nrow(jobs)), run_one, mc.preschedule = FALSE,
    mc.cores = if (.Platform$OS.type == "windows") 1L else 3L
  ))
  utils::write.table(results, destination, sep = "\t", quote = TRUE, row.names = FALSE)
  print(table(results$profile, results$mode, results$passed))
  stopifnot(
    nrow(results) == nrow(jobs), all(results$passed),
    identical(results$file, jobs$file), identical(results$mode, jobs$mode),
    identical(results$profile, jobs$profile)
  )
  quit(save = "no")
}

file <- args[[3L]]
mode <- args[[4L]]
profile <- args[[5L]]
target <- file.path(doc, file)
expected <- vignette_expected_warning(sub("[.]html$", ".Rmd", file))
abort <- grepl("abort", profile)
directory <- tempfile("vignette-reader-")
dir.create(directory)
setwd(directory)
stopifnot(!"package:sitemix" %in% search())
if (mode == "visible") {
  nodes <- xml2::xml_find_all(xml2::read_html(target), "//pre/code")
  blocks <- xml2::xml_text(nodes)
} else {
  blocks <- paste(readLines(sub("[.]html$", ".R", target), warn = FALSE), collapse = "\n")
}
# Installation belongs to a separate procedure. Fail closed if a new article
# adds such a command to reader-facing code.
blocked <- paste0(
  "\\b(install[._][[:alnum:]_.]*|download[.]file|pak|system2?|url|",
  "GET|gh|source|shell|browseURL)\\s*\\("
)
stopifnot(length(blocks) > 0L, !any(grepl(blocked, blocks, perl = TRUE)))
expressions <- lapply(blocks, function(block) parse(text = block, keep.source = FALSE))
# Every exported script must be usable without the vignette builder.
if (mode == "companion") {
  stopifnot(
    !any(grepl("knitr::", blocks, fixed = TRUE)),
    identical(expressions[[1L]][[1L]], quote(library(sitemix)))
  )
}
total <- sum(lengths(expressions))
stopifnot(total > 1L)
if (grepl("strict", profile)) {
  options(warn = 2L, sitemix.vignette.warning_observations = list(reader = 42L))
}
state <- function() {
  keys <- c("warn", "sitemix.vignette.warning_observations")
  options()[intersect(keys, names(options()))]
}
before <- state()
scope <- new.env(parent = globalenv())
seen <- character()
completed <- 0L
position <- 0L
failure <- tryCatch({
  invisible(utils::capture.output(suppressMessages(withCallingHandlers({
    for (position in seq_along(expressions)) {
      for (expr in expressions[[position]]) {
        out <- withVisible(eval(expr, envir = scope))
        if (out$visible) print(out$value)
        completed <- completed + 1L
        if (abort && completed == ceiling(total / 2)) stop("reader-interrupt", call. = FALSE)
      }
    }
  }, warning = function(w) {
    seen <<- c(seen, class(w)[[1L]])
    if (!nzchar(expected) || !inherits(w, expected)) stop(conditionMessage(w), call. = FALSE)
    invokeRestart("muffleWarning")
  }))))
  ""
}, error = function(e) conditionMessage(e))
after <- state()
origin <- if ("sitemix" %in% loadedNamespaces()) {
  normalizePath(getNamespaceInfo("sitemix", "path"))
} else {
  ""
}
passed <- identical(before, after) &&
  identical(origin, pkg) &&
  if (abort) {
    identical(failure, "reader-interrupt") && completed == ceiling(total / 2)
  } else {
    !nzchar(failure) && completed == total && identical(seen, expected[nzchar(expected)])
  }
row <- data.frame(
  file, mode, profile, pid = Sys.getpid(), library = pkg, loaded = origin,
  blocks = length(blocks), position, total, completed,
  warn_before = before$warn, warn_after = after$warn,
  observed_before = length(before) == 2L, observed_after = length(after) == 2L,
  options_identical = identical(before, after), warnings = paste(seen, collapse = ","),
  termination = gsub("[\t\r\n]", " ", failure), passed
)
utils::write.table(row, args[[2L]], sep = "\t", quote = TRUE, row.names = FALSE)

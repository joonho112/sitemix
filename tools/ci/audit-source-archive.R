#!/usr/bin/env Rscript

# Check the full R CMD build output before running submission checks. Read
# inventories from the checkout, since they must not ship in the archive.
archive_paths <- function(root) {
  read_inventory <- function(name) {
    path <- file.path(root, "tests/testthat/_data/test-architecture", name)
    rows <- utils::read.csv(path, stringsAsFactors = FALSE)
    if (!nrow(rows) || is.null(rows$path) || anyNA(rows$path) ||
          any(!nzchar(rows$path)) || anyDuplicated(rows$path)) {
      stop("Empty, invalid or duplicate inventory paths in ", name, call. = FALSE)
    }
    rows
  }
  sources <- function(folder, pattern) {
    files <- list.files(file.path(root, folder), pattern = pattern)
    if (!length(files)) stop("Missing source files in ", folder, call. = FALSE)
    file.path(folder, files)
  }

  tests <- read_inventory("test-file-taxonomy.csv")$path
  if (!setequal(tests, sources("tests/testthat", "^test-.*[.]R$"))) {
    stop("Test taxonomy differs from source test files.", call. = FALSE)
  }
  fixtures <- read_inventory("fixture-provenance.csv")
  private <- startsWith(fixtures$path, "tests/testthat/_data/test-architecture/") |
    startsWith(fixtures$path, "tests/testthat/_data/smoothing/")
  public <- fixtures$path[!private]
  data_files <- c(
    "data/prek_sim.rda", "inst/extdata/prek_sim_counts.rds",
    "inst/extdata/prek_sim_design.txt", "inst/extdata/prek_sim.csv"
  )
  test_data <- "^tests/testthat/(_snaps|_data/(api|regression|conditions|dispatch))/"
  if (!all(data_files %in% public) || !all(grepl(test_data, setdiff(public, data_files)))) {
    stop("Unexpected public fixture path.", call. = FALSE)
  }

  # The README shows local figures. Each one must ship, and nothing else.
  readme <- readLines(file.path(root, "README.md"), warn = FALSE)
  shown <- unlist(regmatches(readme, gregexpr("(?<=src=\")(?!https?:)[^\"]+", readme, perl = TRUE)))
  figures <- sources("man/figures", ".")
  if (!setequal(figures, shown)) stop("README figures differ from man/figures.", call. = FALSE)

  vignettes <- sources("vignettes", "[.]Rmd$")
  required <- c(
    "DESCRIPTION", "NAMESPACE", "LICENSE", "NEWS.md", "README.md",
    "inst/CITATION", "inst/WORDLIST", "inst/hex/sitemix-hex.svg", "inst/scripts/build-prek-sim.R",
    "tests/minimal-smoke.R", "tests/testthat.R", sources("tests/testthat", "^helper-.*[.]R$"),
    tests, public, sources("R", "[.]R$"), sources("man", "[.]Rd$"), figures,
    vignettes, sources("vignettes", "[.]bib$|[.]csl$")
  )
  if (!all(file.exists(file.path(root, required)))) {
    stop("Missing required source file in checkout.", call. = FALSE)
  }
  stems <- tools::file_path_sans_ext(basename(vignettes))
  docs <- file.path("inst/doc", paste0(rep(stems, each = 3L), c(".Rmd", ".R", ".html")))
  c(required, docs, "build/vignette.rds")
}

audit_source_archive <- function(root, archive) {
  required <- file.path("sitemix", archive_paths(root))
  # R may generate the partial help database depending on the Rd content.
  allowed <- c(required, "sitemix/build/partial.rdb")
  directories <- unique(dirname(allowed))
  while (!all(dirname(directories) %in% c(".", directories))) {
    directories <- union(directories, setdiff(dirname(directories), "."))
  }
  members <- utils::untar(archive, list = TRUE, tar = "internal")
  if (anyDuplicated(members)) stop("Duplicate source archive entries.", call. = FALSE)
  unexpected <- setdiff(members, c(allowed, paste0(directories, "/")))
  missing <- setdiff(required, members)
  if (length(unexpected) || length(missing)) {
    stop(
      "Source archive differs from the distribution inventory.",
      if (length(unexpected)) paste0("\nUnexpected: ", paste(unexpected, collapse = ", ")),
      if (length(missing)) paste0("\nMissing: ", paste(missing, collapse = ", ")),
      call. = FALSE
    )
  }
  cat("Archive contents verified.", sum(!endsWith(members, "/")), "files,",
      sum(startsWith(members, "sitemix/tests/testthat/test-")), "test files.\n")
  invisible(TRUE)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) != 2L) {
    stop("Usage: Rscript audit-source-archive.R <source-directory> <archive.tar.gz>", call. = FALSE)
  }
  audit_source_archive(args[[1L]], args[[2L]])
}

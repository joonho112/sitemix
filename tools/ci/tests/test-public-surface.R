# The list of public functions is kept in several files. They must agree.
public_surface <- function(root = testthat::test_path("..", "..", "..")) {
  audit <- new.env()
  # Read the lists without running the audit.
  for (e in parse(file.path(root, "tools/ci/audit-documentation-qa.R"), keep.source = FALSE)) {
    named <- is.call(e) && identical(e[[1L]], as.name("<-")) && is.name(e[[2L]])
    if (named && startsWith(as.character(e[[2L]]), ".documentation_qa_")) eval(e, audit)
  }
  budget <- utils::read.csv(file.path(root, "tools/gates/documentation-qa-budget.csv"))
  threshold <- function(metric) as.integer(budget$threshold[budget$metric == metric])
  exports <- grep("^export\\(", readLines(file.path(root, "NAMESPACE")), value = TRUE)
  signatures <- utils::read.csv(
    file.path(root, "tests/testthat/_data/api/public-signature-lifecycle.csv")
  )
  # Read the site index as text, because the minimal checks do not install yaml.
  site <- readLines(file.path(root, "_pkgdown.yml"))
  keys <- c(grep("^[a-z]", site), length(site) + 1L)
  start <- which(site == "reference:")
  index <- site[seq(start, min(keys[keys > start]) - 1L)]
  list(
    exports = sort(gsub("^export\\(|\\)$", "", exports)),
    signatures = sort(signatures$entrypoint[grepl("^stable_", signatures$surface_status)]),
    help = sort(sub("[.]Rd$", "", list.files(file.path(root, "man"), "[.]Rd$"))),
    audited_help = sort(audit$.documentation_qa_reference_topics),
    site_index = sort(sub("^  - ", "", grep("^  - [[:alnum:]_-]+$", index, value = TRUE))),
    pages = length(audit$.documentation_qa_required_pages),
    expected_pages = threshold("required_site_pages"),
    expected_help = threshold("rd_files")
  )
}

test_that("public functions, help pages and the site index list the same names", {
  surface <- public_surface()
  expect_identical(surface$signatures, surface$exports)
  expect_identical(surface$audited_help, surface$help)
  expect_identical(surface$site_index, surface$help)
  # Every function has its own page. The package and the data have one each.
  expect_setequal(surface$help, c(surface$exports, "sitemix-package", "prek_sim"))
})

test_that("the expected numbers of pages follow from the lists", {
  surface <- public_surface()
  expect_identical(surface$expected_help, length(surface$help))
  expect_identical(surface$expected_pages, surface$pages)
  expect_identical(surface$pages, 23L + length(surface$help))
})

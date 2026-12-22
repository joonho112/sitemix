article_examples <- new.env(parent = globalenv())
sys.source(
  testthat::test_path("..", "audit-article-examples.R"),
  envir = article_examples
)

# A two-chunk article with one hidden setup chunk.
article_fixture <- function(code = "n <- c(12L, 36L)", checks) {
  folder <- tempfile("article-")
  dir.create(folder)
  article <- file.path(folder, "z1-example.Rmd")
  writeLines(c(
    "```{r setup, include = FALSE, purl = FALSE}", "stop(\"not for readers\")", "```",
    "Two sites.", "```{r counts}", code, "```",
    "```{r rates, fig.alt = \"text\"}", "rate <- c(7, 21) / n", "rate", "```"
  ), article)
  writeLines(checks, file.path(folder, "z1-example.R"))
  list(article = article, checks = file.path(folder, "z1-example.R"))
}

article_result <- function(..., perturb = FALSE) {
  files <- article_fixture(...)
  article_examples$article_run(files$article, files$checks, perturb)
}

article_fixture_register <- function(ids, kept_in = "article") {
  data.frame(id = ids, article = "z1", kept_in = kept_in, location = "rates", original = "")
}

good_checks <- c(
  "after(\"counts\", verify(\"z1-01-1.1\", !exists(\"rate\")))",
  "after(\"rates\", {",
  "  difference <- diff(rate)",
  "  verify(\"z1-02-1.1\", abs(difference) < 1e-12)",
  "  verify(\"z1-02-1.2\", n == c(12L, 36L))",
  "})"
)

test_that("article checks run after their chunk with the reader's objects", {
  results <- article_result(checks = good_checks)
  expect_identical(results$id, c("z1-01-1.1", "z1-02-1.1", "z1-02-1.2"))
  expect_true(all(results$passed))
  expect_length(
    article_examples$article_problems(results, article_fixture_register(results$id)), 0L
  )
})

test_that("a wrong value, an error and an empty condition are failures", {
  results <- article_result("n <- c(12L, 35L)", good_checks)
  expect_identical(results$passed, c(TRUE, FALSE, FALSE))
  broken <- article_result(checks = c(
    "after(\"rates\", verify(\"z1-02-1.1\", no_such_object == 1))",
    "after(\"rates\", verify(\"z1-02-1.2\", logical() == TRUE))",
    "after(\"rates\", verify(\"z1-02-1.3\", NA))"
  ))
  expect_false(any(broken$passed))
  expect_match(broken$message[[1L]], "no_such_object")
  problems <- article_examples$article_problems(broken, article_fixture_register(broken$id))
  expect_length(problems, 3L)
  expect_match(problems, "^Failed")
})

test_that("missing, repeated and unlisted conditions are reported", {
  results <- article_result(checks = good_checks)
  register <- article_fixture_register(c("z1-01-1.1", "z1-02-1.1", "z1-09-1.1"))
  problems <- article_examples$article_problems(results, register)
  expect_identical(problems, c("Not evaluated: z1-09-1.1", "Not listed: z1-02-1.2"))
  twice <- article_examples$article_problems(rbind(results, results[1L, ]), article_fixture_register(results$id))
  expect_identical(twice, "Evaluated twice: z1-01-1.1")
  listed <- article_fixture_register(results$id[c(1L, 1:3)])
  expect_identical(article_examples$article_problems(results, listed), "Listed twice: z1-01-1.1")
  wrong <- article_fixture_register(results$id, c("article", "article", "somewhere"))
  expect_match(article_examples$article_problems(results, wrong), "Unknown|Not listed")
})

test_that("a check cannot name a chunk that the article does not have", {
  expect_error(
    article_result(checks = "after(\"plot\", verify(\"z1-02-1.1\", TRUE))"), "Unknown chunk"
  )
  files <- article_fixture(checks = "")
  lines <- readLines(files$article)
  writeLines(sub("r rates, ", "r counts, ", lines), files$article)
  expect_error(article_examples$article_chunks(files$article), "own label")
  writeLines(sub("r rates, ", "r ", lines), files$article)
  expect_error(article_examples$article_chunks(files$article), "own label")
})

test_that("changing the objects shows whether a condition can fail", {
  results <- article_result(perturb = TRUE, checks = c(
    good_checks,
    "after(\"rates\", verify(\"z1-02-1.3\", length(rate) >= 0L))",
    "after(\"rates\", verify(\"z1-02-1.4\", is.list(list(n))))"
  ))
  expect_true(all(results$passed))
  expect_identical(results$can_fail, c(FALSE, TRUE, TRUE, FALSE, FALSE))
})

test_that("every listed condition is kept in one place that exists", {
  root <- testthat::test_path("..", "..", "..")
  register <- article_examples$article_register(root)
  expect_named(register, c("id", "article", "kept_in", "location", "original"))
  expect_identical(anyDuplicated(register$id), 0L)
  expect_true(all(register$kept_in %in% c("article", "test", "reader")))
  expect_length(article_examples$article_other_problems(root, register), 0L)
})

test_that("articles describe their figures and build without dplyr and ggplot2", {
  audit <- new.env(parent = globalenv())
  sys.source(testthat::test_path("..", "audit-vignette-reproducibility.R"), envir = audit)
  guard <- paste0(audit$.vignette_optional_package_guard, ",")
  figure <- c("```{r plot}", "#| fig.alt: Two sites", "sm_plot_se(est)", "```")
  expect_true(audit$vignette_optional_packages_guarded(c("```{r setup}", guard, "```", figure)))
  expect_false(audit$vignette_optional_packages_guarded(figure))
  expect_true(audit$vignette_optional_packages_guarded(c("`dplyr::filter()`", "```{r}", "1", "```")))
  expect_true(audit$vignette_figures_described(figure))
  expect_false(audit$vignette_figures_described(figure[-2L]))
})

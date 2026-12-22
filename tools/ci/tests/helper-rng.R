# Exercise a saved stream, including an audit that exits through an error.
expect_audit_rng_restored <- function(capture_state, restore_state) {
  outer <- capture_state()
  on.exit({
    do.call(RNGkind, unname(as.list(outer$kind)))
    if (outer$seed_exists) {
      assign(".Random.seed", outer$seed, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  }, add = TRUE)

  run_audit <- function(fail) {
    state <- capture_state()
    on.exit(restore_state(state), add = TRUE)
    set.seed(88L, kind = "Mersenne-Twister", normal.kind = "Inversion")
    if ("binom.kind" %in% names(formals(RNGkind))) {
      # Switch only for the restore test. Never draw from the legacy algorithm.
      suppressWarnings(do.call(RNGkind, list(binom.kind = "Buggy BTPE")))
    }
    if (fail) stop("controlled audit error", call. = FALSE)
    TRUE
  }

  for (seeded in c(TRUE, FALSE)) {
    for (fail in c(FALSE, TRUE)) {
      RNGkind("L'Ecuyer-CMRG", "Inversion", "Rejection")
      set.seed(981L)
      expected <- stats::runif(4L)
      set.seed(981L)
      if (!seeded) rm(".Random.seed", envir = .GlobalEnv)
      before <- capture_state()
      outcome <- tryCatch(run_audit(fail), error = conditionMessage)
      after <- capture_state()
      testthat::expect_identical(outcome, if (fail) "controlled audit error" else TRUE)
      testthat::expect_identical(after$kind, before$kind)
      testthat::expect_identical(after$seed_exists, seeded)
      testthat::expect_identical(after$seed, before$seed)
      if (seeded) testthat::expect_identical(stats::runif(4L), expected)
    }
  }
}

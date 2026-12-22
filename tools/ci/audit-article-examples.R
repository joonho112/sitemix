#!/usr/bin/env Rscript
# Run the code of each article as a reader would and check the values that the
# text relies on. The checks are kept here so that the articles show only the
# code a reader needs.
#
# From the repository root:
#   Rscript --vanilla tools/ci/audit-article-examples.R <library> [report.csv]
#   Rscript --vanilla tools/ci/audit-article-examples.R <library> [report.csv] --perturb
#
# tools/ci/article-checks/<article>.R holds calls to after(). The first
# argument is the label of a chunk and the second is a block of calls to
# verify(), each with an identifier and a condition. A block runs when that
# chunk has finished, with the objects a reader would have at that point.
# tools/gates/article-example-conditions.csv lists every identifier once and
# says where the condition is kept. With --perturb, each condition is evaluated
# again after changing the objects it uses, to show that it can fail.

article_chunks <- function(path) {
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  open <- grep("^```\\{r[^}]*\\}\\s*$", lines)
  chunks <- lapply(open, function(start) {
    end <- start + which(grepl("^```\\s*$", lines[-seq_len(start)]))[1L]
    header <- sub("^```\\{r\\s*(.*)\\}\\s*$", "\\1", lines[start])
    label <- trimws(sub(",.*$", "", header))
    code <- lines[seq_len(end - start - 1L) + start]
    # Chunk options can also be written as comments at the top of the chunk.
    code <- code[!grepl("^#\\|", code)]
    list(label = label, header = header, code = code)
  })
  labels <- vapply(chunks, `[[`, character(1), "label")
  if (anyDuplicated(labels) || any(!nzchar(labels)) || any(grepl("=", labels, fixed = TRUE))) {
    stop("Every chunk needs its own label: ", basename(path), call. = FALSE)
  }
  names(chunks) <- labels
  chunks
}

article_read_checks <- function(path, labels) {
  found <- new.env()
  found$blocks <- list()
  after <- function(label, code) {
    if (!is.character(label) || length(label) != 1L || !label %in% labels) {
      stop("Unknown chunk in ", basename(path), ": ", paste(label, collapse = ", "), call. = FALSE)
    }
    found$blocks[[label]] <- c(found$blocks[[label]], list(substitute(code)))
    invisible(NULL)
  }
  sys.source(path, envir = list2env(list(after = after), parent = baseenv()))
  found$blocks
}

article_holds <- function(value) {
  is.logical(value) && length(value) > 0L && !anyNA(value) && all(value)
}

# Several ways in which an object could be wrong.
article_perturb <- function(x) {
  leaf <- function(x, change) {
    if (is.null(x)) return(1)
    if (is.function(x) || is.environment(x) || is.language(x)) return(x)
    if (is.list(x)) {
      kept <- attributes(x)
      out <- lapply(unclass(x), leaf, change = change)
      attributes(out) <- kept
      return(out)
    }
    change(x)
  }
  shift <- function(x) {
    kept <- attributes(x)
    out <- if (is.factor(x) || is.character(x)) {
      paste0(as.character(x), "?")
    } else if (is.logical(x)) {
      ifelse(is.na(x), TRUE, !x)
    } else if (is.integer(x)) {
      ifelse(is.na(x), 1L, x + 1L)
    } else if (is.numeric(x)) {
      ifelse(is.na(x), 1, x + 1)
    } else {
      x
    }
    if (!is.factor(x)) attributes(out) <- kept
    out
  }
  stretch <- function(x) if (is.numeric(x)) x * seq(1.5, 2.5, length.out = max(length(x), 1L)) else x
  negate <- function(x) if (is.numeric(x)) -x - 1 else x
  blank <- function(x) {
    x[] <- NA
    x
  }
  shorter <- function(x) {
    if (is.data.frame(x) || is.matrix(x)) x[-1L, , drop = FALSE] else x[-1L]
  }
  reorder <- function(x) {
    if (is.data.frame(x) || is.matrix(x)) x[rev(seq_len(nrow(x))), , drop = FALSE] else rev(x)
  }
  rename <- function(x) {
    if (!is.null(names(x))) names(x) <- paste0(names(x), "?")
    if (is.matrix(x)) dimnames(x) <- NULL
    x
  }
  bare <- function(x) {
    x <- unclass(x)
    attributes(x) <- attributes(x)["names"]
    x
  }
  list(
    function(x) leaf(x, shift), function(x) leaf(x, stretch), function(x) leaf(x, negate),
    function(x) leaf(x, blank), shorter, reorder, rename, bare, function(x) NULL
  )
}

article_can_fail <- function(condition, frame, scope) {
  used <- all.vars(condition)
  for (name in used) {
    if (!exists(name, envir = frame, inherits = TRUE)) next
    original <- get(name, envir = frame, inherits = TRUE)
    if (is.function(original) || is.environment(original)) next
    for (change in article_perturb(original)) {
      altered <- suppressWarnings(tryCatch(change(original), error = identity))
      if (inherits(altered, "error") || identical(altered, original)) next
      trial <- new.env(parent = frame)
      assign(name, altered, envir = trial)
      value <- suppressWarnings(suppressMessages(
        tryCatch(eval(condition, trial), error = function(cnd) FALSE)
      ))
      if (!article_holds(value)) return(TRUE)
    }
  }
  FALSE
}

article_run <- function(article, checks, perturb = FALSE) {
  chunks <- article_chunks(article)
  blocks <- article_read_checks(checks, names(chunks))
  scope <- new.env(parent = globalenv())
  found <- new.env()
  found$records <- list()
  frame <- NULL
  verify <- function(id, condition) {
    condition <- substitute(condition)
    value <- tryCatch(eval(condition, frame), error = identity)
    failure <- if (inherits(value, "error")) conditionMessage(value) else ""
    found$records[[length(found$records) + 1L]] <- data.frame(
      id = id, chunk = current, passed = article_holds(value),
      can_fail = if (perturb) article_can_fail(condition, frame, scope) else NA,
      condition = paste(trimws(deparse(condition, width.cutoff = 500L)), collapse = " "),
      message = failure, stringsAsFactors = FALSE
    )
    invisible(NULL)
  }
  current <- ""
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  quiet <- function(code) {
    utils::capture.output(suppressWarnings(suppressMessages(code)))
    invisible(NULL)
  }
  for (chunk in chunks) {
    if (grepl("purl\\s*=\\s*FALSE|eval\\s*=\\s*FALSE", chunk$header)) next
    current <- chunk$label
    quiet(for (expression in parse(text = chunk$code, keep.source = FALSE)) {
      out <- withVisible(eval(expression, scope))
      if (out$visible) print(out$value)
    })
    for (block in blocks[[current]]) {
      frame <- new.env(parent = scope)
      frame$verify <- verify
      quiet(eval(block, frame))
    }
  }
  if (length(found$records)) {
    do.call(rbind, found$records)
  } else {
    data.frame(
      id = character(), chunk = character(), passed = logical(), can_fail = logical(),
      condition = character(), message = character(), stringsAsFactors = FALSE
    )
  }
}

article_register <- function(root) {
  utils::read.csv(
    file.path(root, "tools", "gates", "article-example-conditions.csv"),
    stringsAsFactors = FALSE, na.strings = character()
  )
}

# Compare the conditions that were evaluated with the register.
article_problems <- function(results, register) {
  expected <- register$id[register$kept_in == "article"]
  c(
    if (anyDuplicated(register$id)) paste("Listed twice:", register$id[duplicated(register$id)]),
    if (any(!register$kept_in %in% c("article", "test", "reader"))) {
      paste("Unknown `kept_in`:", register$id[!register$kept_in %in% c("article", "test", "reader")])
    },
    if (anyDuplicated(results$id)) paste("Evaluated twice:", results$id[duplicated(results$id)]),
    if (length(setdiff(expected, results$id))) {
      paste("Not evaluated:", setdiff(expected, results$id))
    },
    if (length(setdiff(results$id, expected))) paste("Not listed:", setdiff(results$id, expected)),
    if (any(!results$passed)) {
      paste0("Failed: ", results$id, " ", results$condition, " ", results$message)[!results$passed]
    }
  )
}

# A condition kept as a package test must name a test that exists. One left to
# the reader must name a chunk that still contains the code.
article_other_problems <- function(root, register) {
  tests <- register[register$kept_in == "test", , drop = FALSE]
  missing <- !vapply(seq_len(nrow(tests)), function(i) {
    place <- strsplit(tests$location[[i]], "::", fixed = TRUE)[[1L]]
    path <- file.path(root, "tests", "testthat", place[[1L]])
    length(place) == 2L && file.exists(path) &&
      any(grepl(paste0("test_that(\"", place[[2L]], "\""), readLines(path, warn = FALSE), fixed = TRUE))
  }, logical(1))
  readers <- register[register$kept_in == "reader", , drop = FALSE]
  lost <- !vapply(seq_len(nrow(readers)), function(i) {
    path <- list.files(file.path(root, "vignettes"), paste0("^", readers$article[[i]], "-.*[.]Rmd$"), full.names = TRUE)
    length(path) == 1L && readers$location[[i]] %in% names(article_chunks(path))
  }, logical(1))
  c(
    if (any(missing)) paste("No such test:", tests$id[missing], tests$location[missing]),
    if (any(lost)) paste("No such chunk:", readers$id[lost], readers$location[lost])
  )
}

article_main <- function(args) {
  perturb <- "--perturb" %in% args
  args <- setdiff(args, "--perturb")
  root <- normalizePath(".", mustWork = TRUE)
  stopifnot(file.exists(file.path(root, "DESCRIPTION")), length(args) %in% 1:3)
  library_path <- normalizePath(args[[1L]], mustWork = TRUE)
  .libPaths(c(library_path, .libPaths()))
  stopifnot(identical(dirname(find.package("sitemix")), library_path))
  files <- list.files(file.path(root, "tools", "ci", "article-checks"), "[.]R$", full.names = TRUE)
  sources <- file.path(root, "vignettes", sub("[.]R$", ".Rmd", basename(files)))
  if (any(!file.exists(sources))) stop("No article for: ", basename(files[!file.exists(sources)]), call. = FALSE)

  if (length(args) == 3L) {
    # One article in a fresh process.
    index <- match(args[[3L]], basename(files))
    stopifnot(!is.na(index))
    utils::write.csv(article_run(sources[[index]], files[[index]], perturb), args[[2L]], row.names = FALSE)
    return(0L)
  }

  results <- lapply(files, function(file) {
    path <- tempfile("article-", fileext = ".csv")
    on.exit(unlink(path))
    status <- system2(
      file.path(R.home("bin"), "Rscript"),
      c(
        "--vanilla", "tools/ci/audit-article-examples.R", shQuote(library_path), shQuote(path),
        shQuote(basename(file)), if (perturb) "--perturb"
      )
    )
    if (status != 0L || !file.exists(path)) stop("The article did not run: ", basename(file), call. = FALSE)
    out <- utils::read.csv(path, stringsAsFactors = FALSE, na.strings = "NA")
    out$message[is.na(out$message)] <- ""
    if (nrow(out)) cbind(article = sub("-.*$", "", basename(file)), out) else NULL
  })
  results <- do.call(rbind, results)
  register <- article_register(root)
  if (length(args) == 2L) {
    dir.create(dirname(args[[2L]]), recursive = TRUE, showWarnings = FALSE)
    utils::write.csv(results, args[[2L]], row.names = FALSE)
  }
  # Conditions belong to the articles. None may be left in the text itself.
  texts <- list.files(file.path(root, "vignettes"), "^[am][0-9].*[.]Rmd$", full.names = TRUE)
  inline <- texts[vapply(texts, function(path) {
    any(grepl("stopifnot(", unlist(lapply(article_chunks(path), `[[`, "code")), fixed = TRUE))
  }, logical(1))]
  problems <- c(
    article_problems(results, register), article_other_problems(root, register),
    if (length(inline)) paste("The article still shows `stopifnot()`:", basename(inline)),
    if (perturb && any(!results$can_fail)) {
      paste("Never failed when its objects changed:", results$id[!results$can_fail])
    }
  )
  if (length(problems)) {
    message(paste(problems, collapse = "\n"))
    return(1L)
  }
  cat(
    "Article examples:", nrow(results), "conditions in", length(files), "articles passed;",
    sum(register$kept_in == "test"), "are package tests and",
    sum(register$kept_in == "reader"), "remain in the articles.\n"
  )
  0L
}

if (sys.nframe() == 0L) {
  quit(save = "no", status = article_main(commandArgs(trailingOnly = TRUE)), runLast = FALSE)
}

## ---------------------------------------------------------------------------
## minimal_testthat.R -- a tiny stand-in for the parts of testthat the tests use.
##
## Numora never installs packages on its own. When testthat is not available,
## run_tests.R sources this file instead, so the test suite still runs on a
## bare R installation. It implements only the expectations the tests call, with
## the same argument names, and counts passes, failures and skipped tests.
## ---------------------------------------------------------------------------

.mt <- new.env()
.mt$pass <- 0L
.mt$fail <- character(0)
.mt$skip <- character(0)   # the tests skipped, with why (NB-12, 16-10)
.mt$context <- ""

.mt_record <- function(ok, what) {
  if (isTRUE(ok)) {
    .mt$pass <- .mt$pass + 1L
  } else {
    .mt$fail <- c(.mt$fail, paste0("[", .mt$context, "] ", what))
  }
  invisible(ok)
}

test_that <- function(desc, code) {
  .mt$context <- desc
  res <- tryCatch({
    eval(substitute(code), envir = new.env(parent = parent.frame()))
    NULL
  }, error = function(e) conditionMessage(e))
  # skip_if_not_installed() stops with "skipped: ..."; a skip is not a
  # failure, but it is counted and said (NB-12, 16-10)
  if (!is.null(res) && startsWith(res, "skipped: ")) {
    .mt$skip <- c(.mt$skip, paste0("[", desc, "] ", sub("^skipped: ", "", res)))
  } else if (!is.null(res)) {
    .mt_record(FALSE, paste("error:", res))
  }
  invisible(NULL)
}

expect_true <- function(object, info = NULL) {
  .mt_record(isTRUE(object), paste(deparse(substitute(object))[1], "is not TRUE", info))
}
expect_false <- function(object, info = NULL) {
  .mt_record(identical(as.logical(object), FALSE),
             paste(deparse(substitute(object))[1], "is not FALSE", info))
}
expect_equal <- function(object, expected, tolerance = 1.5e-8, ignore_attr = FALSE,
                         info = NULL) {
  if (ignore_attr) {
    object <- as.vector(object); expected <- as.vector(expected)
  }
  ok <- isTRUE(all.equal(object, expected, tolerance = tolerance,
                         check.attributes = !ignore_attr))
  .mt_record(ok, paste(deparse(substitute(object))[1], "not equal to",
                       deparse(substitute(expected))[1], info))
}
expect_identical <- function(object, expected, info = NULL) {
  .mt_record(identical(object, expected),
             paste(deparse(substitute(object))[1], "not identical to",
                   deparse(substitute(expected))[1], info))
}
expect_s3_class <- function(object, class, info = NULL) {
  .mt_record(inherits(object, class),
             paste(deparse(substitute(object))[1], "does not inherit from",
                   paste(class, collapse = "/"), info))
}
expect_null <- function(object, info = NULL) {
  .mt_record(is.null(object), paste(deparse(substitute(object))[1], "is not NULL"))
}
expect_length <- function(object, n) {
  .mt_record(length(object) == n,
             paste(deparse(substitute(object))[1], "has length", length(object)))
}
expect_match <- function(object, regexp, fixed = FALSE, all = TRUE, info = NULL) {
  hit <- grepl(regexp, object, fixed = fixed)
  ok <- length(hit) > 0 && (if (all) all(hit) else any(hit))
  .mt_record(ok, paste(deparse(substitute(object))[1], "does not match", regexp))
}
expect_no_match <- function(object, regexp, fixed = FALSE, info = NULL) {
  .mt_record(!any(grepl(regexp, object, fixed = fixed)),
             paste(deparse(substitute(object))[1], "matches", regexp))
}
expect_error <- function(object, regexp = NULL, info = NULL, fixed = FALSE) {
  msg <- tryCatch({ force(object); NULL }, error = function(e) conditionMessage(e))
  ok <- !is.null(msg) && (is.null(regexp) || grepl(regexp, msg, fixed = fixed))
  .mt_record(ok, paste(deparse(substitute(object))[1], "did not throw the expected error"))
}
expect_lt <- function(object, expected) {
  .mt_record(isTRUE(object < expected),
             paste(deparse(substitute(object))[1], "=", format(object), "is not <", expected))
}
expect_gt <- function(object, expected) {
  .mt_record(isTRUE(object > expected),
             paste(deparse(substitute(object))[1], "=", format(object), "is not >", expected))
}
expect_gte <- function(object, expected) {
  .mt_record(isTRUE(object >= expected),
             paste(deparse(substitute(object))[1], "=", format(object), "is not >=", expected))
}
expect_lte <- function(object, expected) {
  .mt_record(isTRUE(object <= expected),
             paste(deparse(substitute(object))[1], "=", format(object), "is not <=", expected))
}
expect_setequal <- function(object, expected) {
  .mt_record(setequal(object, expected),
             paste(deparse(substitute(object))[1], "does not have the expected elements"))
}
skip_if_not_installed <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) stop("skipped: ", pkg, " not installed")
}

#' Run every test file of a directory; returns TRUE when nothing failed.
run_minimal <- function(dir, files = NULL, total = TRUE) {
  old <- setwd(dir); on.exit(setwd(old))
  for (f in sort(list.files(".", "^helper.*[.][Rr]$"))) {
    sys.source(f, envir = globalenv(), keep.source = FALSE)
  }
  if (is.null(files)) files <- sort(list.files(".", "^test.*[.][Rr]$"))
  for (f in files) {
    before <- c(.mt$pass, length(.mt$fail), length(.mt$skip))
    sys.source(f, envir = new.env(parent = globalenv()), keep.source = FALSE)
    cat(sprintf("%-32s %3d passed, %d failed, %d skipped\n", f, .mt$pass - before[1],
                length(.mt$fail) - before[2], length(.mt$skip) - before[3]))
  }
  if (total) cat(sprintf("\nTotal: %d passed, %d failed, %d skipped\n", .mt$pass,
                         length(.mt$fail), length(.mt$skip)))
  if (length(.mt$fail)) cat(paste0("  FAIL ", .mt$fail, "\n"), sep = "")
  if (length(.mt$skip)) cat(paste0("  SKIP ", .mt$skip, "\n"), sep = "")
  !length(.mt$fail)
}

## ---------------------------------------------------------------------------
## run_tests.R -- runs the automated tests of the statistical engine.
##
##   Rscript tests/run_tests.R            every test file, several at a time
##   Rscript tests/run_tests.R io refs    only the files whose name contains "io" or "refs"
##   Rscript tests/run_tests.R -j 1       one file at a time
##
## (from the root of the repository). Each test file runs in its own R process,
## with the helpers loaded first, exactly as if it were the only file: the
## files do not share state, so several run at once (two thirds of the cores
## by default), the largest first. With testthat installed, each process runs
## its file under testthat. Without it, a minimal built-in runner takes over:
## Numora installs nothing on its own, and the tests must not be the exception.
## ---------------------------------------------------------------------------

args <- commandArgs(trailingOnly = FALSE)
script <- sub("^--file=", "", args[grepl("^--file=", args)])
root <- if (length(script)) {
  normalizePath(file.path(dirname(script), ".."), winslash = "/")
} else {
  normalizePath(".", winslash = "/")
}
test_dir_path <- file.path(root, "tests", "testthat")
has_testthat <- requireNamespace("testthat", quietly = TRUE)
args <- commandArgs(trailingOnly = TRUE)

## --- One file (the process started for it) -----------------------------------
one <- match("--one", args)
if (!is.na(one)) {
  f <- args[one + 1]
  ok <- if (has_testthat) {
    stem <- sub("^test-?", "", sub("[.][Rr]$", "", f))
    res <- testthat::test_dir(test_dir_path, filter = paste0("^", stem, "$"),   # stems: letters and hyphens
                              reporter = "summary", stop_on_failure = FALSE)
    df <- as.data.frame(res)
    # the skipped tests are counted, as with the minimal runner (NB-12, 16-10)
    cat(sprintf("%s: %d skipped\n", f, sum(df$skipped %in% TRUE)))
    !any(df$failed > 0 | df$error)
  } else {
    source(file.path(root, "tests", "minimal_testthat.R"))
    run_minimal(test_dir_path, files = f, total = FALSE)
  }
  quit(status = if (isTRUE(ok)) 0 else 1)
}

## --- Every file, several at a time -------------------------------------------
jobs <- NA_integer_
k <- which(args == "-j")
if (length(k)) { jobs <- suppressWarnings(as.integer(args[k[1] + 1])); args <- args[-c(k[1], k[1] + 1)] }
k <- grep("^-j[0-9]+$", args)
if (length(k)) { jobs <- as.integer(sub("^-j", "", args[k[1]])); args <- args[-k] }
filters <- args[!startsWith(args, "-")]

files <- sort(list.files(test_dir_path, "^test.*[.][Rr]$"))
if (length(filters)) files <- files[Reduce(`|`, lapply(filters, function(p) grepl(p, files, fixed = TRUE)))]
if (!length(files)) { cat("No test file matches:", paste(filters, collapse = ", "), "\n"); quit(status = 1) }
files <- files[order(-file.size(file.path(test_dir_path, files)))]          # the largest first
if (is.na(jobs) || jobs < 1) {
  nc <- suppressWarnings(parallel::detectCores())
  jobs <- if (is.na(nc)) 4L else max(1L, floor(nc * 2 / 3))
}
jobs <- min(jobs, length(files))
if (!has_testthat) message("testthat is not installed: using the minimal built-in runner.")

## Each file runs under a small R process that waits for it and leaves its
## output and its exit status in two files; the status is written last, so
## its presence means that the file has finished.
rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
q <- function(x) shQuote(x, type = if (.Platform$OS.type == "windows") "cmd" else "sh")
wrapper <- paste(
  "a <- commandArgs(TRUE)",
  "q <- function(x) shQuote(x, type = if (.Platform$OS.type == 'windows') 'cmd' else 'sh')",
  "o <- suppressWarnings(system2(a[1], c(q(a[2]), '--one', q(a[3])), stdout = TRUE, stderr = TRUE))",
  "writeLines(o, a[4], useBytes = TRUE)",
  "writeLines(as.character(if (is.null(attr(o, 'status'))) 0L else attr(o, 'status')), a[5])",
  sep = "; ")
tmp <- file.path(tempdir(), "run_tests"); dir.create(tmp, showWarnings = FALSE)
f_out <- file.path(tmp, paste0(files, ".log")); f_status <- file.path(tmp, paste0(files, ".status"))
unlink(c(f_out, f_status))
me <- normalizePath(script, winslash = "/")
start <- function(i) system2(rscript, c("-e", q(wrapper), q(rscript), q(me), q(files[i]), q(f_out[i]), q(f_status[i])),
                             wait = FALSE, stdout = FALSE, stderr = FALSE)
finished <- function(i) {
  if (!file.exists(f_status[i])) return(FALSE)
  st <- suppressWarnings(as.integer(readLines(f_status[i], warn = FALSE)))
  length(st) == 1 && !is.na(st)
}
status <- rep(NA_integer_, length(files))
passed <- failed <- skipped <- 0L
skip_why <- character(0)
t0 <- Sys.time()
queue <- seq_along(files); running <- integer(0)
repeat {
  while (length(running) < jobs && length(queue)) { start(queue[1]); running <- c(running, queue[1]); queue <- queue[-1] }
  if (!length(running)) break
  Sys.sleep(0.2)
  for (i in running) if (finished(i)) {
    status[i] <- as.integer(readLines(f_status[i], warn = FALSE))
    out <- readLines(f_out[i], warn = FALSE, encoding = "UTF-8")
    # The line of the file and its failures; everything else (package startup
    # messages, warnings) only when the file did not finish cleanly.
    keep <- if (has_testthat) out[nzchar(trimws(out))] else
      out[grepl("passed, [0-9]+ failed, [0-9]+ skipped$|^  FAIL |^  SKIP ", out)]
    cat(keep, sep = "\n")
    m <- regmatches(out, regexec("([0-9]+) passed, ([0-9]+) failed", out))
    m <- m[lengths(m) == 3]
    if (length(m)) { passed <- passed + as.integer(m[[1]][2]); failed <- failed + as.integer(m[[1]][3]) }
    # a skipped test is neither a pass nor a failure, and it is said (NB-12, 16-10)
    ms <- regmatches(out, regexec("([0-9]+) skipped$", out))
    ms <- ms[lengths(ms) == 2]
    if (length(ms)) skipped <- skipped + as.integer(ms[[1]][2])
    skip_why <- c(skip_why, sub("^.* ([^ ]+) not installed$", "\\1",
                                grep("^  SKIP .* not installed$", out, value = TRUE)))
    if (status[i] != 0 && !has_testthat && !length(m))
      cat(sprintf("%-32s stopped with an error:\n", files[i]), paste0("  | ", utils::tail(out, 20), "\n"), sep = "")
    running <- setdiff(running, i)
  }
}
unlink(tmp, recursive = TRUE)
bad <- files[status != 0]
cat(sprintf("\n%d files, %d at a time, %.0f s\n", length(files), jobs, as.numeric(difftime(Sys.time(), t0, units = "secs"))))
if (!has_testthat) cat(sprintf("Total: %d passed, %d failed, %d skipped\n", passed, failed, skipped))
if (skipped) cat(sprintf("%d tests skipped, so not run%s\n", skipped,
                         if (length(skip_why)) paste0(" (not installed: ",
                           paste(sort(unique(skip_why)), collapse = ", "), ")") else ""))
if (length(bad)) cat("Files with failures or errors:", paste(bad, collapse = ", "), "\n")

if (!interactive()) quit(status = if (length(bad)) 1 else 0)

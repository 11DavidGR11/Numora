## ---------------------------------------------------------------------------
## analysis_background.R -- a large analysis, run in another R process so the
## interface does not freeze. (UTF-8)
##
## With 50 000 rows the analysis took more than a minute and a half, and the
## page did not answer while it ran (NC-7 of the audit of 04-10-2026). Shiny
## runs one R process: anything computed in it blocks the page. From
## ANALYSIS_BACKGROUND_ROWS rows on, or with the bootstrap of many pairs of
## groups (ANALYSIS_BACKGROUND_RESAMPLES, NB-6 of the audit of 16-10-2026),
## step 4 hands the analysis to a second R process (Rscript, the one of this
## same R) through shiny::ExtendedTask, and the page stays usable meanwhile.
## Below that, starting a process (a few seconds to load Numora) would cost
## more than the analysis itself, which runs as always, with its progress bar.
##
## Nothing new is installed: the promise is resolved by polling with `later`,
## which Shiny already uses. The inputs and the result travel through files of
## the temporary folder of R, deleted as soon as they are read. The other
## process writes its PID first: a process that died is noticed within
## seconds, with the last line it wrote, and «Cancelar» ends it (NB-7).
## ---------------------------------------------------------------------------

#' From this many rows, the analysis runs in another R process.
ANALYSIS_BACKGROUND_ROWS <- 10000L

#' From this much bootstrap work (resamples of a pair of groups, over every
#' pair and response), the analysis runs in another R process too: some 5 s,
#' at about 0.065 ms per resample of a pair (the AKP d of 105 pairs with 1999
#' resamples each took 13 s; NB-6, 16-10).
ANALYSIS_BACKGROUND_RESAMPLES <- 75000

#' Longest wait for the other process, in seconds; after it the run is given
#' up. A process that died is noticed long before (process_alive()).
ANALYSIS_BACKGROUND_TIMEOUT <- 4 * 3600

#' Longest wait for the other process to start and say its PID, in seconds.
ANALYSIS_BACKGROUND_START <- 120

#' Seconds between two looks at whether the other process still runs.
ANALYSIS_BACKGROUND_CHECK <- 5

#' The bootstrap resamples an analysis would draw for the intervals of the AKP
#' d of its pairs (boot_ci()): every pair of groups of every response, with
#' BOOT_B resamples in the primary analysis with trimmed means and
#' BOOT_SE_B[["min"]] in the robust sensitivity scenario. None when a group
#' has fewer than BOOT_MIN_N rows, where no bootstrap is drawn.
background_work <- function(data, vars = NULL, options = NULL) {
  g <- vars$group
  r <- intersect(vars$responses, names(data))
  if (is.null(g) || length(g) != 1 || !g %in% names(data) || !length(r)) return(0)
  n <- table(data[[g]])
  n <- n[n > 0]
  if (length(n) < 2 || min(n) < BOOT_MIN_N) return(0)
  pairs <- length(n) * (length(n) - 1) / 2
  per_pair <- (if (identical(options$estimand, "trimmed")) BOOT_B else 0) +
    BOOT_SE_B[["min"]]
  as.numeric(pairs * length(r) * per_pair)
}

#' Whether an analysis of these data runs in another process: a table of
#' ANALYSIS_BACKGROUND_ROWS rows or more, or ANALYSIS_BACKGROUND_RESAMPLES of
#' bootstrap work (background_work(), when the variables are given), and the
#' folder of Numora (R/deps.R) at hand, where the other process loads it from.
use_background <- function(data, app_dir = getwd(), vars = NULL, options = NULL) {
  is.data.frame(data) && file.exists(file.path(app_dir, "R", "deps.R")) &&
    (nrow(data) >= ANALYSIS_BACKGROUND_ROWS ||
       background_work(data, vars, options) >= ANALYSIS_BACKGROUND_RESAMPLES)
}

#' What the other process runs: it says its PID and its temporary folder,
#' loads Numora as app.R does, runs run_analysis() with the arguments of the
#' job and writes the result, or the error, which keeps its class (an issue of Numora is said in the language
#' of the page, error_text()). Each file appears complete or not at all.
BACKGROUND_WORKER <- "
args <- commandArgs(trailingOnly = TRUE)
writeLines(c(as.character(Sys.getpid()), normalizePath(tempdir(), winslash = '/')),
           paste0(args[3], '.part'))
file.rename(paste0(args[3], '.part'), args[3])
job <- readRDS(args[1])
unlink(args[1])
.libPaths(job$libs)
setwd(job$app_dir)
res <- tryCatch({
  suppressMessages({
    source(file.path('R', 'deps.R'), encoding = 'UTF-8')
    load_app_sources('R')
  })
  suppressPackageStartupMessages({
    library(ggplot2); library(car); library(multcompView)
  })
  do.call(run_analysis, job$args)
}, error = function(e) e)
part <- paste0(args[2], '.part')
saveRDS(res, part)
file.rename(part, args[2])
"

#' The error of an analysis whose process could not start, never answered or
#' stopped, an issue of Numora so that the page says it in its language; with
#' the last line the process wrote, when it wrote one.
background_failed <- function(detail = NULL) {
  detail <- detail[nzchar(trimws(detail %||% ""))]
  iss <- if (length(detail)) {
    issue("error", "an_background_failed_detail", detail = trimws(detail[1]))
  } else {
    issue("error", "an_background_failed")
  }
  tryCatch(stop_issue(iss), error = function(e) e)
}

#' What a cancelled run resolves to: a condition, not an error, so that the
#' page says it was cancelled and shows no error.
background_cancelled <- function() {
  structure(class = c("numora_cancelled", "condition"),
            list(message = issue_text(issue("info", "an_background_cancelled"), "en"),
                 call = NULL))
}

#' Whether the process with this PID still runs: TRUE, FALSE, or NA when it
#' cannot be told. On Windows tasklist says it (tools::pskill() there always
#' ends the process, whatever the signal); elsewhere, the signal 0.
process_alive <- function(pid) {
  pid <- suppressWarnings(as.integer(pid))
  if (length(pid) != 1 || is.na(pid)) return(NA)
  if (.Platform$OS.type == "windows") {
    o <- tryCatch(suppressWarnings(system2("tasklist",
                    c("/FI", shQuote(paste("PID eq", pid)), "/NH", "/FO", "CSV"),
                    stdout = TRUE, stderr = FALSE)), error = function(e) NULL)
    if (!length(o)) return(NA)
    return(any(grepl(paste0("\",\"", pid, "\","), o, fixed = TRUE)))
  }
  isTRUE(tools::pskill(pid, 0L))
}

#' The last line a file holds, or NULL; also NULL while another process holds
#' the file open for writing, as on Windows the log of the other process.
last_line <- function(path) {
  x <- tryCatch(suppressWarnings(readLines(path, warn = FALSE, encoding = "UTF-8")),
                error = function(e) NULL)
  if (is.null(x)) return(NULL)
  x <- x[nzchar(trimws(x))]
  if (length(x)) x[length(x)] else ""
}

#' Run run_analysis() in another R process.
#'
#' @param args the arguments of run_analysis(), as a named list (no progress
#'   callback: the other process cannot draw on the page).
#' @param app_dir the folder of Numora.
#' @param poll seconds between two looks for the result.
#' @param handle an environment, or NULL: the run leaves in it `cancel()`,
#'   which ends the other process; the promise then resolves to
#'   background_cancelled().
#' @return a promise of the result of run_analysis(), or of the error it
#'   raised (resolved, not rejected, so that its class survives); rejected
#'   only when the other process cannot be started, stops without a result or
#'   never answers.
run_analysis_background <- function(args, app_dir = getwd(), poll = 0.25,
                                    handle = NULL) {
  job <- tempfile("numora_job_", fileext = ".rds")
  out <- tempfile("numora_result_", fileext = ".rds")
  worker <- tempfile("numora_worker_", fileext = ".R")
  pid_file <- tempfile("numora_pid_", fileext = ".txt")
  log <- tempfile("numora_log_", fileext = ".txt")
  saveRDS(list(args = args, app_dir = normalizePath(app_dir, winslash = "/"),
               libs = .libPaths()), job)
  writeLines(BACKGROUND_WORKER, worker)
  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  started <- tryCatch({
    system2(rscript, shQuote(c(worker, job, out, pid_file)), wait = FALSE,
            stdout = FALSE, stderr = log)
    TRUE
  }, error = function(e) FALSE)
  t0 <- Sys.time()
  pid <- NA_integer_
  child_tmp <- NULL
  cancelled <- FALSE
  read_pid <- function() {
    if (is.na(pid) && file.exists(pid_file)) {
      x <- readLines(pid_file, warn = FALSE)
      pid <<- suppressWarnings(as.integer(x[1]))
      # its temporary folder, which R deletes when the process ends, not when
      # it is ended («Cancelar», a crash): deleted here, if it is an R one
      # next to ours
      tmp <- x[2]
      norm <- function(p) normalizePath(p, winslash = "/", mustWork = FALSE)
      if (!is.na(tmp) && grepl("^Rtmp", basename(tmp)) &&
          identical(norm(dirname(tmp)), norm(dirname(tempdir()))) &&
          !identical(norm(tmp), norm(tempdir()))) {
        child_tmp <<- tmp
      }
    }
    pid
  }
  killed <- FALSE
  kill <- function() {
    if (!killed && !is.na(read_pid()) && !file.exists(out)) {
      killed <<- TRUE
      try(tools::pskill(pid, tools::SIGTERM), silent = TRUE)
    }
  }
  # the log is held by the other process until it ends (on Windows): what
  # cannot be deleted yet is deleted a few seconds later
  done <- function() {
    read_pid()
    files <- c(job, worker, out, paste0(out, ".part"), pid_file,
               paste0(pid_file, ".part"), log, child_tmp)
    unlink(files, recursive = TRUE)
    tries <- 0
    again <- function() {
      tries <<- tries + 1
      unlink(files, recursive = TRUE)
      if (any(file.exists(files)) && tries < 20) later::later(again, 1)
    }
    if (any(file.exists(files))) later::later(again, 1)
  }
  # after «Cancelar»: the process is ended, also one that has not said its
  # PID yet, as soon as it says it
  reap <- function() {
    kill()
    if (killed || file.exists(out) ||
        difftime(Sys.time(), t0, units = "secs") > ANALYSIS_BACKGROUND_START) {
      done()
    } else {
      later::later(reap, poll)
    }
  }
  if (is.environment(handle)) {
    handle$cancel <- function() {
      cancelled <<- TRUE
      kill()
    }
  }
  last_check <- t0
  promises::promise(function(resolve, reject) {
    if (!started) {
      done()
      return(reject(background_failed()))
    }
    look <- function() {
      now <- Sys.time()
      if (cancelled) {
        resolve(background_cancelled())
        return(reap())
      }
      if (file.exists(out)) {
        res <- tryCatch(readRDS(out), error = function(e) e)
        done()
        return(resolve(res))
      }
      since <- as.numeric(difftime(now, t0, units = "secs"))
      gone <- FALSE
      if (is.na(read_pid())) {
        # it never said its PID (the first thing it does): it did not start
        gone <- since > ANALYSIS_BACKGROUND_START
      } else if (as.numeric(difftime(now, last_check, units = "secs")) >= ANALYSIS_BACKGROUND_CHECK &&
                 (.Platform$OS.type != "windows" || !is.null(last_line(log)))) {
        # on Windows the log stays locked while the process runs, so tasklist
        # is asked only once it is free
        last_check <<- now
        gone <- identical(process_alive(pid), FALSE)
      }
      if (gone && !file.exists(out)) {
        detail <- last_line(log)
        done()
        return(reject(background_failed(detail)))
      }
      if (since > ANALYSIS_BACKGROUND_TIMEOUT) {
        kill()
        done()
        return(reject(background_failed()))
      }
      later::later(look, poll)
    }
    look()
  })
}

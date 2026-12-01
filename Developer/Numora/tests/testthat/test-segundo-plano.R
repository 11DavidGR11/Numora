## ---------------------------------------------------------------------------
## test-segundo-plano.R -- el análisis en otro proceso de R: cuándo se lanza,
## que da lo mismo que aquí, que se puede cancelar y que se nota si muere
## (NC-7 de la auditoría del 04-10-2026; NB-6 y NB-7 de la del 16-10-2026).
## ---------------------------------------------------------------------------

## --- Los datos grandes, en otro proceso (NC-7) ---------------------------------------

test_that("large data run in another process; small ones here (NC-7)", {
  root <- numora_root()
  expect_false(use_background(data.frame(y = 1:10), root))
  big <- data.frame(y = seq_len(ANALYSIS_BACKGROUND_ROWS))
  expect_true(use_background(big, root))
  expect_false(use_background(big, tempdir()))  # no Numora there
  e <- background_failed()
  expect_s3_class(e, "numora_issue")
  expect_identical(error_text(e, "es"), tr("an_background_failed", "es"))
})

test_that("the analysis in another process gives what run_analysis() gives (NC-7)", {
  d <- sim_groups(n = c(8, 8, 8), mean = c(0, 1, 2))
  p <- run_analysis_background(list(data = d, vars = one_way_vars()), numora_root(),
                               poll = 0.1)
  out <- NULL
  promises::then(p, function(r) out <<- r, function(e) out <<- e)
  t0 <- Sys.time()
  while (is.null(out) && difftime(Sys.time(), t0, units = "secs") < 120) {
    later::run_now(0.1)
  }
  expect_false(inherits(out, "error"))
  here <- run_analysis(d, one_way_vars())
  expect_equal(out$oneway$global, here$oneway$global)
  # every file of the run is deleted; the log, once the other process has
  # ended and let it go (on Windows), a few seconds later (NB-7, 16-10)
  left <- function() list.files(tempdir(), "^numora_(job|result|worker|pid|log)_")
  t0 <- Sys.time()
  while (length(left()) && difftime(Sys.time(), t0, units = "secs") < 30) {
    later::run_now(0.2)
  }
  expect_length(left(), 0)

  # an error of the engine comes back as the condition, said in either language
  p <- run_analysis_background(list(data = d, vars = one_way_vars(responses = "nada")),
                               numora_root(), poll = 0.1)
  bad <- NULL
  promises::then(p, function(r) bad <<- r, function(e) bad <<- e)
  t0 <- Sys.time()
  while (is.null(bad) && difftime(Sys.time(), t0, units = "secs") < 120) {
    later::run_now(0.1)
  }
  expect_true(inherits(bad, "error"))
})

test_that("many pairs with the bootstrap run in another process; few stay here (NB-6)", {
  root <- numora_root()
  v <- one_way_vars()
  many <- sim_groups(n = rep(10, 15), mean = 0)
  trimmed <- analysis_options(estimand = "trimmed")
  expect_equal(background_work(many, v, trimmed), 105 * (BOOT_B + BOOT_SE_B[["min"]]))
  expect_equal(background_work(many, v, analysis_options()), 105 * BOOT_SE_B[["min"]])
  expect_true(use_background(many, root, vars = v, options = trimmed))
  expect_false(use_background(many, root, vars = v, options = analysis_options()))
  expect_false(use_background(many, root))          # without the variables: the rows only
  # groups below BOOT_MIN_N draw no bootstrap
  expect_equal(background_work(sim_groups(n = rep(5, 15), mean = 0), v, trimmed), 0)
  expect_equal(background_work(many, one_way_vars(responses = "nada"), trimmed), 0)
})

## --- El otro proceso: si sigue vivo, cancelarlo, si muere (NB-7) ---------------------

#' Run the event loop until done() is TRUE or secs have passed; done() at the end.
wait_for <- function(done, secs) {
  t0 <- Sys.time()
  while (!done() && difftime(Sys.time(), t0, units = "secs") < secs) later::run_now(0.1)
  done()
}

pid_files <- function() list.files(tempdir(), "^numora_pid_.*[.]txt$", full.names = TRUE)

run_files <- function() list.files(tempdir(), "^numora_(job|result|worker|pid|log)_")

test_that("whether a process still runs is asked by its PID (NB-7)", {
  expect_true(process_alive(Sys.getpid()))
  expect_true(is.na(process_alive(NA)))
  expect_true(is.na(process_alive("x")))
  pid <- suppressWarnings(as.integer(system2(rscript_path(), c("-e", shQuote("cat(Sys.getpid())")),
                                             stdout = TRUE)))
  expect_false(process_alive(pid))           # it has ended
  e <- background_failed("Error: there is no package called 'car'")
  expect_s3_class(e, "numora_issue")
  for (lang in c("es", "en")) {
    expect_match(error_text(e, lang), "there is no package called 'car'", fixed = TRUE)
  }
  expect_identical(error_text(background_failed(""), "es"), tr("an_background_failed", "es"))
  expect_s3_class(background_cancelled(), "numora_cancelled")
  expect_false(inherits(background_cancelled(), "error"))
})

test_that("«Cancelar» ends the other process, and the run gives no result (NB-7)", {
  d <- sim_groups(n = c(8, 8, 8), mean = c(0, 1, 2))
  h <- new.env()
  p <- run_analysis_background(list(data = d, vars = one_way_vars()), numora_root(),
                               poll = 0.1, handle = h)
  out <- NULL
  promises::then(p, function(r) out <<- list(r), function(e) out <<- list(e))
  expect_true(wait_for(function() length(pid_files()) > 0, 60))
  said <- readLines(pid_files()[1], warn = FALSE)    # its PID and its temporary folder
  pid <- as.integer(said[1])
  expect_true(dir.exists(said[2]))
  expect_true(is.function(h$cancel))
  h$cancel()
  expect_true(wait_for(function() !is.null(out), 30))
  expect_s3_class(out[[1]], "numora_cancelled")
  expect_true(wait_for(function() identical(process_alive(pid), FALSE), 30))
  expect_true(wait_for(function() !length(run_files()), 30))
  # R does not delete the temporary folder of a process that is ended: Numora does
  expect_true(wait_for(function() !dir.exists(said[2]), 30))
})

test_that("a process that dies is noticed in seconds, not after the timeout (NB-7)", {
  d <- sim_groups(n = c(8, 8, 8), mean = c(0, 1, 2))
  p <- run_analysis_background(list(data = d, vars = one_way_vars()), numora_root(), poll = 0.1)
  out <- NULL
  promises::then(p, function(r) out <<- list(r), function(e) out <<- list(e))
  expect_true(wait_for(function() length(pid_files()) > 0, 60))
  said <- readLines(pid_files()[1], warn = FALSE)    # its PID and its temporary folder
  pid <- as.integer(said[1])
  expect_true(dir.exists(said[2]))
  tools::pskill(pid, tools::SIGTERM)     # as if it had crashed
  expect_true(wait_for(function() !is.null(out), 60))
  expect_true(inherits(out[[1]], "error"))
  expect_s3_class(out[[1]], "numora_issue")
  expect_true(wait_for(function() !length(run_files()), 30))
  # R does not delete the temporary folder of a process that is ended: Numora does
  expect_true(wait_for(function() !dir.exists(said[2]), 30))
})

test_that("the page shows «Cancelar» while the other process runs, and it cancels (NB-7)", {
  three <- sim_groups(n = c(5, 5, 5), mean = c(0, 1, 2))
  rv <- shiny::reactiveValues(data = three, raw = three, vars = one_way_vars(),
                              lang = "es", manifest = NULL)
  shiny::testServer(mod_analysis_server, args = list(rv = rv), {
    called <- 0
    background_handle$cancel <- function() called <<- called + 1
    background_job(list(data = three))
    session$flushReact()
    html <- as.character(output$body$html)
    expect_match(html, tr("an_cancel_background", "es"), fixed = TRUE)
    expect_match(html, session$ns("cancel_background"), fixed = TRUE)
    session$setInputs(cancel_background = 1)
    expect_identical(called, 1)
  })
})


## ---------------------------------------------------------------------------
## helper-guion-r.R -- what the tests of the reproducible R script share
## (test-guion-r*.R; Numora tanda 4, N15, and NC-14 of the audit of 04-10).
##
## For each design the script and the analysed data are written to a temporary
## folder and the script runs in a SEPARATE R process (Rscript --vanilla), with
## no Numora loaded; its `resultados` must give the numbers of the app's tables.
## ---------------------------------------------------------------------------

gr_vars <- function(responses, group, id_col = NULL, factor2 = NULL,
                    unit_class = NULL) {
  list(responses = responses, group = group, factor2 = factor2, block = NULL,
       id_col = id_col, order_col = NULL, unit_class = unit_class)
}

#' Write the script of a result, run it in another R process, read its results.
gr_run <- function(state) {
  dir <- tempfile("guion_")
  dir.create(dir)
  write_rscript_data(state, file.path(dir, "datos.csv"))
  write_rscript(state, file.path(dir, "guion.R"), data_file = "datos.csv")
  runner <- file.path(dir, "correr.R")
  writeLines(c(paste0("setwd(", deparse(normalizePath(dir, winslash = "/")), ")"),
               "sink(file('salida.txt', open = 'wt')); sink(file('salida.txt', open = 'at'), type = 'message')",
               "source('guion.R', encoding = 'UTF-8')",
               "sink(type = 'message'); sink()",
               "saveRDS(resultados, 'resultados.rds')"), runner)
  out <- suppressWarnings(system2(rscript_path(), c("--vanilla", shQuote(runner)),
                                  stdout = TRUE, stderr = TRUE))
  res <- file.path(dir, "resultados.rds")
  if (!file.exists(res)) {
    log <- file.path(dir, "salida.txt")
    stop("the script failed:\n", paste(c(out, if (file.exists(log)) readLines(log)),
                                       collapse = "\n"))
  }
  list(res = readRDS(res), dir = dir,
       text = readLines(file.path(dir, "guion.R"), encoding = "UTF-8"))
}

#' Compare columns of the app and the script, row by row (by keys), in three
#' expectations per table: the script has the table, the same rows, and the
#' same values; the last one names every column that differs.
#' `na_ok`: columns where the script may leave NA what the app gives
#' (the Hodges-Lehmann interval with ties).
gr_compare <- function(app, scr, keys, cols, tol = 1e-8, na_ok = character(0),
                       what = "") {
  expect_true(!is.null(scr) && nrow(scr) > 0, info = what)
  if (is.null(scr) || !nrow(scr)) return(invisible(NULL))
  ka <- do.call(paste, c(app[keys], sep = "\r"))
  ks <- do.call(paste, c(scr[keys], sep = "\r"))
  expect_setequal(ks, ka)
  i <- match(ks, ka)
  shown <- function(x) paste(format(x), collapse = " ")
  bad <- character(0)
  for (cl in cols) {
    a <- app[[cl]][i]; s <- scr[[cl]]
    if (is.character(a) || is.character(s)) {
      if (!identical(as.character(s), as.character(a))) {
        bad <- c(bad, paste(cl, shown(s), "vs", shown(a)))
      }
      next
    }
    a <- as.numeric(a); s <- as.numeric(s)
    if (cl %in% na_ok) {
      keep <- !is.na(s)
      a <- a[keep]; s <- s[keep]
    }
    if (!identical(is.na(s), is.na(a))) bad <- c(bad, paste(cl, "NA:", shown(s), "vs", shown(a)))
    ok <- !is.na(a) & !is.na(s)
    if (any(ok) && !isTRUE(all.equal(s[ok], a[ok], tolerance = tol))) {
      bad <- c(bad, paste(cl, shown(s[ok]), "vs", shown(a[ok])))
    }
  }
  expect_identical(bad, character(0), info = what)
}

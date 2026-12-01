## Numora tanda 4: an analysis reopened from its exported record (reopen.R).
##
## Round trip: run -> record (JSON) -> read -> run again must give the same
## tables, to the last digit, for every design; and in the interface, loading
## the record in step 1 restores the data, the cleaning, the variables and the
## options without the restored results being discarded as stale.
##
## Después, la interfaz entera paso a paso (N24) y el filtro de estabilidad de
## un análisis reabierto.

# The variables of a design: gr_vars() (helper-guion-r.R).

#' Every data frame of a result, by its path (plain lists only: a fitted model
#' holds environments that are never identical between two runs).
ro_tables <- function(x, path = "", depth = 0) {
  if (is.data.frame(x)) return(stats::setNames(list(x), path))
  if (!is.list(x) || depth > 5 || !(is.null(oldClass(x)) || identical(oldClass(x), "list"))) {
    return(list())
  }
  nm <- names(x) %||% as.character(seq_along(x))
  nm[!nzchar(nm)] <- as.character(which(!nzchar(nm)))
  # attempts: the history of runs (tanda 3, N21) grows with the reopened run
  # on the same data in the session; it is not a result of the analysis.
  skip <- c("provenance", "reopen", "reopened", "attempts")
  out <- list()
  for (i in seq_along(x)) {
    if (depth == 0 && nm[i] %in% skip) next
    out <- c(out, ro_tables(x[[i]], paste0(path, "/", nm[i]), depth + 1))
  }
  out
}

#' Run, write the record, read it back, run again; the same tables.
ro_round_trip <- function(data, vars, options = analysis_options(), raw = data,
                          exclusions = NULL) {
  s1 <- run_analysis(data, vars, options, raw = raw, exclusions = exclusions,
                     source_name = "ensayo.csv", source_hash = "abc")
  s1$reopen <- reopen_inputs(list(raw = raw, data = data, vars = vars,
                                  exclusions = exclusions, source_name = "ensayo.csv",
                                  source_hash = "abc"), options)
  f <- tempfile(fileext = ".json")
  writeBin(charToRaw(enc2utf8(analysis_record_json_reopen(s1))), f)
  inp <- reopen_read(f)
  expect_identical(inp$raw, raw)
  expect_identical(inp$data, data)
  expect_identical(inp$vars, vars)
  expect_identical(inp$options, options)
  expect_identical(inp$exclusions, exclusions)
  s2 <- reopen_run(inp)
  expect_true(isTRUE(s2$reopened))
  t1 <- ro_tables(s1); t2 <- ro_tables(s2)
  expect_true(length(t1) > 0)
  expect_identical(names(t2), names(t1))
  for (k in names(t1)) expect_identical(t2[[k]], t1[[k]], info = k)
  expect_identical(s2$provenance$input$md5 %||% NA, s1$provenance$input$md5 %||% NA)
  # the record of the reopened run can be reopened again
  expect_false(is.null(jsonlite::fromJSON(analysis_record_json_reopen(s2))$reopen))
  invisible(list(s1 = s1, s2 = s2, file = f))
}

test_that("one factor, with rows removed and options away from the defaults", {
  d <- example_csv("bmp.csv")
  kept <- d[-c(2, 5), ]
  ex <- list(manual = c(2L, 5L), manual_reason = "instrument_failure",
             rules = list(), kept = nrow(kept), total = nrow(d))
  o <- analysis_options(estimand = "trimmed", alpha = 0.1, n_perm = 99, seed = 77,
                        roles = list(`k (1/d)` = "exploratory"),
                        adjust = list(confirmatory = "bonferroni", exploratory = "BH"),
                        comparisons = "control", reference_level = unique(d$material)[1],
                        show_magnitude = TRUE)
  ro_round_trip(kept, gr_vars(c("BMP (NmL CH4/g SV)", "k (1/d)"), "material", "botella"),
                o, raw = d, exclusions = ex)
})

test_that("two factors, the same units under several conditions, and curves", {
  o <- analysis_options()
  o$modules <- c(o$modules, "twoway")
  ro_round_trip(example_csv("bmp_tres_inoculos.csv"),
                gr_vars("BMP (NmL CH4/g SV)", "inoculo", "botella", factor2 = "sustrato"), o)
  ro_round_trip(example_csv("reactores_antes_despues.csv"),
                gr_vars(c("CH4 en el biogás (%)", "productividad de CH4 (L/L·d)"),
                        "condición", "reactor", unit_class = "paired"),
                analysis_options(paired_scale = "log"))
  ro_round_trip(example_csv("reactores_curvas.csv"),
                gr_vars(c("rendimiento de CH4 (mL/g SV)", "pH"), "condición", "reactor",
                        unit_class = "curves"))
})

test_that("an Excel for Numora keeps its origin (attributes and manifest)", {
  path <- file.path(examples_dir(numora_root()), "biotracker_bmp.xlsx")
  loaded <- read_dataset(path, "biotracker_bmp.xlsx")
  bx <- bx_open(loaded, path, "biotracker_bmp.xlsx", 1)
  expect_false(is.null(bx))
  d <- bx_dataset(bx, blanks = FALSE)
  v <- utils::modifyList(gr_vars(character(0), NULL), bx_defaults(d, bx_source(d)))
  expect_true(length(v$responses) > 0 && !is.null(v$group))
  s1 <- run_analysis(d, v, analysis_options(), source_name = "biotracker_bmp.xlsx")
  s1$reopen <- reopen_inputs(list(raw = d, data = d, vars = v,
                                  manifest = bx_manifest(d)), analysis_options())
  f <- tempfile(fileext = ".json")
  writeBin(charToRaw(enc2utf8(analysis_record_json_reopen(s1))), f)
  inp <- reopen_read(f)
  expect_identical(inp$raw, d)
  expect_identical(bx_source(inp$raw), bx_source(d))
  expect_identical(inp$manifest, bx_manifest(d))
})

test_that("only a record of this kind is reopened, and never code", {
  d <- example_csv("bmp.csv")
  v <- gr_vars("BMP (NmL CH4/g SV)", "material", "botella")
  s <- run_analysis(d, v, analysis_options())
  # the record without its inputs (computed outside the interface)
  f <- tempfile(fileext = ".json")
  writeLines(analysis_record_json_reopen(s), f, useBytes = TRUE)
  expect_error(reopen_read(f), "reopen_no_block")
  writeLines("{not json", f)
  expect_error(reopen_read(f), "reopen_bad")
  # a payload that holds a function is refused before it is read
  evil <- list(raw = d, data = d, vars = v, options = analysis_options(),
               hook = function() stop("ran"))
  blk <- list(record_version = 2, reopen = list(
    format = REOPEN_FORMAT, version = 1,
    payload = as.character(jsonlite::serializeJSON(evil))))
  writeLines(jsonlite::toJSON(blk, auto_unbox = TRUE), f, useBytes = TRUE)
  expect_error(reopen_read(f), "reopen_bad: not data")
  # a newer format says so
  blk$reopen$version <- 99
  blk$reopen$payload <- as.character(jsonlite::serializeJSON(evil[1:4]))
  writeLines(jsonlite::toJSON(blk, auto_unbox = TRUE), f, useBytes = TRUE)
  expect_error(reopen_read(f), "reopen_version")
  expect_identical(reopen_failure(simpleError("reopen_version"), "x.json")$args$detail$key,
                   "dat_reopen_version")
})

test_that("the variables step holds its selection until it shows the restored one", {
  v <- list(responses = "a", group = "g", factor2 = NULL, block = NULL, dose = FALSE,
            order_col = NULL, id_col = "u", unit_class = "technical", id_fill = FALSE,
            censored_na = character(0), censored_rank = character(0))
  rs <- list(at = 1, vars = v)
  h <- reopen_taker()
  other <- utils::modifyList(v, list(group = "h"))
  expect_true(reopen_hold_vars(other, rs, h))            # defaults still on screen
  partial <- v; partial["unit_class"] <- list(NULL)
  expect_true(reopen_hold_vars(partial, rs, h))          # the radio not drawn yet
  expect_false(reopen_hold_vars(v, rs, h))               # shown: nothing held
  expect_false(reopen_hold_vars(other, rs, h))           # a later change publishes
  # a control drawn with another value is the user's
  h2 <- reopen_taker()
  expect_false(reopen_hold_vars(utils::modifyList(v, list(unit_class = "biological")), rs, h2))
  # a restored value is given once
  t <- reopen_taker()
  expect_identical(reopen_take(t, rs, "vars", "unit_class"), "technical")
  expect_null(reopen_take(t, rs, "vars", "unit_class"))
  expect_identical(reopen_take(t, list(at = 2, vars = v), "vars", "unit_class"), "technical")
  inp <- reopen_analysis_inputs(analysis_options(roles = list(b = "exploratory"),
                                                 n_perm = 999),
                                list(responses = c("a", "b")))
  expect_identical(inp$role_1, "primary")
  expect_identical(inp$role_2, "exploratory")
  expect_true(inp$perm_on)
  expect_true(reopen_expected_input(list(inputs = inp), "n_perm", 999L))
  expect_false(reopen_expected_input(list(inputs = inp), "estimand", "rank"))
})

## --- in the interface -----------------------------------------------------------

test_that("loading the record in step 1 restores everything and the same results", {
  old <- setwd(numora_root())
  on.exit(setwd(old), add = TRUE)
  resp <- c("BMP (NmL CH4/g SV)", "k (1/d)")
  vars_in <- list(`vars-responses` = resp, `vars-group` = "material",
                  `vars-factor2` = "", `vars-block` = "", `vars-order_col` = "",
                  `vars-id_col` = "botella")
  opts_in <- list(`analysis-estimand` = "trimmed", `analysis-comparisons` = "all",
                  `analysis-tost` = FALSE, `analysis-tost_margin` = 10,
                  `analysis-modules` = c("desc", "diag", "oneway"),
                  `analysis-alpha` = 0.1, `analysis-adjust_conf` = "bonferroni",
                  `analysis-adjust_expl` = "BH", `analysis-pairwise` = "always",
                  `analysis-magnitude` = TRUE, `analysis-perm_on` = FALSE,
                  `analysis-n_perm` = 4999, `analysis-seed` = 99)
  shiny::testServer(app_server(), {
    session$setInputs(lang = "es")   # the first flush (what the browser sends first)
    session$setInputs(`data-example` = "bmp.csv", `data-example_open` = 1)
    do.call(session$setInputs, vars_in)
    # two rows removed, with their reason
    session$setInputs(`filter-rows_tab_rows_selected` = c(3L, 7L), `filter-manual_exclude` = 1,
                      `filter-manual_reason` = "contamination")
    session$setInputs(`filter-apply` = 1)
    expect_identical(rv$exclusions$manual, c(3L, 7L))
    do.call(session$setInputs, opts_in)
    session$setInputs(`analysis-run` = 1)
    first <- rv$results
    expect_false(is.null(first$oneway))
    rec <- output$`export-record`
    rec_copy <- tempfile(fileext = ".json")
    file.copy(rec, rec_copy)

    # something else on screen: another file, other options
    session$setInputs(`data-example` = "bottles_6x5.csv", `data-example_open` = 2)
    expect_null(rv$results)
    session$setInputs(`vars-responses` = "pH", `vars-group` = "tratamiento")
    session$setInputs(`analysis-estimand` = "rank", `analysis-alpha` = 0.05)

    # the record, loaded in step 1
    session$setInputs(`data-file` = upload_df(rec_copy, "registro.json"))
    expect_identical(rv$source_name, "bmp.csv")
    expect_identical(rv$exclusions$manual, c(3L, 7L))
    expect_identical(rv$data, first$reopen$data)
    expect_identical(rv$vars, first$vars)
    expect_true(isTRUE(rv$results$reopened))
    t1 <- ro_tables(first); t2 <- ro_tables(rv$results)
    for (k in names(t1)) expect_identical(t2[[k]], t1[[k]], info = k)
    expect_identical(rv$restore$inputs$estimand, "trimmed")
    expect_identical(rv$restore$inputs$seed, 99)

    # the browser shows the restored options and variables a moment later:
    # the results stay
    session$setInputs(`analysis-estimand` = "trimmed", `analysis-alpha` = 0.1)
    expect_false(is.null(rv$results))
    session$setInputs(`vars-group` = "tipo")            # the defaults, before the update
    expect_identical(rv$vars, first$vars)
    expect_false(is.null(rv$results))
    do.call(session$setInputs, vars_in)                   # the restored variables arrive
    expect_identical(rv$vars, first$vars)
    expect_false(is.null(rv$results))
    expect_null(rv$results_stale)

    # the cleaning step shows the restored exclusions as applied
    expect_null(rv$clean_pending)

    # from then on, a change is a change
    session$setInputs(`analysis-estimand` = "mean")
    expect_null(rv$results)
    expect_identical(rv$results_stale, "dat_stale_options")

    # a JSON that is not a record says so in step 1
    bad <- tempfile(fileext = ".json"); writeLines("{\"a\": 1}", bad)
    session$setInputs(`data-file` = upload_df(bad, "otro.json"))
    expect_null(rv$raw)
    expect_match(as.character(output$`data-alerts`$html %||% output$`data-body`$html),
                 "otro.json", fixed = TRUE)
  })
})

## --- La interfaz entera (N24) --------------------------------------------------------

## Numora tanda 4 (N24): the whole interface, step by step, with
## shiny::testServer() on the server of app.R -- the six modules and the shell
## that ties them (the shared state, the stale results) -- with an example of
## Numora/ejemplos. No browser (no shinytest2): the inputs are set as the
## browser would send them, and the outputs are read as the browser would get
## them.

#' The options of step 4 as the browser sends them (namespaced).
ti_analysis_inputs <- function(estimand = "mean") {
  list(`analysis-estimand` = estimand, `analysis-comparisons` = "all",
       `analysis-tost` = FALSE, `analysis-tost_margin` = 10,
       `analysis-modules` = c("desc", "diag", "oneway"), `analysis-alpha` = 0.05,
       `analysis-adjust_conf` = "holm", `analysis-adjust_expl` = "BH",
       `analysis-pairwise` = "always", `analysis-magnitude` = FALSE,
       `analysis-perm_on` = FALSE, `analysis-n_perm` = 4999,
       `analysis-seed` = 1234)
}
TI_RESP <- c("BMP (NmL CH4/g SV)", "k (1/d)")
ti_vars_inputs <- function(responses = TI_RESP, group = "material", id = "botella") {
  list(`vars-responses` = responses, `vars-group` = group, `vars-factor2` = "",
       `vars-block` = "", `vars-order_col` = "", `vars-id_col` = id)
}

test_that("the whole interface: data, variables, cleaning, analysis, results and export", {
  server <- app_server()
  # the examples are found from the folder of the application, as when it runs
  old <- setwd(numora_root())
  on.exit(setwd(old), add = TRUE)
  shiny::testServer(server, {
    session$setInputs(lang = "es")

    ## step 1: an example, read like a file of the user
    session$setInputs(`data-example` = "bmp.csv", `data-example_open` = 1)
    expect_false(is.null(rv$raw))
    expect_identical(rv$source_name, "bmp.csv")
    expect_identical(nrow(rv$raw), nrow(rv$data))
    expect_match(html_of(output$`data-body`), "data-i18n=\"data_overview\"", fixed = TRUE)

    ## step 2: the variables, published to the shared state
    do.call(session$setInputs, ti_vars_inputs())
    expect_identical(rv$vars$responses, TI_RESP)
    expect_identical(rv$vars$group, "material")
    expect_identical(rv$vars$id_col, "botella")
    expect_false(has_errors(tryCatch(
      validate_selection(rv$raw, rv$vars$responses, rv$vars$group, NULL),
      error = function(e) list(issue("error", "x")))))
    expect_match(html_of(output$`vars-body`), tr("vars_design", "es"), fixed = TRUE)

    ## step 3: nothing removed, applied
    session$setInputs(`filter-apply` = 1)
    expect_identical(rv$exclusions$kept, nrow(rv$raw))
    expect_null(rv$clean_pending)

    ## step 4: the analysis runs what the engine runs
    do.call(session$setInputs, ti_analysis_inputs())
    session$setInputs(`analysis-run` = 1)
    expect_null(rv$run_error)
    expect_false(is.null(rv$results$oneway))
    direct <- run_analysis(rv$data, rv$vars,
                           analysis_options(seed = 1234, n_perm = 0,
                                            roles = as.list(stats::setNames(c("primary", "primary"), TI_RESP)),
                                            reference_level = rv$results$options$reference_level))
    expect_identical(rv$results$oneway$global, direct$oneway$global)
    expect_identical(rv$results$oneway$posthoc_all, direct$oneway$posthoc_all)
    # the inputs of the run travel with it, for its record
    expect_identical(rv$results$reopen$vars, rv$vars)
    expect_identical(rv$results$reopen$data, rv$data)

    ## step 5: the results are drawn
    body <- html_of(output$`results-body`)
    expect_true(nzchar(body))
    expect_match(body, "BMP", fixed = TRUE)

    ## step 6: the tables, the record, the R script and its data
    ex <- html_of(output$`export-body`)
    expect_match(ex, tr("exp_rscript", "es"), fixed = TRUE)
    expect_match(ex, tr("exp_record_reopen", "es"), fixed = TRUE)
    cov <- html_of(output$`export-rscript_coverage`)
    expect_match(cov, tr("rs_sec_oneway", "es"), fixed = TRUE)
    expect_match(cov, tr("rs_never_sensitivity", "es"), fixed = TRUE)
    rec <- output$`export-record`
    j <- jsonlite::fromJSON(rec, simplifyVector = FALSE)
    expect_identical(j$reopen$format, "numora-reopen")
    scr <- readLines(output$`export-rscript`, encoding = "UTF-8")
    expect_true(any(grepl(rscript_data_filename("bmp.csv", "es"), scr, fixed = TRUE)))
    csv <- utils::read.csv(output$`export-rscript_data`, check.names = FALSE,
                           fileEncoding = "UTF-8-BOM")
    expect_identical(nrow(csv), nrow(rv$results$data))

    ## an option changed after the run discards the results, with the reason
    session$setInputs(`analysis-estimand` = "rank")
    expect_null(rv$results)
    expect_identical(rv$results_stale, "dat_stale_options")
  })
})

test_that("the interface in English: the R script card is translated", {
  d <- utils::read.csv(file.path(examples_dir(numora_root()), "bmp.csv"),
                       check.names = FALSE, stringsAsFactors = FALSE)
  v <- list(responses = TI_RESP, group = "material", factor2 = NULL, block = NULL,
            id_col = "botella", order_col = NULL, unit_class = NULL)
  rv <- shiny::reactiveValues(lang = "en", raw = d, data = d, source_name = "bmp.csv",
                              vars = v, results = run_analysis(d, v, analysis_options()))
  shiny::testServer(mod_export_server, args = list(rv = rv), {
    # the static labels are translated in the browser, from the dictionary
    expect_match(html_of(output$body), "data-i18n=\"exp_rscript\"", fixed = TRUE)
    expect_identical(tr("exp_rscript", "en"), "Reproducible R script")
    cov <- html_of(output$rscript_coverage)
    expect_match(cov, tr("rs_sec_oneway", "en"), fixed = TRUE)
    expect_match(cov, tr("rs_lim_mde", "en"), fixed = TRUE)
    expect_no_match(cov, "planificación", fixed = TRUE)
    # a result computed outside the interface carries no inputs: no reopen note
    expect_no_match(html_of(output$body), tr("exp_record_reopen", "en"), fixed = TRUE)
    expect_null(jsonlite::fromJSON(output$record)$reopen)
  })
})
## --- El filtro de estabilidad de un análisis reabierto -------------------------------

test_that("a reopened analysis shows its stability filter in the controls of step 3", {
  f <- list(enabled = TRUE, role = "endpoint", reason = NULL, method = "periods",
            ref = "y", by = c("g", "u"), unit = "u", threshold = 5, k = 2.5,
            n_tail = 5, thr_unit = "abs", n_min = 4, max_trend = 1, which = "all",
            which_n = 1, reduce = TRUE)
  v <- filter_control_values(f, list(group = "g"))
  expect_identical(v$by, "g")
  expect_equal(v$ss_x, 5)
  expect_null(v$threshold)
  expect_identical(v$ss_unit, "abs")
  expect_equal(c(v$ss_nmin, v$ss_trend), c(4, 1))
  expect_identical(v$which, "all")
  expect_true(v$ss_reduce)
  fd <- utils::modifyList(f, list(method = "diff", role = "qc", reason = "startup_artefact",
                                  threshold = 0.3, by = "g", unit = NULL))
  vd <- filter_control_values(fd, list(group = "g"))
  expect_equal(vd$threshold, 0.3)
  expect_null(vd$ss_x)
  expect_identical(vd$filter_reason, "startup_artefact")
  expect_null(filter_control_values(list(enabled = FALSE)))
})


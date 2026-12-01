## ---------------------------------------------------------------------------
## test-dos-etapas.R -- tanda 3, N21: the pre-tests that choose the
## method (curvature of the curves, lack of fit of the dose line) declared as
## a two-stage procedure, and the history of the runs (stats_pretests.R). The
## numbers of the analyses do not change: only what is said about them.
## ---------------------------------------------------------------------------

pt_curves_csv <- function(k = 4, conds = c("A", "B", "C"), days = c(0, 2, 4, 7, 10, 14),
                          seed = 1, bend = 0) {
  set.seed(seed)
  do.call(rbind, lapply(seq_along(conds), function(j) {
    do.call(rbind, lapply(seq_len(k), function(i) {
      b <- stats::rnorm(1, 10, 1); s <- stats::rnorm(1, 1, 0.2) + (conds[j] == "C") * 0.5
      data.frame(reactor = paste0(conds[j], i), cond = conds[j], dia = days,
                 ch4 = b + s * days - bend * days^2 + stats::rnorm(length(days), 0, 0.5))
    }))
  }))
}
pt_curves_vars <- function() {
  list(responses = "ch4", group = "cond", factor2 = NULL, id_col = "reactor",
       order_col = NULL, unit_class = "curves")
}
pt_dose_csv <- function() {
  utils::read.csv(file.path(examples_dir(numora_root()), "botellas_metanol_dosis.csv"),
                  check.names = FALSE, stringsAsFactors = FALSE)
}
pt_dose_vars <- function() {
  list(responses = c("CH4 acumulado (mL)", "AGV (mg/L)"), group = "metanol (g/L)",
       dose = TRUE, id_col = "botella")
}

test_that("the curvature pre-test of the curves is declared, with its p", {
  s <- run_analysis(pt_curves_csv(), pt_curves_vars(), analysis_options())
  pt <- analysis_pretests(s)
  expect_identical(nrow(pt), 1L)
  expect_identical(pt$Pretest, "curvature")
  expect_equal(pt$P_value, s$curves$fits$Bend_p)
  expect_equal(pt$Threshold, CURVES_BEND_P)
  expect_identical(pt$Chosen, s$curves$fits$Method)
  expect_identical(pt$Outcome, if (s$curves$fits$Bent) "rejected" else "kept")
  # bent curves: the value of each unit answers
  sb <- run_analysis(pt_curves_csv(bend = 0.08), pt_curves_vars(), analysis_options())
  ptb <- analysis_pretests(sb)
  if (isTRUE(sb$curves$fits$Bent)) {
    expect_identical(ptb$Chosen, "units")
    expect_identical(ptb$Outcome, "rejected")
    expect_identical(ptb$Tried, "curvature>units")
  }
  for (lang in c("es", "en")) {
    m <- methods_paragraph(s, lang)
    expect_match(m, tr("pt_m_lme_car1", lang), fixed = TRUE)
    expect_match(m, "Rochon", fixed = TRUE)
    expect_false(grepl("{", m, fixed = TRUE))
    tab <- table_pretests(pt, lang)
    expect_identical(nrow(tab), 1L)
    expect_false(any(grepl("^pt_", unlist(tab))))
    expect_true(tr("pt_tab", lang) %in% names(all_tables(s, lang)))
  }
  expect_true("rochon2012" %in% report_refs_used(s))
})

test_that("the lack-of-fit pre-test of the dose is declared, and the slope kept", {
  s <- run_analysis(pt_dose_csv(), pt_dose_vars(),
                    analysis_options(modules = c("desc", "oneway")))
  pt <- analysis_pretests(s)
  expect_identical(unique(pt$Pretest), "lack_of_fit")
  expect_true(all(pt$Chosen == "slope"))
  sl <- s$dose$slopes[s$dose$slopes$Status != "too_few", ]
  expect_equal(pt$P_value, sl$LOF_p)
  expect_identical(pt$Reason == "lof_groups_advised", sl$LOF_p < DOSE_LOF_P)
  m <- methods_paragraph(s, "es")
  expect_match(m, "falta de ajuste", fixed = TRUE)
  f <- tempfile(fileext = ".html")
  render_report_html(s, f, "en", meta = list(methods = methods_paragraph(s, "en")))
  rep <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "")
  expect_match(rep, tr("pt_title", "en"), fixed = TRUE)
  expect_match(rep, "lack of fit", fixed = TRUE)
  unlink(f)
})

test_that("the numbers of the analyses do not change", {
  # the paragraph of before is still the beginning of the paragraph
  s <- run_analysis(pt_curves_csv(), pt_curves_vars(), analysis_options())
  expect_true(startsWith(methods_paragraph(s, "es"), methods_paragraph_core(s, "es")))
  # a one-way analysis has no pre-test, and its paragraph is the one of before
  d <- sim_groups(n = c(10, 12, 11), mean = c(0, 0.5, 1))
  s1 <- run_analysis(d, one_way_vars(), analysis_options())
  expect_null(analysis_pretests(s1))
  expect_identical(methods_paragraph(s1, "en"), methods_paragraph_core(s1, "en"))
  # recording the run changes no result
  r <- record_attempt(s1)
  expect_equal(r$state$oneway, s1$oneway)
  expect_equal(r$state$curves, s1$curves)
})

test_that("the history keeps every run with the same data, and what changed", {
  d <- sim_groups(n = c(10, 12, 11), mean = c(0, 0.5, 1))
  s1 <- run_analysis(d, one_way_vars(), analysis_options(), source_name = "a.csv")
  r1 <- record_attempt(s1)
  expect_identical(nrow(r1$history), 1L)
  expect_identical(r1$history$Changed, "")
  s2 <- run_analysis(d, one_way_vars(), analysis_options(estimand = "rank"),
                     source_name = "a.csv")
  r2 <- record_attempt(s2, r1$history)
  expect_identical(nrow(r2$history), 2L)
  expect_match(r2$history$Changed[2], "Estimand", fixed = TRUE)
  expect_identical(r2$state$provenance$attempts$Run, 1:2)
  # in the record, the report and the methods
  js <- jsonlite::fromJSON(analysis_record_json(r2$state))
  expect_identical(js$provenance$attempts$Run, 1:2)
  for (lang in c("es", "en")) {
    m <- methods_paragraph(r2$state, lang)
    expect_match(m, tr("hist_meth", lang, n = 2, run = 2), fixed = TRUE)
    tab <- table_attempts(r2$state$attempts, lang)
    expect_identical(nrow(tab), 2L)
    expect_match(tab[[1]][2], tr("hist_reported", lang), fixed = TRUE)
    expect_false(any(grepl("hist_", unlist(tab), fixed = TRUE)))
    pv <- provenance_table(r2$state$provenance, lang)
    expect_true(tr("hist_prov", lang) %in% pv[[1]])
    f <- tempfile(fileext = ".html")
    render_report_html(r2$state, f, lang, meta = list(methods = m))
    rep <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "")
    expect_match(rep, tr("hist_title", lang), fixed = TRUE)
    unlink(f)
  }
  # another file starts a new history
  d2 <- sim_groups(n = c(10, 12, 11), mean = c(0, 0.5, 1), seed = 2)
  s3 <- run_analysis(d2, one_way_vars(), analysis_options(), source_name = "b.csv")
  r3 <- record_attempt(s3, r2$history)
  expect_identical(nrow(r3$history), 1L)
})

test_that("step 4 records every run in the history", {
  d <- sim_groups(n = c(10, 12, 11), mean = c(0, 0.5, 1))
  rv <- shiny::reactiveValues(data = d, raw = d, vars = one_way_vars(), lang = "es",
                              manifest = NULL, filter = NULL, source_name = "a.csv")
  shiny::testServer(mod_analysis_server, args = list(rv = rv), {
    session$flushReact()
    session$setInputs(modules = c("desc", "oneway"), estimand = "mean", comparisons = "all")
    session$setInputs(run = 1)
    expect_identical(nrow(rv$results$attempts), 1L)
    session$setInputs(estimand = "trimmed")
    session$setInputs(run = 2)
    expect_identical(nrow(rv$results$attempts), 2L)
  })
})

test_that("the methods paragraph reaches step 6 for every kind of analysis", {
  s <- run_analysis(pt_curves_csv(), pt_curves_vars(), analysis_options())
  rv <- shiny::reactiveValues(results = s, lang = "es", source_name = "c.csv",
                              current_plots = NULL)
  shiny::testServer(mod_export_server, args = list(rv = rv), {
    expect_true(nzchar(methods_text()))
  })
})

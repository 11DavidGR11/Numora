## ---------------------------------------------------------------------------
## test-registro-resultados.R -- the registry of results (results_registry.R;
## NC-16 and NC-6 of the audit of 04-10-2026): every design is shown on
## screen, in the report and in the exported tables from ONE entry, and the
## analysis record (JSON) holds the results of every design.
## ---------------------------------------------------------------------------

# One result of each design, with the record key it must write.
rr_states <- local({
  cache <- NULL
  function() {
    if (!is.null(cache)) return(cache)
    set.seed(3)
    base <- stats::rnorm(8, 50, 10)
    pd <- do.call(rbind, lapply(1:2, function(j) {
      data.frame(matraz = paste0("M", 1:8), fase = c("antes", "después")[j],
                 od = base + (j - 1) * 2 + stats::rnorm(8, 0, 1))
    }))
    set.seed(1)
    days <- c(0, 2, 4, 7, 10, 14)
    cd <- do.call(rbind, lapply(1:3, function(j) do.call(rbind, lapply(1:4, function(i) {
      b <- stats::rnorm(1, 10, 1); s <- stats::rnorm(1, 1, 0.2) + (j == 3) * 0.5
      data.frame(reactor = paste0(LETTERS[j], i), cond = LETTERS[j], dia = days,
                 ch4 = b + s * days + stats::rnorm(6, 0, 0.5))
    }))))
    set.seed(1)
    t5 <- data.frame(g = rep(c("a", "b", "c"), each = 10), f2 = rep(c("x", "y"), 15))
    t5$y <- stats::rnorm(30, rep(c(0, 0.5, 1.5), each = 10))
    t5$z <- t5$y + stats::rnorm(30, 0.2, 0.3)
    t5$w <- stats::rnorm(30)
    o <- analysis_options()
    cache <<- list(
      reactor = list(run_analysis(example_csv("continuous_reactor.csv"),
                                  list(responses = "CH4 (%)", group = "etapa",
                                       unit_class = "single_unit"), o), "reactor"),
      paired = list(run_analysis(pd, list(responses = "od", group = "fase", id_col = "matraz",
                                          unit_class = "paired"), o), "paired"),
      curves = list(run_analysis(cd, list(responses = "ch4", group = "cond", id_col = "reactor",
                                          unit_class = "curves"), o), "curves"),
      dose = list(run_analysis(example_csv("botellas_metanol_dosis.csv"),
                               list(responses = c("CH4 acumulado (mL)", "AGV (mg/L)"),
                                    group = "metanol (g/L)", dose = TRUE, id_col = "botella"),
                               analysis_options(modules = c("desc", "oneway", "cor"))),
                  c("dose", "correlation")),
      block = list(run_analysis(example_csv("bmp_tres_inoculos.csv"),
                                list(responses = "BMP (NmL CH4/g SV)", group = "sustrato",
                                     block = "inoculo", id_col = "botella"), o), "block"),
      ancova = list(run_analysis(example_csv("bmp_inoculo_covariable.csv"),
                                 list(responses = "BMP (NmL CH4/g SV)", group = "sustrato",
                                      id_col = "botella", covariates = "inoculo (g SV)",
                                      lm_kind = "ancova"), o), "linear_model"),
      categorical = list(run_analysis(example_csv("placas_fitotoxicidad.csv"),
                                      list(responses = "germinadas", group = "tratamiento",
                                           id_col = "placa", response_type = "binomial",
                                           trials_col = "semillas"), o), "categorical"),
      gompertz = list(run_analysis(example_csv("bmp_cinetica.csv"),
                                   list(responses = "CH4 acumulado (mL/g SV)", group = "sustrato",
                                        id_col = "botella", unit_class = "curves"),
                                   analysis_options(curve_model = "gompertz")), "nonlinear"),
      tanda5 = list(run_analysis(t5, one_way_vars(c("y", "z")),
                                 analysis_options(t5 = list(agree = TRUE, pcor = TRUE,
                                                            pcor_controls = "w", bayes = TRUE))),
                    c("one_way", "agreement", "partial_correlation", "bayes_factors")))
    cache
  }
})

test_that("the registry holds every design, each with its record", {
  ids <- names(results_sections())
  expect_true(all(c("reactor", "paired", "curves", "categorical", "nonlinear", "dose",
                    "correlation", "block", "linear_model", "complementary", "one_way",
                    "two_way", "sensitivity", "censored_survival") %in% ids))
  # every component the analysis can give has an entry (or is metadata)
  comps <- unique(vapply(results_sections(), function(e) e$component, ""))
  expect_true(all(c("reactor", "paired", "curves", "dose", "block", "correlation", "t2b",
                    "categorical", "nonlinear", "censored_surv", "tanda5", "oneway",
                    "twoway", "sensitivity", "independence") %in% comps))
  # a design drawn by the registry names every table it shows on screen
  for (s in results_sections("design")) {
    if (is.function(s$report)) next
    expect_true(length(s$tables) > 0, info = s$id)
  }
})

test_that("the record (JSON) holds the results of every design (NC-6)", {
  for (nm in names(rr_states())) {
    st <- rr_states()[[nm]][[1]]
    keys <- rr_states()[[nm]][[2]]
    js <- as.character(analysis_record_json(st))
    rec <- jsonlite::fromJSON(js, simplifyVector = FALSE)
    expect_identical(rec$record_version, 3L, info = nm)
    for (k in keys) {
      expect_false(is.null(rec[[k]]), info = paste(nm, k))
      expect_true(length(rec[[k]]) > 0, info = paste(nm, k))
    }
    # the keys of version 2 are still there
    expect_true(all(c("one_way", "sensitivity", "independence", "validation_controls",
                      "two_way", "issues") %in% names(rec)), info = nm)
  }
  # the numbers are those of the tables
  st <- rr_states()$block[[1]]
  rec <- jsonlite::fromJSON(analysis_record_json(st))
  expect_equal(rec$block$contrasts$P_adj, st$block$contrasts$P_adj)
  st <- rr_states()$paired[[1]]
  rec <- jsonlite::fromJSON(analysis_record_json(st))
  expect_equal(rec$paired$contrasts$Estimate, st$paired$contrasts$Estimate)
  st <- rr_states()$ancova[[1]]
  rec <- jsonlite::fromJSON(analysis_record_json(st))
  expect_equal(rec$linear_model$contrasts$P_adj, st$t2b$contrasts$P_adj)
  # the per-row data of the figures stay out of it
  st <- rr_states()$curves[[1]]
  rec <- jsonlite::fromJSON(analysis_record_json(st), simplifyVector = FALSE)
  expect_null(rec$curves$points)
  expect_false(is.null(rec$curves$units))
  # a one-way analysis without the new parts writes none of them
  rec <- jsonlite::fromJSON(analysis_record_json(rr_states()$tanda5[[1]]),
                            simplifyVector = FALSE)
  expect_false(any(c("reactor", "paired", "curves", "dose", "block", "linear_model",
                     "categorical", "nonlinear") %in% names(rec)))
})

test_that("the report and the exported tables show the same tables of each design", {
  for (nm in setdiff(names(rr_states()), "tanda5")) {
    st <- rr_states()[[nm]][[1]]
    for (lang in c("es", "en")) {
      tabs <- all_tables(st, lang)
      f <- tempfile(fileext = ".html")
      render_report_html(st, f, lang = lang)
      html <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
      for (s in results_present(st, "design")) {
        if (is.function(s$report)) next
        x <- st[[s$component]]
        expect_match(html, html_escape(tr(results_key(s$title, x), lang)), fixed = TRUE,
                     info = paste(nm, s$id, lang))
        for (t in results_section_tables(s, x)) {
          title <- tr(results_key(t$key, x), lang)
          expect_true(title %in% names(tabs), info = paste(nm, s$id, title))
          expect_match(html, html_escape(title), fixed = TRUE, info = paste(nm, title))
        }
      }
    }
  }
})

test_that("the results page draws each design from its entry", {
  for (nm in c("reactor", "paired", "curves", "dose", "block")) {
    st <- rr_states()[[nm]][[1]]
    rv <- shiny::reactiveValues(results = st, lang = "es")
    shiny::testServer(mod_results_server, args = list(rv = rv), {
      session$flushReact()
      body <- paste(as.character(output$body$html), collapse = "")
      s <- results_present(st, "design")[[1]]
      for (t in results_section_tables(s, st[[s$component]])) {
        expect_match(body, session$ns(t$out), fixed = TRUE, info = paste(nm, t$out))
        expect_match(body, tr(t$key, "es"), fixed = TRUE, info = paste(nm, t$key))
      }
      expect_match(body, session$ns(paste0(s$prefix, "_plot")), fixed = TRUE)
      # the figure handed to the export module is that of the design
      do.call(session$setInputs, stats::setNames(list(st[[s$component]]$responses[1]),
                                                 paste0(s$prefix, "_plot_var")))
      expect_true(inherits(rv$current_plots$groups, "ggplot"), info = nm)
    })
  }
})

## --- the R script covers every design (NC-14) -------------------------------------

test_that("every section of the R script has its title in both languages", {
  expect_bilingual(paste0("rs_sec_", vapply(rscript_sections(), `[[`, "", "id")))
})

test_that("no design is left without its section of the R script", {
  for (nm in names(rr_states())) {
    st <- rr_states()[[nm]][[1]]
    cv <- rscript_coverage(st)
    expect_true(length(cv$sections) > 0, info = nm)
    expect_false(any(grepl("sin sección en el guion", cv$uncovered, fixed = TRUE)),
                 info = paste(nm, paste(cv$uncovered, collapse = " | ")))
    for (lang in c("es", "en")) {
      txt <- paste(unlist(rscript_coverage_text(st, lang)), collapse = " ")
      expect_no_match(txt, c(es = "sin sección en el guion", en = "no section in the script")[[lang]],
                      fixed = TRUE, info = paste(nm, lang))
    }
  }
})

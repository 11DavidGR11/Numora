## Presentation fixes: the texts of DataTables in the language of the page,
## headers that do not change letters, the level words of a QC table, the
## decimal mark of each language, the export layout, the base font of
## the pandoc report, singulars, and the units written for reading.

## --- B2: the decimal mark ------------------------------------------------------

test_that("numbers use a decimal comma in Spanish and a point in English", {
  expect_identical(num_fmt(c(3.14159, NA), 2, "es"), c("3,14", "-"))
  expect_identical(num_fmt(3.14159, 2, "en"), "3.14")
  expect_identical(num_fmt(3.14159, 2), "3.14")            # no language: a point
  expect_identical(num_fmt(-12, 0, "es"), "-12")
  expect_identical(p_fmt(c(0.0312, 0.0004, NA), lang = "es"), c("0,031", "<0,001", "-"))
  expect_identical(p_fmt(c(0.0312, 0.0004), lang = "en"), c("0.031", "<0.001"))
  # With a decimal comma, the two ends of an interval are split by a semicolon.
  expect_identical(ci_fmt(0.123, 0.5, 2, "es"), "[0,12; 0,50]")
  expect_identical(ci_fmt(0.123, 0.5, 2, "en"), "[0.12, 0.50]")
  expect_identical(est_ci_fmt(1.5, 0.2, 2.8, 1, lang = "es"), "1,5 [0,2; 2,8]")
  expect_identical(pct_fmt(12.34, 1, "es"), "12,3 %")
  expect_identical(pct_fmt(12.34, 1, "en"), "12.3%")
  expect_identical(localise_decimal("1.25", "es"), "1,25")
  expect_identical(list_sep("es"), "; ")
  expect_identical(list_sep("en"), ", ")
})

test_that("a file export pins the decimal point whatever the language", {
  expect_identical(with_decimal_mark(".", num_fmt(1.5, 1, "es")), "1.5")
  expect_identical(with_decimal_mark(".", ci_fmt(1, 2, 1, "es")), "[1.0, 2.0]")
  expect_null(getOption("numora.decimal"))                 # restored afterwards
  expect_identical(num_fmt(1.5, 1, "es"), "1,5")
})

test_that("the numbers put into a sentence follow the language", {
  expect_match(tr("val_filter_aggressive", "es", pct = 12.5), "12,5 %", fixed = TRUE)
  expect_match(tr("val_filter_aggressive", "en", pct = 12.5), "12.5%", fixed = TRUE)
  # Text arguments are left alone: a version or a file name is not a number.
  expect_match(tr("fmt_pct", "es", x = "v1.2"), "v1.2", fixed = TRUE)
  # The level of an interval (an exact Hodges-Lehmann one may reach 97.1 %).
  expect_match(tr("ci_level", "es", conf = 97.1), "97,1", fixed = TRUE)
  expect_match(tr("ci_level", "en", conf = 97.1), "97.1", fixed = TRUE)
  # A list of numbers written with a decimal comma is split by semicolons.
  expect_match(tr("fmt_pct", "es", x = c(0.5, 1.5)), "0,5; 1,5", fixed = TRUE)
})

test_that("the printed tables use the decimal mark of the language, the files a point", {
  st <- run_analysis(sim_groups(n = c(6, 7, 8), mean = c(0, 1.3, 2.1)), one_way_vars())
  cells <- function(tabs) unlist(lapply(tabs, function(t) as.character(unlist(t))))
  es <- cells(all_tables(st, "es"))
  en <- cells(all_tables(st, "en"))
  file_es <- cells(with_decimal_mark(".", all_tables(st, "es")))
  expect_true(any(grepl("^-?[0-9]+,[0-9]+$", es)))
  expect_false(any(grepl("^-?[0-9]+\\.[0-9]+$", es)))
  expect_true(any(grepl("^-?[0-9]+\\.[0-9]+$", en)))
  expect_false(any(grepl("^-?[0-9]+,[0-9]+$", en)))
  expect_false(any(grepl("^-?[0-9]+,[0-9]+$", file_es)))
  expect_true(any(grepl("^-?[0-9]+\\.[0-9]+$", file_es)))
})

## --- B8: singulars ---------------------------------------------------------------

test_that("a count of one takes the singular sentence", {
  expect_identical(tr("clean_manual_count", "es", n = 1), "1 fila excluida a mano.")
  expect_identical(tr("clean_manual_count", "es", n = 2), "2 filas excluidas a mano.")
  expect_identical(tr("clean_manual_count", "en", n = 1L), "1 row excluded by hand.")
  one <- issue("warning", "val_filter_thin_groups", n = 1, min = 3)
  expect_match(issue_text(one, "es"), "^Tras la depuración queda 1 condición con menos de 3")
  expect_match(issue_text(one, "en"), "^After cleaning, 1 condition is left")
  # It no longer says "filter": the rows may have been excluded by hand.
  expect_no_match(issue_text(one, "es"), "filtro", fixed = TRUE)
  two <- issue("warning", "val_filter_thin_groups", n = 2, min = 3)
  expect_match(issue_text(two, "es"), "quedan 2 condiciones", fixed = TRUE)
  expect_match(issue_text(list(key = "note_sens_reversed", args = list(n = 1)), "en"),
               "^1 result changes sign")
  # {m} counts too when there is no {n}; tr_n() still works on top of it.
  expect_identical(tr_n("meth_family_one", 1, "en", family = "primary", m = 1,
                        method = "Holm", vars = "y"),
                   "primary family (1 hypothesis, Holm: y)")
})

test_that("every singular has its plural, both languages and no new placeholder", {
  ph <- function(s) sort(unique(regmatches(s, gregexpr("[{][a-z_]+[}]", s))[[1]]))
  sing <- grep("_sing$", names(I18N), value = TRUE)
  expect_true(length(sing) >= 20)
  expect_bilingual(sing)   # (the same placeholders in both: test-i18n.R)
  base <- sub("_sing$", "", sing)
  expect_identical(base[!base %in% names(I18N)], character(0))
  new_ph <- vapply(sing, function(k) {
    !all(ph(I18N[[k]][["es"]]) %in% ph(I18N[[sub("_sing$", "", k)]][["es"]]))
  }, logical(1))
  expect_identical(sing[new_ph], character(0))
})

## --- A9: DataTables in the language of the page ------------------------------------

test_that("DataTables gets its texts and decimal mark from the dictionary", {
  keys <- c("emptyTable", "info", "infoEmpty", "infoFiltered", "lengthMenu",
            "loadingRecords", "processing", "search", "zeroRecords", "paginate",
            "aria", "decimal", "thousands")
  for (lang in c("es", "en")) {
    l <- dt_language(lang)
    expect_true(all(keys %in% names(l)), info = lang)
    expect_true(all(c("first", "last", "next", "previous") %in% names(l$paginate)))
    expect_no_match(unlist(l), "^dt_")                     # no key left untranslated
    expect_false(any(grepl("url", names(l), ignore.case = TRUE)))
  }
  expect_identical(dt_language("es")$decimal, ",")
  expect_identical(dt_language("en")$decimal, ".")
  expect_identical(dt_language("en")$search, "Search:")
  expect_identical(dt_language("es")$paginate$`next`, "Siguiente")
  expect_match(dt_language("es")$info, "_TOTAL_", fixed = TRUE)
  # Before the session has a language: the default one, texts and mark alike.
  expect_identical(dt_language(NULL), dt_language(DEFAULT_LANG))

  tab <- data.frame(a = c("x", "y"), b = c("0,12", "0,50"))
  en <- dt_table(tab, lang = "en")
  expect_identical(en$x$options$language$search, "Search:")
  expect_identical(en$x$options$language$decimal, ".")
  # Outside a session, the default language.
  expect_identical(dt_session_lang(), DEFAULT_LANG)
  expect_identical(dt_table(tab)$x$options$language$decimal, ",")
})

test_that("long text columns wrap and numbers stay on one line", {
  tab <- data.frame(n = c(1, 2),
                    test = c("Welch's t-test with Games-Howell comparisons", "x"),
                    p = c("0.01", "0.2"))
  defs <- dt_wrap_defs(tab)
  cls <- vapply(defs, `[[`, character(1), "className")
  expect_setequal(cls, c("dt-body-nowrap", "dt-wrap"))
  wrap <- unlist(defs[[which(cls == "dt-wrap")]]$targets)
  expect_identical(wrap, 1L)                               # 0-based: the second column
  expect_identical(unlist(defs[[which(cls == "dt-body-nowrap")]]$targets), c(0L, 2L))
  expect_length(dt_wrap_defs(data.frame(a = 1:3)), 1)
})

## --- A10: headers that keep their letters ------------------------------------------

test_that("no header or label changes the letters of units and symbols", {
  css <- as.character(app_css())
  rules <- regmatches(css, gregexpr("[^{}]+[{][^{}]*uppercase[^{}]*[}]", css))[[1]]
  sel <- trimws(sub("[{].*$", "", rules))
  # Only the fixed tag of the brand ("Comparación de grupos") is capitalised.
  expect_identical(sel, ".brand-tag")
  expect_no_match(as.character(report_css()), "uppercase", fixed = TRUE)
})

## --- FA-5 (decision 5a of 13-11): BioTracker's status colours ---------------------------

test_that("warnings, errors and information take BioTracker's amber, red and grey", {
  css <- as.character(app_css())
  root <- regmatches(css, regexpr(":root [{][^}]*[}]", css))
  dark <- regmatches(css, regexpr("\\[data-bs-theme='dark'\\] [{][^}]*--app-warn[^}]*[}]", css))
  val <- function(block, v) sub(paste0(".*--app-", v, ":\\s*(#[0-9a-f]{6});.*"), "\\1", block)
  expect_identical(vapply(c("warn", "warn-soft", "danger", "danger-soft", "info", "info-soft"), val, "", block = root),
                   c(warn = "#92400e", `warn-soft` = "#fef3c7", danger = "#b91c1c", `danger-soft` = "#fee2e2",
                     info = "#475569", `info-soft` = "#f1f5f9"))
  expect_identical(vapply(c("warn", "danger", "info"), val, "", block = dark),
                   c(warn = "#fbbf24", danger = "#fca5a5", info = "#cbd5e1"))
  expect_match(css, ".app-alert.alert-info { background: var(--app-info-soft); border-color: var(--app-info);", fixed = TRUE)
  app_r <- paste(readLines(file.path(numora_root(), "R", "app.R"), encoding = "UTF-8"), collapse = "\n")
  th <- vapply(c("warning", "danger", "info"), function(k) sub(paste0(".*\\b", k, " = \"(#[0-9a-f]{6})\".*"), "\\1", app_r), "")
  expect_identical(unname(th), c("#92400e", "#b91c1c", "#475569"))
})

## --- B1: the level of a message as a word ---------------------------------------------

test_that("the level of a message is written as a word", {
  expect_identical(level_label(c("warning", "ERROR", "info", "other", NA), "es"),
                   c("Aviso", "Error", "Información", "other", ""))
})

## --- C: units written for reading ----------------------------------------------------

test_that("units are written with sub- and superscripts on the page only", {
  expect_identical(pretty_unit("NmL CH4 g VS-1"), "NmL CH₄ g VS⁻¹")
  expect_identical(pretty_unit("g COD m-3 d-1"), "g COD m⁻³ d⁻¹")
  expect_identical(pretty_unit(c("m3", "H2S ppmv", "%", "mg/L", "", NA)),
                   c("m³", "H₂S ppmv", "%", "mg/L", "", NA))
  expect_identical(pretty_unit("NmL CH4/g SV"), "NmL CH₄/g SV")
  expect_identical(pretty_unit("CO2-eq"), "CO2-eq")        # not a formula to guess at
})

## --- B5: the report prints at the size of the application --------------------------
## (the pandoc route and its 16 px patch are gone since Numora 1.2.0, NC-1)

test_that("the report prints its text at 15 px", {
  expect_match(report_css(), "font-size:15px", fixed = TRUE)
})

## --- B4 and C: the export step ---------------------------------------------------------

test_that("the export step lays out its tables and figure preview", {
  st <- run_analysis(sim_groups(n = c(6, 7, 8), mean = c(0, 1.3, 2.1)), one_way_vars())
  rv <- numora_rv(results = st)
  shiny::testServer(mod_export_server, args = list(rv = rv), {
    html <- output$body$html
    expect_match(html, "exp-controls", fixed = TRUE)
    expect_match(html, "exp-buttons", fixed = TRUE)
    expect_match(html, "exp_preview_rows", fixed = TRUE)
    expect_match(html, "plot-frame", fixed = TRUE)
    expect_match(html, ns("figure_preview"), fixed = TRUE)
    # The tables are built for the files with the decimal point; the
    # "Standard" CSV keeps it and "Excel in Spanish" (the default in Spanish)
    # turns the single numbers into decimal commas, with ";" between fields.
    tabs <- export_tables()
    session$setInputs(table = names(tabs)[1], csv_style = "standard")
    expect_match(output$table_preview, "[0-9],[0-9]")      # the screen: a comma
    csv <- readLines(output$csv, encoding = "UTF-8", warn = FALSE)
    expect_no_match(csv, "[0-9],[0-9]")
    expect_match(paste(csv, collapse = "\n"), "[0-9][.][0-9]")
    session$setInputs(csv_style = "excel_es")
    csv <- paste(readLines(output$csv, encoding = "UTF-8", warn = FALSE), collapse = "\n")
    expect_match(csv, ";", fixed = TRUE)
    expect_match(csv, "[0-9],[0-9]")
  })
})

test_that("the texts of this file exist in both languages", {
  keys <- c("dt_empty", "dt_info", "dt_info_empty", "dt_info_filtered", "dt_length_menu",
            "dt_loading", "dt_processing", "dt_search", "dt_zero", "dt_first", "dt_last",
            "dt_next", "dt_previous", "dt_sort_asc", "dt_sort_desc", "dt_thousands",
            "lvl_error", "lvl_warning", "lvl_info", "exp_preview_rows",
            "exp_fig_unavailable", "sb_resize_label", "sb_resize_title",
            "sb_resize_help", "sb_toggle")
  expect_bilingual(keys)
  # The side panel labels bslib writes in English are translated on the page.
  js <- paste(as.character(i18n_head()), collapse = "")
  expect_match(js, "bslib-sidebar-resize-handle", fixed = TRUE)
  expect_match(js, "sb_toggle", fixed = TRUE)
})

## --- El singular de los métodos y los porcentajes ------------------------------------

test_that("the methods sentences use the singular for one hypothesis", {
  expect_identical(tr_n("meth_family_one", 1, "en", family = "primary", m = 1,
                        method = "no adjustment", vars = "y"),
                   "primary family (1 hypothesis, no adjustment: y)")
  expect_identical(tr_n("meth_family_one", 2, "en", family = "primary", m = 2,
                        method = "Holm", vars = "y, z"),
                   tr("meth_family_one", "en", family = "primary", m = 2,
                      method = "Holm", vars = "y, z"))
  # A key without a singular is left alone.
  expect_identical(tr_n("lbl_yes", 1, "en"), tr("lbl_yes", "en"))
  expect_identical(tr_n("meth_family_one", NA, "en", family = "f", m = NA,
                        method = "x", vars = "y"),
                   tr("meth_family_one", "en", family = "f", m = NA,
                      method = "x", vars = "y"))

  st <- run_analysis(sim_groups(n = c(4, 4), mean = c(0, 2)), one_way_vars(),
                     analysis_options(reference_level = "a", comparisons = "control"))
  for (lang in c("es", "en")) {
    m <- methods_paragraph(st, lang)
    expect_match(m, tr("meth_control_sing", lang, level = "a"), fixed = TRUE)
  }
  expect_match(families_sentence(st$oneway, "en"), "(1 hypothesis,", fixed = TRUE)
  expect_no_match(families_sentence(st$oneway, "en"), "hypotheses", fixed = TRUE)
})

test_that("percentages follow the style of the language", {
  expect_identical(pct_fmt(c(12.34, NA), 1, "es"), c("12,3 %", "-"))
  expect_identical(pct_fmt(c(12.34, NA), 1, "en"), c("12.3%", "-"))
  expect_identical(pct_fmt(95, 0, "en"), "95%")
  expect_identical(pct_fmt(numeric(0), 1, "es"), character(0))

  d3 <- sim_groups(n = c(4, 4, 4), mean = c(0, 2, 3))
  st <- run_analysis(d3, one_way_vars(),
                     analysis_options(reference_level = "a", comparisons = "control"))
  pl_es <- table_planning(st$oneway, "es")
  pl_en <- table_planning(st$oneway, "en")
  expect_true(all(grepl("[0-9] %$", pl_es[[ncol(pl_es)]])))
  expect_true(all(grepl("[0-9]%$", pl_en[[ncol(pl_en)]])))
  expect_true(all(grepl("^[0-9.]+%$", table_control(st$oneway, "en")[[5]])))
  expect_true(all(grepl("^[0-9,]+ %$", table_control(st$oneway, "es")[[5]])))
})

## --- Una p que se escribiría como alfa (NA-13) ---------------------------------------

test_that("a p that would print as alpha gets the decimals that tell them apart (NA-13)", {
  expect_identical(p_fmt(0.0496, lang = "es"), "0,050")
  expect_identical(p_fmt(0.0496, lang = "es", alpha = 0.05), "0,0496")
  expect_identical(p_fmt(0.04996, alpha = 0.05), "0.04996")
  expect_identical(p_fmt(c(0.2, 0.0003, NA), alpha = 0.05), c("0.200", "<0.001", "-"))
  r <- list(P_adj = 0.0496, Family = "primary", k = 2)
  expect_match(sig_badge_html(r, 0.05, "es"), "(0,0496) es menor que", fixed = TRUE)
})


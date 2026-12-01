## ---------------------------------------------------------------------------
## test-dosis.R -- Numora 2.9.0, phase C of PLAN_AMPLIACION.md: a numeric
## dose and the correlation between responses (stats_dose.R, ui_dose.R and
## their place in the steps 2 to 6).
## ---------------------------------------------------------------------------

dose_csv <- function() {
  utils::read.csv(file.path(examples_dir(numora_root()), "botellas_metanol_dosis.csv"),
                  check.names = FALSE, stringsAsFactors = FALSE)
}
dose_vars <- function(dose = TRUE) {
  list(responses = c("CH4 acumulado (mL)", "AGV (mg/L)"), group = "metanol (g/L)",
       dose = dose, id_col = "botella")
}

test_that("the levels of a factor are read as doses only when all are numbers", {
  expect_equal(unname(dose_values(c("0", "0,5", "2 g/L", "2 g/L"))), c(0, 0.5, 2))
  expect_null(dose_values(c("0", "Lodo")))
  expect_equal(unname(dose_values(c(0, 1, 4))), c(0, 1, 4))
})

test_that("the slope is the Welch slope of the dose means", {
  d <- dose_csv()
  dx <- dose_analysis(d, "CH4 acumulado (mL)", "metanol (g/L)")
  s <- dx$slopes
  # by hand: the least-squares slope of the dose means, each with its variance
  y <- d[["CH4 acumulado (mL)"]]; x <- d[["metanol (g/L)"]]
  m <- tapply(y, x, mean); v <- tapply(y, x, stats::var); n <- tapply(y, x, length)
  xx <- as.numeric(names(m)); cc <- (xx - mean(xx)) / sum((xx - mean(xx))^2)
  expect_equal(s$Estimate, sum(cc * m))
  expect_equal(s$SE, sqrt(sum(cc^2 * v / n)))
  df <- sum(cc^2 * v / n)^2 / sum((cc^2 * v / n)^2 / (n - 1))
  expect_equal(s$df, df, tolerance = 1e-8)
  expect_lt(s$CI_high, 0)
  expect_gt(s$LOF_p, 0.05)
  expect_true("val_dose_heteroscedastic" %in% keys_in(dose_issues(dx)))
})

test_that("a curve is caught by the lack of fit, and few doses give no slope", {
  set.seed(9)
  x <- rep(c(0, 1, 2, 4, 8), each = 4)
  d <- data.frame(g = as.character(x), y = 10 * (1 - exp(-x)) + stats::rnorm(20, 0, 0.3))
  dx <- dose_analysis(d, "y", "g")
  expect_lt(dx$slopes$LOF_p, 0.05)
  expect_true("val_dose_lof" %in% keys_in(dose_issues(dx)))
  two <- data.frame(g = rep(c("0", "1"), each = 3), y = c(1, 2, 3, 4, 5, 6))
  d2 <- dose_analysis(two, "y", "g")
  expect_identical(d2$slopes$Status, "too_few")
  expect_true("val_dose_too_few" %in% keys_in(dose_issues(d2)))
})

test_that("Spearman with Fieller's variance and Pearson with Fisher's z", {
  d <- dose_csv()
  cx <- correlation_analysis(d, c("CH4 acumulado (mL)", "AGV (mg/L)"))
  a <- d[["CH4 acumulado (mL)"]]; b <- d[["AGV (mg/L)"]]; n <- length(a)
  rs <- stats::cor(a, b, method = "spearman")
  expect_equal(cx$Spearman, rs)
  expect_equal(cx$S_low, tanh(atanh(rs) - stats::qnorm(0.975) * sqrt(1.06 / (n - 3))))
  expect_equal(cx$P_high, tanh(atanh(stats::cor(a, b)) + stats::qnorm(0.975) / sqrt(n - 3)))
  expect_lt(cx$S_p_adj, 0.01)
  expect_null(correlation_analysis(d, "AGV (mg/L)"))
})

test_that("within the treatments: each unit minus its treatment's mean, then Pearson (decision 8)", {
  set.seed(26)
  d <- data.frame(t = rep(c("A", "B", "C", "D"), each = 3), x = stats::rnorm(12), y = stats::rnorm(12),
                  z = stats::rnorm(12))
  d$x <- d$x + rep(c(0, 5, 9, 2), each = 3); d$y <- d$y + d$x / 2
  cw <- correlation_within(d, c("x", "y", "z"), "t")
  rx <- d$x - stats::ave(d$x, d$t); ry <- d$y - stats::ave(d$y, d$t)
  r <- stats::cor(rx, ry); df <- 12 - 4 - 1
  expect_equal(cw$Pearson[1], r)
  expect_equal(cw$P_p[1], 2 * stats::pt(-abs(r * sqrt(df / (1 - r^2))), df))
  expect_equal(c(cw$P_low[1], cw$P_high[1]), tanh(atanh(r) + c(-1, 1) * stats::qnorm(0.975) / sqrt(12 - 4 - 2)))
  expect_equal(cw$P_p_adj, stats::p.adjust(cw$P_p, "holm"))
  expect_identical(cw$Groups, rep(4L, 3)); expect_identical(cw$Strata, rep("", 3))
  # the partial correlation with the treatment as control gives the same
  pc <- partial_correlation(cbind(d, stats::model.matrix(~ t, d)[, -1]), c("x", "y"), c("tB", "tC", "tD"))
  expect_equal(cw$Pearson[1], pc$Pearson); expect_equal(cw$P_p[1], pc$P_p)
  # one treatment: nothing to remove; fewer than 3 degrees of freedom: no number
  expect_null(correlation_within(d[d$t == "A", ], c("x", "y"), "t"))
  few <- correlation_within(d[d$t %in% c("A", "B"), ][-1, ], c("x", "y"), "t")
  expect_true(all(is.na(few$Pearson))); expect_null(table_correlations_within(few, "es"))
  # with several experiments (8.4), the mean of each treatment in its experiment
  d2 <- rbind(d, transform(d, x = x + 40, y = y - 30))
  s <- structure(rep(c("E1", "E2"), each = 12), column = "experimento")
  cw2 <- correlation_within(d2, c("x", "y"), "t", strata = s)
  expect_identical(cw2$Groups, 8L); expect_identical(cw2$Strata, "experimento")
  expect_equal(cw2$Pearson, r)
  expect_false(isTRUE(all.equal(correlation_within(d2, c("x", "y"), "t")$Pearson, r)))
})

test_that("the report and the record carry the table within the treatments", {
  d <- dose_csv()
  s <- run_analysis(d, dose_vars(FALSE), analysis_options(modules = c("desc", "oneway", "cor")))
  expect_identical(s$correlation_within$Groups[1], 5L)
  expect_match(methods_paragraph(s, "es"), tr("cr_meth_within", "es"), fixed = TRUE)
  expect_true(tr("cr_within_tab", "es") %in% names(all_tables(s, "es")))
  expect_false(is.null(results_record(s)$correlation_within))
  f <- tempfile(fileext = ".html")
  render_report_html(s, f, "es")
  rep <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "")
  i <- regexpr(tr("cr_within_tab", "es"), rep, fixed = TRUE)
  j <- regexpr(tr("cr_all_tab", "es"), rep, fixed = TRUE)
  expect_true(i > 0 && j > i)
  expect_match(rep, tr("cr_all_caveat", "es"), fixed = TRUE)
  # 27-10-2026: with options$unit_noun = "bottle" (BioTracker), the texts about
  # the units say «botellas»; the results do not change
  sb <- run_analysis(d, dose_vars(FALSE), analysis_options(modules = c("desc", "oneway", "cor"), unit_noun = "bottle"))
  expect_identical(sb$correlation_within, s$correlation_within)
  rb <- function(lang) {
    fb <- tempfile(fileext = ".html")
    render_report_html(sb, fb, lang)
    paste(readLines(fb, encoding = "UTF-8", warn = FALSE), collapse = "")
  }
  repb <- rb("es")
  expect_match(repb, "Todas las botellas juntas", fixed = TRUE)
  expect_match(repb, "Cada botella menos la media de su tratamiento", fixed = TRUE)
  expect_match(repb, "lo que varía cada botella", fixed = TRUE)
  expect_false(grepl(tr("cr_all_tab", "es"), repb, fixed = TRUE))
  expect_match(rb("en"), "All the bottles together", fixed = TRUE)
  # a noun without its variant, or none: the general text
  expect_identical(unit_noun_key("cr_all_tab", list(options = list(unit_noun = "reactor"))), "cr_all_tab")
  expect_identical(unit_noun_key("cr_all_tab", list(options = list())), "cr_all_tab")
  expect_identical(unit_noun_key("cr_tab", list(options = list(unit_noun = "bottle"))), "cr_tab")
  # one group: the table of every unit alone, as before
  s1 <- run_analysis(transform(d, g = "uno"), list(responses = c("CH4 acumulado (mL)", "AGV (mg/L)"),
                                                   group = "g", id_col = "botella"),
                     analysis_options(modules = c("desc", "cor")))
  expect_null(s1$correlation_within)
  expect_false(grepl(tr("cr_meth_within", "es"), methods_paragraph(s1, "es"), fixed = TRUE))
})

test_that("run_analysis: the dose mode, and the correlation in any mode", {
  d <- dose_csv()
  s <- run_analysis(d, dose_vars(), analysis_options(modules = c("desc", "oneway", "cor")))
  expect_false(is.null(s$dose)); expect_null(s$oneway)
  expect_false(is.null(s$correlation))
  tabs <- all_tables(s, "es")
  expect_true(all(c("Pendientes", "Medias por dosis", "Correlaciones") %in% names(tabs)))
  m <- methods_paragraph(s, "en")
  expect_match(m, "Satterthwaite", fixed = TRUE)
  expect_match(m, "Spearman", fixed = TRUE)
  html <- dose_cards_html(s$dose, "es", source = s)
  expect_match(html, tr("ds_badge", "es", dose = "metanol (g/L)"), fixed = TRUE)
  expect_s3_class(plot_dose(s$data, s$dose, "AGV (mg/L)"), "ggplot")
  expect_s3_class(plot_correlation(s$data, "AGV (mg/L)", "CH4 acumulado (mL)"), "ggplot")
  expect_true(all(c("fieller1957", "bonett2000", "satterthwaite1946") %in% report_refs_used(s)))
  f <- tempfile(fileext = ".html")
  render_report_html(s, f, "es", meta = list(methods = m))
  rep <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "")
  expect_match(rep, tr("ds_rep_title", "es"), fixed = TRUE)
  expect_match(rep, tr("cr_tab", "es"), fixed = TRUE)
  # without the dose box, the usual comparison runs, with its correlations
  s2 <- run_analysis(d, dose_vars(FALSE), analysis_options(modules = c("desc", "oneway", "cor")))
  expect_null(s2$dose); expect_false(is.null(s2$oneway)); expect_false(is.null(s2$correlation))
  expect_match(methods_paragraph(s2, "en"), "Spearman", fixed = TRUE)
})

test_that("the correlation alone: no comparison of groups, and its own methods paragraph (28-10-2026)", {
  d <- dose_csv()
  s <- run_analysis(d, dose_vars(FALSE), analysis_options(modules = "cor"))
  expect_null(s$oneway); expect_false(is.null(s$correlation))
  for (lang in c("es", "en")) {
    m <- methods_paragraph(s, lang)
    expect_match(m, tr("cr_meth", lang), fixed = TRUE)
    expect_match(m, tr("cr_meth_within", lang), fixed = TRUE)
    expect_match(m, "Numora", fixed = TRUE)
    expect_false(grepl("Welch|Games-Howell", m))
  }
  # with "desc" (as BioTracker asked until 27-10), the one-way comparison came with it
  expect_false(is.null(run_analysis(d, dose_vars(FALSE), analysis_options(modules = c("desc", "cor")))$oneway))
  # nothing to correlate: no paragraph, as before
  expect_identical(correlation_methods_paragraph(list(correlation = NULL), "es"), "")
})

test_that("the censored values declared missing are said in the methods paragraph (28-10-2026)", {
  d <- dose_csv()
  h <- "AGV (mg/L)"
  d[[h]] <- as.character(d[[h]]); d[[h]][c(1, 4)] <- c("<5", "<5")
  v <- utils::modifyList(dose_vars(FALSE), list(censored_na = h))
  s <- run_analysis(d, v, analysis_options(modules = "cor"))
  expect_true("val_response_censored_na" %in% keys_in(s$issues))
  es <- methods_paragraph(s, "es"); en <- methods_paragraph(s, "en")
  expect_match(es, "Los valores censurados de AGV (mg/L) (2 en total", fixed = TRUE)
  expect_match(en, "The censored values of AGV (mg/L) (2 in all", fixed = TRUE)
  # and in the comparison of the groups too (two groups left with n = 2: the
  # diagnostics warn of NaN); without them, nothing
  s2 <- suppressWarnings(run_analysis(d, utils::modifyList(v, list(responses = h)), analysis_options(modules = c("desc", "oneway"))))
  expect_match(methods_paragraph(s2, "es"), "(2 en total", fixed = TRUE)
  s0 <- run_analysis(dose_csv(), dose_vars(FALSE), analysis_options(modules = "cor"))
  expect_false(grepl("Los valores censurados de", methods_paragraph(s0, "es"), fixed = TRUE))
})

test_that("steps 2, 4 and 5 offer and show the dose", {
  d <- dose_csv()
  rv <- shiny::reactiveValues(raw = d, data = d, lang = "es", vars = NULL, manifest = NULL)
  shiny::testServer(mod_variables_server, args = list(rv = rv), {
    session$setInputs(group = "metanol (g/L)", responses = "AGV (mg/L)")
    session$flushReact()
    expect_true(dose_ok())
    expect_match(as.character(output$dose_ui$html), tr("vars_dose", "es"), fixed = TRUE)
    session$setInputs(group = "experimento")
    expect_false(dose_ok())
  })
  rv2 <- shiny::reactiveValues(data = d, raw = d, vars = dose_vars(), lang = "es",
                               manifest = NULL, filter = NULL)
  shiny::testServer(mod_analysis_server, args = list(rv = rv2), {
    session$flushReact()
    expect_match(as.character(output$shape$html), tr("ds_an_note", "es"), fixed = TRUE)
    session$setInputs(modules = c("oneway", "cor"), estimand = "mean", comparisons = "all")
    session$setInputs(run = 1)
    expect_false(is.null(rv2$results$dose))
  })
  s <- run_analysis(d, dose_vars(), analysis_options(modules = c("oneway", "cor")))
  rv3 <- shiny::reactiveValues(results = s, lang = "es")
  shiny::testServer(mod_results_server, args = list(rv = rv3), {
    session$flushReact()
    html <- as.character(output$body$html)
    expect_match(html, tr("ds_tab_slopes", "es"), fixed = TRUE)
    expect_match(html, tr("cr_tab", "es"), fixed = TRUE)
  })
})

test_that("every text of the dose and the correlation exists in both languages", {
  keys <- grep("^(ds_|cr_|val_dose_|vars_dose|an_dose|an_cor|src_dose|src_correlation)",
               names(I18N), value = TRUE)
  expect_gt(length(keys), 45)
  expect_bilingual(keys)
})

## --- Lo que dice la falta de ajuste (NA-2) -------------------------------------------

four_doses <- function(means, noise) {
  data.frame(g = rep(c("0", "1", "2", "4"), each = 4), y = rep(means, each = 4) + noise)
}

dose_card <- function(d, lang = "es") {
  dose_cards_html(run_analysis(d, utils::modifyList(one_way_vars(), list(dose = TRUE)))$dose,
                  lang)
}

card_says <- function(html, key, lang = "es") grepl(html_escape(tr(key, lang)), html, fixed = TRUE)

test_that("a dose card says only what the lack of fit showed (NA-2)", {
  noise <- rep(c(-0.3, 0.1, 0.2, 0), 4)
  # a straight line: no curvature detected, which is not said to prove one
  line <- dose_card(four_doses(c(0, 2, 4, 8), noise))
  expect_true(card_says(line, "ds_interp_yes"))
  expect_true(card_says(line, "ds_lof_ok"))
  expect_identical(tr("ds_lof_ok", "es"), "no se detecta curvatura")
  expect_match(tr("ds_interp_yes", "es"), "no prueba que la relación sea recta", fixed = TRUE)
  for (lang in c("es", "en")) {
    expect_no_match(tr("ds_interp_yes", lang), "describe bien|describes .*well")
    expect_no_match(tr("pt_why_line_enough", lang), "^la recta basta|^a line is enough")
  }
  # the line bends
  curve <- dose_card(four_doses(c(0, 10, 10, 0), noise))
  expect_true(card_says(curve, "ds_interp_curve"))
  expect_false(card_says(curve, "ds_interp_yes"))
  # no trend
  flat <- dose_card(four_doses(rep(5, 4), c(0.3, -0.2, 0.1, -0.4, -0.1, 0.2, 0.3, -0.3,
                                            0.2, -0.1, -0.2, 0.1, 0.1, 0.3, -0.3, -0.2)))
  expect_true(card_says(flat, "ds_interp_no"))
  # a dose with SD 0 (least squares with HC3): no lack of fit is computed, and
  # the card says it could not be checked, not that a line is enough
  hc3 <- data.frame(g = rep(c("0", "1", "2", "4"), each = 3),
                    y = c(10.2, 9.8, 10.1, 8.1, 7.7, 8.0, 6.2, 5.9, 6.1, 0, 0, 0))
  for (lang in c("es", "en")) {
    h <- dose_card(hc3, lang)
    expect_true(card_says(h, "ds_interp_yes_unchecked", lang))
    expect_false(card_says(h, "ds_interp_yes", lang))
  }
})

## --- Dosis en notación científica y una dosis con DE 0 (NB-1, NB-7) ------------------

test_that("doses 1e-4 and 2e5 are read whole, as numbers and as text (NB-1)", {
  x <- c(0, 1e-4, 1e-3, 1e-2, 0.1)
  expect_equal(unname(dose_values(x)), x)
  expect_equal(unname(dose_values(as.character(x))), x)
  expect_equal(unname(dose_values(c("1e-4 M", "2,5E-3 M", "0 M"))), c(1e-4, 2.5e-3, 0))
  cells <- c(0, 5e4, 1e5, 2e5)
  expect_equal(unname(dose_values(format(cells, scientific = TRUE))), cells)
  expect_equal(unname(dose_values(c("0", "0,5", "2 g/L"))), c(0, 0.5, 2))
  expect_null(dose_values(c("0", "Lodo")))
  # the slope of the audit: about -291 per unit of dose, never +5.76
  set.seed(4)
  xd <- rep(x, each = 3)
  y <- 50 - 291 * xd + stats::rnorm(15, 0, 1)
  for (g in list(xd, as.character(xd))) {
    dx <- dose_analysis(data.frame(g = g, y = y, stringsAsFactors = FALSE), "y", "g")
    expect_lt(dx$slopes$Estimate, -250)
    expect_lt(dx$slopes$P_value, 1e-6)
  }
})

test_that("a dose with SD 0 keeps the slope, by least squares with HC3, and says why (NB-7)", {
  d <- data.frame(g = rep(c("0", "1", "2", "4"), each = 3),
                  y = c(10.2, 9.8, 10.1, 8.1, 7.7, 8.0, 6.2, 5.9, 6.1, 0, 0, 0))
  dx <- dose_analysis(d, "y", "g")
  s <- dx$slopes
  expect_identical(s$Status, "ok")
  expect_identical(s$Method, "hc3")
  ols <- stats::lm(y ~ as.numeric(g), d)
  expect_equal(s$Estimate, unname(stats::coef(ols)[2]))
  expect_equal(s$SE, sqrt(hc_vcov(ols, "HC3")[2, 2]))
  expect_equal(s$df, 10)
  expect_true(is.na(s$LOF_p))
  expect_lt(s$CI_high, 0)
  iss <- dose_issues(dx)
  expect_identical(keys_in(iss), "val_dose_hc3_flat")
  expect_match(issue_text(iss[[1]], "es"), "en las dosis 4 todas las unidades valen lo mismo")
  # a dose with one unit: another cause, another message
  d1 <- d[-c(8, 9), ]
  dx1 <- dose_analysis(d1, "y", "g")
  expect_identical(keys_in(dose_issues(dx1)), c("val_dose_hc3_flat", "val_dose_hc3_single"))
  # two doses: still too few, with the message that says so
  d2 <- d[d$g %in% c("0", "1"), ]
  expect_identical(keys_in(dose_issues(dose_analysis(d2, "y", "g"))), "val_dose_too_few")
  # the cards and the methods say which slope it is
  st <- run_analysis(d, utils::modifyList(one_way_vars(), list(dose = TRUE)))
  expect_identical(st$dose$slopes$Method, "hc3")
  expect_match(dose_cards_html(st$dose, "es"), "mínimos cuadrados con errores HC3", fixed = TRUE)
  expect_match(dose_methods_paragraph(st, "en"), "HC3 robust standard errors", fixed = TRUE)
  expect_true("val_dose_hc3_flat" %in% keys_in(st$issues))
})


## What the user reads: the neutral interpretation, the rationale, the
## methods paragraph, the report and the analysis record. (The dictionary
## itself: test-i18n.R.)

test_that("the recommended sentences are used word for word", {
  expect_identical(tr("note_small_sample", "en"),
    paste("The sample size is small. Formal distributional tests have limited",
          "ability to detect departures from their assumptions. The analysis",
          "therefore relies more heavily on the experimental design, graphical",
          "diagnostics and robust inference."))
  expect_identical(tr("note_robust_added", "en"),
    paste("The primary mean-based estimate is sensitive to distributional",
          "features. A robust sensitivity analysis was therefore added."))
  expect_match(tr("note_imbalance_high", "en"),
               "^The groups are highly unbalanced\\.")
  expect_match(tr("note_shapiro_large", "en"),
               "^Formal Shapiro-Wilk testing was not used")
})

test_that("the interpretation is neutral and based on the interval", {
  d <- sim_groups(n = c(20, 20), mean = c(0, 2))
  st <- run_analysis(d, one_way_vars())
  txt <- interpretation_text(st$oneway$global[1, ], "en")
  expect_match(txt, "The estimated difference is positive, with the 95% confidence interval excluding zero under the specified model",
               fixed = TRUE)
  expect_no_match(txt, "significant")

  d0 <- sim_groups(n = c(10, 10), mean = c(0, 0), seed = 11)
  st0 <- run_analysis(d0, one_way_vars())
  txt0 <- interpretation_text(st0$oneway$global[1, ], "en")
  expect_match(txt0, "includes zero")
  expect_match(txt0, "not evidence that there is no effect")
})

test_that("the rationale explains why Welch's t was selected", {
  d <- sim_groups(n = c(10, 16), mean = c(0, 1))
  st <- run_analysis(d, one_way_vars())
  tab <- table_rationale(st$oneway, "en")
  txt <- paste(unlist(tab), collapse = " ")
  expect_match(txt, "Welch's two-sample t-test was selected because the outcome is continuous",
               fixed = TRUE)
  expect_match(txt, "does not pool the variances", fixed = TRUE)
})

test_that("the methods paragraph declares what was done, in both languages", {
  d <- sim_groups(n = c(10, 12, 11), mean = c(0, 0.5, 1))
  st <- run_analysis(d, one_way_vars(), analysis_options(n_perm = 99))
  en <- methods_paragraph(st, "en")
  es <- methods_paragraph(st, "es")
  expect_match(en, "Welch", fixed = TRUE)
  expect_match(en, "Games-Howell", fixed = TRUE)
  expect_match(en, "99 permutations, seed 1234", fixed = TRUE)
  expect_match(es, "semilla 1234", fixed = TRUE)
  expect_no_match(c(en, es), "[{][a-z_]+[}]")
})

test_that("the HTML report is complete and has no unfilled placeholders", {
  d <- sim_groups(n = c(10, 12, 11), mean = c(0, 0.5, 1))
  st <- run_analysis(d, one_way_vars(), source_name = "test.csv")
  for (lang in c("es", "en")) {
    f <- tempfile(fileext = ".html")
    render_report_html(st, f, lang, meta = list(title = "t", author = "a",
                                                 source = "s",
                                                 methods = methods_paragraph(st, lang)))
    html <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
    expect_match(html, tr("res_why", lang), fixed = TRUE)
    expect_match(html, tr("res_provenance", lang), fixed = TRUE)
    expect_no_match(html, "[{][a-z_]+[}]")
    expect_no_match(html, "https?://(cdn|fonts|ajax)")
    unlink(f)
  }
})

test_that("the analysis record is valid JSON with the provenance", {
  d <- sim_groups(n = c(10, 12))
  st <- run_analysis(d, one_way_vars(), analysis_options(seed = 99),
                     source_name = "test.csv", source_hash = "0123")
  rec <- jsonlite::fromJSON(analysis_record_json(st), simplifyVector = FALSE)
  expect_identical(rec$provenance$application$version, APP_VERSION)
  expect_identical(rec$provenance$random$seed, 99L)
  expect_identical(rec$provenance$input$md5, "0123")
  expect_true(length(rec$one_way$global) > 0)
})

## --- Las palabras de la explicación y los IC descriptivos (N8) -----------------------

test_that("the explanation uses the words of the labels (ES/EN)", {
  es <- explain("sensitivity", "es")$means
  en <- explain("sensitivity", "en")$means
  for (k in c("sens_consistent", "sens_shifted", "sens_reversed")) {
    expect_match(es, paste0("«", tr(k, "es"), "»"), fixed = TRUE)
    expect_match(en, paste0("“", tr(k, "en"), "”"), fixed = TRUE)
  }
  expect_false(grepl("coherente|desplazada|invertida", es))
  expect_match(tr("flow_stage9_sub", "es"), "«INVERTIDO»", fixed = TRUE)
  expect_match(tr("note_sens_shifted", "es"), "cambia la conclusión", fixed = TRUE)
  expect_match(tr("note_sens_shifted", "en"), "conclusion changes", fixed = TRUE)
})

test_that("the descriptive intervals stay at 95 % and the methods say so when alpha changes", {
  d <- data.frame(g = rep(c("A", "B"), each = 5),
                  y = c(9, 10, 11, 12, 13, 20, 21, 22, 23, 24))
  v <- list(responses = "y", group = "g", factor2 = NULL, id_col = NULL,
            order_col = NULL, unit_class = NULL, censored_na = character(0))
  r10 <- run_analysis(d, v, analysis_options(alpha = 0.10))
  a <- d$y[d$g == "A"]
  expect_equal(r10$oneway$desc$CI95[1], qt(0.975, 4) * sd(a) / sqrt(5))
  expect_equal(r10$oneway$global$Conf_level, 0.90)
  m_es <- methods_paragraph(r10, "es")
  expect_match(m_es, tr("meth_desc_ci95", "es", conf = "90"), fixed = TRUE)
  expect_match(methods_paragraph(r10, "en"), tr("meth_desc_ci95", "en", conf = "90"),
               fixed = TRUE)
  r05 <- run_analysis(d, v)
  expect_false(grepl("son descriptivos y del 95 %", methods_paragraph(r05, "es"),
                     fixed = TRUE))
  expect_match(explain("descriptives", "es")$means, "siempre del 95 %", fixed = TRUE)
  expect_match(explain("descriptives", "en")$means, "always 95%", fixed = TRUE)
  expect_match(tr("tbl_ci95_mean", "es"), "95", fixed = TRUE)
})

## --- El informe del diseño pareado y los nombres escapados (NC-1, NC-5) --------------

au_report <- function(st, lang = "es") {
  f <- tempfile(fileext = ".html")
  on.exit(unlink(f))
  render_report(st, f, lang, meta = list(title = "t"))
  paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
}

test_that("the report of a paired design carries its results, whatever is installed (NC-1)", {
  set.seed(3)
  base <- stats::rnorm(8, 50, 10)
  d <- rbind(data.frame(matraz = paste0("M", 1:8), fase = "antes", od = base + stats::rnorm(8)),
             data.frame(matraz = paste0("M", 1:8), fase = "después", od = base + 2 + stats::rnorm(8)))
  st <- run_analysis(d, list(responses = "od", group = "fase", factor2 = NULL,
                             id_col = "matraz", order_col = NULL, unit_class = "paired"))
  expect_false(is.null(st$paired))
  html <- au_report(st)
  expect_match(html, tr("pa_tab_contrasts", "es"), fixed = TRUE)
  expect_match(html, tr("pa_rep_title", "es"), fixed = TRUE)
  expect_match(html, "después − antes", fixed = TRUE)
})

test_that("names with quotes and tags are escaped in the report (NC-5)", {
  expect_identical(html_escape("Hoagland's \"x\" <b>&"),
                   "Hoagland&#39;s &quot;x&quot; &lt;b&gt;&amp;")
  set.seed(1)
  d <- data.frame(g = rep(c("A", "B'<i>"), each = 6), y = stats::rnorm(12))
  names(d)[2] <- "Hoagland's <script>alert(1)</script>"
  st <- run_analysis(d, one_way_vars(responses = names(d)[2]))
  html <- au_report(st)
  expect_no_match(html, "<script>", fixed = TRUE)
  expect_no_match(html, "B'<i>", fixed = TRUE)
  expect_match(html, "alt='Hoagland&#39;s &lt;script&gt;", fixed = TRUE)
})


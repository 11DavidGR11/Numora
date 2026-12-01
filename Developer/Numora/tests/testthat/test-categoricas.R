## ---------------------------------------------------------------------------
## test-categoricas.R -- tanda 2a, N17: respuestas categóricas, binomiales y de
## conteo (stats_categorical.R), y su sitio en los pasos 2 a 6 (ui_tanda2a.R).
## Las curvas no lineales de la misma tanda están en test-no-lineales.R.
## ---------------------------------------------------------------------------

t2_counts <- function(seed = 3, size = 3) {
  set.seed(seed)
  g <- rep(c("ctl", "a", "b"), each = 6)
  mu <- c(ctl = 10, a = 15, b = 10)[g]
  data.frame(id = paste0("u", seq_along(g)), g = g,
             y = stats::rnbinom(length(g), size = size, mu = mu),
             vol = rep(c(1, 2), 9), stringsAsFactors = FALSE)
}

test_that("Wilson and Newcombe intervals match their definitions and published values", {
  # Wilson = the score interval of prop.test without continuity correction
  for (xn in list(c(81, 263), c(0, 10), c(10, 10), c(3, 7))) {
    expect_equal(wilson_ci(xn[1], xn[2]),
                 as.numeric(stats::prop.test(xn[1], xn[2], correct = FALSE)$conf.int),
                 tolerance = 1e-10)
  }
  # Newcombe (1998), example (a): 56/70 - 48/80, method 10: 0.0524 to 0.3339
  ci <- newcombe_diff_ci(48, 80, 56, 70)
  expect_equal(round(ci, 4), c(0.0524, 0.3339))
  # Woolf's odds ratio and the MOVER-Wilson risk ratio (Zou & Donner, 2008;
  # Numora 1.2.1, NB-11): its limits recovered from the Wilson interval of
  # each proportion
  or <- woolf_or_ci(10, 40, 20, 40)
  expect_equal(or[1], (20 * 30) / (20 * 10))
  expect_equal(log(or[3] / or[1]), stats::qnorm(0.975) * sqrt(1 / 20 + 1 / 20 + 1 / 10 + 1 / 30))
  rr <- risk_ratio_ci(10, 40, 20, 40)
  expect_equal(rr[1], 2)
  w1 <- wilson_ci(20, 40); w2 <- wilson_ci(10, 40); p1 <- 0.5; p2 <- 0.25
  expect_equal(rr[2], (p1 * p2 - sqrt((p1 * p2)^2 - w1[1] * w2[2] * (2 * p1 - w1[1]) * (2 * p2 - w2[2]))) /
                 (w2[2] * (2 * p2 - w2[2])))
  expect_equal(rr[3], (p1 * p2 + sqrt((p1 * p2)^2 - w1[2] * w2[1] * (2 * p1 - w1[2]) * (2 * p2 - w2[1]))) /
                 (w2[1] * (2 * p2 - w2[1])))
  # an empty cell: Haldane's 0.5
  expect_true(all(is.finite(woolf_or_ci(0, 10, 5, 10))))
})

test_that("χ² of independence matches chisq.test and gives way to Fisher with small counts", {
  tab <- matrix(c(20, 15, 10, 25, 18, 12), 2, byrow = TRUE)
  ci <- cat_independence(tab)
  ref <- suppressWarnings(stats::chisq.test(tab, correct = FALSE))
  expect_identical(ci$test, "chisq")
  expect_equal(ci$stat, unname(ref$statistic))
  expect_equal(ci$p, ref$p.value)
  expect_equal(ci$cramer_v, sqrt(unname(ref$statistic) / (sum(tab) * 1)))
  small <- matrix(c(5, 1, 1, 6), 2)
  cs <- cat_independence(small)
  expect_identical(cs$test, "fisher")
  expect_equal(cs$p, stats::fisher.test(small)$p.value)
  expect_true(cs$min_expected < CAT_MIN_EXPECTED)
  # r x c Fisher
  rc <- matrix(c(3, 1, 0, 1, 4, 2, 0, 1, 5), 3)
  expect_equal(cat_independence(rc)$p, stats::fisher.test(rc)$p.value)
})

## RF-13: two conditions in one single category have Fisher's p of 1, and the
## pair counts in the m of its family.
test_that("a pair with every unit in the same category counts in m", {
  dd <- data.frame(id = paste0("u", 1:15), g = rep(c("A", "B", "C"), each = 5),
                   y = c(rep("si", 10), rep("no", 5)), stringsAsFactors = FALSE)
  ct <- categorical_analysis(dd, "y", "g", type = "categorical")$contrasts
  expect_identical(ct$m, rep(3L, 3))
  expect_equal(ct$P_value[ct$Contrast == "B − A"], 1)
  expect_equal(sort(ct$P_adj), c(0.02381, 0.02381, 1), tolerance = 1e-3)
})

test_that("the overdispersed Poisson model is the quasi-Poisson of glm()", {
  d <- t2_counts()
  gr <- glm_response(d$y, d$g, c("ctl", "a", "b"), "poisson")
  expect_true(gr$disp$quasi)
  expect_gt(gr$disp$phi_hat, 1)
  q1 <- stats::glm(y ~ factor(g, levels = c("ctl", "a", "b")), family = stats::quasipoisson(), data = d)
  q0 <- stats::glm(y ~ 1, family = stats::quasipoisson(), data = d)
  expect_equal(gr$disp$phi, summary(q1)$dispersion, tolerance = 1e-6)
  an <- stats::anova(q0, q1, test = "F")
  expect_equal(gr$global$stat, an$F[2], tolerance = 1e-6)
  expect_equal(gr$global$p, an[["Pr(>F)"]][2], tolerance = 1e-6)
  pr <- glm_pair(gr, "ctl", "a")
  cf <- summary(q1)$coefficients[2, ]
  expect_equal(pr$Estimate, exp(cf[["Estimate"]]))
  expect_equal(pr$P_value, cf[["Pr(>|t|)"]], tolerance = 1e-6)
  expect_equal(log(pr$CI_high), cf[["Estimate"]] + stats::qt(0.975, q1$df.residual) * cf[["Std. Error"]])
  # the exposure is an offset
  ge <- glm_response(d$y, d$g, c("ctl", "a", "b"), "poisson", exposure = d$vol)
  qe <- stats::glm(y ~ factor(g, levels = c("ctl", "a", "b")) + offset(log(vol)),
                   family = stats::quasipoisson(), data = d)
  expect_equal(unname(stats::coef(ge$fit)), unname(stats::coef(qe)))
})

test_that("the dispersion is floored at 1: data less variable than Poisson keep the Poisson errors", {
  d <- data.frame(g = rep(c("a", "b", "c"), each = 4), y = c(10, 10, 11, 10, 14, 15, 14, 15, 9, 10, 10, 9))
  gr <- glm_response(d$y, d$g, c("a", "b", "c"), "poisson")
  expect_lt(gr$disp$phi_hat, 1)
  expect_equal(gr$disp$phi, 1)
  p <- stats::glm(y ~ g, family = stats::poisson(), data = d)
  pr <- glm_pair(gr, "a", "b")
  se <- summary(p)$coefficients[2, "Std. Error"]
  expect_equal(log(pr$CI_high / pr$Estimate), stats::qt(0.975, p$df.residual) * se)
})

test_that("the binomial model with trials matches glm(quasibinomial) and its pairs", {
  set.seed(7)
  g <- rep(c("a", "b", "c"), each = 5)
  p <- stats::rbeta(15, 6, 6)
  y <- stats::rbinom(15, 20, p)
  gr <- glm_response(y, g, c("a", "b", "c"), "binomial", trials = rep(20, 15))
  q <- stats::glm(cbind(y, 20 - y) ~ g, family = stats::quasibinomial())
  expect_equal(gr$disp$phi, max(1, summary(q)$dispersion), tolerance = 1e-6)
  cx <- categorical_analysis(data.frame(g = g, y = y, n = 20), "y", "g", type = "binomial",
                             trials = "n")
  expect_identical(cx$contrasts$Measure[1], "or")
  expect_equal(nrow(cx$contrasts), 3L)
  expect_true(all(cx$contrasts$P_adjust_method %in% c("holm", "none")))
})

test_that("a condition without events is not estimated, and its p comes from the likelihood ratio", {
  d <- data.frame(g = rep(c("a", "b"), each = 5), y = c(0, 0, 0, 0, 0, 3, 5, 2, 4, 6))
  cx <- categorical_analysis(d, "y", "g", type = "count")
  expect_identical(cx$contrasts$Status, "separated")
  expect_true(is.na(cx$contrasts$Estimate))
  expect_true(is.finite(cx$contrasts$P_value))
  expect_true("val_cat_separated" %in% keys_in(categorical_issues(cx)))
})

test_that("the declarations of step 2 are checked", {
  d <- data.frame(id = 1:8, g = rep(c("a", "b"), each = 4), y = c(1, 2.5, 3, 4, 5, 6, 7, 8),
                  k = c(3, 25, 4, 5, 6, 7, 8, 9), n = 20, z = "x", stringsAsFactors = FALSE)
  v <- list(responses = "y", group = "g", id_col = "id", response_type = "count")
  expect_true("val_cat_not_counts" %in% keys_in(validate_categorical(d, v)))
  v <- list(responses = "k", group = "g", id_col = "id", response_type = "binomial", trials_col = "n")
  expect_true("val_cat_above_trials" %in% keys_in(validate_categorical(d, v)))
  v$trials_col <- NULL
  expect_true("val_cat_need_trials" %in% keys_in(validate_categorical(d, v)))
  v <- list(responses = "z", group = "g", id_col = "id", response_type = "categorical")
  expect_true("val_cat_one_category" %in% keys_in(validate_categorical(d, v)))
  v <- list(responses = "y", group = "g", factor2 = "z", response_type = "count")
  expect_true("val_cat_factor2" %in% keys_in(validate_categorical(d, v)))
  # the non-linear dose: enough doses, no block
  dd <- data.frame(dose = rep(c(0, 1, 2, 4), each = 3), y = 1:12)
  v <- list(responses = "y", group = "dose", dose = TRUE, dose_model = "4pl")
  expect_true("val_nl_too_few_doses" %in% keys_in(validate_nonlinear(dd, v)))
  v$block <- "lote"
  expect_true("val_nl_block" %in% keys_in(validate_nonlinear(dd, v)))
  # the defaults change nothing
  expect_false(is_categorical_mode(list(responses = "y", group = "g")))
  expect_false(is_nonlinear_dose_mode(list(responses = "y", group = "dose", dose = TRUE)))
  expect_false(is_nonlinear_dose_mode(list(responses = "y", group = "dose", dose_model = "4pl")))
  expect_false(is_gompertz_mode(analysis_options()))
})

## --- La razón de riesgos MOVER-Wilson (NB-11) ----------------------------------------

test_that("the risk ratio is MOVER-Wilson: ∞ or 0 with its finite bound, never [1; 1] (NB-11)", {
  # 100 % against 100 %: 1 with an interval, no longer [1; 1]
  w <- wilson_ci(4, 4)
  expect_equal(risk_ratio_ci(4, 4, 4, 4), c(1, w[1], 1 / w[1]))
  # 0/4 against 4/4: infinite, with a lower bound above 1, as Fisher says
  # (p = 0.029); Katz gave an interval with 1 inside
  r <- risk_ratio_ci(0, 4, 4, 4)
  w0 <- wilson_ci(0, 4)
  expect_identical(r[1], Inf)
  expect_equal(r[2], sqrt(w[1] * (2 - w[1])) / w0[2])
  expect_gt(r[2], 1)
  expect_identical(r[3], Inf)
  expect_lt(stats::fisher.test(matrix(c(4, 0, 0, 4), 2))$p.value, 0.05)
  # the other way round: 0 with a finite upper bound, the inverse of the above
  r0 <- risk_ratio_ci(4, 4, 0, 4)
  expect_equal(r0, c(0, 0, 1 / r[2]))
  expect_equal(risk_ratio_ci(4, 10, 1, 4)[2:3], 1 / rev(risk_ratio_ci(1, 4, 4, 10)[2:3]))
  # no event anywhere: it does not exist
  expect_true(all(is.na(risk_ratio_ci(0, 4, 0, 5))))
})

test_that("an infinite risk ratio is shown with its bound and next to the difference of proportions (NB-11)", {
  d <- data.frame(g = rep(c("ctrl", "tox"), each = 4),
                  y = rep(c("no", "si"), each = 4), stringsAsFactors = FALSE)
  cx <- categorical_analysis(d, "y", "g", type = "categorical", event = "si")
  ct <- cx$contrasts
  expect_identical(ct$Measure, "diff")
  expect_identical(ct$RR, Inf)
  expect_true(is.finite(ct$RR_low) && ct$RR_low > 1)
  expect_equal(ct$Estimate, 1)
  expect_true(is.finite(ct$CI_low) && is.finite(ct$CI_high))
  # the table (screen, report and the exported CSV and Excel)
  tab <- table_cat_pairs(cx, "es")
  expect_match(tab[["Razón de riesgos [IC]"]], "^∞ \\[1,\\d+; ∞\\)$")
  expect_match(tab[[5]], "^1,000 \\[")
  expect_identical(results_tables(list(categorical = cx), "es", "design")[[tr("t2_tab_pairs", "es")]], tab)
  expect_match(table_cat_pairs(cx, "en")[["Risk ratio [CI]"]], "^∞ \\[1\\.\\d+, ∞\\)$")
  # the card: the difference with its interval, and the ratio next to it
  card <- categorical_cards_html(cx, "es")
  expect_match(card, "1,00 [", fixed = TRUE)
  expect_match(card, "razón de riesgos ∞ [", fixed = TRUE)
  expect_match(card, "; ∞)", fixed = TRUE)
  # what it means, in the warnings
  iss <- categorical_issues(cx)
  expect_true("val_cat_rr_open" %in% keys_in(iss))
  expect_match(issue_text(iss[[which(keys_in(iss) == "val_cat_rr_open")]], "es"),
               "y: tox − ctrl", fixed = TRUE)
  # 0: «0 [0; …]»
  cx2 <- categorical_analysis(d, "y", "g", type = "categorical", event = "si",
                              reference = "tox")
  expect_identical(cx2$contrasts$RR, 0)
  expect_match(table_cat_pairs(cx2, "es")[["Razón de riesgos [IC]"]], "^0 \\[0; 0,\\d+\\]$")
  # the methods name the interval, and the report cites it
  st <- run_analysis(d, list(responses = "y", group = "g", response_type = "categorical",
                             event = "si"), analysis_options())
  expect_match(methods_paragraph(st, "es"), "intervalo MOVER-Wilson (Zou y Donner, 2008)",
               fixed = TRUE)
  expect_true(all(c("zou2008", "fagerland2015") %in% report_refs_used(st)))
})

## --- En la tubería y en los pasos 2 a 6, con las curvas no lineales ------------------

test_that("run_analysis gives the new kinds, with tables, report and texts in both languages", {
  p <- example_csv("placas_fitotoxicidad.csv")
  e <- example_csv("ensayo_inhibicion.csv")
  b <- example_csv("bmp_cinetica.csv")
  runs <- list(
    list(p, list(responses = "germinadas", group = "tratamiento", id_col = "placa",
                 response_type = "binomial", trials_col = "semillas"), analysis_options(), "categorical"),
    list(p, list(responses = "colonias de hongos", group = "tratamiento", id_col = "placa",
                 response_type = "count"), analysis_options(), "categorical"),
    list(p, list(responses = "contaminación", group = "tratamiento", id_col = "placa",
                 response_type = "categorical"), analysis_options(), "categorical"),
    list(e, list(responses = "CH4 producido (mL)", group = "amonio (g N/L)", dose = TRUE,
                 factor2 = "inóculo", id_col = "botella", dose_model = "4pl"), analysis_options(), "nonlinear"),
    list(b, list(responses = "CH4 acumulado (mL/g SV)", group = "sustrato", id_col = "botella",
                 unit_class = "curves"), analysis_options(curve_model = "gompertz"), "nonlinear"))
  for (r in runs) {
    s <- run_analysis(r[[1]], r[[2]], r[[3]])
    expect_false(is.null(s[[r[[4]]]]))
    expect_null(s$oneway)
    for (lang in c("es", "en")) {
      m <- methods_paragraph(s, lang)
      expect_false(grepl("{", m, fixed = TRUE))
      tabs <- all_tables(s, lang)
      expect_true(length(tabs) >= 3)
      html <- if (r[[4]] == "categorical") categorical_cards_html(s$categorical, lang, source = s) else
        nonlinear_cards_html(s$nonlinear, lang, source = s)
      expect_false(grepl("{", html, fixed = TRUE))
      for (iss in s$issues) expect_false(grepl("{", issue_text(iss, lang), fixed = TRUE))
    }
    f <- tempfile(fileext = ".html")
    render_report_html(s, f, "es", meta = list(methods = methods_paragraph(s, "es")))
    rep <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "")
    title <- if (r[[4]] == "categorical") "t2_cat_rep_title" else
      if (identical(s$nonlinear$kind, "gompertz")) "t2_gz_rep_title" else "t2_nl_rep_title"
    expect_match(rep, tr(title, "es"), fixed = TRUE)
    resp <- r[[2]]$responses
    g <- if (r[[4]] == "categorical") plot_categorical(s$categorical, resp, data = s$data) else
      plot_nonlinear(s$nonlinear, resp, data = s$data)
    expect_s3_class(g, "ggplot")
  }
  s <- run_analysis(p, runs[[3]][[2]], analysis_options())
  expect_true(all(c("pearson1900", "cochran1954", "fisher1922", "newcombe1998") %in% report_refs_used(s)))
  expect_true("val_cat_fisher" %in% keys_in(s$issues))
  s <- run_analysis(e, runs[[4]][[2]], analysis_options())
  expect_true(all(c("ritz2015", "bates1988") %in% report_refs_used(s)))
  expect_match(methods_paragraph(s, "en"), "log-logistic", fixed = TRUE)
  s <- run_analysis(b, runs[[5]][[2]], runs[[5]][[3]])
  expect_true("zwietering1990" %in% report_refs_used(s))
})

test_that("the analyses that existed give the same results", {
  d <- t2_counts()
  v <- list(responses = "y", group = "g", id_col = "id")
  s0 <- run_analysis(d, v, analysis_options())
  s1 <- run_analysis(d, c(v, list(response_type = "continuous")), analysis_options(curve_model = NULL))
  expect_identical(s0$oneway, s1$oneway)
  expect_null(s0$categorical); expect_null(s0$nonlinear)
  # a dose with the straight line stays the dose analysis
  e <- example_csv("ensayo_inhibicion.csv")
  ve <- list(responses = "CH4 producido (mL)", group = "amonio (g N/L)", dose = TRUE, id_col = "botella")
  se <- run_analysis(e, ve, analysis_options())
  expect_false(is.null(se$dose)); expect_null(se$nonlinear)
  # nothing is published while the defaults hold
  base <- list(responses = "y", group = "g", dose = FALSE)
  expect_identical(t2a_publish(base, list(t2_type = "continuous", t2_dose_model = "line")), base)
  expect_identical(t2a_publish(base, list()), base)
})

test_that("step 2 publishes the type of response, and steps 4 and 5 run and show it", {
  p <- example_csv("placas_fitotoxicidad.csv")
  rv <- shiny::reactiveValues(raw = p, data = p, lang = "es", vars = NULL, manifest = NULL)
  shiny::testServer(mod_variables_server, args = list(rv = rv), {
    session$setInputs(group = "tratamiento", responses = "colonias de hongos", id_col = "placa",
                      t2_type = "count", t2_exposure = "")
    session$flushReact()
    expect_identical(rv$vars$response_type, "count")
    expect_match(as.character(output$t2a_ui$html), "t2_type", fixed = TRUE)
  })
  v <- list(responses = "colonias de hongos", group = "tratamiento", id_col = "placa",
            response_type = "count")
  rv2 <- shiny::reactiveValues(data = p, raw = p, vars = v, lang = "es", manifest = NULL, filter = NULL)
  shiny::testServer(mod_analysis_server, args = list(rv = rv2), {
    session$flushReact()
    expect_false(has_errors(issues()))
    expect_match(as.character(output$shape$html), "Poisson", fixed = TRUE)
    session$setInputs(modules = "oneway", estimand = "mean", comparisons = "all")
    session$setInputs(run = 1)
    expect_false(is.null(rv2$results$categorical))
  })
  s <- run_analysis(p, v, analysis_options())
  rv3 <- shiny::reactiveValues(results = s, lang = "es")
  shiny::testServer(mod_results_server, args = list(rv = rv3), {
    session$flushReact()
    expect_match(as.character(output$body$html), tr("t2_tab_global", "es"), fixed = TRUE)
  })
  b <- example_csv("bmp_cinetica.csv")
  vb <- list(responses = "CH4 acumulado (mL/g SV)", group = "sustrato", id_col = "botella",
             unit_class = "curves")
  rv4 <- shiny::reactiveValues(data = b, raw = b, vars = vb, lang = "es", manifest = NULL, filter = NULL)
  shiny::testServer(mod_analysis_server, args = list(rv = rv4), {
    session$flushReact()
    expect_match(as.character(output$t2a_an_ui$html), "curve_model", fixed = TRUE)
    session$setInputs(modules = "oneway", estimand = "mean", comparisons = "all",
                      curve_model = "gompertz")
    session$setInputs(run = 1)
    expect_identical(rv4$results$nonlinear$kind, "gompertz")
  })
})


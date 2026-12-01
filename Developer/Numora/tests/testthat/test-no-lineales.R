## ---------------------------------------------------------------------------
## test-no-lineales.R -- tanda 2a, N18: las curvas no lineales
## (stats_nonlinear.R): 4PL y la EC50, Monod y Gompertz modificada.
## ---------------------------------------------------------------------------

test_that("the 4PL recovers its EC50 and its profile interval covers it", {
  set.seed(11)
  x <- rep(c(0, 0.5, 1, 2, 4, 8, 16), each = 3)
  y <- f_4pl(x, 10, 100, log(1.5), log(2)) + stats::rnorm(length(x), 0, 2)
  f <- nl_dose_fit(x, y, "4pl")
  e <- f$params[f$params$Term == "ec50", ]
  expect_identical(e$CI_method, "profile")
  expect_lt(abs(e$Estimate / 2 - 1), 0.1)
  expect_true(e$CI_low < 2 && 2 < e$CI_high)
  expect_equal(f$params$Estimate[f$params$Term == "top"], 100, tolerance = 0.05)
  # too few doses: said, not fitted
  expect_identical(nl_dose_fit(c(0, 1, 2), c(5, 4, 3), "4pl")$reason, "too_few")
})

test_that("the 4PL agrees with drc when it is installed", {
  skip_if_not_installed("drc")   # optional: only these tests use it
  set.seed(12)
  x <- rep(c(0, 0.5, 1, 2, 4, 8, 16), each = 3)
  y <- f_4pl(x, 10, 100, log(1.5), log(2)) + stats::rnorm(length(x), 0, 2)
  f <- nl_dose_fit(x, y, "4pl")
  m <- drc::drm(y ~ x, fct = drc::LL.4())
  expect_equal(f$params$Estimate[f$params$Term == "ec50"], unname(stats::coef(m)[4]), tolerance = 1e-3)
})

test_that("the comparison of two EC50 is the F test of nested nls models", {
  set.seed(13)
  x <- rep(c(0, 0.5, 1, 2, 4, 8, 16), each = 3)
  xx <- c(x, x); cnd <- rep(c("A", "B"), each = length(x))
  y <- f_4pl(xx, 10, 100, log(1.5), log(ifelse(cnd == "A", 2, 4))) + stats::rnorm(length(xx), 0, 3)
  d <- data.frame(dose = xx, cond = cnd, y = y)
  nx <- nonlinear_dose_analysis(d, "y", "dose", "cond", "4pl")
  ct <- nx$contrasts
  expect_identical(ct$Question, "ec50")
  expect_true(ct$Ratio)
  # by hand: separate curves against a common EC50
  k <- as.integer(factor(cnd))
  st <- list(c = c(10, 10), d = c(100, 100), lb = log(c(1.5, 1.5)), le = log(c(2, 4)))
  full <- stats::nls(y ~ f_4pl(xx, c[k], d[k], lb[k], le[k]), start = st)
  null <- stats::nls(y ~ f_4pl(xx, c[k], d[k], lb[k], le), start = c(st[1:3], list(le = log(3))))
  an <- stats::anova(null, full)
  expect_equal(ct$F, an$`F value`[2], tolerance = 1e-4)
  expect_equal(ct$P_value, an$`Pr(>F)`[2], tolerance = 1e-4)
  # Sin los nombres: ignore_attr no los quita con la edición 2 de testthat.
  expect_equal(unname(ct$Estimate), unname(exp(diff(stats::coef(full)[c("le1", "le2")]))),
               tolerance = 1e-4)
  expect_true(ct$CI_low < 2 && 2 < ct$CI_high)
})

test_that("Monod recovers mu_max and Ks", {
  set.seed(14)
  s <- rep(c(0, 0.5, 1, 2, 5, 10, 20), each = 3)
  y <- f_monod(s, 0.8, log(2)) + stats::rnorm(length(s), 0, 0.02)
  f <- nl_dose_fit(s, y, "monod")
  expect_equal(f$params$Estimate, c(0.8, 2), tolerance = 0.1)
  expect_true(all(f$params$CI_low < c(0.8, 2) & c(0.8, 2) < f$params$CI_high))
})

test_that("the modified Gompertz recovers P, Rm and lambda, compared by Welch on the units", {
  t <- c(0, 2, 4, 6, 8, 10, 14, 20, 30)
  set.seed(15)   # nls() needs some residual: the noise of a real measurement
  fit <- gompertz_unit_fit(t, f_gompertz(t, log(300), log(40), 3) + stats::rnorm(length(t), 0, 0.5))
  expect_equal(unname(fit[c("P", "Rm", "lambda")]), c(300, 40, 3), tolerance = 0.02)
  gd <- example_csv("bmp_cinetica.csv")
  tm <- curves_time(gd, "sustrato", "botella", time_cols = "día")
  gx <- gompertz_analysis(gd, "CH4 acumulado (mL/g SV)", "sustrato", "botella", tm)
  expect_true(all(gx$units$Status == "ok"))
  u <- gx$units
  ct <- gx$contrasts[gx$contrasts$Question == "P", ]
  w <- stats::t.test(u$P[u$Group == ct$Group_b], u$P[u$Group == ct$Group_a])
  expect_equal(ct$P_value, w$p.value)
  expect_equal(ct$Estimate, unname(diff(rev(w$estimate))))
  # too few samplings: the unit is left out and said
  short <- gd[gd$día <= 3, ]
  gs <- gompertz_analysis(short, "CH4 acumulado (mL/g SV)", "sustrato", "botella",
                          curves_time(short, "sustrato", "botella", time_cols = "día"))
  expect_true(all(gs$units$Status == "too_few"))
  expect_true("val_gz_no_fit" %in% keys_in(nonlinear_issues(gs)))
})

test_that("an open bound of a profile interval is written open, not hidden", {
  expect_identical(t2_ci_fmt(1.5, NA, 2, "en", positive = TRUE), "[1.50, ∞)")
  expect_match(t2_ci_fmt(NA, 3, 1, "en", positive = TRUE), "^\\(0")
  expect_match(t2_ci_fmt(NA, 3, 1, "en"), "−∞", fixed = TRUE)
  expect_identical(t2_ci_fmt(NA, NA, 1, "en"), "-")
  expect_identical(t2_ci_fmt(1, 2, 1, "es"), ci_fmt(1, 2, 1, "es"))
})

## --- Gompertz con unidades que no producen (NB-6) ------------------------------------

gz_inhibited <- function() {
  t <- c(0, 2, 4, 6, 8, 10, 14, 20, 30)
  set.seed(7)
  mk <- function(g, u, P, R, l, flat = FALSE) {
    y <- if (flat) abs(stats::rnorm(length(t), 0, 0.3)) else
      f_gompertz(t, log(P), log(R), l) + stats::rnorm(length(t), 0, 2)
    data.frame(grupo = g, botella = u, dia = t, ch4 = y)
  }
  rbind(mk("ctrl", "C1", 300, 40, 3), mk("ctrl", "C2", 290, 38, 3),
        mk("ctrl", "C3", 310, 42, 3), mk("tox", "T1", 290, 30, 5),
        mk("tox", "T2", 300, 32, 5), mk("tox", "T3", 0, 0, 0, flat = TRUE))
}

gz_inhibited_vars <- function() {
  list(responses = "ch4", group = "grupo", id_col = "botella", order_col = NULL,
       unit_class = "curves", factor2 = NULL)
}

test_that("a unit below 5 % of the group that produces most enters P as 0 and is left out of Rm and λ (NB-6)", {
  d <- gz_inhibited()
  tm <- curves_time(d, "grupo", "botella", time_cols = "dia")
  gx <- gompertz_analysis(d, "ch4", "grupo", "botella", tm)
  u <- gx$units
  t3 <- u[u$Unit == "T3", ]
  expect_identical(t3$Status, "no_production")
  expect_identical(t3$P, 0)
  expect_true(is.na(t3$Rm) && is.na(t3$lambda))
  # the threshold: 5 % of the mean final value of ctrl, the group that produces most
  fin <- tapply(d$ch4[d$dia == 30], d$grupo[d$dia == 30], mean)
  expect_identical(gx$zero$Top_group, "ctrl")
  expect_equal(gx$zero$Threshold, 0.05 * fin[["ctrl"]])
  expect_identical(gx$zero$n_zero, 1L)
  # P: Welch on (P1, P2, 0) against the controls; Rm and λ without T3
  ok <- u$Status == "ok"
  ct <- gx$contrasts
  pc <- u$P[ok & u$Group == "ctrl"]; pt <- c(u$P[ok & u$Group == "tox"], 0)
  tt <- stats::t.test(pt, pc)
  expect_equal(ct$Estimate[ct$Question == "P"], mean(pt) - mean(pc))
  expect_equal(ct$P_value[ct$Question == "P"], tt$p.value)
  expect_identical(ct$n_b[ct$Question == "P"], 3L)
  expect_identical(ct$n_b[ct$Question == "Rm"], 2L)
  expect_true(all(ct$Status == "ok"))
  expect_identical(unique(ct$n_zero_b), 1L)
  expect_equal(gx$desc$Mean[gx$desc$Group == "tox" & gx$desc$Term == "P"], mean(pt))
  # said in the warnings, the card, the tables and the methods
  iss <- nonlinear_issues(gx)
  expect_true("val_gz_no_production" %in% keys_in(iss))
  expect_false("val_gz_units_lost" %in% keys_in(iss))
  txt <- issue_text(iss[[which(keys_in(iss) == "val_gz_no_production")]], "es")
  expect_match(txt, "1 unidad no produce (T3)", fixed = TRUE)
  expect_match(txt, "menor que el 5 % de la media del grupo que más produce (ctrl)", fixed = TRUE)
  card <- nonlinear_cards_html(gx, "es")
  expect_match(card, "sin 1 unidad que no produce", fixed = TRUE)
  expect_match(card, "con 1 unidad que no produce como P = 0", fixed = TRUE)
  expect_match(nonlinear_cards_html(gx, "en"), "without 1 unit that does not produce", fixed = TRUE)
  fits <- table_nl_fits(gx, "es")
  expect_identical(fits[[6]][fits[[3]] == "T3"], "No produce (P = 0)")
  expect_true("Valor final" %in% names(fits))
  expect_true("1 fuera" %in% table_nl_params(gx, "es")[["No producen"]])
  # 0 switches the rule off: the group that lost a unit is not compared, and
  # that is said in the warnings and the card
  g0 <- gompertz_analysis(d, "ch4", "grupo", "botella", tm, zero_pct = 0)
  expect_true(all(g0$contrasts$Status == "units_lost"))
  expect_true(all(is.na(g0$contrasts$P_value)))
  expect_identical(g0$units$Status[g0$units$Unit == "T3"], "no_fit")
  expect_true("val_gz_units_lost" %in% keys_in(nonlinear_issues(g0)))
  expect_match(nonlinear_cards_html(g0, "es"), tr("t2_status_units_lost", "es"), fixed = TRUE)
  # with every unit fitted, the comparison is made as before
  d2 <- d[d$botella != "T3", ]
  g2 <- gompertz_analysis(d2, "ch4", "grupo", "botella",
                          curves_time(d2, "grupo", "botella", time_cols = "dia"))
  expect_true(all(g2$contrasts$Status == "ok"))
  expect_false(anyNA(g2$contrasts$P_value))
  # a stricter threshold the inhibited bottle passes: no curve, not compared
  g1 <- gompertz_analysis(d, "ch4", "grupo", "botella", tm, zero_pct = 0.1)
  expect_identical(g1$units$Status[g1$units$Unit == "T3"], "no_fit")
  expect_identical(gz_zero_pct_of(NULL), 5)
  expect_identical(gz_zero_pct_of("abc"), 5)
  expect_identical(gz_zero_pct_of(150), 5)
  expect_identical(gz_zero_pct_of(10), 10)
})

test_that("the threshold of «does not produce» is an option of step 4, in the record and in the methods (NB-6)", {
  d <- gz_inhibited()
  st <- run_analysis(d, gz_inhibited_vars(), analysis_options(curve_model = "gompertz", gz_zero_pct = 10))
  expect_identical(st$nonlinear$zero_pct, 10)
  expect_identical(st$provenance$options$gz_zero_pct, 10)
  rec <- jsonlite::fromJSON(analysis_record_json(st), simplifyVector = FALSE)
  expect_identical(rec$provenance$options$gz_zero_pct, 10L)
  expect_true("val_gz_no_production" %in% keys_in(rec$issues))
  expect_match(methods_paragraph(st, "es"), "menor que el 10 % de la media del valor final", fixed = TRUE)
  expect_match(methods_paragraph(st, "en"), "below 10 % of the mean final value", fixed = TRUE)
  f <- tempfile(fileext = ".html")
  render_report_html(st, f, "es", meta = list(methods = methods_paragraph(st, "es")))
  rep <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "")
  expect_match(rep, "No produce (P = 0)", fixed = TRUE)
  expect_match(rep, "menor que el 10 %", fixed = TRUE)
  s0 <- run_analysis(d, gz_inhibited_vars(), analysis_options(curve_model = "gompertz", gz_zero_pct = 0))
  expect_match(methods_paragraph(s0, "es"), "No se aplicó ningún umbral", fixed = TRUE)
  # reopened, the controls take the threshold again
  inp <- reopen_analysis_inputs(st$options, st$vars)
  expect_identical(inp$curve_model, "gompertz")
  expect_identical(inp$gz_zero_pct, 10)
  # the control of step 4, with its help, and the option it sends
  rv <- shiny::reactiveValues(data = d, raw = d, vars = gz_inhibited_vars(), lang = "es",
                              manifest = NULL, filter = NULL)
  shiny::testServer(mod_analysis_server, args = list(rv = rv), {
    session$flushReact()
    ui <- as.character(output$t2a_an_ui$html)
    expect_match(ui, "gz_zero_pct", fixed = TRUE)
    expect_match(ui, "t2_gz_zero_pct_help", fixed = TRUE)
    session$setInputs(modules = "oneway", estimand = "mean", comparisons = "all",
                      curve_model = "gompertz", gz_zero_pct = 20)
    session$setInputs(run = 1)
    expect_identical(rv$results$options$gz_zero_pct, 20)
    expect_identical(rv$results$nonlinear$zero_pct, 20)
  })
})


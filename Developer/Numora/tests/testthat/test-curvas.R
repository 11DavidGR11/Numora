## Numora 1.0.1 (fase D, segunda entrega): several units per condition, each
## followed over time. Every unit is one curve; the conditions are compared in
## the level and the trend of their curves with a mixed model (random level
## and slope per unit, CAR1) and the degrees of freedom of the units.

# k reactors per condition sampled on the same days; condition C grows faster.
curves_csv <- function(k = 4, conds = c("A", "B", "C"), days = c(0, 2, 4, 7, 10, 14),
                       seed = 1, slope_c = 0.5) {
  set.seed(seed)
  do.call(rbind, lapply(seq_along(conds), function(j) {
    do.call(rbind, lapply(seq_len(k), function(i) {
      b <- stats::rnorm(1, 10, 1); s <- stats::rnorm(1, 1, 0.2) + (conds[j] == "C") * slope_c
      data.frame(reactor = paste0(conds[j], i), cond = conds[j], dia = days,
                 ch4 = b + s * days + stats::rnorm(length(days), 0, 0.5))
    }))
  }))
}
curves_vars <- function(resp = "ch4") {
  list(responses = resp, group = "cond", factor2 = NULL, id_col = "reactor",
       order_col = NULL, unit_class = "curves")
}

test_that("a time course within each identifier is offered as curves", {
  d <- curves_csv()
  st <- detect_unit_structure(d, "reactor", "cond")
  expect_identical(st$status, "nested_time")
  expect_identical(st$min_ids_per_cond, 4L)
  expect_identical(unit_classes_for(st$status, st), "curves")
  # not classified yet: blocked, and the message names the option
  dec0 <- unit_decision(st, NULL)
  expect_identical(dec0$action, "block")
  expect_true("val_unit_time_course" %in% keys_in(dec0$issues))
  expect_match(tr("val_unit_time_course", "es"), "Curvas", fixed = TRUE)
  dec <- unit_decision(st, "curves")
  expect_identical(dec$action, "curves")
  expect_true("val_unit_curves" %in% keys_in(dec$issues))
  # two units per condition: the trend test has no power, blocked
  d2 <- curves_csv(k = 2)
  dec2 <- unit_decision(detect_unit_structure(d2, "reactor", "cond"), "curves")
  expect_identical(dec2$action, "block")
  expect_true("val_curves_too_few_units" %in% keys_in(dec2$issues))
  expect_false(grepl("{", issue_text(dec2$issues[[1]], "es"), fixed = TRUE))
})

test_that("the model is lme with a random slope, CAR1 and the df of the units", {
  d <- curves_csv()
  tm <- curves_time(d, "cond", "reactor", "dia")
  expect_identical(tm$kind, "days")
  cx <- curves_analysis(d, "ch4", "cond", "reactor", tm)
  expect_identical(cx$fits$Method, "lme_car1")
  expect_identical(cx$fits$df, 9L)          # 12 units - 3 conditions
  ct <- cx$contrasts
  expect_identical(sort(unique(ct$Question)), c("level", "trend"))
  expect_identical(nrow(ct), 6L)
  # the same fit by hand
  dd <- stats::aggregate(ch4 ~ reactor + cond + dia, d, mean)
  dd$tc <- dd$dia - mean(dd$dia)
  dd$cond <- factor(dd$cond)
  f <- nlme::lme(ch4 ~ 0 + cond + cond:tc, random = ~ tc | reactor, data = dd,
                 correlation = nlme::corCAR1(form = ~ dia | reactor), method = "REML",
                 control = nlme::lmeControl(returnObject = TRUE, msMaxIter = 200, opt = "optim"))
  b <- nlme::fixef(f)
  tr_ca <- ct[ct$Question == "trend" & ct$Contrast == "C − A", ]
  expect_equal(tr_ca$Estimate, unname(b["condC:tc"] - b["condA:tc"]), tolerance = 1e-4)
  t_val <- tr_ca$Estimate / tr_ca$SE
  expect_equal(tr_ca$P_value, 2 * stats::pt(-abs(t_val), 9), tolerance = 1e-8)
  # C grows faster: the trend differs, and Holm within the trend family
  expect_lt(tr_ca$P_adj, 0.05)
  expect_identical(tr_ca$P_adjust_method, "holm")
  expect_identical(tr_ca$m, 3L)
  # the interval goes with the correction (Bonferroni level for Holm)
  expect_equal(tr_ca$Conf_level, 1 - 0.05 / 3)
  # the value of each unit beside it
  u <- cx$units
  expect_identical(nrow(u), 12L)
  sl <- tapply(u$Slope, u$Group, mean)
  expect_equal(tr_ca$Alt_est, unname(sl["C"] - sl["A"]), tolerance = 1e-10)
})

test_that("with no difference the tests stay quiet, and missing points are fine", {
  d <- curves_csv(slope_c = 0, seed = 7)
  d <- d[-c(2, 9, 30), ]
  tm <- curves_time(d, "cond", "reactor", "dia")
  cx <- curves_analysis(d, "ch4", "cond", "reactor", tm)
  expect_true(all(cx$contrasts$P_adj >= 0.05))
  expect_identical(sum(cx$desc$n_points), nrow(d))
})

test_that("dates start every unit at its own first sampling; an order is said", {
  d <- curves_csv()
  start <- as.Date("2026-03-01") + rep(0:11, each = 6)
  d$fecha <- format(start + d$dia)
  tm <- curves_time(d, "cond", "reactor", "fecha")
  expect_identical(tm$kind, "date")
  # without attributes, also under testthat's second edition (no ignore_attr)
  expect_equal(as.numeric(unname(tm$t)), as.numeric(d$dia))
  d$muestreo <- rep(1:6, 12)
  tm2 <- curves_time(d, "cond", "reactor", character(0), order_col = "muestreo")
  expect_identical(tm2$kind, "order")
  cx <- curves_analysis(d, "ch4", "cond", "reactor", tm2)
  expect_true("val_curves_order" %in% keys_in(curves_issues(cx)))
})

test_that("validation: second factor, block, one condition, no time", {
  d <- curves_csv()
  expect_identical(keys_in(validate_curves(d, "cond", "reactor", factor2 = "x",
                                           time = list(t = 0))), "val_curves_factor2")
  expect_identical(keys_in(validate_curves(d, "cond", "reactor", block = "b",
                                           time = list(t = 0))), "val_curves_block")
  expect_identical(keys_in(validate_curves(d[d$cond == "A", ], "cond", "reactor",
                                           time = list(t = 0))), "val_curves_one_condition")
  expect_identical(keys_in(validate_curves(d, "cond", "reactor")), "val_curves_no_time")
  expect_identical(keys_in(validate_curves(curves_csv(k = 2), "cond", "reactor",
                                           time = list(t = 0))), "val_curves_min_units")
})

test_that("a model that does not fit falls back to the value of each unit", {
  d <- curves_csv()
  tm <- curves_time(d, "cond", "reactor", "dia")
  cx <- curves_analysis(d, "ch4", "cond", "reactor", tm, fit = function(d) NULL)
  expect_identical(cx$fits$Method, "units")
  expect_true(all(cx$contrasts$Method == "units"))
  expect_equal(cx$contrasts$Estimate, cx$contrasts$Alt_est)
  expect_true("val_curves_no_fit" %in% keys_in(curves_issues(cx)))
  expect_false(any(is.na(cx$contrasts$CI_low)))
})

test_that("curves that bend are answered with the value of each unit", {
  # saturating curves, as the cumulative methane of a BMP (fase_d_mixto_app.R:
  # the straight-line model detected nothing there)
  set.seed(11)
  days <- c(0, 1, 3, 5, 7, 10, 14, 21)
  d <- do.call(rbind, lapply(c("A", "B"), function(g) {
    do.call(rbind, lapply(1:4, function(i) {
      A <- stats::rnorm(1, 20, 3) * (if (g == "B") 1.3 else 1)
      data.frame(botella = paste0(g, i), cond = g, dia = days,
                 ch4 = A * (1 - exp(-0.2 * days)) + stats::rnorm(8, 0, 0.5))
    }))
  }))
  tm <- curves_time(d, "cond", "botella", "dia")
  cx <- curves_analysis(d, "ch4", "cond", "botella", tm)
  expect_true(cx$fits$Bent)
  expect_lt(cx$fits$Bend_p, 0.05)
  expect_identical(cx$fits$Method, "units")
  expect_true(all(cx$contrasts$Method == "units"))
  expect_true("val_curves_bent" %in% keys_in(curves_issues(cx)))
  expect_match(curves_cards_html(cx, "es"), tr("cu_method_units_bent", "es"), fixed = TRUE)
  # straight curves are not flagged
  cs <- curves_analysis(curves_csv(), "ch4", "cond", "reactor",
                        curves_time(curves_csv(), "cond", "reactor", "dia"))
  expect_false(cs$fits$Bent)
})

test_that("run_analysis gives the curves, with tables, report and texts in both languages", {
  d <- curves_csv()
  s <- run_analysis(d, curves_vars(), analysis_options())
  expect_false(is.null(s$curves))
  expect_null(s$oneway); expect_null(s$sensitivity); expect_null(s$twoway)
  tabs <- all_tables(s, "es")
  expect_true(all(c(tr("cu_tab_contrasts", "es"), tr("cu_tab_desc", "es"),
                    tr("cu_tab_units", "es"), tr("cu_tab_model", "es")) %in% names(tabs)))
  for (lang in c("es", "en")) {
    m <- methods_paragraph(s, lang)
    expect_false(grepl("{", m, fixed = TRUE))
    html <- curves_cards_html(s$curves, lang, source = s)
    expect_match(html, "C − A", fixed = TRUE)
    expect_false(grepl("{", html, fixed = TRUE))
    for (iss in s$issues) expect_false(grepl("{", issue_text(iss, lang), fixed = TRUE))
  }
  expect_match(methods_paragraph(s, "en"), "Laird", fixed = TRUE)
  expect_s3_class(plot_curves(s$curves, "ch4"), "ggplot")
  expect_true(all(c("laird1982", "pinheiro2000", "matthews1990", "hurlbert1984") %in%
                    report_refs_used(s)))
  f <- tempfile(fileext = ".html")
  render_report_html(s, f, "es", meta = list(methods = methods_paragraph(s, "es")))
  rep <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "")
  expect_match(rep, tr("cu_rep_title", "es"), fixed = TRUE)
  expect_match(rep, "Laird", fixed = TRUE)
  v <- curves_vars(); v$factor2 <- "cond"
  expect_error(run_analysis(d, v, analysis_options()))
})

test_that("steps 4 and 5 show the curves", {
  d <- curves_csv()
  rv <- shiny::reactiveValues(data = d, raw = d, vars = curves_vars(), lang = "es",
                              manifest = NULL, filter = NULL)
  shiny::testServer(mod_analysis_server, args = list(rv = rv), {
    session$flushReact()
    expect_true(is_curves())
    expect_false(has_errors(issues()))
    expect_match(as.character(output$shape$html), tr("cu_tile_units", "es"), fixed = TRUE)
    session$setInputs(modules = "oneway", estimand = "mean", comparisons = "all")
    session$setInputs(run = 1)
    expect_false(is.null(rv$results$curves))
  })
  s <- run_analysis(d, curves_vars(), analysis_options())
  rv2 <- shiny::reactiveValues(results = s, lang = "es")
  shiny::testServer(mod_results_server, args = list(rv = rv2), {
    session$flushReact()
    html <- as.character(output$body$html)
    expect_match(html, tr("cu_tab_contrasts", "es"), fixed = TRUE)
    expect_match(html, "C − A", fixed = TRUE)
  })
})

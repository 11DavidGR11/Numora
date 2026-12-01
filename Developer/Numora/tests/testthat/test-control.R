## Each treatment against a control: the reference level, the Welch family
## with the maximum |t|, the percentage change with its Fieller interval, the equivalence
## test, the minimum detectable difference, and how all of it reaches the
## tables and the interface.

trial <- function() {
  data.frame(g = factor(rep(c("Lodo A", "Celulosa", "Lodo B"), each = 3),
                        levels = c("Lodo A", "Celulosa", "Lodo B")),
             y = c(118.2, 121.9, 111.9, 99.1, 97.4, 98.9, 103.2, 108.6, 101.7))
}

test_that("the reference level comes from the names, then the order", {
  lv <- c("Lodo A", "Celulosa", "Control")
  expect_identical(default_reference(lv, NULL), list(level = "Control",
                                                     source = "name"))
  expect_identical(default_reference(c("T1", "Blanco"))$level, "Blanco")
  expect_identical(default_reference(c("dosis", "Vehículo"))$level, "Vehículo")
  expect_identical(default_reference(c("x", "sin_tratar"))$level, "sin_tratar")
  expect_identical(default_reference(c("A", "B")), list(level = "A",
                                                        source = "first"))
  expect_identical(default_reference(character(0))$source, "none")
  expect_identical(looks_like_control(c("ctrl-1", "Uncontrolled", "CONTROL",
                                        "placebos", "Testigo")),
                   c(TRUE, FALSE, TRUE, FALSE, TRUE))
})

test_that("with a reference, every contrast reads treatment minus control", {
  d <- trial()
  f <- analyse_family(d, "y", "g", reference = "Celulosa",
                      comparisons = "control", n_perm = 0)
  ph <- f$posthoc
  expect_identical(ph$Contrast, c("Lodo A − Celulosa",
                                  "Lodo B − Celulosa"))
  a <- d$y[d$g == "Lodo A"]; c0 <- d$y[d$g == "Celulosa"]
  expect_equal(ph$Estimate[1], mean(a) - mean(c0))
  expect_identical(f$reference, "Celulosa")
  expect_identical(f$desc$Group[1], "Celulosa")
  # No letters: the treatments were not compared with each other.
  expect_true(all(is.na(f$desc$Letter)))
  expect_false(tr("tbl_letter", "en") %in% names(table_desc(f, "en")))
  keys <- vapply(f$results$y$rationale, `[[`, character(1), "key")
  expect_true(all(c("rat_reference", "rat_control_mean_maxt") %in% keys))

  # A reference absent from the data is said and the order is kept.
  f2 <- analyse_family(d, "y", "g", reference = "Glucosa", n_perm = 0)
  expect_true(any(vapply(f2$notes, function(n) n$key == "note_reference_missing",
                         logical(1))))
  expect_identical(f2$desc$Group[1], "Lodo A")
})

test_that("each treatment against the control is Welch's t, adjusted by the maximum |t| (NA-14)", {
  # Since Numora 2.0.0 the family is the maximum |t| (Dunnett-Welch): every
  # interval is Welch's at the individual level 1 - c of its critical value c.
  # Holm with Bonferroni intervals (posthoc_welch_holm) is left only for a
  # single treatment, where both are Welch's t (test-comparaciones.R).
  d <- sim_groups(n = c(4, 5, 6), mean = c(0, 1, 2), sd = c(1, 2, 1), seed = 21)
  ph <- posthoc_welch_maxt(d, 0.95, control_pairs(levels(d$g)))
  cr <- attr(ph, "crit")
  xa <- d$y[d$g == "a"]
  w <- lapply(c("b", "c"), function(l) t.test(d$y[d$g == l], xa, conf.level = 1 - cr))
  p <- vapply(w, `[[`, numeric(1), "p.value")
  expect_equal(ph$CI_low, vapply(w, function(x) x$conf.int[1], numeric(1)))
  expect_equal(ph$CI_high, vapply(w, function(x) x$conf.int[2], numeric(1)))
  expect_equal(ph$Estimate, vapply(w, function(x) unname(diff(rev(x$estimate))),
                                   numeric(1)))
  expect_identical(unique(ph$ES_type), "d_av")
  expect_equal(ph$Effect_size[1], d_av_ci(xa, d$y[d$g == "b"], 1 - cr)$estimate)

  # The same family through analyse_family(): the unadjusted p is still
  # Welch's, the adjusted one between it and Bonferroni's.
  f <- analyse_family(d, "y", "g", comparisons = "control", reference = "a", n_perm = 0)
  expect_true(all(f$control$P_adjusted >= p & f$control$P_adjusted <= pmin(1, 2 * p) + 0.01))
  expect_equal(f$control$P_value, p)
  expect_equal(unique(f$control$Conf_level), 0.95)
  expect_identical(unique(f$control$Method), "Welch (Dunnett)")
  expect_equal(unique(f$control$m), 2)
})

test_that("with two groups the control family is Welch's t itself", {
  d <- trial()
  d <- droplevels(d[d$g != "Lodo B", ])
  f <- analyse_family(d, "y", "g", reference = "Celulosa",
                      comparisons = "control", n_perm = 0)
  ct <- f$control
  w <- t.test(d$y[d$g == "Lodo A"], d$y[d$g == "Celulosa"])
  expect_equal(ct$Estimate, unname(diff(rev(w$estimate))))
  expect_equal(c(ct$CI_low, ct$CI_high), as.numeric(w$conf.int))
  expect_equal(ct$P_value, w$p.value)
  expect_equal(ct$P_adjusted, w$p.value)
  expect_equal(ct$Conf_level, 0.95)
})

test_that("the Fieller interval solves its quadratic", {
  xt <- c(118.2, 121.9, 111.9); xc <- c(99.1, 97.4, 98.9)
  a <- mean(xt); b <- mean(xc)
  va <- var(xt) / 3; vb <- var(xc) / 3
  ci <- fieller_ratio_ci(a, b, va, vb, 3, 3, 0.95)
  df <- (va + (a / b)^2 * vb)^2 / (va^2 / 2 + (a / b)^4 * vb^2 / 2)
  q <- qt(0.975, df)
  A <- b^2 - q^2 * vb; B <- a * b; C <- a^2 - q^2 * va
  expect_equal(ci, (B + c(-1, 1) * sqrt(B^2 - A * C)) / A)
  # At both limits the Fieller statistic equals the t quantile.
  expect_equal(abs(a - ci * b) / sqrt(va + ci^2 * vb), c(q, q))
  expect_true(ci[1] < a / b && a / b < ci[2])

  pc <- pct_change_ci(xc, xt, 0.95)
  expect_identical(pc$method, "fieller")
  expect_identical(pc$status, "ok")
  expect_equal(pc$estimate, 100 * (a / b - 1))
  expect_equal(pc$ci, 100 * (ci - 1))
})

test_that("an unbounded ratio is said to be unbounded, and a nonpositive control is refused", {
  # The control mean is not clearly different from zero: Fieller is unbounded.
  # Since 2.4.0 (N8) the estimand stays the ratio of arithmetic means and the
  # interval is reported as unbounded (until then: geometric means, log scale).
  xc <- c(0.2, 3.5, 0.1); xt <- c(2.1, 2.4, 2.2)
  expect_identical(fieller_ratio_ci(mean(xt), mean(xc), var(xt) / 3,
                                    var(xc) / 3, 3, 3, 0.95), c(-Inf, Inf))
  pc <- pct_change_ci(xc, xt, 0.95)
  expect_identical(pc$method, "fieller")
  expect_identical(pc$status, "unbounded")
  expect_true(all(is.na(pc$ci)))
  expect_equal(pc$estimate, 100 * (mean(xt) / mean(xc) - 1))

  neg <- pct_change_ci(c(-1, 0.5, -0.2), xt)
  expect_identical(neg$status, "control_nonpositive")
  expect_true(is.na(neg$estimate))
  expect_identical(pct_change_ci(1, xt)$status, "too_few")
  expect_identical(pct_change_ci(c(-0.5, 3.5, 0.1), xt)$status, "unbounded")
})

test_that("the equivalence test is two one-sided tests on the ratio", {
  xc <- c(10.1, 9.8, 10.3, 10.0); xt <- c(10.2, 10.4, 9.9, 10.1)
  r <- tost_ratio(xc, xt, margin = 10)
  a <- mean(xt); b <- mean(xc); va <- var(xt) / 4; vb <- var(xc) / 4
  side_df <- function(th) (va + th^2 * vb)^2 / (va^2 / 3 + th^4 * vb^2 / 3)
  p_lo <- pt((a - 0.9 * b) / sqrt(va + 0.81 * vb), side_df(0.9),
             lower.tail = FALSE)
  p_hi <- pt((a - 1.1 * b) / sqrt(va + 1.21 * vb), side_df(1.1))
  expect_equal(r$p_lower, p_lo)
  expect_equal(r$p_upper, p_hi)
  expect_equal(r$p, max(p_lo, p_hi))
  expect_equal(r$bounds, c(-0.1, 0.1) * b)
  expect_lt(r$p, 0.05)                   # precise and centred: equivalent
  # Far from the control: equivalence is not shown.
  expect_gt(tost_ratio(xc, xt * 1.3, 10)$p, 0.5)
  expect_true(is.na(tost_ratio(xc, xt, margin = 0)$p))
  expect_equal(tost_margin_value("15"), 15)
  expect_equal(tost_margin_value(NULL), TOST_MARGIN_DEFAULT)
  expect_equal(tost_margin_value(150), TOST_MARGIN_DEFAULT)
})

test_that("the equivalence test is Holm-adjusted within the family", {
  d <- sim_groups(n = c(4, 4, 4), mean = c(10, 10.1, 9.9), sd = 0.2, seed = 2)
  f <- analyse_family(d, "y", "g", reference = "a", comparisons = "control",
                      tost = TRUE, tost_margin = 5, n_perm = 0)
  ct <- f$control
  expect_equal(ct$P_tost_adj, p.adjust(ct$P_tost, "holm"))
  expect_identical(ct$Equivalent, ct$P_tost_adj < 0.05)
  expect_equal(unique(ct$Tost_margin), 5)
  expect_equal(ct$Tost_high_abs, rep(0.05 * mean(d$y[d$g == "a"]), 2))

  # Without a control family there is nothing to test against.
  f2 <- analyse_family(d, "y", "g", tost = TRUE, n_perm = 0)
  expect_null(f2$control)
  expect_true(any(vapply(f2$notes, function(n) n$key == "note_tost_needs_control",
                         logical(1))))
})

test_that("the minimum detectable difference of Student's t matches power.t.test", {
  # power.t.test() is solved here with a tight tolerance: its default one
  # leaves an error of about 1e-5 in delta. Since 2.4.0 (N7) the planning
  # uses Welch's exact power (test-potencia.R); Student's is kept as the
  # reference it is compared with.
  ref <- power.t.test(n = 3, sd = 1, power = 0.8, strict = TRUE,
                      tol = 1e-12)$delta
  mde <- min_detectable_diff(3, 3, 1, 1, 0.05, 0.8, method = "student")
  expect_equal(mde, ref, tolerance = 1e-8)
  expect_equal(mde, 3.0709, tolerance = 1e-4)
  expect_equal(power.t.test(n = 3, delta = mde, sd = 1, strict = TRUE)$power,
               0.8, tolerance = 1e-8)
  ref10 <- power.t.test(n = 10, sd = 2, sig.level = 0.025, power = 0.8,
                        strict = TRUE, tol = 1e-12)$delta
  expect_equal(min_detectable_diff(10, 10, 2, 2, 0.025, 0.8,
                                   method = "student"), ref10,
               tolerance = 1e-8)
  expect_true(is.na(min_detectable_diff(1, 3, 1, 1)))

  d <- trial()
  d$g <- factor(d$g, levels = c("Celulosa", "Lodo A", "Lodo B"))
  pl <- mde_planning(d, alpha = 0.05, m = 2)
  s <- sqrt(mean(tapply(d$y, d$g, var)))
  expect_equal(pl$SD[1], s)
  expect_identical(pl$n[pl$Observed], 3L)
  expect_equal(pl$MDE[pl$n == 3], min_detectable_diff(3, 3, s, s, 0.025))
  expect_equal(pl$MDE_pct, 100 * pl$MDE / mean(d$y[d$g == "Celulosa"]))
  expect_true(all(diff(pl$MDE) < 0))
  f <- analyse_family(trial(), "y", "g", reference = "Celulosa",
                      comparisons = "control", n_perm = 0)
  expect_equal(f$planning$MDE, pl$MDE)
})

test_that("the percentage change is written as in the protocol", {
  expect_identical(pct_change_text(18.2, 6.1, 31.4, 95, "es"),
                   "+18 % [IC 95 %: 6 %, 31 %]")
  expect_identical(pct_change_text(18.2, 6.1, 31.4, 95, "en"),
                   "+18% [95% CI: 6%, 31%]")
  expect_identical(pct_change_text(4.53, -14.2, 25.1, 97.5, "es"),
                   "+5 % [IC 97,5 %: -14 %, 25 %]")
  expect_identical(pct_change_text(-3.21, -8.04, 1.96, 95, "en"),
                   "-3.2% [95% CI: -8.0%, 2.0%]")
  expect_identical(pct_change_text(0.02, -0.4, 0.4, 95, "en"),
                   "0.0% [95% CI: -0.4%, 0.4%]")
  expect_identical(pct_change_text(NA, 1, 2, 95), "-")
})

test_that("the control table and card carry the family, the change and the equivalence", {
  f <- analyse_family(trial(), "y", "g", reference = "Celulosa",
                      comparisons = "control", tost = TRUE)
  for (lang in c("es", "en")) {
    tab <- table_control(f, lang)
    expect_identical(nrow(tab), 2L)
    expect_true(tr("tbl_equivalence", lang) %in% names(tab))
    expect_true(tr("tbl_pct_change", lang) %in% names(tab))
    txt <- paste(unlist(tab), collapse = " ")
    expect_match(txt, paste0(tr("an_padj_maxt", lang), ", m = 2"), fixed = TRUE)
    expect_match(txt, tr("pct_method_fieller", lang), fixed = TRUE)
    expect_no_match(txt, "[{][a-z_]+[}]")
    card <- control_card_html(f, "y", lang)
    expect_match(card, "Lodo A − Celulosa", fixed = TRUE)
    expect_match(result_cards_html(f, lang), tr("tbl_pct_change", lang),
                 fixed = TRUE)
    expect_false(is.null(table_planning(f, lang)))
  }
  f0 <- analyse_family(trial(), "y", "g", reference = "Celulosa",
                       comparisons = "control")
  expect_false(tr("tbl_equivalence", "en") %in% names(table_control(f0, "en")))
  expect_null(table_control(analyse_family(trial(), "y", "g"), "en"))
})

test_that("the control forest plot draws one interval per treatment and the margin", {
  f <- analyse_family(trial(), "y", "g", reference = "Celulosa",
                      comparisons = "control", tost = TRUE, tost_margin = 10, n_perm = 0)
  p <- plot_control(f, "y", "es")
  geoms <- vapply(p$layers, function(l) class(l$geom)[1], character(1))
  b <- ggplot2::ggplot_build(p)
  expect_identical(sum(geoms == "GeomVline"), 2L)     # zero, and the margin
  expect_identical(nrow(b$data[[2]]), 2L)             # -10 and +10
  expect_equal(sort(b$data[[2]]$xintercept), c(-10, 10))
  expect_identical(nrow(b$data[[which(geoms == "GeomPoint")]]), 2L)
  expect_identical(p$labels$x, tr("plot_pct_axis", "es", control = "Celulosa"))
  expect_null(plot_control(analyse_family(trial(), "y", "g", n_perm = 0), "y"))
})

test_that("run_analysis carries the reference, the family and the margin", {
  d <- trial()
  # One QC exclusion, so that the sensitivity analysis has a scenario (with
  # three units per group and nothing excluded it has none).
  raw <- rbind(d, data.frame(g = "Lodo A", y = 131.0))
  st <- run_analysis(d, one_way_vars(),
                     analysis_options(reference_level = "Celulosa",
                                      comparisons = "control", tost = TRUE,
                                      tost_margin = 15), raw = raw)
  expect_identical(st$oneway$reference, "Celulosa")
  expect_identical(st$oneway$comparisons, "control")
  expect_equal(unique(st$oneway$control$Tost_margin), 15)
  expect_true(any(st$sensitivity$long$Contrast == "Lodo A − Celulosa"))
  for (lang in c("es", "en")) {
    m <- methods_paragraph(st, lang)
    expect_match(m, tr("meth_control_maxt", lang, level = "Celulosa", m = 2,
                       B = CONTROL_MAXT_B),
                 fixed = TRUE)
    expect_match(m, tr("meth_tost", lang, margin = 15), fixed = TRUE)
    f <- tempfile(fileext = ".html")
    render_report_html(st, f, lang, meta = list(title = "t", methods = m))
    html <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
    expect_match(html, html_escape(tr("res_control", lang)), fixed = TRUE)
    expect_match(html, html_escape(tr("res_planning", lang)), fixed = TRUE)
    expect_match(html, html_escape(tr("note_small_n_ci_first", lang)), fixed = TRUE)
    expect_no_match(html, "[{][a-z_]+[}]")
    unlink(f)
  }
  # The default stays every pair, without a control block.
  st0 <- run_analysis(d, one_way_vars())
  expect_identical(st0$oneway$comparisons, "all")
  expect_null(st0$oneway$control)
})

test_that("the analysis step proposes the control and runs against it", {
  d <- trial()
  d$g <- factor(sub("Celulosa", "Control", as.character(d$g)),
                levels = c("Lodo A", "Control", "Lodo B"))
  rv <- shiny::reactiveValues(data = d, raw = d, vars = one_way_vars(), lang = "es",
                              manifest = NULL)
  shiny::testServer(mod_analysis_server, args = list(rv = rv), {
    session$flushReact()
    expect_identical(reference_default(), list(level = "Control", source = "name"))
    html <- as.character(output$reference_ui$html)
    expect_match(html, "<option value=\"Control\" selected>", fixed = TRUE)
    expect_match(html, tr("an_reference_name", "es"), fixed = TRUE)
    session$setInputs(reference = "Control", comparisons = "control",
                      tost = TRUE, tost_margin = 12, modules = "oneway",
                      estimand = "mean")
    session$setInputs(run = 1)
    expect_identical(rv$results$options$reference_level, "Control")
    expect_identical(rv$results$options$comparisons, "control")
    expect_true(rv$results$options$tost)
    expect_equal(rv$results$options$tost_margin, 12)
    expect_false(is.null(rv$results$oneway$control))
  })

})

test_that("the results step shows the control tab and the small-n message", {
  d <- trial()
  st <- run_analysis(d, one_way_vars(),
                     analysis_options(reference_level = "Celulosa",
                                      comparisons = "control"))
  rv <- shiny::reactiveValues(results = st, lang = "es")
  shiny::testServer(mod_results_server, args = list(rv = rv), {
    session$flushReact()
    html <- as.character(output$body$html)
    expect_match(html, tr("res_control", "es"), fixed = TRUE)
    expect_match(html, tr("note_small_n_ci_first", "es"), fixed = TRUE)
    expect_match(html, tr("res_planning", "es"), fixed = TRUE)
  })
})

## --- review: edge cases ----------------------------------------------------

test_that("a control missing from the data falls back to every pair, and says so", {
  d <- trial()
  f <- analyse_family(d, "y", "g", reference = "Glucosa",
                      comparisons = "control", tost = TRUE, n_perm = 0)
  expect_true(has_key(f$notes, "note_control_missing"))
  # The fallback is said once, not also as "TOST needs a control".
  expect_false(has_key(f$notes, "note_tost_needs_control"))
  expect_identical(f$results$y$comparisons, "all")
  expect_null(f$control)
  expect_identical(nrow(f$posthoc), 3L)                 # every pair
  expect_false(any(is.na(f$desc$Letter)))               # letters are defined
  # The methods paragraph describes what was done: every pair.
  st <- list(oneway = f, options = analysis_options())
  for (lang in c("es", "en")) {
    m <- methods_paragraph(st, lang)
    # (It names only the method of the means, Games-Howell.)
    expect_match(m, tr("meth_pairwise_always_m", lang,
                       method = tr("meth_ph_mean", lang)), fixed = TRUE)
    expect_no_match(m, tr("meth_control_pairs", lang, level = "Glucosa"),
                    fixed = TRUE)
  }
  # The sensitivity scenarios compare the same (fallback) contrasts.
  s <- sensitivity_analysis(f, d, full_data = d[-1, ])
  expect_setequal(unique(s$long$Contrast), unique(f$posthoc$Contrast))
})

test_that("a manifest of another shape is ignored", {
  lv <- c("T1", "Control")
  expect_identical(default_reference(lv, list(numora = "x"))$source, "name")
  expect_identical(default_reference(lv, "not a list")$level, "Control")
})

test_that("a control name may carry a number, a word containing it may not", {
  expect_identical(looks_like_control(c("control1", "Ctrl2", "Blanco_3",
                                        "Uncontrolled", "controlling", "C1")),
                   c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE))
  expect_identical(default_reference(c("R1", "R2", "Control 2"))$level,
                   "Control 2")
})

test_that("the methods say 'against the control' for trimmed means and ranks too", {
  d <- sim_groups(n = c(6, 6, 6), mean = c(0, 1, 2), seed = 3)
  for (est in c("trimmed", "rank")) {
    st <- run_analysis(d, one_way_vars(),
                       analysis_options(reference_level = "b", estimand = est,
                                        comparisons = "control"))
    expect_null(st$oneway$control)                      # no % change here
    expect_identical(nrow(st$oneway$posthoc), 2L)       # k - 1 pairs
    for (lang in c("es", "en")) {
      m <- methods_paragraph(st, lang)
      expect_match(m, tr("meth_control_pairs", lang, level = "b"), fixed = TRUE)
      expect_no_match(m, tr("meth_pairwise_always_m", lang,
                            method = tr(paste0("meth_ph_", est), lang)),
                      fixed = TRUE)
    }
  }
})

test_that("the plot draws no letters where none are defined", {
  labels <- function(p) sum(vapply(p$layers, function(l) {
    inherits(l$geom, "GeomLabel")
  }, logical(1)))
  fc <- analyse_family(trial(), "y", "g", reference = "Celulosa",
                       comparisons = "control", n_perm = 0)
  expect_identical(labels(plot_groups(fc$results$y, show_letters = TRUE)), 0L)
  fa <- analyse_family(trial(), "y", "g", n_perm = 0)
  expect_identical(labels(plot_groups(fa$results$y, show_letters = TRUE)), 1L)
})

test_that("the planning table shows the CV behind the minimum difference", {
  f <- analyse_family(trial(), "y", "g", reference = "Celulosa",
                      comparisons = "control", n_perm = 0)
  pl <- f$planning
  expect_equal(pl$CV, 100 * pl$SD / mean(trial()$y[trial()$g == "Celulosa"]))
  for (lang in c("es", "en")) {
    tab <- table_planning(f, lang)
    expect_true(tr("tbl_cv", lang) %in% names(tab))
    expect_identical(tab[[tr("tbl_cv", lang)]], num_fmt(pl$CV, 1, lang))
  }
  # A control mean that is not positive has no CV.
  d <- trial(); d$y[d$g == "Celulosa"] <- c(-1, 0.5, -0.2)
  f2 <- analyse_family(d, "y", "g", reference = "Celulosa",
                       comparisons = "control", n_perm = 0)
  expect_identical(unique(table_planning(f2, "en")[[tr("tbl_cv", "en")]]), "-")
})

## --- Un intervalo de Fieller no acotado (N8) -----------------------------------------

test_that("an unbounded Fieller interval is said, not replaced by geometric means", {
  # The example of the evaluation: +192 % [-89; +7711] on the log scale,
  # where the arithmetic change is +79 %.
  xc <- c(2, 10, 30); xt <- c(20, 25, 30)
  pc <- pct_change_ci(xc, xt, 0.95)
  expect_identical(pc$status, "unbounded")
  expect_identical(pc$method, "fieller")
  expect_equal(pc$estimate, 100 * (25 / 14 - 1))
  expect_true(all(is.na(pc$ci)))

  d <- data.frame(g = factor(rep(c("C", "T"), each = 3)), y = c(xc, xt))
  ct <- control_comparisons(d, 0.95)
  expect_identical(ct$Pct_status, "unbounded")
  fam <- list(control = data.frame(Parameter = "y", ct, stringsAsFactors = FALSE))
  for (lang in c("es", "en")) {
    tab <- table_control(fam, lang)
    cell <- tab[[tr("tbl_pct_change", lang)]]
    expect_identical(cell, paste0("+79 (", tr("pct_status_unbounded", lang), ")"))
    expect_identical(tab[[tr("tbl_pct_method", lang)]], tr("pct_method_fieller", lang))
    card <- control_card_html(fam, "y", lang)
    expect_match(card, "+79", fixed = TRUE)
  }
  expect_false(grepl("geométricas en escala log, y se indica",
                     explain("pct_change", "es")$means, fixed = TRUE))
  expect_match(explain("pct_change", "es")$means, "«IC no acotado»", fixed = TRUE)
  expect_match(explain("pct_change", "en")$means, "unbounded CI", fixed = TRUE)
})

test_that("an unbounded percentage change is drawn without a bar and without a warning", {
  xc <- c(2, 10, 30); xt <- c(20, 25, 30)
  d <- data.frame(g = factor(rep(c("C", "T"), each = 3)), y = c(xc, xt))
  ct <- control_comparisons(d, 0.95)
  fam <- list(control = data.frame(Parameter = "y", ct, stringsAsFactors = FALSE))
  for (lang in c("es", "en")) {
    p <- plot_control(fam, "y", lang)
    expect_null(tryCatch({ ggplot2::ggplot_build(p); NULL },
                         warning = function(w) conditionMessage(w)))
    geoms <- vapply(p$layers, function(l) class(l$geom)[1], character(1))
    expect_false("GeomErrorbar" %in% geoms)
    expect_match(p$labels$caption, tr("plot_pct_unbounded", lang), fixed = TRUE)
  }
})


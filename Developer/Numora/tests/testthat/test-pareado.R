## Numora 3.0.0 (fase D, primera entrega): the same units measured under every
## condition (before and after, or several treatments in turn), each unit
## compared with itself: paired t, Wilcoxon signed-rank with the Hodges-Lehmann
## shift, or the trimmed mean of the differences.

# Eight flasks measured before and after a treatment: the flasks differ much
# more between them than the treatment moves each one.
paired_csv <- function(n = 8, shift = 2, seed = 3, conds = c("antes", "después")) {
  set.seed(seed)
  base <- stats::rnorm(n, 50, 10)
  do.call(rbind, lapply(seq_along(conds), function(j) {
    data.frame(matraz = paste0("M", seq_len(n)), fase = conds[j],
               od = base + (j - 1) * shift + stats::rnorm(n, 0, 1))
  }))
}
paired_vars <- function(resp = "od") {
  list(responses = resp, group = "fase", factor2 = NULL, id_col = "matraz",
       order_col = NULL, unit_class = "paired")
}

test_that("a crossed identifier is offered as paired, and a time course is blocked", {
  d <- paired_csv()
  st <- detect_unit_structure(d, "matraz", "fase")
  expect_identical(st$status, "crossed")
  expect_true("paired" %in% unit_classes_for(st$status, st))
  dec <- unit_decision(st, "paired")
  expect_identical(dec$action, "paired")
  expect_true("val_unit_paired" %in% keys_in(dec$issues))
  # the old class of a crossed identifier reads as paired
  expect_identical(unit_decision(st, "repeated")$action, "paired")
  # several times of each unit under each condition: a mixed model, blocked
  d2 <- rbind(transform(d, dia = 1), transform(d, dia = 2, od = od + 1))
  st2 <- detect_unit_structure(d2, "matraz", "fase")
  dec2 <- unit_decision(st2, "paired")
  expect_identical(dec2$action, "block")
  expect_true("val_paired_time_course" %in% keys_in(dec2$issues))
})

test_that("technical replicates of a unit under a condition are averaged first", {
  d <- paired_csv()
  d2 <- rbind(d, transform(d, od = od + 0.2))
  st <- detect_unit_structure(d2, "matraz", "fase")
  dec <- unit_decision(st, "paired")
  expect_identical(dec$action, "paired")
  expect_true("val_paired_aggregated" %in% keys_in(dec$issues))
  s <- run_analysis(d2, paired_vars(), analysis_options())
  expect_identical(nrow(s$data), 16L)
  expect_equal(s$paired$contrasts$Estimate, mean(tapply(d$od, d$matraz, diff)) + 0,
               tolerance = 1e-8)
})

test_that("the paired t is the textbook one, measured from the baseline", {
  d <- paired_csv()
  px <- paired_analysis(d, "od", "fase", "matraz")
  expect_identical(px$reference, "antes")
  ct <- px$contrasts
  expect_identical(ct$Contrast, "después − antes")
  w <- paired_wide(d, "od", "fase", "matraz", c("antes", "después"))
  ref <- stats::t.test(w[, "después"], w[, "antes"], paired = TRUE)
  expect_equal(ct$Estimate, unname(ref$estimate))
  expect_equal(ct$P_value, ref$p.value)
  expect_equal(c(ct$CI_low, ct$CI_high), as.numeric(ref$conf.int))
  expect_identical(ct$n_pairs, 8L)
  # the naive comparison as independent groups is far wider
  expect_gt(ct$Naive_high - ct$Naive_low, 3 * (ct$CI_high - ct$CI_low))
  expect_gt(ct$R, 0.9)
})

test_that("the rank estimand gives the exact signed-rank test and its shift", {
  d <- paired_csv()
  px <- paired_analysis(d, "od", "fase", "matraz", estimand = "rank")
  ct <- px$contrasts
  w <- paired_wide(d, "od", "fase", "matraz", c("antes", "después"))
  ref <- stats::wilcox.test(w[, "después"] - w[, "antes"], exact = TRUE,
                            conf.int = TRUE)
  expect_identical(ct$Method, "wilcoxon")
  expect_equal(ct$P_value, ref$p.value)
  expect_equal(ct$Estimate, unname(ref$estimate), tolerance = 1e-6)
  expect_identical(ct$Alt_method, "t")
  # below six pairs the exact test cannot reach 5 %: it is said
  px5 <- paired_analysis(paired_csv(n = 5), "od", "fase", "matraz", estimand = "rank")
  expect_true("val_paired_rank_small" %in% keys_in(paired_issues(px5)))
})

## RF-11: differences equal on paper are ties, whatever their binary noise.
test_that("differences equal on paper are ties in the signed-rank test", {
  d1 <- c(1.2, 0.5, 4.8, 3.8, 2.6, 4.2, 7.0, 2.3) - c(0.9, 0.2, 5.1, 3.3, 2.0, 4.4, 6.1, 1.5)
  expect_false(d1[1] == d1[2])                         # 0.3 and 0.3, in binary
  expect_equal(paired_inference(d1, "rank")$p, 0.0625)
  expect_equal(paired_inference(10 * d1, "rank")$p, 0.0625)
  expect_equal(signrank_cond_test(d1, 0)$p, 0.0625)
  # the worst of 2000 sets without effect: 0.6875 with the noise
  d2 <- c(-3, 3, 0, 4, -3, -3, 3, -2) / 10
  expect_equal(paired_inference(d2, "rank")$p, 1)
  # one difference less than 1e-10 of the others is still a difference
  expect_equal(snap_diffs(c(0.1 + 0.2, 0.3, 1e-6)), c(0.3, 0.3, 1e-6))
  expect_identical(snap_diffs(c(0, 0)), c(0, 0))
  # the interval and its level do not move when the data are multiplied by 10
  a <- paired_inference(d1, "rank"); b <- paired_inference(round(10 * d1), "rank")
  expect_equal(10 * a$ci, b$ci)
  expect_equal(a$conf, b$conf, tolerance = 1e-6)
  expect_equal(10 * a$estimate, b$estimate)
})

## RF-12: with every difference the same there is no variation, and it is said.
test_that("every difference the same: no p, and the reason is not «too few units»", {
  base <- c(3.1, 4.7, 5.2, 6.9, 2.4, 8.3)
  d <- data.frame(matraz = rep(paste0("M", 1:6), 2), fase = rep(c("antes", "después"), each = 6),
                  od = c(base, base + 0.3))
  expect_false(length(unique(d$od[7:12] - d$od[1:6])) == 1)   # the binary noise
  s <- run_analysis(d, paired_vars(), analysis_options(estimand = "mean"))
  expect_identical(s$paired$contrasts$n_pairs, 6L)
  expect_true(is.na(s$paired$contrasts$P_value))
  expect_equal(s$paired$contrasts$Estimate, 0.3)
  shiny::testServer(mod_results_server, args = list(rv = shiny::reactiveValues(results = s, lang = "es")), {
    session$flushReact()
    html <- as.character(output$body$html)
    expect_match(html, tr("pa_reason_const", "es", n = 6), fixed = TRUE)
    expect_no_match(html, tr("pa_reason_few", "es", n = PAIRED_MIN_N), fixed = TRUE)
  })
})

test_that("the trimmed mean needs six pairs; below, the t", {
  px <- paired_analysis(paired_csv(n = 8), "od", "fase", "matraz", estimand = "trimmed")
  expect_identical(px$contrasts$Method, "trimmed")
  px4 <- paired_analysis(paired_csv(n = 4), "od", "fase", "matraz", estimand = "trimmed")
  expect_identical(px4$contrasts$Method, "t")
})

test_that("three conditions: every pair, Holm within the family, Bonferroni intervals", {
  d <- paired_csv(conds = c("pre", "dia 1", "dia 2"))
  px <- paired_analysis(d, "od", "fase", "matraz")
  expect_identical(px$reference, "pre")
  ct <- px$contrasts
  expect_identical(nrow(ct), 3L)
  expect_true(all(ct$m == 3))
  expect_equal(ct$P_adj, stats::p.adjust(ct$P_value, "holm"))
  expect_equal(unique(ct$Conf_level), 1 - 0.05 / 3)
  pc <- paired_analysis(d, "od", "fase", "matraz", comparisons = "control")
  expect_identical(nrow(pc$contrasts), 2L)
  expect_true(all(pc$contrasts$Group_a == "pre"))
})

test_that("a unit without one condition leaves only that contrast, and it is said", {
  d <- paired_csv(n = 9)
  d <- d[!(d$matraz == "M9" & d$fase == "después"), ]
  px <- paired_analysis(d, "od", "fase", "matraz")
  expect_identical(px$contrasts$n_pairs, 8L)
  expect_identical(px$contrasts$n_incomplete, 1L)
  expect_true("val_paired_incomplete" %in% keys_in(paired_issues(px)))
})

test_that("with fewer than three pairs there is no p, and the reason is given", {
  px <- paired_analysis(paired_csv(n = 2), "od", "fase", "matraz")
  expect_true(is.na(px$contrasts$P_value))
  expect_true("val_paired_too_few" %in% keys_in(paired_issues(px)))
})

test_that("an answer that hangs on one unit is said", {
  d <- paired_csv(n = 6, shift = 0, seed = 11)
  d$od[d$matraz == "M1" & d$fase == "después"] <-
    d$od[d$matraz == "M1" & d$fase == "después"] + 40
  d$od[d$fase == "después"] <- d$od[d$fase == "después"] + 0.6
  px <- paired_analysis(d, "od", "fase", "matraz", estimand = "mean")
  iss <- keys_in(paired_issues(px))
  if (px$contrasts$P_adj < 0.05) expect_true("val_paired_one_unit" %in% iss)
  expect_true(is.finite(px$contrasts$Loo_p_max))
})

test_that("the design is checked: no second factor, no block, no censored ranks", {
  d <- paired_csv()
  d$medio <- "A"
  expect_true("val_paired_factor2" %in% keys_in(validate_paired(d, "fase", factor2 = "medio")))
  expect_true("val_paired_block" %in% keys_in(validate_paired(d, "fase", block = "medio")))
  expect_true("val_paired_one_condition" %in%
                keys_in(validate_paired(d[d$fase == "antes", ], "fase")))
  d$od <- as.character(round(d$od, 1)); d$od[1] <- "<30"
  expect_true("val_censored_rank_paired" %in%
                keys_in(censored_rank_context_issues(d, "od", "rank", action = "paired")))
  v <- paired_vars(); v$factor2 <- "medio"
  expect_error(run_analysis(paired_csv(), v, analysis_options()))
})

test_that("run_analysis gives the paired results, and nothing of independent groups", {
  d <- paired_csv()
  s <- run_analysis(d, paired_vars(), analysis_options())
  expect_false(is.null(s$paired))
  expect_null(s$oneway); expect_null(s$sensitivity); expect_null(s$twoway)
  tabs <- all_tables(s, "es")
  expect_true(all(c(tr("pa_tab_contrasts", "es"), tr("pa_tab_desc", "es"),
                    tr("pa_tab_diffs", "es")) %in% names(tabs)))
  expect_identical(nrow(tabs[[tr("pa_tab_diffs", "es")]]), 8L)
  m <- methods_paragraph(s, "en")
  expect_match(m, "paired", fixed = TRUE)
  html <- paired_cards_html(s$paired, "es", source = s)
  expect_match(html, "después − antes", fixed = TRUE)
  expect_match(html, "8 (2 condiciones; 8 con todas)", fixed = TRUE)
  expect_s3_class(plot_paired(s$data, s$paired, "od"), "ggplot")
  expect_true(all(c("student1908", "hurlbert1984", "welch1938") %in% report_refs_used(s)))
  f <- tempfile(fileext = ".html")
  render_report_html(s, f, "es", meta = list(methods = m))
  rep <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "")
  expect_match(rep, tr("pa_rep_title", "es"), fixed = TRUE)
  expect_match(rep, "Student", fixed = TRUE)
  s2 <- run_analysis(d, paired_vars(), analysis_options(estimand = "rank"))
  expect_true("wilcoxon1945" %in% report_refs_used(s2))
})

test_that("steps 4 and 5 show the paired design", {
  d <- paired_csv()
  rv <- shiny::reactiveValues(data = d, raw = d, vars = paired_vars(), lang = "es",
                              manifest = NULL, filter = NULL)
  shiny::testServer(mod_analysis_server, args = list(rv = rv), {
    session$flushReact()
    expect_true(is_paired())
    expect_false(has_errors(issues()))
    expect_identical(reference_default()$level, "antes")
    expect_match(as.character(output$shape$html), tr("pa_tile_complete", "es"), fixed = TRUE)
    session$setInputs(modules = "oneway", estimand = "mean", comparisons = "all")
    session$setInputs(run = 1)
    expect_false(is.null(rv$results$paired))
  })
  s <- run_analysis(d, paired_vars(), analysis_options())
  rv2 <- shiny::reactiveValues(results = s, lang = "es")
  shiny::testServer(mod_results_server, args = list(rv = rv2), {
    session$flushReact()
    html <- as.character(output$body$html)
    expect_match(html, tr("pa_tab_contrasts", "es"), fixed = TRUE)
    expect_match(html, "después − antes", fixed = TRUE)
  })
})

## 3.1.0: the change as a ratio. Units of very different sizes that all grow
## by the same proportion.
log_csv <- function(n = 8, ratio = 1.2, seed = 5) {
  set.seed(seed)
  size <- stats::rlnorm(n, 3, 1)
  rbind(data.frame(matraz = paste0("M", seq_len(n)), fase = "antes",
                   od = size * exp(stats::rnorm(n, 0, 0.05))),
        data.frame(matraz = paste0("M", seq_len(n)), fase = "después",
                   od = size * ratio * exp(stats::rnorm(n, 0, 0.1))))
}

test_that("the log scale gives the ratio of geometric means and its t interval", {
  d <- log_csv()
  px <- paired_analysis(d, "od", "fase", "matraz", scale = "log")
  expect_identical(px$scale, "log")
  ct <- px$contrasts
  w <- paired_wide(d, "od", "fase", "matraz", c("antes", "después"))
  lr <- log(w[, "después"] / w[, "antes"])
  ref <- stats::t.test(lr)
  expect_equal(ct$Estimate, exp(mean(lr)))
  expect_equal(c(ct$CI_low, ct$CI_high), exp(as.numeric(ref$conf.int)))
  expect_equal(ct$P_value, ref$p.value)
  expect_equal(ct$Pct, 100 * (exp(mean(lr)) - 1))
  # the table of each unit gives its own ratio
  expect_equal(sort(px$differences$Difference), sort(unname(exp(lr))), tolerance = 1e-8)
  # on the raw scale the same data are far less clear, and a hint points to the log
  pd <- paired_analysis(d, "od", "fase", "matraz")
  expect_identical(pd$scale, "diff")
  expect_gt(pd$contrasts$P_value, ct$P_value)
  expect_true("val_paired_log_hint" %in% keys_in(paired_issues(pd)))
  expect_false("val_paired_log_hint" %in% keys_in(paired_issues(px)))
  # ranks on the log scale: the shift of the log ratios, back-transformed
  pr <- paired_analysis(d, "od", "fase", "matraz", estimand = "rank", scale = "log")
  wr <- stats::wilcox.test(lr, exact = TRUE, conf.int = TRUE)
  expect_equal(pr$contrasts$Estimate, exp(unname(wr$estimate)), tolerance = 1e-6)
})

test_that("the log scale needs positive values, and is reported and cited", {
  d <- log_csv()
  d2 <- d; d2$od[1] <- 0
  iss <- validate_paired(d2, "fase", responses = "od", scale = "log")
  expect_true("val_paired_log_nonpositive" %in% keys_in(iss))
  expect_true(has_errors(iss))
  expect_false(has_errors(validate_paired(d2, "fase", responses = "od")))
  o <- analysis_options(paired_scale = "log")
  expect_error(run_analysis(d2, paired_vars(), o))
  s <- run_analysis(d, paired_vars(), o)
  expect_identical(s$paired$scale, "log")
  expect_true("keene1995" %in% report_refs_used(s))
  expect_match(methods_paragraph(s, "es"), "Keene, 1995", fixed = TRUE)
  html <- paired_cards_html(s$paired, "es", source = s)
  expect_match(html, tr("pa_est_log_t", "es"), fixed = TRUE)
  expect_match(html, tr("pa_scale_log", "es"), fixed = TRUE)
  tabs <- all_tables(s, "es")
  expect_true(tr("pa_tbl_ratio", "es") %in% names(tabs[[tr("pa_tab_contrasts", "es")]]))
  expect_s3_class(plot_paired(s$data, s$paired, "od"), "ggplot")
  # step 4: the option shows only for the paired design and reaches the engine
  rv <- shiny::reactiveValues(data = d, raw = d, vars = paired_vars(), lang = "es",
                              manifest = NULL, filter = NULL)
  shiny::testServer(mod_analysis_server, args = list(rv = rv), {
    session$flushReact()
    expect_match(as.character(output$paired_log_ui$html), "paired_log", fixed = TRUE)
    session$setInputs(modules = "oneway", estimand = "mean", comparisons = "all",
                      paired_log = TRUE)
    session$setInputs(run = 1)
    expect_identical(rv$results$paired$scale, "log")
  })
})

test_that("every text of the paired design exists in both languages", {
  keys <- grep("^(pa_|val_paired_|unit_class_paired|val_unit_paired|rat_unit_paired|an_paired|src_paired|an_reference_baseline|val_censored_rank_paired)",
               names(I18N), value = TRUE)
  expect_gt(length(keys), 60)
  expect_bilingual(keys)
})

test_that("no placeholder can be taken for an argument of tr()", {
  # tr(key, lang, ...): a placeholder named {k} or {la} would be matched
  # partially to `key` or `lang` and translate another text.
  ph <- unique(unlist(regmatches(unlist(I18N), gregexpr("[{][a-z_0-9]+[}]", unlist(I18N)))))
  ph <- gsub("[{}]", "", ph)
  clash <- ph[startsWith("key", ph) | startsWith("lang", ph)]
  expect_identical(clash, character(0))
})

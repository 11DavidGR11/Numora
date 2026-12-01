## ---------------------------------------------------------------------------
## test-un-reactor.R -- Numora 2.7.0, phase A of PLAN_AMPLIACION.md: the
## stages of one reactor (stats_reactor.R, ui_reactor.R and their place in
## the steps 2 to 6).
## ---------------------------------------------------------------------------

reactor_csv <- function() {
  utils::read.csv(file.path(examples_dir(numora_root()), "continuous_reactor.csv"),
                  check.names = FALSE, stringsAsFactors = FALSE)
}

reactor_vars <- function(responses = c("CH4 (%)", "pH"), id = NULL) {
  list(responses = responses, group = "etapa", id_col = id,
       unit_class = "single_unit", order_col = NULL)
}

# One reactor, three stages of n samplings every 2-4 days, AR(1) noise with
# correlation rho between consecutive samplings, stage means `mu`.
ar_reactor <- function(n = c(8, 8, 8), mu = c(0, 0, 0), rho = 0.5, seed = 1) {
  set.seed(seed)
  t <- numeric(0); g <- character(0); t0 <- 0
  for (j in seq_along(n)) {
    tt <- t0 + c(0, cumsum(stats::runif(n[j] - 1, 2, 4)))
    t <- c(t, tt); g <- c(g, rep(paste("Etapa", j), n[j])); t0 <- max(tt) + 10
  }
  e <- numeric(length(t)); e[1] <- stats::rnorm(1)
  for (i in seq_along(t)[-1]) {
    a <- rho^((t[i] - t[i - 1]) / 3)
    e[i] <- a * e[i - 1] + sqrt(1 - a^2) * stats::rnorm(1)
  }
  data.frame(dia = round(t, 2), etapa = g,
             y = 50 + mu[match(g, paste("Etapa", seq_along(n)))] + e,
             stringsAsFactors = FALSE)
}

## --- step 2: offered and decided -----------------------------------------------

test_that("one reactor is offered as such, and only when there is one unit", {
  d <- reactor_csv()
  st0 <- detect_unit_structure(d, NULL, "etapa")
  expect_identical(st0$status, "no_id_time")
  expect_true("single_unit" %in% unit_classes_for(st0$status, st0))
  st1 <- detect_unit_structure(d, "experimento", "etapa")
  expect_identical(st1$status, "crossed")
  expect_identical(unit_classes_for(st1$status, st1)[1], "single_unit")
  # Two reactors through the same stages: not one reactor.
  d2 <- rbind(d, transform(d, experimento = "R2"))
  st2 <- detect_unit_structure(d2, "experimento", "etapa")
  expect_false("single_unit" %in% unit_classes_for(st2$status, st2))
  # Bottles that are units: nothing about reactors.
  st3 <- detect_unit_structure(data.frame(b = 1:6, g = rep(c("a", "b"), 3)), NULL, "g")
  expect_false("single_unit" %in% unit_classes_for(st3$status, st3))

  dec <- unit_decision(st1, "single_unit")
  expect_identical(dec$action, "single_unit")
  expect_identical(keys_in(dec$issues), "val_unit_single")
  # Without the classification it stays blocked, as before.
  expect_identical(unit_decision(st1, NULL)$action, "block")
})

## --- the time axis -----------------------------------------------------------------

test_that("the time is a global clock, a date with its hour, or an order", {
  d <- reactor_csv()
  st <- detect_unit_structure(d, NULL, "etapa")
  tm <- reactor_time(d, "etapa", st$time_cols)
  expect_identical(tm$col, "tiempo_d")
  expect_equal(tm$t, d$tiempo_d - min(d$tiempo_d))
  # A clock that restarts in every stage cannot place the stages.
  expect_null(reactor_time(d, "etapa", "tiempo_etapa_h"))
  # Without a day column: the date with its clock time.
  tm2 <- reactor_time(d, "etapa", c("fecha", "hora"))
  expect_identical(tm2$col, "fecha + hora")
  expect_equal(tm2$t, tm$t, tolerance = 0.01)
  # Hours are turned into days.
  d$t_h <- d$tiempo_d * 24
  expect_equal(reactor_time(d, "etapa", "t_h")$t, tm$t)
  # A sampling order is used as it is, and said.
  d$orden <- seq_len(nrow(d))
  expect_identical(reactor_time(d, "etapa", character(0), "orden")$kind, "order")
  expect_identical(parse_date_text(c("2026-03-02", "02/03/2026", "x")),
                   as.Date(c("2026-03-02", "2026-03-02", NA)))
})

test_that("the stages follow the time, not the alphabet", {
  expect_identical(reactor_stage_order(c("b", "b", "a", "a"), c(1, 2, 10, 11)),
                   c("b", "a"))
})

## --- the model -------------------------------------------------------------------

test_that("every pair of stages, with intervals that contain their estimate", {
  d <- reactor_csv()
  st <- detect_unit_structure(d, NULL, "etapa")
  rx <- reactor_analysis(d, c("CH4 (%)", "pH"), "etapa",
                         reactor_time(d, "etapa", st$time_cols))
  expect_identical(rx$levels, c("Etapa 1", "Etapa 2", "Etapa 3"))
  ct <- rx$contrasts
  expect_identical(nrow(ct), 6L)
  expect_identical(ct$Contrast[1], "Etapa 2 − Etapa 1")
  expect_true(all(ct$CI_low < ct$Estimate & ct$Estimate < ct$CI_high))
  # One family of six contrasts, Holm, Bonferroni intervals.
  expect_identical(unique(ct$m), 6L)
  expect_identical(unique(ct$P_adjust_method), "holm")
  expect_equal(unique(ct$Conf_level), 1 - 0.05 / 6)
  expect_true(all(ct$P_adj >= ct$P_value))
  # The stage means are the sample means.
  s1 <- rx$stages[rx$stages$Parameter == "pH" & rx$stages$Stage == "Etapa 1", ]
  expect_equal(s1$Mean, mean(d$pH[d$etapa == "Etapa 1"]))
  expect_true(all(rx$model$Status == "ok"))
})

test_that("against a reference stage, k - 1 contrasts", {
  d <- reactor_csv()
  st <- detect_unit_structure(d, NULL, "etapa")
  rx <- reactor_analysis(d, "pH", "etapa", reactor_time(d, "etapa", st$time_cols),
                         comparisons = "control", reference = "Etapa 2")
  expect_identical(rx$contrasts$Stage_a, c("Etapa 2", "Etapa 2"))
  expect_identical(rx$contrasts$Stage_b, c("Etapa 1", "Etapa 3"))
})

test_that("a stage with too few samplings is described but gets no p-value", {
  d <- ar_reactor(n = c(8, 2, 8))
  tm <- reactor_time(d, "etapa", "dia")
  rx <- reactor_analysis(d, "y", "etapa", tm)
  ct <- rx$contrasts
  short <- ct$Stage_a == "Etapa 2" | ct$Stage_b == "Etapa 2"
  expect_true(all(is.na(ct$P_value[short])))
  expect_true(all(ct$Reason[short] == "too_few"))
  expect_false(any(is.na(ct$P_value[!short])))
  expect_true("val_reactor_few" %in% keys_in(reactor_issues(rx)))
  # Only one stage left with enough samplings: no p-value at all.
  rx1 <- reactor_analysis(ar_reactor(n = c(8, 2)), "y", "etapa",
                          reactor_time(ar_reactor(n = c(8, 2)), "etapa", "dia"))
  expect_identical(rx1$model$Status, "too_few")
  expect_true(all(is.na(rx1$contrasts$P_value)))
})

test_that("short steady states: stages of 3 samplings enter (04-11-2026, boceto 1b)", {
  expect_identical(REACTOR_MIN_N, 3L)
  d <- ar_reactor(n = c(5, 3, 7), seed = 3)
  rx <- reactor_analysis(d, "y", "etapa", reactor_time(d, "etapa", "dia"))
  expect_false(any(rx$contrasts$Reason %in% "too_few"))
  expect_false("val_reactor_few" %in% keys_in(reactor_issues(rx)))
  expect_true(all(is.na(rx$contrasts$Rho_limit_state[!is.na(rx$contrasts$P_value)])))
})

test_that("a contrast without p says up to which correlation it would be significant (3b)", {
  # a clear difference with a stage of 2 samplings
  d <- ar_reactor(n = c(8, 2, 8), mu = c(0, 6, 0), rho = 0.3, seed = 2)
  rx <- reactor_analysis(d, "y", "etapa", reactor_time(d, "etapa", "dia"))
  ct <- rx$contrasts
  j <- which(ct$Stage_a == "Etapa 1" & ct$Stage_b == "Etapa 2")
  expect_true(is.na(ct$P_value[j]))
  expect_true(ct$Rho_limit_state[j] %in% c("value", "all"))
  expect_true(ct$Rho_limit[j] %in% c(0, REACTOR_RHO_GRID))
  # at that correlation it is significant; at the next one of the grid, not (unless at the top)
  lim <- reactor_rho_limit(d$y, d$etapa, d$dia, "Etapa 1", "Etapa 2", 0.05)
  expect_identical(lim$rho, ct$Rho_limit[j])
  # no difference at all: not even with independent samplings
  flat <- data.frame(y = c(1, 2, 3, 4, 2.5, 2.5), etapa = rep(c("A", "B"), c(4, 2)),
                     dia = c(0, 1, 2, 3, 10, 11), stringsAsFactors = FALSE)
  expect_identical(reactor_rho_limit(flat$y, flat$etapa, flat$dia, "A", "B")$state, "none")
  # one sampling in a stage: nothing can be said
  one <- flat[-6, ]
  expect_identical(reactor_rho_limit(one$y, one$etapa, one$dia, "A", "B")$state, "na")
  # in words: the card, the table and the methods paragraph
  txt <- reactor_limit_text(ct[j, ], 0.05, "es")
  expect_match(txt, "Sería significativa (p < 0,05, sin corregir)", fixed = TRUE)
  expect_match(reactor_limit_text(ct[j, ], 0.05, "en"), "It would be significant (p < 0.05, uncorrected)", fixed = TRUE)
  expect_identical(reactor_limit_cell(c("none", NA, "all"), c(NA, NA, 0.99), "es"), c("ninguna", "-", "≥ 0,99"))
  expect_match(reactor_cards_html(rx, "es"), "Sería significativa", fixed = TRUE)
  tb <- table_reactor_contrasts(rx, "es")
  expect_true("Correlación límite" %in% names(tb))
  par <- reactor_methods_paragraph(list(reactor = rx, options = list(alpha = 0.05)), "es")
  expect_match(par, "la correlación más alta entre muestreos seguidos con la que la diferencia seguiría siendo significativa", fixed = TRUE)
  expect_match(par, "las etapas con 3 muestreos o más", fixed = TRUE)
  expect_bilingual(c("rx_limit_value", "rx_limit_none", "rx_limit_all", "rx_tbl_limit",
                     "rx_limit_short_none", "rx_meth_limit"))
})

test_that("a p that would print as alpha keeps its decimals in the card and the table (NA-13)", {
  # 30-11-2026: the S3 of an airlift said «0,050» beside «Diferencia
  # significativa»; the p adjusted by Holm was between 0.0495 and 0.0500.
  d <- ar_reactor(n = c(6, 6), mu = c(0, 3), rho = 0.3, seed = 3)
  rx <- reactor_analysis(d, "y", "etapa", reactor_time(d, "etapa", "dia"))
  rx$contrasts$P_value <- 0.0124; rx$contrasts$P_adj <- 0.0496; rx$contrasts$Naive_p <- 0.0498
  tb <- table_reactor_contrasts(rx, "es")
  expect_identical(tb[[tr("tbl_padj", "es")]], "0,0496")
  expect_identical(tb[[tr("tbl_p", "es")]], "0,012")
  expect_match(tb[[tr("rx_naive_title", "es")]], "p = 0,0498", fixed = TRUE)
  html <- reactor_cards_html(rx, "es")
  expect_match(html, "<td>0,0496</td>", fixed = TRUE)
  expect_false(grepl("<td>0,050</td>", html, fixed = TRUE))
  expect_match(html, "p = 0,0498", fixed = TRUE)
  # with another alpha, the decimals that tell it apart from that one
  rx$alpha <- 0.01; rx$contrasts$P_adj <- 0.0096
  expect_identical(table_reactor_contrasts(rx, "es")[[tr("tbl_padj", "es")]], "0,0096")
  expect_identical(table_reactor_contrasts(rx, "en")[[tr("tbl_padj", "en")]], "0.0096")
})

test_that("a stage whose samplings are all equal loses only its own variance", {
  # SC-569: one stage with SD 0 dropped the variance per stage for
  # every stage: a common variance with the zero residuals of that stage
  # inside and its rows in the degrees of freedom (8.2 % of rejections at a
  # nominal 5 %, Welch 4.5 %). Now that stage leaves the fit and its mean
  # counts as exact in its contrasts, the limit of Welch's t.
  d <- ar_reactor(n = c(6, 6, 6), rho = 0.3, seed = 5)
  d$y[d$etapa == "Etapa 3"] <- 50.5
  tm <- reactor_time(d, "etapa", "dia")
  rx <- reactor_analysis(d, "y", "etapa", tm)
  ct <- rx$contrasts
  pick <- function(a, b) which(ct$Stage_a == a & ct$Stage_b == b)
  j12 <- pick("Etapa 1", "Etapa 2"); j13 <- pick("Etapa 1", "Etapa 3"); j23 <- pick("Etapa 2", "Etapa 3")
  ## 2 - 1: the model of those two stages alone, each with its own variance
  d12 <- d[d$etapa != "Etapa 3", ]
  rx12 <- reactor_analysis(d12, "y", "etapa", reactor_time(d12, "etapa", "dia"))
  expect_identical(rx$model$Status, "ok")
  expect_equal(ct$Estimate[j12], rx12$contrasts$Estimate[1])
  expect_equal(ct$SE[j12], rx12$contrasts$SE[1])
  expect_equal(ct$df[j12], 12 - 2)
  expect_equal(ct$P_value[j12], rx12$contrasts$P_value[1])
  expect_equal(rx$model$Rho_used, rx12$model$Rho_used)
  ## against stage 3: its mean (50.5) as an exact value, the uncertainty of
  ## the other stage alone and its n - 1 degrees of freedom
  expect_false(any(is.na(ct$P_value)))
  expect_equal(ct$Estimate[j13] - ct$Estimate[j23], ct$Estimate[j12])
  expect_equal(ct$df[c(j13, j23)], c(5, 5))
  expect_true(all(ct$SE[c(j13, j23)] > 0))
  expect_true(all(is.na(ct$Reason)))
  ## it is said (the sentence of the methods paragraph, rx_meth_constant,
  ## waits for ui_reactor.R)
  iss <- reactor_issues(rx)
  expect_true("val_reactor_constant" %in% keys_in(iss))
  expect_match(issue_text(iss[[which(keys_in(iss) == "val_reactor_constant")]], "es"),
               "y: en Etapa 3 todos los muestreos valen lo mismo", fixed = TRUE)
  expect_identical(table_reactor_model(rx3 <- reactor_analysis(transform(d, y = 7), "y", "etapa", tm), "es")[[tr("rx_tbl_status", "es")]],
                   tr("rx_status_constant", "es"))
  ## two constant stages: their difference gets no p-value, and says why
  d2 <- d; d2$y[d2$etapa == "Etapa 2"] <- 51
  ct2 <- reactor_analysis(d2, "y", "etapa", tm)$contrasts
  k <- ct2$Stage_a == "Etapa 2" & ct2$Stage_b == "Etapa 3"
  expect_true(is.na(ct2$P_value[k]) && ct2$Reason[k] == "constant")
  expect_identical(ct2$Rho_limit_state[k], "na")
  expect_false(any(is.na(ct2$P_value[!k])))
  expect_equal(ct2$df[!k], c(5, 5))
  expect_match(table_reactor_contrasts(list(contrasts = ct2), "es")[k, tr("rx_tbl_reason", "es")],
               "valen lo mismo", fixed = TRUE)
  ## every stage constant: nothing to fit, and no p-value
  d3 <- d2; d3$y[d3$etapa == "Etapa 1"] <- 49
  rx3 <- reactor_analysis(d3, "y", "etapa", tm)
  expect_identical(rx3$model$Status, "constant")
  expect_true(all(is.na(rx3$contrasts$P_value)) && all(rx3$contrasts$Reason == "constant"))
  ## a stage without a p-value against a constant one: its correlation limit
  ## comes from the other stage alone (no pooled variance with the zeros)
  lim <- reactor_rho_limit(d$y, d$etapa, d$dia, "Etapa 1", "Etapa 3", 0.05)
  expect_true(lim$state %in% c("value", "none", "all"))
  expect_identical(reactor_rho_limit(d2$y, d2$etapa, d2$dia, "Etapa 2", "Etapa 3")$state, "na")
  expect_bilingual(c("val_reactor_constant", "rx_reason_constant", "rx_status_constant", "rx_meth_constant"))
})

test_that("with a constant stage the rejections do not pass the nominal 5 % and A against B is as without it", {
  # SC-569: the scenario of the review of 07-11-2026: two stages
  # of 3 independent samplings with the same mean and a third one constant.
  # A short run with a seed; the long one (1000 replicates, 8.0 % -> 2.7 % with 6
  # samplings and an AR(1)) is in SCIENTIFIC_CHANGES.md, SC-569.
  # In the first 25, A against B must give the same p as A and B alone (the
  # constant stage used to change it).
  set.seed(831)
  B <- 150
  rej <- vapply(seq_len(B), function(b) {
    d <- data.frame(dia = c(0, 2, 4, 14, 16, 18, 28, 30, 32),
                    etapa = rep(c("A", "B", "C"), each = 3),
                    y = c(stats::rnorm(6), rep(0, 3)), stringsAsFactors = FALSE)
    ct <- reactor_analysis(d, "y", "etapa", reactor_time(d, "etapa", "dia"))$contrasts
    p_ab <- ct$P_value[ct$Stage_a == "A" & ct$Stage_b == "B"]
    same <- if (b <= 25) {
      d2 <- d[d$etapa != "C", ]
      identical(p_ab, reactor_analysis(d2, "y", "etapa", reactor_time(d2, "etapa", "dia"))$contrasts$P_value)
    } else TRUE
    c(ab = isTRUE(p_ab < 0.05),
      ac = isTRUE(ct$P_value[ct$Stage_a == "A" & ct$Stage_b == "C"] < 0.05), same = same)
  }, logical(3))
  expect_true(all(rej["same", ]))
  expect_lte(mean(rej["ab", ]), 0.07)
  expect_lte(mean(rej["ac", ]), 0.07)
})

test_that("the serial correlation widens the interval the naive test reports", {
  d <- ar_reactor(n = c(12, 12, 12), rho = 0.7, seed = 4)
  rx <- reactor_analysis(d, "y", "etapa", reactor_time(d, "etapa", "dia"))
  expect_gt(rx$model$Rho, 0.2)
  ct <- rx$contrasts
  ok <- !is.na(ct$CI_low)
  # At the same 95 % level, the model interval is wider than the naive one.
  q <- stats::qt(0.975, ct$df[ok])
  expect_true(all(2 * q * ct$SE[ok] > (ct$Naive_high - ct$Naive_low)[ok]))
  # Equivalent independent samplings below the samplings.
  expect_true(all(rx$stages$n_eff < rx$stages$n))
})

test_that("a drifting stage and the confounding with time are said", {
  d <- ar_reactor(n = c(8, 8), rho = 0.1)
  d$y[d$etapa == "Etapa 2"] <- d$y[d$etapa == "Etapa 2"] +
    0.05 * 50 * (d$dia[d$etapa == "Etapa 2"] - min(d$dia[d$etapa == "Etapa 2"]))
  rx <- reactor_analysis(d, "y", "etapa", reactor_time(d, "etapa", "dia"))
  k <- keys_in(reactor_issues(rx))
  expect_true("val_reactor_confounded" %in% k)
  expect_true("val_reactor_drift" %in% k)
})

## --- the whole pipeline and the outputs ----------------------------------------------

test_that("run_analysis describes the reactor, and nothing of independent groups", {
  d <- reactor_csv()
  s <- run_analysis(d, reactor_vars(), analysis_options())
  expect_false(is.null(s$reactor))
  expect_null(s$oneway); expect_null(s$sensitivity); expect_null(s$twoway)
  expect_true("val_reactor_confounded" %in% keys_in(s$issues))
  tabs <- all_tables(s, "es")
  expect_true(all(c("Etapas", "Contrastes", "Modelo") %in% names(tabs)))
  m <- methods_paragraph(s, "en")
  expect_match(m, "CAR1", fixed = TRUE)
  expect_match(m, "replicated reactors", fixed = TRUE)
  html <- reactor_cards_html(s$reactor, "es", source = s)
  expect_match(html, tr("rx_badge", "es"), fixed = TRUE)
  expect_match(html, "Etapa 3 − Etapa 1", fixed = TRUE)
  expect_s3_class(plot_reactor(s$data, s$reactor, "pH", s$reactor$t), "ggplot")
  expect_true(all(c("pinheiro2000", "zuur2009", "hurlbert1984") %in% report_refs_used(s)))
  f <- tempfile(fileext = ".html")
  render_report_html(s, f, "es", meta = list(methods = m))
  rep <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "")
  expect_match(rep, tr("rx_rep_title", "es"), fixed = TRUE)
  expect_match(rep, "Pinheiro", fixed = TRUE)
  # what the caller adds (BioTracker's sensitivity, 30-11-2026): as it comes,
  # after the results and before the warnings; nothing without it
  expect_false(grepl("rx-extra-test", rep, fixed = TRUE))
  render_report_html(s, f, "es", meta = list(methods = m, extra_html = "<h2 class='rx-extra-test'>Extra</h2>"))
  rep <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "")
  at <- function(x) regexpr(x, rep, fixed = TRUE)[1]
  expect_true(at("rx-extra-test") > at(tr("rx_rep_title", "es")))
  expect_true(at("rx-extra-test") < at(paste0("<h2>", tr("res_notes", "es"), "</h2>")))
})

test_that("the same reactor named by its column gives the same result", {
  d <- reactor_csv()
  a <- run_analysis(d, reactor_vars("pH"), analysis_options())
  b <- run_analysis(d, reactor_vars("pH", id = "experimento"), analysis_options())
  expect_equal(a$reactor$contrasts$P_adj, b$reactor$contrasts$P_adj)
})

test_that("steps 4 and 5 show the reactor", {
  d <- reactor_csv()
  rv <- shiny::reactiveValues(data = d, raw = d, vars = reactor_vars(), lang = "es",
                              manifest = NULL, filter = NULL)
  shiny::testServer(mod_analysis_server, args = list(rv = rv), {
    session$flushReact()
    expect_true(is_reactor())
    expect_false(has_errors(issues()))
    expect_match(as.character(output$shape$html), tr("rx_tile_stages", "es"), fixed = TRUE)
    session$setInputs(modules = "oneway", estimand = "mean", comparisons = "all")
    session$setInputs(run = 1)
    expect_false(is.null(rv$results$reactor))
  })
  s <- run_analysis(d, reactor_vars(), analysis_options())
  rv2 <- shiny::reactiveValues(results = s, lang = "es")
  shiny::testServer(mod_results_server, args = list(rv = rv2), {
    session$flushReact()
    html <- as.character(output$body$html)
    expect_match(html, tr("rx_tab_contrasts", "es"), fixed = TRUE)
    expect_match(html, tr("rx_badge", "es"), fixed = TRUE)
  })
})

test_that("every text of the reactor exists in both languages", {
  keys <- grep("^(rx_|val_reactor_|unit_class_single|val_unit_single|an_reactor|src_reactor)",
               names(I18N), value = TRUE)
  expect_gt(length(keys), 40)
  expect_bilingual(keys)
})

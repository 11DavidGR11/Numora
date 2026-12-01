## ---------------------------------------------------------------------------
## test-censura-supervivencia.R -- tanda 3, N20: censored values with survival
## methods (stats_censored_surv.R): Kaplan-Meier on the flipped scale for one
## detection limit, Turnbull for several, Peto-Peto between groups; their
## place in the pipeline, the texts, the report and the record. The numbers
## are checked against NADA (Helsel's package) when it is installed.
## ---------------------------------------------------------------------------

# three groups with censored values below one or two detection limits
cens_df <- function(seed = 1, lds = 1) {
  set.seed(seed)
  y <- round(stats::rlnorm(30, rep(c(0, 0.5, 1), each = 10), 0.6), 2)
  ld <- rep_len(lds, 30)
  data.frame(g = rep(c("A", "B", "C"), each = 10),
             yc = ifelse(y < ld, paste0("<", ld), format(y, trim = TRUE)),
             z = stats::rnorm(30), stringsAsFactors = FALSE)
}
surv_vars <- function(resp = c("yc", "z"), surv = "yc") {
  v <- one_way_vars(resp)
  v$censored_surv <- surv
  v
}

test_that("a column is read as values and censoring indicators", {
  p <- censored_surv_parse(c("<0,5", "<1", "2", "3", NA))
  expect_true(p$ok)
  expect_equal(p$value[1:4], c(0.5, 1, 2, 3))
  expect_identical(p$cens[1:4], c(TRUE, TRUE, FALSE, FALSE))
  expect_false(p$keep[5])
  expect_equal(p$lds, c(0.5, 1))
  expect_identical(censored_surv_parse(c(">9", "1", "3"))$reason, "above")
  expect_identical(censored_surv_parse(c("<1", "<1"))$reason, "no_detected")
  expect_identical(censored_surv_parse(c("< LD", "<1", "2"))$reason, "mixed")
  nd <- censored_surv_parse(c("n.d.", "1", "3"))
  expect_true(nd$ok && nd$nold)
  expect_equal(nd$value[1], 1)
})

## RF-33: NADA's convention counts the mean of negative values from the
## smallest one; it is kept, and a warning says so.
test_that("negative values with censored ones are warned about", {
  x <- c("<1", "1.5", "2", "4")
  key <- function(x) vapply(censored_surv_issues(data.frame(y = x), "y"), function(i) i$key, "")
  expect_false("val_censored_surv_negative" %in% key(x))
  expect_true("val_censored_surv_negative" %in% key(c("<-4", "-3.5", "-3", "-1")))
  m <- function(s) cens_km_mean(cens_km_fit(c(1, 1.5, 2, 4) - s, c(TRUE, FALSE, FALSE, FALSE)))[["mean"]]
  expect_equal(m(1), m(0) - 1)
  expect_equal(m(5), m(100))      # the mean that does not move with the data
  for (l in c("es", "en")) expect_match(tr("val_censored_surv_negative", l, col = "ORP"), "ORP", fixed = TRUE)
})

test_that("the Kaplan-Meier mean, its SE and the medians are those of NADA", {
  skip_if_not_installed("NADA")
  # cenfit() evaluates its formula with NADA's flip() in sight: attached, and
  # detached at the end of the test
  suppressPackageStartupMessages(library(NADA))
  on.exit(detach("package:NADA"), add = TRUE)
  for (s in 1:40) {
    set.seed(s)
    n <- sample(8:30, 1)
    x <- round(stats::rlnorm(n, 0, 1), 2)
    ld <- if (s %% 2) rep(0.8, n) else sample(c(0.5, 1, 2), n, TRUE)
    cen <- x < ld
    if (all(cen) || sum(!cen) < 2) next
    obs <- ifelse(cen, ld, x)
    cf <- NADA::cenfit(obs, cen)
    m1 <- NADA::mean(cf)
    m2 <- cens_km_mean(cens_km_fit(obs, cen))
    expect_equal(unname(m2[1]), unname(m1[1]), tolerance = 1e-8, info = s)
    expect_equal(unname(m2[2]), unname(m1[2]), tolerance = 1e-8, info = s)
    meth <- if (length(unique(obs[cen])) > 1) "turnbull" else "km"
    d <- cens_distribution(obs, cen, meth)
    q1 <- suppressWarnings(NADA::quantile(cf, 0.5))
    q2 <- cens_quantile(d, 0.5)
    if (!is.na(q1) && !is.na(q2)) expect_equal(unname(q2), unname(q1), info = s)
    # the Turnbull EM of survival agrees with the closed form
    if (meth == "turnbull") expect_true(is.na(d$check) || d$check < 1e-3, info = s)
  }
})

test_that("the Peto-Peto test is NADA's cendiff", {
  skip_if_not_installed("NADA")
  # cenfit() evaluates its formula with NADA's flip() in sight: attached, and
  # detached at the end of the test
  suppressPackageStartupMessages(library(NADA))
  on.exit(detach("package:NADA"), add = TRUE)
  set.seed(9)
  x <- round(stats::rlnorm(40, rep(c(0, 0.6), each = 20)), 2)
  ld <- sample(c(0.5, 1), 40, TRUE)
  cen <- x < ld; obs <- ifelse(cen, ld, x)
  g <- factor(rep(c("a", "b"), each = 20))
  nd <- NADA::cendiff(obs, cen, g)
  expect_equal(unname(cens_peto(obs, cen, g)[1]), unname(nd$chisq), tolerance = 1e-8)
})

test_that("the Peto-Peto test is survdiff with rho = 1 on the flipped scale", {
  set.seed(9)
  x <- round(stats::rlnorm(40, rep(c(0, 0.6), each = 20)), 2)
  cen <- x < 0.7; obs <- ifelse(cen, 0.7, x)
  g <- factor(rep(c("a", "b"), each = 20))
  ff <- max(obs) + 1
  sd <- survival::survdiff(survival::Surv(ff - obs, !cen) ~ g, rho = 1)
  expect_equal(unname(cens_peto(obs, cen, g)[1]), unname(sd$chisq), tolerance = 1e-6)
})

test_that("run_analysis: the censored responses leave the comparison of means", {
  d <- cens_df()
  s <- run_analysis(d, surv_vars(), analysis_options())
  cs <- s$censored_surv
  expect_false(is.null(cs))
  expect_identical(cs$responses, "yc")
  expect_identical(cs$global$Method, "km")
  expect_identical(nrow(cs$pairs), 3L)
  expect_true(all(cs$pairs$P_adj >= cs$pairs$P_value))
  # the other response is analysed exactly as without the censored one
  s0 <- run_analysis(d, one_way_vars("z"), analysis_options())
  expect_identical(s$oneway$global$Parameter, "z")
  expect_equal(s$oneway$global$P_value, s0$oneway$global$P_value)
  expect_equal(s$oneway$desc, s0$oneway$desc)
  expect_true("val_censored_surv_km" %in% keys_in(s$issues))
  # only the censored response: no comparison of means at all
  s1 <- run_analysis(d, surv_vars("yc"), analysis_options())
  expect_null(s1$oneway)
  expect_false(is.null(s1$censored_surv))
  # against the control
  s2 <- run_analysis(d, surv_vars("yc"),
                     analysis_options(comparisons = "control", reference_level = "A"))
  expect_identical(nrow(s2$censored_surv$pairs), 2L)
  expect_true(all(s2$censored_surv$pairs$Group_1 == "A"))
})

test_that("different detection limits go to Turnbull and to the report", {
  d <- cens_df(lds = c(0.8, 1.5))
  s <- run_analysis(d, surv_vars(), analysis_options())
  expect_identical(s$censored_surv$global$Method, "turnbull")
  expect_true("val_censored_surv_turnbull" %in% keys_in(s$issues))
  expect_true(all(c("turnbull1976", "peto1972", "kaplan1958", "helsel2012") %in%
                    report_refs_used(s)))
  for (lang in c("es", "en")) {
    m <- methods_paragraph(s, lang)
    expect_match(m, "Peto", fixed = TRUE)
    expect_match(m, "Turnbull", fixed = TRUE)
    expect_false(grepl("{", m, fixed = TRUE))
    for (iss in s$issues) expect_false(grepl("{", issue_text(iss, lang), fixed = TRUE))
    tabs <- all_tables(s, lang)
    expect_true(all(c(tr("cs_tab_desc", lang), tr("cs_tab_global", lang),
                      tr("cs_tab_pairs", lang)) %in% names(tabs)))
    f <- tempfile(fileext = ".html")
    render_report_html(s, f, lang, meta = list(methods = methods_paragraph(s, lang)))
    rep <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "")
    expect_match(rep, tr("cs_title", lang), fixed = TRUE)
    expect_match(rep, "10.2307/2344317", fixed = TRUE)
    unlink(f)
  }
  js <- jsonlite::fromJSON(analysis_record_json(s))
  expect_true("censored_survival" %in% names(js))
  # the Spanish table writes the limits with the decimal comma
  expect_match(table_censored_surv_desc(s$censored_surv, "es")[[5]][1], "0,8", fixed = TRUE)
})

test_that("the survival methods refuse the designs that need the values", {
  d <- cens_df()
  expect_true(has_errors(censored_surv_context_issues("yc", "twoway")))
  expect_false(has_errors(censored_surv_context_issues("yc", "oneway")))
  d$f2 <- rep(c("x", "y"), 15)
  v <- surv_vars(); v$factor2 <- "f2"
  expect_error(run_analysis(d, v, analysis_options(modules = c("desc", "oneway", "twoway"))))
  d2 <- d; d2$yc[d2$g %in% c("A", "B")] <- NA
  iss <- censored_surv_issues(d2, "yc", "g")
  expect_true("val_censored_surv_groups" %in% keys_in(iss))
  d3 <- d; d3$yc[1] <- ">5"
  expect_error(run_analysis(d3, surv_vars(), analysis_options()))
  # validation of the selection: no complaint about non-numeric cells
  sel <- t3_selection_issues(d, surv_vars())
  expect_false(has_errors(sel$issues))
  expect_identical(sel$vars$responses, "z")
  sel1 <- t3_selection_issues(d, surv_vars("yc"))
  expect_false(has_errors(sel1$issues))
})

test_that("nothing changes for the analyses without the new option", {
  d <- cens_df()
  v <- one_way_vars("yc"); v$censored_rank <- "yc"
  o <- analysis_options(estimand = "rank")
  s_old <- run_analysis(d, v, o)
  v2 <- v; v2$censored_surv <- character(0)
  s_new <- run_analysis(d, v2, o)
  expect_null(s_old$censored_surv)
  expect_equal(s_old$oneway$global, s_new$oneway$global)
  expect_equal(s_old$oneway$posthoc, s_new$oneway$posthoc)
  # declaring them missing takes precedence over the survival methods
  v3 <- surv_vars("yc"); v3$censored_na <- "yc"
  s3 <- run_analysis(d, v3, analysis_options())
  expect_null(s3$censored_surv)
  expect_false(is.null(s3$oneway))
  # the record of an analysis without the new parts has no new entries
  js <- jsonlite::fromJSON(analysis_record_json(s_old))
  expect_false(any(c("censored_survival", "pretests") %in% names(js)))
})

test_that("step 2 offers the survival methods first and publishes them", {
  d <- cens_df()
  rv <- shiny::reactiveValues(raw = d, data = d, lang = "es", manifest = NULL,
                              vars = NULL, filter = NULL)
  shiny::testServer(mod_variables_server, args = list(rv = rv), {
    session$setInputs(responses = c("yc", "z"), group = "g")
    session$flushReact()
    html <- as.character(output$censored$html)
    expect_match(html, "censored_surv", fixed = TRUE)
    expect_lt(regexpr("censored_surv", html), regexpr("censored_na", html))
    session$setInputs(censored_surv = "yc")
    session$flushReact()
    expect_identical(rv$vars$censored_surv, "yc")
    expect_false(has_errors(issues()))
    session$setInputs(censored_rank = "yc")
    session$flushReact()
    expect_length(rv$vars$censored_rank, 0)
  })
})

test_that("the overridden texts no longer say that Numora lacks survival methods", {
  for (k in c("cens_rank_explain", "val_censored_rank_different_ld")) {
    expect_false(grepl("no incluye", tr(k, "es"), fixed = TRUE), info = k)
    expect_false(grepl("does not include", tr(k, "en"), fixed = TRUE), info = k)
  }
  expect_match(tr("cs_explain", "es"), "Peto-Peto", fixed = TRUE)
  expect_true("survival" %in% REQUIRED_PACKAGES)
})

test_that("steps 4 and 5 run and show the censored responses", {
  d <- cens_df()
  rv <- shiny::reactiveValues(raw = d, data = d, lang = "es", manifest = NULL,
                              vars = surv_vars(), filter = NULL, source_name = "c.csv")
  shiny::testServer(mod_analysis_server, args = list(rv = rv), {
    session$flushReact()
    expect_false(has_errors(issues()))
    expect_true("val_censored_surv_km" %in% keys_in(issues()))
    session$setInputs(modules = c("desc", "oneway"), estimand = "mean", comparisons = "all")
    session$setInputs(run = 1)
    expect_null(rv$run_error)
    expect_false(is.null(rv$results$censored_surv))
  })
  rv2 <- shiny::reactiveValues(results = shiny::isolate(rv$results), lang = "en")
  shiny::testServer(mod_results_server, args = list(rv = rv2), {
    session$flushReact()
    h <- as.character(output$body$html)
    expect_match(h, "t3_cs_global", fixed = TRUE)
    expect_match(h, "t3_attempts", fixed = TRUE)
    expect_match(as.character(output$t3_cs_desc), "KM mean", fixed = TRUE)
  })
})

## --- Censurados por rangos con un límite común (N8) ----------------------------------

cens_data <- function() {
  data.frame(
    id = sprintf("u%02d", 1:18),
    g = rep(c("A", "B", "C"), each = 6),
    y = c("<0,5", "<0,5", "0.7", "0.9", "<0,5", "1.2",
          "1.5", "2.0", "<0,5", "2.2", "3.1", "2.8",
          "4", "5", "3.3", "4.4", "6", "5.1"),
    stringsAsFactors = FALSE)
}

test_that("the plan finds a common limit, and refuses the rest", {
  p <- censored_rank_plan(cens_data()$y)
  expect_true(p$ok); expect_identical(p$n, 4L); expect_equal(p$ld, 0.5)
  expect_lt(p$sub, 0.5); expect_gt(p$sub, 0.49)
  expect_identical(censored_rank_plan(c("<0,5", "<1", "2", "3"))$reason,
                   "different_ld")
  expect_identical(censored_rank_plan(c("< LD", "<1", "2", "3"))$reason, "mixed")
  expect_identical(censored_rank_plan(c("<2", "1", "3"))$reason,
                   "detected_below_ld")
  expect_identical(censored_rank_plan(c(">9", "1", "3"))$reason, "above")
  expect_identical(censored_rank_plan(c("<1", "<1"))$reason, "no_detected")
  nd <- censored_rank_plan(c("n.d.", "1", "3"))
  expect_true(nd$ok); expect_true(is.na(nd$ld)); expect_lt(nd$sub, 1)
})

test_that("the validation warns instead of blocking, and checks the analysis", {
  d <- cens_data()
  keys <- function(x) vapply(x, function(i) i$key, character(1))
  expect_true("val_response_censored" %in% keys(validate_selection(d, "y", "g")))
  iss <- validate_selection(d, "y", "g", censored_rank = "y")
  expect_true("val_censored_rank" %in% keys(iss))
  expect_false(has_errors(iss))
  ctx <- censored_rank_context_issues(d, "y", "mean", "twoway", "aggregate")
  expect_setequal(keys(ctx), c("val_censored_rank_estimand",
                               "val_censored_rank_twoway",
                               "val_censored_rank_aggregate"))
  expect_length(censored_rank_context_issues(d, "y", "rank", "oneway", "none"), 0)
  d$y[1] <- "<0,2"
  expect_true("val_censored_rank_different_ld" %in%
                keys(validate_selection(d, "y", "g", censored_rank = "y")))
})

test_that("the rank tests see the tie; what needs the value is blank", {
  d <- cens_data()
  v <- list(responses = "y", group = "g", id_col = "id", censored_rank = "y")
  expect_error(run_analysis(d, v, analysis_options(estimand = "mean")),
               "Ranks")
  st <- run_analysis(d, v, analysis_options(estimand = "rank"))
  f <- st$oneway
  # Kruskal-Wallis with the censored values tied below every measured one
  y <- suppressWarnings(as.numeric(d$y)); y[is.na(y)] <- -1
  expect_equal(f$global$P_value, stats::kruskal.test(y, factor(d$g))$p.value)
  expect_true(is.finite(f$global$Effect_size))
  expect_identical(f$global$Shapiro_status, "censored")
  # pairs with a censored group: no shift; the pair without one keeps it
  expect_true(all(is.na(f$posthoc$Estimate)))
  expect_true(all(is.finite(f$posthoc$P_adjusted)))
  expect_true(all(is.finite(f$posthoc$Effect_size)))
  ds <- f$desc
  expect_true(all(is.na(ds$Mean[ds$Group %in% c("A", "B")])))
  expect_true(is.na(ds$Median[ds$Group == "A"]))      # 3 of 6 censored
  expect_true(is.finite(ds$Median[ds$Group == "B"]))  # 1 of 6
  expect_true(is.finite(ds$Mean[ds$Group == "C"]))
  expect_true("note_censored_rank" %in% vapply(f$notes, function(n) n$key,
                                               character(1)))
  for (lang in c("es", "en")) {
    txt <- paste(notes_as_text(f$notes, lang), collapse = " ")
    expect_match(txt, "Helsel", fixed = TRUE)
    expect_no_match(txt, "[{][a-z_]+[}]")
    expect_false(inherits(try(table_global(f, lang), silent = TRUE), "try-error"))
    expect_false(inherits(try(table_posthoc(f, lang), silent = TRUE), "try-error"))
    expect_false(inherits(try(result_cards_html(f, lang), silent = TRUE), "try-error"))
  }
  expect_true("helsel2012" %in% unlist(report_procedures(st)))
  # two groups: the sentence does not point to pairs that do not exist
  st2 <- run_analysis(d[d$g != "C", ], v, analysis_options(estimand = "rank"))
  txt <- interpretation_text(st2$oneway$global, "es")
  expect_match(txt, substr(tr("interp_test_only", "es", p = "", padj = ""),
                           1, 12), fixed = TRUE)
})


test_that("the censored responses are corrected in one family with the others (F-3, 18-10)", {
  # three primary responses: z (numeric), yc and y2c (censored, survival methods)
  set.seed(71)
  n <- 10
  g <- rep(c("A", "B", "C"), each = n)
  y <- exp(rnorm(3 * n, rep(c(0.3, 0.6, 1.1), each = n), 0.7))
  y2 <- exp(rnorm(3 * n, rep(c(0, 0.2, 0.9), each = n), 0.8))
  ld2 <- rep(c(0.5, 1), length.out = 3 * n)
  z <- rnorm(3 * n, rep(c(10, 10.5, 11), each = n))
  d <- data.frame(Trat = g, Botella = paste0("B", seq_len(3 * n)),
                  yc = ifelse(y < 1, "<1", format(round(y, 3), nsmall = 3)),
                  y2c = ifelse(y2 < ld2, paste0("<", ld2), format(round(y2, 3), nsmall = 3)),
                  z = z, stringsAsFactors = FALSE)
  v <- list(responses = c("z", "yc", "y2c"), group = "Trat", factor2 = NULL, id_col = "Botella",
            order_col = NULL, unit_class = NULL, censored_surv = c("yc", "y2c"))
  s <- run_analysis(d, v, analysis_options())
  og <- s$oneway$global; cg <- s$censored_surv$global
  p <- c(og$P_value, cg$P_value)
  expect_identical(og$Family_size, 3L)
  expect_identical(cg$m, c(3L, 3L))
  expect_equal(c(og$P_adj, cg$P_adj), stats::p.adjust(p, "holm"))
  expect_true(og$P_adj > 0.05)   # 0.0335 alone; 0.067 in its family of three
  # pairs with means: each response at alpha / m
  ph <- s$censored_surv$pairs
  within <- unlist(lapply(split(ph$P_value, ph$Parameter)[c("yc", "y2c")], stats::p.adjust, "holm"))
  expect_equal(ph$P_adj, pmin(1, 3 * unname(within)))
  expect_true(all(ph$Family_m == 3) && all(ph$Family_pairs == 9))
  expect_true(all(s$oneway$posthoc_all$Family_m == 3))
  # with another estimand: the correction over the M = 9 pairs of the family
  s2 <- run_analysis(d, v, analysis_options(estimand = "trimmed"))
  ph2 <- s2$censored_surv$pairs
  expect_equal(ph2$P_adj, stats::p.adjust(ph2$P_value, "holm", n = 9))
  expect_true(all(s2$oneway$posthoc_all$Family_pairs == 9))
  # the methods name the whole family and how the pairs were corrected
  m <- methods_paragraph(s, "es")
  expect_match(m, "familia primaria (3 hipótesis, Holm: z, yc, y2c)", fixed = TRUE)
  expect_match(m, "cada respuesta a α/m", fixed = TRUE)
  expect_match(methods_paragraph(s2, "en"), "over its 9 pairs", fixed = TRUE)
  # an exploratory censored response is not in the primary family
  s3 <- run_analysis(d, v, analysis_options(roles = list(yc = "exploratory")))
  expect_identical(s3$oneway$global$Family_size, 2L)
  expect_identical(s3$censored_surv$global$m[s3$censored_surv$global$Parameter == "yc"], 1L)
  # only censored responses: their family is theirs, and the pairs are corrected across them
  v4 <- v; v4$responses <- c("yc", "y2c")
  s4 <- run_analysis(d, v4, analysis_options())
  expect_identical(s4$censored_surv$global$m, c(2L, 2L))
  expect_true(all(s4$censored_surv$pairs$Family_m == 2))
})

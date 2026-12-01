## ---------------------------------------------------------------------------
## test-guion-r-censored.R -- the section of the reproducible R script for the
## censored values analysed with survival methods (rscript_censored.R,
## state$censored_surv): the script, run in a separate R process without
## Numora or the survival package, gives the numbers of the app's tables
## (per-group summaries, global Peto-Peto test, pairs and adjustments).
## The helpers that write, run and compare the script are in helper-guion-r.R.
## ---------------------------------------------------------------------------

# groups with censored values below one or several detection limits
gr_cens_df <- function(seed = 1, lds = 1, n = 10, k = 3) {
  set.seed(seed)
  y <- round(stats::rlnorm(n * k, rep(seq(0, 0.5 * (k - 1), by = 0.5), each = n), 0.6), 2)
  ld <- rep_len(lds, n * k)
  data.frame(g = rep(LETTERS[seq_len(k)], each = n),
             yc = ifelse(y < ld, paste0("<", ld), format(y, trim = TRUE)),
             z = stats::rnorm(n * k), stringsAsFactors = FALSE)
}
gr_cens_vars <- function(resp = c("yc", "z"), surv = "yc") {
  v <- gr_vars(resp, "g")
  v$censored_surv <- surv
  v
}

gr_check_censored <- function(state, out, tol = 1e-8) {
  cs <- state$censored_surv
  sc <- out$res$censurados
  expect_false(is.null(sc))
  gr_compare(cs$desc, sc$descriptivos, c("Parameter", "Group"),
             c("n", "n_cens", "Pct_cens", "LD", "Method", "Mean", "SE", "Mean_low",
               "Mean_high", "Mean_upper_bound", "Q1", "Median", "Q3",
               "Min_detected", "P_below"), tol, character(0), "desc")
  gr_compare(cs$global, sc$global, "Parameter",
             c("Method", "k", "n", "n_cens", "Chisq", "df", "P_value", "P_method",
               "Family", "P_adj", "P_adjust_method", "m"), tol, character(0), "global")
  if (!is.null(cs$pairs)) {
    gr_compare(cs$pairs, sc$pares, c("Parameter", "Group_1", "Group_2"),
               c("Median_1", "Median_2", "Median_diff", "Chisq", "P_value",
                 "P_method", "P_adj", "P_adjust_method"), tol, character(0), "pairs")
  } else expect_null(sc$pares)
}

test_that("one detection limit (Kaplan-Meier), every pair: the script gives the app's numbers", {
  s <- run_analysis(gr_cens_df(), gr_cens_vars(), analysis_options())
  expect_identical(s$censored_surv$global$Method, "km")
  # three groups of 10: the global p by Monte Carlo (seeded), the pairs exact
  expect_identical(s$censored_surv$global$P_method, "monte_carlo")
  expect_true(all(s$censored_surv$pairs$P_method == "exact"))
  out <- gr_run(s)
  gr_check_censored(s, out)
  # the other response still goes to the one-factor section
  expect_identical(out$res$un_factor$global$Parameter, "z")
  expect_true(any(grepl("CENSURADOS", out$text, fixed = TRUE)))
  # survival is only named in the comments, never called
  code <- out$text[!grepl("^\\s*#", out$text)]
  expect_false(any(grepl("survival::", code, fixed = TRUE)))
  expect_false(any(grepl("library(", out$text, fixed = TRUE) |
                     grepl("require(", out$text, fixed = TRUE)))
  # what it redoes, in both languages
  for (lang in c("es", "en")) {
    ct <- rscript_coverage_text(s, lang)
    expect_true(tr("rs_sec_censored_surv", lang) %in% ct$covered)
    expect_true(tr("rs_lim_cens_surv_notes", lang) %in% ct$uncovered)
  }
  expect_identical(tr("rs_sec_censored_surv", "es"),
                   .rscript_env$sections$censored_surv$title)
})

test_that("several detection limits (Turnbull), against the control", {
  s <- run_analysis(gr_cens_df(lds = c(0.8, 1.5)), gr_cens_vars("yc"),
                    analysis_options(comparisons = "control", reference_level = "B"))
  expect_identical(s$censored_surv$global$Method, "turnbull")
  expect_identical(nrow(s$censored_surv$pairs), 2L)
  expect_true(all(s$censored_surv$pairs$Group_1 == "B"))
  gr_check_censored(s, gr_run(s))
  expect_true(tr("rs_lim_cens_surv_check", "en") %in% rscript_coverage_text(s, "en")$uncovered)
})

test_that("large groups (survdiff's chi-square), two families, unwritten limits and a group of one", {
  d <- gr_cens_df(seed = 3, lds = c(0.7, 1.2), n = 16)
  set.seed(4)
  y2 <- round(stats::rlnorm(nrow(d), 0, 0.8), 2)
  d$yc2 <- ifelse(y2 < 0.6, "n.d.", format(y2, trim = TRUE))
  d$yc3 <- ifelse(y2 < 0.9, "<0,9", format(y2 * 2, trim = TRUE))
  o <- analysis_options()
  o$roles <- list(yc3 = "exploratory")
  s <- run_analysis(d, gr_cens_vars(c("yc", "yc2", "yc3"), c("yc", "yc2", "yc3")), o)
  gl <- s$censored_surv$global
  expect_true(all(gl$P_method == "asymptotic"))
  expect_identical(gl$P_adjust_method[gl$Parameter %in% c("yc", "yc2")], c("holm", "holm"))
  gr_check_censored(s, gr_run(s))
  # a group of one: described, left out of the comparisons
  d1 <- gr_cens_df(seed = 5)
  d1 <- rbind(d1, data.frame(g = "D", yc = "2.5", z = 0))
  d1$yc[d1$g == "C"][1:3] <- c("< LD", "n.d.", "<LD")
  d1$yc[grepl("^<[0-9]", d1$yc)] <- "ND"
  s1 <- run_analysis(d1, gr_cens_vars("yc"), analysis_options())
  expect_true("D" %in% s1$censored_surv$desc$Group)
  expect_identical(s1$censored_surv$global$k, 3L)
  gr_check_censored(s1, gr_run(s1))
})

test_that("a family with numeric and censored responses: one correction, in the app and in the script (F-3, 18-10)", {
  d <- gr_cens_df(seed = 7)
  set.seed(8)
  y2 <- round(stats::rlnorm(nrow(d), rep(c(0, 0.3, 0.9), each = 10), 0.7), 2)
  d$yc2 <- ifelse(y2 < 0.8, "<0,8", format(y2, trim = TRUE))
  for (est in c("mean", "trimmed")) {
    s <- run_analysis(d, gr_cens_vars(c("z", "yc", "yc2"), c("yc", "yc2")),
                      analysis_options(estimand = est))
    expect_identical(s$oneway$global$Family_size, 3L)
    expect_identical(s$censored_surv$global$m, c(3L, 3L))
    out <- gr_run(s)
    gr_check_censored(s, out)
    gr_compare(s$oneway$global, out$res$un_factor$global, "Parameter",
               c("P_value", "P_adj", "P_adjust_method", "Family_size"), 1e-8, character(0), "global z")
    gr_compare(s$oneway$posthoc_all, out$res$un_factor$pares, c("Parameter", "Contrast"),
               c("Estimate", "CI_low", "CI_high", "P_adjusted"), 1e-8, character(0), "pairs z")
  }
})

test_that("the script's helpers match the engine on many data sets", {
  e <- new.env()
  for (h in c("km_volteado", "media_km", "distribucion_censurada", "peto_peto")) {
    eval(parse(text = .rscript_env$helpers[[h]]$code, encoding = "UTF-8"), envir = e)
  }
  for (sd in 1:30) {
    set.seed(sd)
    n <- sample(8:40, 1)
    x <- round(stats::rlnorm(n, 0, 1), 2)
    ld <- if (sd %% 2) rep(0.8, n) else sample(c(0.5, 1, 2), n, TRUE)
    cen <- x < ld
    if (sum(!cen) < 2) next
    obs <- ifelse(cen, ld, x)
    m1 <- cens_km_mean(cens_km_fit(obs, cen))
    m2 <- e$media_km(e$km_volteado(obs, cen))
    expect_equal(unname(m2), unname(m1), tolerance = 1e-10, info = sd)
    meth <- if (length(unique(obs[cen])) > 1) "turnbull" else "km"
    d1 <- cens_distribution(obs, cen, meth)
    d2 <- e$distribucion_censurada(obs, cen)
    expect_equal(d2$F, d1$F, tolerance = 1e-12, info = sd)
    expect_equal(d2$debajo, d1$below, tolerance = 1e-12, info = sd)
    g <- factor(rep_len(c("a", "b", "c"), n))
    a1 <- cens_peto(obs, cen, g)
    a2 <- e$peto_asintotica(obs, cen, g)
    expect_equal(a2$chisq, unname(a1[["chisq"]]), tolerance = 1e-8, info = sd)
  }
})

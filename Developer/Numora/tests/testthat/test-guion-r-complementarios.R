## ---------------------------------------------------------------------------
## test-guion-r-complementarios.R -- the reproducible R script of the complementary
## analyses of tanda 5 (rscript_tanda5.R): Bland-Altman, partial correlation,
## Friedman, ART/ATS and Bayes factors.
##
## As in test-guion-r.R, the script and the analysed data are written to a
## temporary folder and the script runs in a separate R process with no Numora
## loaded (gr_run(), helper-guion-r.R); its `resultados` must give the numbers
## of the app.
## ---------------------------------------------------------------------------

g5_groups <- function() {
  set.seed(1)
  d <- data.frame(g = rep(c("a", "b", "c"), each = 10), f2 = rep(c("x", "y"), 15))
  d$y <- stats::rnorm(30, rep(c(0, 0.5, 1.5), each = 10))
  d$z <- d$y + stats::rnorm(30, 0.2, 0.3); d$w <- stats::rnorm(30)
  d$v <- stats::rnorm(30) + 0.5 * d$y
  d
}

g5_paired <- function(n = 9, k = 4, seed = 5, shift = c(0, 0.5, 1, 1.2)) {
  set.seed(seed)
  base <- stats::rnorm(n, 20, 4)
  do.call(rbind, lapply(seq_len(k), function(j) {
    data.frame(unit = paste0("u", seq_len(n)), cond = paste0("c", j),
               y = base + shift[j] + stats::rnorm(n),
               q = exp(base / 10 + shift[j] / 2 + stats::rnorm(n, 0, 0.2)))
  }))
}
g5_paired_vars <- function(resp = c("y", "q")) {
  list(responses = resp, group = "cond", factor2 = NULL, id_col = "unit",
       order_col = NULL, unit_class = "paired")
}

#' The app's Bland-Altman as the table of the script.
g5_ba_table <- function(ag) {
  t <- data.frame(
    Quantity = c("bias", "sd", "sd_between", "sd_within", "loa_low", "loa_high",
                 "prop_slope", "shapiro"),
    Estimate = c(ag$bias, ag$sd, ag$sd_between %||% NA, ag$sd_within %||% NA,
                 ag$loa[1], ag$loa[2], ag$prop$slope, NA),
    CI_low = c(ag$bias_ci[1], NA, NA, NA, ag$loa_low_ci[1], ag$loa_high_ci[1], ag$prop$ci[1], NA),
    CI_high = c(ag$bias_ci[2], NA, NA, NA, ag$loa_low_ci[2], ag$loa_high_ci[2], ag$prop$ci[2], NA),
    P_value = c(NA, NA, NA, NA, NA, NA, ag$prop$p, ag$shapiro_p),
    stringsAsFactors = FALSE)
  if (!is.null(ag$back)) {
    t <- rbind(t, data.frame(
      Quantity = c("ratio_bias", "ratio_loa_low", "ratio_loa_high"),
      Estimate = c(ag$back$bias, ag$back$loa),
      CI_low = c(ag$back$bias_ci[1], ag$back$loa_low_ci[1], ag$back$loa_high_ci[1]),
      CI_high = c(ag$back$bias_ci[2], ag$back$loa_low_ci[2], ag$back$loa_high_ci[2]),
      P_value = NA_real_, stringsAsFactors = FALSE))
  }
  t
}

g5_check_ba <- function(s, out, tol = 1e-8) {
  ag <- s$tanda5$agreement
  sc <- out$res$t5_concordancia
  expect_identical(sc$pares$Status, "ok")
  expect_equal(sc$pares$n, ag$n)
  expect_equal(sc$pares$n_units, ag$n_units)
  expect_identical(sc$pares$Repeated, ag$repeated)
  expect_identical(sc$pares$CI_method, ag$ci_method)
  gr_compare(g5_ba_table(ag), sc$resumen, "Quantity",
             c("Estimate", "CI_low", "CI_high", "P_value"), tol, what = "Bland-Altman")
}

## --- Bland-Altman ---------------------------------------------------------------

test_that("Bland-Altman read from the analysed data: the script gives the app's numbers", {
  d <- g5_groups()
  for (sc in BA_SCALES) {
    d2 <- d; d2$y <- d2$y + 5; d2$z <- d2$z + 5
    s <- run_analysis(d2, one_way_vars(c("y", "z")),
                      analysis_options(t5 = list(agree = TRUE, agree_a = "y", agree_b = "z",
                                                 agree_scale = sc)))
    expect_identical(s$tanda5$agreement$status, "ok")
    expect_true(rs_t5_ba_from_data(s))
    out <- gr_run(s)
    g5_check_ba(s, out)
    expect_false(any(grepl("pares_ba <- data.frame", out$text, fixed = TRUE)))
    # the section is listed as redone, and the component is not "without section"
    cv <- rscript_coverage(s)
    expect_true(any(grepl("Bland-Altman", cv$covered)))
    expect_false(any(grepl("tanda5.agreement", cv$uncovered, fixed = TRUE)))
  }
})

test_that("Bland-Altman with several rows per unit (MOVER): the pairs before averaging travel in the script", {
  set.seed(4)
  u <- rep(paste0("u", 1:8), times = c(2, 3, 4, 2, 3, 3, 2, 4))
  ue <- stats::rnorm(8, 0, 0.6)[as.integer(factor(u, levels = paste0("u", 1:8)))]
  d <- data.frame(u = u, g = ifelse(u %in% paste0("u", 1:4), "A", "B"),
                  a = 10 + ue + stats::rnorm(length(u), 0.3, 0.3),
                  b = 10 + stats::rnorm(length(u), 0, 0.2))
  d$c <- stats::rnorm(nrow(d))
  s <- run_analysis(d, one_way_vars(c("a", "b"), group = "g", id_col = "u", unit_class = "technical"),
                    analysis_options(t5 = list(agree = TRUE, agree_a = "a", agree_b = "b",
                                               pcor = TRUE, pcor_controls = "c")))
  ag <- s$tanda5$agreement
  expect_true(ag$repeated)
  expect_identical(ag$ci_method, "mover")
  expect_lt(nrow(s$data), ag$n)
  expect_false(rs_t5_ba_from_data(s))
  out <- gr_run(s)
  g5_check_ba(s, out)
  expect_true(any(grepl("pares_ba <- data.frame", out$text, fixed = TRUE)))
  cv <- rscript_coverage_text(s, "en")
  expect_true(tr("rs_lim_t5_ba_rows", "en") %in% cv$uncovered)
  expect_true(tr("rs_sec_t5_agreement", "en") %in% cv$covered)
})

## --- partial correlation --------------------------------------------------------

test_that("partial correlation and the plain correlation beside it", {
  d <- g5_groups()
  s <- run_analysis(d, one_way_vars(c("y", "z", "v")),
                    analysis_options(t5 = list(pcor = TRUE, pcor_controls = c("w"))))
  expect_false(is.null(s$tanda5$partial))
  expect_true(rs_t5_pcor_from_data(s))
  out <- gr_run(s)
  pc <- out$res$t5_correlacion_parcial
  gr_compare(s$tanda5$partial, pc$parcial, c("Var1", "Var2"),
             c("Controls", "n", "k", "Spearman", "S_low", "S_high", "S_p", "S_p_adj",
               "Pearson", "P_low", "P_high", "P_p", "P_p_adj"), what = "partial")
  gr_compare(s$tanda5$partial_full, pc$sin_controles, c("Var1", "Var2"),
             c("n", "Spearman", "S_low", "S_high", "S_p", "S_p_adj", "Pearson",
               "P_low", "P_high", "P_p"), what = "plain")
  ## two controls, one of them a response
  s2 <- run_analysis(d, one_way_vars(c("y", "z", "v")),
                     analysis_options(t5 = list(pcor = TRUE, pcor_controls = c("v", "w"))))
  gr_compare(s2$tanda5$partial, gr_run(s2)$res$t5_correlacion_parcial$parcial,
             c("Var1", "Var2"), c("k", "Pearson", "P_low", "P_high", "P_p", "Spearman",
                                  "S_low", "S_high", "S_p"), what = "partial, two controls")
})

test_that("partial correlation with controls averaged from rows the CSV lacks is said, not redone", {
  set.seed(9)
  u <- rep(paste0("u", 1:12), each = 2)
  d <- data.frame(u = u, g = rep(c("A", "B"), each = 12),
                  a = stats::rnorm(24), b = stats::rnorm(24), c = stats::rnorm(24))
  s <- run_analysis(d, one_way_vars(c("a", "b"), group = "g", id_col = "u", unit_class = "technical"),
                    analysis_options(t5 = list(pcor = TRUE, pcor_controls = "c")))
  expect_false(is.null(s$tanda5$partial))
  expect_false(rs_t5_pcor_from_data(s))
  out <- gr_run(s)
  expect_null(out$res$t5_correlacion_parcial)
  expect_true(tr("rs_lim_t5_pcor_rows", "es") %in% rscript_coverage_text(s, "es")$uncovered)
})

## --- Friedman -------------------------------------------------------------------

g5_check_friedman <- function(s, out, tol = 1e-8) {
  fx <- s$tanda5$friedman
  fr <- out$res$t5_friedman
  app_g <- do.call(rbind, lapply(fx$results, function(f) data.frame(
    Response = f$response, n = f$n, k = f$k, Statistic = f$statistic %||% NA_real_,
    df = f$df %||% NA_real_, P_value = f$p %||% NA_real_, W = f$W %||% NA_real_,
    Posthoc = f$posthoc, Status = f$status, stringsAsFactors = FALSE)))
  gr_compare(app_g, fr$global, "Response",
             c("n", "k", "Statistic", "df", "P_value", "W", "Posthoc", "Status"), tol,
             what = "Friedman")
  ok <- Filter(function(f) identical(f$status, "ok"), fx$results)
  app_p <- do.call(rbind, lapply(ok, function(f) cbind(Response = f$response, f$pairs)))
  gr_compare(app_p, fr$pares, c("Response", "Level1", "Level2"),
             c("Diff_rank", "Statistic", "df", "P_value", "P_adj"), tol, what = "pairs")
  app_s <- do.call(rbind, lapply(ok, function(f) cbind(Response = f$response, f$summary)))
  gr_compare(app_s, fr$resumen, c("Response", "Level"), c("n", "Median", "Mean_rank"), tol,
             what = "summary")
}

test_that("Friedman of repeated measures, with Conover and with Wilcoxon", {
  d <- g5_paired()
  for (ph in FRIEDMAN_POSTHOC) {
    s <- run_analysis(d, g5_paired_vars(),
                      analysis_options(t5 = list(np = TRUE, np_posthoc = ph)))
    expect_identical(s$tanda5$friedman$results$y$status, "ok")
    g5_check_friedman(s, gr_run(s))
  }
})

test_that("Friedman in blocks, with several units per cell averaged", {
  d <- example_csv("bmp_tres_inoculos.csv")
  v <- list(responses = "BMP (NmL CH4/g SV)", group = "sustrato", block = "inoculo",
            id_col = "botella")
  s <- run_analysis(d, v, analysis_options(t5 = list(np = TRUE)))
  expect_identical(s$tanda5$friedman$unit_kind, "block")
  g5_check_friedman(s, gr_run(s))
})

## --- ART and ATS ----------------------------------------------------------------

test_that("ART and ATS (pseudo-ranks) of two factors, balanced and unbalanced", {
  d <- g5_groups()
  set.seed(3)
  d$y2 <- stats::rexp(30) + (d$f2 == "y") + 0.8 * (d$g == "c")
  du <- d[-c(1, 2, 13), ]
  for (dd in list(d, du)) {
    s <- run_analysis(dd, one_way_vars(c("y", "y2"), factor2 = "f2"),
                      analysis_options(t5 = list(np = TRUE)))
    rx <- s$tanda5$rank2
    expect_false(is.null(rx))
    out <- gr_run(s)
    r2 <- out$res$t5_rangos_dos_factores
    app_art <- do.call(rbind, lapply(rx$results, function(r) cbind(Response = r$response, r$art)))
    app_ats <- do.call(rbind, lapply(rx$results, function(r) cbind(Response = r$response, r$ats)))
    app_cel <- do.call(rbind, lapply(rx$results, function(r)
      cbind(Response = r$response, attr(r$ats, "cells"))))
    gr_compare(app_art, r2$art, c("Response", "Effect"),
               c("F", "df1", "df2", "P_value", "Eta2_p"), what = "ART")
    gr_compare(app_ats, r2$ats, c("Response", "Effect"),
               c("F", "df1", "df2", "P_value"), what = "ATS")
    gr_compare(app_cel, r2$celdas, c("Response", "Cell"), c("n", "Rel_effect"),
               what = "cells")
    expect_identical(r2$estado$Status, vapply(rx$results, `[[`, "", "status", USE.NAMES = FALSE))
  }
})

## --- Bayes factors --------------------------------------------------------------

g5_bf_cols <- c("Kind", "n1", "n2", "Estimate", "t", "BF10", "BF01", "Category",
                "Delta", "Delta_low", "Delta_high", "Conf", "r")

test_that("Bayes factors of independent groups: every pair and the one-way ANOVA", {
  d <- g5_groups()
  s <- run_analysis(d, one_way_vars(c("y", "z")),
                    analysis_options(t5 = list(bayes = TRUE)))
  out <- gr_run(s)
  bx <- s$tanda5$bayes
  # the integrals are the engine's own calls (optimize, then integrate with
  # rel.tol = 1e-10) on data read back from the CSV: they agree to 1e-8
  gr_compare(bx$pairs, out$res$t5_bayes$pares, c("Response", "Level1", "Level2"),
             c(g5_bf_cols, "Var_ratio"), what = "BF pairs")
  gr_compare(bx$anova, out$res$t5_bayes$anova, "Response",
             c("k", "N", "BF10", "BF01", "Category", "r"), what = "BF ANOVA")
  ## each treatment against the control, with a wide prior
  o <- analysis_options(t5 = list(bayes = TRUE, bayes_r = 1))
  o$comparisons <- "control"; o$reference_level <- "b"
  s2 <- run_analysis(d, one_way_vars("y"), o)
  expect_equal(nrow(s2$tanda5$bayes$pairs), 2)
  gr_compare(s2$tanda5$bayes$pairs, gr_run(s2)$res$t5_bayes$pares,
             c("Response", "Level1", "Level2"), g5_bf_cols, what = "BF control")
})

test_that("Bayes factors of the same units under several conditions, also on logarithms", {
  d <- g5_paired(k = 3, shift = c(0, 0.6, 1.5))
  for (sc in c("diff", "log")) {
    o <- analysis_options(t5 = list(bayes = TRUE))
    o$paired_scale <- sc
    s <- run_analysis(d, g5_paired_vars(), o)
    bx <- s$tanda5$bayes
    expect_identical(bx$design, "paired")
    out <- gr_run(s)
    gr_compare(bx$pairs, out$res$t5_bayes$pares, c("Response", "Level1", "Level2"),
               g5_bf_cols, what = paste("BF paired", sc))
  }
})

## --- texts ----------------------------------------------------------------------

test_that("every section and limit of tanda 5 has its text in both languages", {
  for (id in c("t5_agreement", "t5_partial", "t5_friedman", "t5_rank2", "t5_bayes")) {
    sec <- rscript_sections()[[id]]
    expect_false(is.null(sec))
    expect_identical(tr(paste0("rs_sec_", id), "es"), sec$title)
    expect_true(nzchar(tr(paste0("rs_sec_", id), "en")))
  }
  src <- readLines(file.path(numora_root(), "R", "rscript_tanda5.R"), encoding = "UTF-8")
  keys <- unique(unlist(regmatches(src, gregexpr("rs_lim_[a-z0-9_]+", src))))
  expect_true(length(keys) >= 2)
  expect_bilingual(keys)
})

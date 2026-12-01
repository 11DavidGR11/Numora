## The reproducible R script of the designs of the extension plan
## (rscript_disenos.R): one reactor through its stages, treatments in blocks,
## a numeric dose and the correlation between responses.
##
## As in test-guion-r.R, the script and the analysed data are written to a
## temporary folder and the script runs in a SEPARATE R process (gr_run(),
## helper-guion-r.R), with no Numora loaded; its `resultados` must give the
## numbers of the app's tables.

CT_COLS <- c("Estimate", "SE", "df", "Pct", "P_value", "P_adj", "P_adjust_method",
             "Conf_level", "CI_type", "CI_low", "CI_high", "Naive_est", "Naive_low",
             "Naive_high", "Naive_p", "Family")

## --- one reactor ----------------------------------------------------------------

gr_reactor_vars <- function(responses = c("CH4 (%)", "pH", "AGV (mg/L)")) {
  # the two «<LD» of the AGV are declared missing, as step 2 would
  list(responses = responses, group = "etapa", id_col = NULL,
       unit_class = "single_unit", order_col = NULL,
       censored_na = intersect("AGV (mg/L)", responses))
}

# The estimated autocorrelation (Rho, Phi of the model table) comes from nlme's
# optimiser, run on data that went through a CSV with 15 significant digits:
# where it sits on the boundary (about 4e-9 for the CH4) it moves by about
# 1e-5 of itself, so the model table is compared with 1e-6. The contrasts come
# from the refit with the autocorrelation fixed at a value of the grid, where
# only the variances of the stages are optimised: they agree within about
# 3e-9, and are compared with 1e-8.
gr_check_reactor <- function(s, out, tol = 1e-8) {
  rx <- s$reactor; sr <- out$res$reactor
  gr_compare(rx$stages, sr$etapas, c("Parameter", "Stage"),
             c("From", "To", "n", "Mean", "SD", "Trend", "n_eff"), 1e-8, what = "stages")
  gr_compare(rx$model, sr$modelo, "Parameter",
             c("Status", "Family", "Rho", "Rho_used", "Phi_level", "Phi", "Gap",
               "n_total", "k"), 1e-6, what = "model")
  gr_compare(rx$contrasts, sr$contrastes, c("Parameter", "Contrast"),
             c(CT_COLS, "Reason", "Rho_limit", "Rho_limit_state"), tol, what = "contrasts")
}

test_that("one reactor: the gls contrasts, every pair, with an exploratory response", {
  d <- example_csv("continuous_reactor.csv")
  o <- analysis_options()
  o$roles <- list(`AGV (mg/L)` = "exploratory")
  s <- run_analysis(d, gr_reactor_vars(), o)
  expect_false(is.null(s$reactor))
  out <- gr_run(s)
  gr_check_reactor(s, out)
  expect_true(any(grepl("nlme::gls(", out$text, fixed = TRUE)))
  expect_false(any(grepl("library(", out$text, fixed = TRUE)))
  # the section is covered: it applies, and the reactor is not among what the
  # script does not redo
  cov <- rscript_coverage(s)
  expect_true("reactor" %in% unlist(lapply(cov$sections, `[[`, "covers")))
  expect_false(any(grepl("«reactor»", cov$uncovered, fixed = TRUE)))
})

test_that("one reactor: each stage against a reference, and a stage with too few samplings", {
  d <- example_csv("continuous_reactor.csv")
  o <- analysis_options()
  o$comparisons <- "control"
  o$reference_level <- "Etapa 2"
  s <- run_analysis(d, gr_reactor_vars(c("CH4 (%)", "pH")), o)
  gr_check_reactor(s, gr_run(s))
  # Etapa 3 with 2 samplings (the minimum is 3 since 04-11-2026): described,
  # its contrasts without p but with the correlation limit, the same in the script
  i3 <- which(d$etapa == "Etapa 3")
  few <- d[-i3[3:length(i3)], ]
  expect_identical(sum(few$etapa == "Etapa 3"), 2L)
  s2 <- run_analysis(few, gr_reactor_vars(c("CH4 (%)", "pH")), analysis_options())
  ct2 <- s2$reactor$contrasts
  expect_true(any(ct2$Reason %in% "too_few"))
  expect_true(all(ct2$Rho_limit_state[ct2$Reason %in% "too_few"] %in% c("value", "none", "all")))
  gr_check_reactor(s2, gr_run(s2))
})

test_that("one reactor: a stage whose samplings are all equal, the same in the script", {
  # SC-569: the constant stage leaves the fit and its mean counts as
  # exact (n - 1 df of the other stage); two constant stages, no p
  d <- example_csv("continuous_reactor.csv")
  d$pH[d$etapa == "Etapa 3"] <- 7.4
  s <- run_analysis(d, gr_reactor_vars(c("CH4 (%)", "pH")), analysis_options())
  ct <- s$reactor$contrasts
  ph <- ct[ct$Parameter == "pH", ]
  expect_true(all(is.finite(ph$P_value)))
  expect_equal(ph$df[ph$Stage_b == "Etapa 3"], c(7, 7))
  expect_equal(ph$df[ph$Stage_a == "Etapa 1" & ph$Stage_b == "Etapa 2"], 14)
  gr_check_reactor(s, gr_run(s))
  expect_match(methods_paragraph(s, "es"), "no entraron en el ajuste", fixed = TRUE)
  expect_match(methods_paragraph(s, "en"), "were left out of the fit", fixed = TRUE)
  # pH constant in Etapa 1 and Etapa 2 (no stage left to fit), the CH4
  # constant in Etapa 1 (Etapa 2 fitted alone) and Etapa 3 with 2 samplings
  # (its contrasts without p, with the correlation limit against a constant stage)
  d2 <- d
  d2$pH[d2$etapa == "Etapa 1"] <- 7.1; d2$pH[d2$etapa == "Etapa 2"] <- 7.3
  d2$`CH4 (%)`[d2$etapa == "Etapa 1"] <- 58
  i3 <- which(d2$etapa == "Etapa 3")
  d2 <- d2[-i3[3:length(i3)], ]
  d2$pH[d2$etapa == "Etapa 3"] <- c(7.41, 7.38)
  s2 <- run_analysis(d2, gr_reactor_vars(c("CH4 (%)", "pH")), analysis_options())
  ct2 <- s2$reactor$contrasts; md2 <- s2$reactor$model
  expect_identical(md2$Status[md2$Parameter == "pH"], "constant")
  expect_identical(ct2$Reason[ct2$Parameter == "pH" & ct2$Stage_b == "Etapa 2"], "constant")
  ch <- ct2[ct2$Parameter == "CH4 (%)", ]
  expect_true(is.finite(ch$P_value[ch$Stage_b == "Etapa 2"]))
  expect_equal(ch$df[ch$Stage_b == "Etapa 2"], 7)
  expect_true(all(ct2$Rho_limit_state[ct2$Reason %in% "too_few"] %in% c("value", "none", "all")))
  # The CH4 of Etapa 2, fitted alone, puts its estimated autocorrelation on the
  # boundary (Rho about 1e-9): there its value is noise of nlme's optimiser
  # and Phi (Rho^(1/gap), about 3e-5) moves by a third. Both are compared as
  # zero; the contrasts come from the refit at the profile limit (Rho_used),
  # which agrees within 1e-8.
  out2 <- gr_run(s2); rx2 <- s2$reactor; sr2 <- out2$res$reactor
  gr_compare(rx2$stages, sr2$etapas, c("Parameter", "Stage"),
             c("From", "To", "n", "Mean", "SD", "Trend", "n_eff"), 1e-8, what = "stages")
  gr_compare(rx2$model, sr2$modelo, "Parameter",
             c("Status", "Family", "Rho_used", "Phi_level", "Gap", "n_total", "k"), 1e-6, what = "model")
  expect_lt(max(abs(c(rx2$model$Rho, rx2$model$Phi, sr2$modelo$Rho, sr2$modelo$Phi)), na.rm = TRUE), 1e-3)
  expect_identical(is.na(sr2$modelo$Phi), is.na(rx2$model$Phi[match(sr2$modelo$Parameter, rx2$model$Parameter)]))
  gr_compare(rx2$contrasts, sr2$contrastes, c("Parameter", "Contrast"),
             c(CT_COLS, "Reason", "Rho_limit", "Rho_limit_state"), 1e-8, what = "contrasts")
})

## --- blocks ---------------------------------------------------------------------

gr_block_vars <- function(responses = "BMP (NmL CH4/g SV)") {
  list(responses = responses, group = "sustrato", block = "inoculo",
       id_col = "botella", factor2 = NULL)
}

gr_check_block <- function(s, out, tol = 1e-8) {
  bx <- s$block; sb <- out$res$bloques
  gr_compare(bx$contrasts, sb$contrastes, c("Parameter", "Contrast"),
             c(CT_COLS, "m"), tol, what = "block contrasts")
  gr_compare(bx$model, sb$modelo, "Parameter",
             c("Status", "N", "k", "Blocks", "Min_cell", "df", "Resid_sd",
               "P_interaction"), tol, what = "block model")
}

test_that("blocks: HC2 with Bell-McCaffrey df, every pair and against the control", {
  d <- example_csv("bmp_tres_inoculos.csv")
  s <- run_analysis(d, gr_block_vars(), analysis_options())
  expect_false(is.null(s$block))
  gr_check_block(s, gr_run(s))
  o <- analysis_options()
  o$comparisons <- "control"
  o$reference_level <- "Lodo + 10 % grasa"
  s2 <- run_analysis(d, gr_block_vars(), o)
  expect_true(all(s2$block$contrasts$Group_a == "Lodo + 10 % grasa"))
  gr_check_block(s2, gr_run(s2))
})

test_that("blocks: one unit per cell, two families (Holm and BH) and a second response", {
  d <- example_csv("bmp_tres_inoculos.csv")
  set.seed(3)
  d$`CH4 (%)` <- round(60 + stats::rnorm(nrow(d), 0, 2) +
                         as.integer(factor(d$sustrato)), 2)
  d$`k (1/d)` <- round(0.2 + stats::rnorm(nrow(d), 0, 0.02), 4)
  o <- analysis_options()
  o$roles <- list(`CH4 (%)` = "exploratory", `k (1/d)` = "exploratory")
  s <- run_analysis(d, gr_block_vars(c("BMP (NmL CH4/g SV)", "CH4 (%)", "k (1/d)")), o)
  expect_true("BH" %in% s$block$contrasts$P_adjust_method)
  gr_check_block(s, gr_run(s))
  one <- d[!duplicated(paste(d$inoculo, d$sustrato)), ]
  s1 <- run_analysis(one, gr_block_vars(), analysis_options())
  expect_identical(s1$block$model$Min_cell, 1L)
  gr_check_block(s1, gr_run(s1))
})

## --- dose and correlation ---------------------------------------------------------

gr_dose_vars <- function(dose = TRUE) {
  list(responses = c("CH4 acumulado (mL)", "AGV (mg/L)"), group = "metanol (g/L)",
       dose = dose, id_col = "botella")
}

gr_check_dose <- function(s, out, tol = 1e-8) {
  gr_compare(s$dose$slopes, out$res$dosis$pendientes, "Parameter",
             c("Status", "Estimate", "SE", "df", "P_value", "LOF_p", "R2", "OLS_est",
               "OLS_p", "SD_ratio", "n_max", "Method", "Dose_single", "Dose_flat",
               "Intercept", "Family", "P_adj", "P_adjust_method", "m", "Conf_level",
               "CI_type", "CI_low", "CI_high"), tol, what = "dose")
}

gr_check_cor <- function(s, out, tol = 1e-8) {
  gr_compare(s$correlation, out$res$correlacion$pares, c("Var1", "Var2"),
             c("n", "Spearman", "S_low", "S_high", "S_p", "Pearson", "P_low",
               "P_high", "P_p", "S_p_adj"), tol, what = "correlation")
}

test_that("dose: the Welch slope with its lack of fit, and the correlation beside it", {
  d <- example_csv("botellas_metanol_dosis.csv")
  s <- run_analysis(d, gr_dose_vars(), analysis_options(modules = c("oneway", "cor")))
  expect_false(is.null(s$dose)); expect_false(is.null(s$correlation))
  out <- gr_run(s)
  gr_check_dose(s, out)
  gr_check_cor(s, out)
  # two families: the exploratory response alone is not adjusted
  o <- analysis_options(modules = "oneway")
  o$roles <- list(`AGV (mg/L)` = "exploratory")
  s2 <- run_analysis(d, gr_dose_vars(), o)
  gr_check_dose(s2, gr_run(s2))
})

test_that("dose: a dose with one unit gives the HC3 slope", {
  d <- example_csv("botellas_metanol_dosis.csv")
  x <- d[["metanol (g/L)"]]
  d1 <- d[!(x == max(x) & duplicated(x)), ]
  s <- run_analysis(d1, gr_dose_vars(), analysis_options(modules = "oneway"))
  expect_true(all(s$dose$slopes$Method == "hc3"))
  gr_check_dose(s, gr_run(s))
})

test_that("correlation beside one factor and beside blocks", {
  d <- example_csv("bmp.csv")
  s <- run_analysis(d, gr_vars(c("BMP (NmL CH4/g SV)", "k (1/d)", "eliminacion SV (%)"),
                               "material", "botella"),
                    analysis_options(modules = c("desc", "oneway", "cor")))
  expect_false(is.null(s$correlation)); expect_false(is.null(s$oneway))
  out <- gr_run(s)
  gr_check_cor(s, out)
  expect_false(is.null(out$res$un_factor))
  d2 <- example_csv("botellas_metanol_dosis.csv")
  s2 <- run_analysis(d2, gr_dose_vars(FALSE), analysis_options(modules = c("oneway", "cor")))
  gr_check_cor(s2, gr_run(s2))
})

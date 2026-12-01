## The reproducible R script of the non-linear curves (rscript_nonlinear.R):
## the Gompertz of each unit over time and the dose–response curves (4PL and
## Monod). The script runs in a SEPARATE R process (gr_run(), helper-guion-r.R)
## and its `resultados` must give the numbers of the app's tables.
##
## Tolerance 1e-6 (relative): the script repeats the same nls() fits from the
## same starts, but it reads the data from a CSV with 15 significant digits,
## and nls() stops at its convergence criterion, not at the exact optimum
## (see the header of rscript_nonlinear.R).

NL_TOL <- 1e-6

gr_check_gompertz <- function(state, out) {
  nx <- state$nonlinear
  gz <- out$res$gompertz
  expect_false(is.null(gz))
  gr_compare(nx$units, gz$unidades, c("Parameter", "Unit"),
             c("Group", "Status", "n_points", "Final", "P", "Rm", "lambda"),
             NL_TOL, what = "units")
  gr_compare(nx$desc, gz$resumen, c("Parameter", "Group", "Term"),
             c("n", "Mean", "SD"), NL_TOL, what = "desc")
  gr_compare(nx$contrasts, gz$contrastes, c("Parameter", "Question", "Contrast"),
             c("Status", "n_a", "n_b", "Estimate", "CI_low", "CI_high", "P_value",
               "P_adj", "P_adjust_method", "m", "Conf_level", "CI_type"),
             NL_TOL, what = "contrasts")
}

gr_check_dose <- function(state, out) {
  nx <- state$nonlinear
  cd <- out$res$curvas_dosis
  expect_false(is.null(cd))
  gr_compare(nx$fits, cd$ajustes, c("Parameter", "Condition"),
             c("Status", "n", "n_doses", "df", "Sigma", "R2", "LOF_p"),
             NL_TOL, what = "fits")
  gr_compare(nx$params, cd$parametros, c("Parameter", "Condition", "Term"),
             c("Estimate", "SE", "CI_low", "CI_high", "CI_method", "Conf_level"),
             NL_TOL, what = "params")
  if (!is.null(nx$contrasts)) {
    gr_compare(nx$contrasts, cd$contrastes, c("Parameter", "Question", "Contrast"),
               c("Status", "Estimate", "F", "df", "P_value", "P_adj",
                 "P_adjust_method", "m", "Conf_level", "CI_type", "CI_method",
                 "CI_low", "CI_high"), NL_TOL, what = "contrasts")
  } else expect_null(cd$contrastes)
}

GZ_RESP <- "CH4 acumulado (mL/g SV)"
gz_vars <- function(resp = GZ_RESP) {
  list(responses = resp, group = "sustrato", id_col = "botella", unit_class = "curves")
}

test_that("Gompertz of each unit: the script gives the app's units, means and contrasts", {
  s <- run_analysis(example_csv("bmp_cinetica.csv"), gz_vars(),
                    analysis_options(curve_model = "gompertz"))
  expect_identical(s$nonlinear$kind, "gompertz")
  out <- gr_run(s)
  gr_check_gompertz(s, out)
  # the time Numora computed travels in the CSV; the dose section is not written
  expect_true(any(grepl(RSCRIPT_TIME_COL, out$text, fixed = TRUE)))
  expect_null(out$res$curvas_dosis)
  expect_false(any(grepl("library(", out$text, fixed = TRUE) |
                     grepl("require(", out$text, fixed = TRUE)))
  cov <- rscript_coverage_text(s, "en")
  expect_true(tr("rs_sec_gompertz", "en") %in% cov$covered)
  expect_true(tr("rs_lim_gompertz", "en") %in% cov$uncovered)
  expect_false(any(grepl("nonlinear", cov$uncovered, fixed = TRUE)))
})

test_that("Gompertz: units that do not produce, three groups, two families and the control", {
  b <- example_csv("bmp_cinetica.csv")
  inh <- b[b$sustrato == "lodo", ]
  inh$sustrato <- "inhibido"
  inh$botella <- sub("^L", "I", inh$botella)
  inh[[GZ_RESP]] <- inh[[GZ_RESP]] * 0.01
  d <- rbind(b, inh)
  # a second response, in the exploratory family
  d[["H2 acumulado (mL/g SV)"]] <- round(d[[GZ_RESP]] * 0.3 + (seq_len(nrow(d)) %% 3), 2)
  o <- analysis_options(curve_model = "gompertz")
  o$roles <- list(`H2 acumulado (mL/g SV)` = "exploratory")
  o$comparisons <- "control"
  o$reference_level <- "lodo"
  s <- run_analysis(d, gz_vars(c(GZ_RESP, "H2 acumulado (mL/g SV)")), o)
  nx <- s$nonlinear
  expect_true(any(nx$units$Status == "no_production"))
  expect_true(length(unique(nx$contrasts$Family)) == 2)
  gr_check_gompertz(s, gr_run(s))
})

test_that("4PL by condition: the script gives the app's parameters, fits and EC50 ratio", {
  v <- list(responses = "CH4 producido (mL)", group = "amonio (g N/L)", dose = TRUE,
            factor2 = "inóculo", id_col = "botella", dose_model = "4pl")
  s <- run_analysis(example_csv("ensayo_inhibicion.csv"), v, analysis_options())
  expect_identical(s$nonlinear$model, "4pl")
  expect_false(is.null(s$nonlinear$contrasts))
  out <- gr_run(s)
  gr_check_dose(s, out)
  expect_true(any(grepl(RSCRIPT_DOSE_COL, out$text, fixed = TRUE)))
  expect_null(out$res$gompertz)
  cov <- rscript_coverage_text(s, "es")
  expect_true(tr("rs_sec_nonlinear_dose", "es") %in% cov$covered)
  # one curve, without conditions
  v$factor2 <- NULL
  e <- example_csv("ensayo_inhibicion.csv")
  s1 <- run_analysis(e[e[["inóculo"]] == "inóculo A", ], v, analysis_options())
  expect_null(s1$nonlinear$contrasts)
  gr_check_dose(s1, gr_run(s1))
})

test_that("Monod with three conditions and two families: mu_max and Ks compared", {
  set.seed(11)
  S <- rep(c(0.25, 0.5, 1, 2, 4, 8), each = 3)
  cnd <- rep(c("C1", "C2", "C3"), each = length(S))
  ks <- c(C1 = 1, C2 = 2, C3 = 1.2)[cnd]
  mu <- c(C1 = 0.8, C2 = 0.8, C3 = 1.1)[cnd]
  d <- data.frame(id = sprintf("u%02d", seq_along(cnd)), cond = cnd, S = rep(S, 3),
                  stringsAsFactors = FALSE)
  d$mu1 <- round(mu * d$S / (ks + d$S) + stats::rnorm(nrow(d), 0, 0.02), 4)
  d$mu2 <- round(0.5 * mu * d$S / (2 * ks + d$S) + stats::rnorm(nrow(d), 0, 0.02), 4)
  o <- analysis_options()
  o$roles <- list(mu2 = "exploratory")
  v <- list(responses = c("mu1", "mu2"), group = "S", dose = TRUE, factor2 = "cond",
            id_col = "id", dose_model = "monod")
  s <- run_analysis(d, v, o)
  expect_identical(s$nonlinear$model, "monod")
  expect_setequal(unique(s$nonlinear$contrasts$Question), c("mumax", "ks"))
  gr_check_dose(s, gr_run(s))
})

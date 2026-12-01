## ---------------------------------------------------------------------------
## test-guion-r-modelos-lineales.R -- the reproducible R script of the analyses of tanda 2b
## (rscript_t2b.R): ANCOVA, multiple regression and three factors.
##
## The script and the analysed data are written to a temporary folder and the
## script runs in a SEPARATE R process (helper-guion-r.R); its `resultados`
## must give the numbers of the app's tables to 1e-8, the p of the wild
## bootstrap of the parallel slopes included (same seed, same calls).
## ---------------------------------------------------------------------------

gr_t2b_example <- function() example_csv("bmp_inoculo_covariable.csv")
GR_T2B_Y <- "BMP (NmL CH4/g SV)"
GR_T2B_X <- "inoculo (g SV)"
gr_t2b_vars <- function(...) {
  utils::modifyList(list(responses = GR_T2B_Y, group = "sustrato", id_col = "botella"),
                    list(...))
}

#' Groups with different slopes and variances, and a second response.
gr_t2b_sim <- function(seed = 7, n = 7, slopes = c(0, 5, 10), sd = c(0.3, 0.6, 1.2)) {
  set.seed(seed)
  g <- rep(c("C", "T1", "T2"), each = n)
  d <- data.frame(id = paste0("u", seq_along(g)), g = g,
                  f2 = rep(c("a", "b"), length.out = 3 * n),
                  x = round(stats::runif(3 * n, 1, 3), 3), stringsAsFactors = FALSE)
  k <- match(d$g, c("C", "T1", "T2"))
  d$y <- round(2 + slopes[k] * d$x + (d$g == "T1") + stats::rnorm(3 * n, 0, sd[k]), 4)
  d$y2 <- round(d$y + stats::rnorm(3 * n), 4)
  d
}

gr_check_ancova <- function(state, out, tol = 1e-8) {
  x <- state$t2b
  a <- out$res$ancova
  expect_false(is.null(a))
  gr_compare(x$terms, a$terminos, c("Parameter", "Term_key"),
             c("Term", "Df", "Df_res", "F_value", "P_value", "Test_type", "F_classical",
               "P_classical", "P_adj", "P_adjust_method", "m"), tol, what = "terms")
  gr_compare(x$slopes, a$pendientes, c("Parameter", "Covariate"),
             c("Slope", "SE", "df", "CI_low", "CI_high", "P_value"), tol, what = "slopes")
  gr_compare(x$parallel, a$paralelas, "Parameter",
             c("F_value", "Df", "Df_res", "P_value", "Test_type", "B", "F_classical",
               "P_classical"), tol, what = "parallel")
  gr_compare(x$group_slopes, a$pendientes_grupo, c("Parameter", "Covariate", "Group"),
             "Slope", tol, what = "group slopes")
  gr_compare(x$means, a$medias, c("Parameter", "Group"),
             c("n", "Mean", "SD", "Adj_mean", "SE", "df", "CI_low", "CI_high"), tol,
             what = "means")
  gr_compare(x$contrasts, a$contrastes, c("Parameter", "Contrast"),
             c("Estimate", "SE", "df", "t", "P_value", "Test_type", "P_adj",
               "P_adjust_method", "m", "Conf_level", "CI_type", "CI_low", "CI_high"),
             tol, what = "contrasts")
  if (!is.null(x$at)) {
    gr_compare(x$at, a$en_valores, c("Parameter", "At", "Contrast"),
               c("Estimate", "SE", "df", "P_value", "Outside", "P_adj", "m", "Conf_level",
                 "CI_low", "CI_high"), tol, what = "at")
  } else expect_null(a$en_valores)
  gr_compare(x$model[x$model$Status == "ok", ], a$modelo, "Parameter",
             c("N", "Df_res", "Sigma", "R2", "Robust"), tol, what = "model")
}

gr_check_regression <- function(state, out, tol = 1e-8) {
  x <- state$t2b
  r <- out$res$regresion
  expect_false(is.null(r))
  gr_compare(x$terms, r$terminos, c("Parameter", "Term_key"),
             c("Term", "Df", "Df_res", "F_value", "P_value", "VIF", "P_adj",
               "P_adjust_method", "m"), tol, what = "terms")
  gr_compare(x$coefs, r$coeficientes, c("Parameter", "Term", "Level"),
             c("Estimate", "SE", "t", "df", "P_value", "Std_scale", "Conf_level", "CI_type",
               "P_adj", "P_adjust_method", "CI_low", "CI_high", "Std_estimate", "Std_low",
               "Std_high"), tol, what = "coefficients")
  gr_compare(x$model[x$model$Status == "ok", ], r$modelo, "Parameter",
             c("N", "Params", "Df_res", "R2", "R2_adj", "F_value", "Df1", "Df2", "P_value",
               "Sigma"), tol, what = "model")
}

gr_check_threeway <- function(state, out, tol = 1e-8) {
  x <- state$t2b
  r <- out$res$tres_factores
  expect_false(is.null(r))
  gr_compare(x$table, r$terminos, c("Parameter", "Term_key"),
             c("Term", "Df", "Df_res", "F_value", "P_value", "Test_type", "Test_reason",
               "F_classical", "P_classical", "P_adj", "P_adjust_method", "m"), tol,
             what = "terms")
  gr_compare(x$marginal, r$marginales, c("Parameter", "Factor", "Level"),
             c("Mean", "SE", "CI_low", "CI_high"), tol, what = "marginal means")
  gr_compare(x$contrasts, r$contrastes, c("Parameter", "Factor", "Contrast"),
             c("Estimate", "SE", "df", "t", "P_value", "CI_low", "CI_high", "P_adj",
               "Family_size"), tol, what = "contrasts")
}

## --- ANCOVA ---------------------------------------------------------------------------

test_that("ANCOVA, every pair: HTZ terms, HC2 pairs and the wild bootstrap of the parallel slopes", {
  s <- run_analysis(gr_t2b_example(), gr_t2b_vars(covariates = GR_T2B_X, lm_kind = "ancova"),
                    analysis_options())
  expect_identical(s$t2b$kind, "ancova")
  expect_identical(unique(s$t2b$parallel$Test_type), "wild_bootstrap")
  out <- gr_run(s)
  gr_check_ancova(s, out)
  # only its section, and it says what it does not redo
  expect_identical(names(out$res), "ancova")
  expect_true(any(grepl("Johnson-Neyman", out$text, fixed = TRUE)))
  expect_false(any(grepl("library(", out$text, fixed = TRUE) |
                     grepl("require(", out$text, fixed = TRUE)))
  cov <- rscript_coverage_text(s, "en")
  expect_true(tr("rs_sec_ancova", "en") %in% cov$covered)
  expect_true(tr("rs_lim_anc_jn", "en") %in% cov$uncovered)
})

test_that("ANCOVA against the control, two responses in a family, slopes that differ", {
  d <- gr_t2b_sim()
  o <- analysis_options()
  o$comparisons <- "control"
  o$reference_level <- "T1"
  o$t2b <- list(at = c(1.5, 2.5))
  v <- list(responses = c("y", "y2"), group = "g", id_col = "id", covariates = "x",
            lm_kind = "ancova")
  s <- run_analysis(d, v, o)
  expect_identical(s$t2b$levels[1], "T1")
  expect_equal(nrow(s$t2b$contrasts), 4)
  expect_true(any(s$t2b$parallel$P_value < 0.05))
  expect_identical(sort(unique(s$t2b$at$At)), c(1.5, 2.5))
  gr_check_ancova(s, gr_run(s))
  # the second response exploratory: BH and the FCR interval
  o$roles <- list(y2 = "exploratory")
  o$comparisons <- "all"
  o$t2b <- NULL
  s2 <- run_analysis(d, v, o)
  gr_check_ancova(s2, gr_run(s2))
})

test_that("ANCOVA with two factors and two covariates", {
  d <- gr_t2b_sim(seed = 11, n = 8)
  d$x2 <- round(stats::runif(nrow(d), 0, 1), 3)
  v <- list(responses = "y", group = "g", factor2 = "f2", id_col = "id",
            covariates = c("x", "x2"), lm_kind = "ancova")
  s <- run_analysis(d, v, analysis_options())
  expect_setequal(s$t2b$terms$Term_key, c("main1", "main2", "interaction", "cov1", "cov2"))
  expect_null(s$t2b$at)
  gr_check_ancova(s, gr_run(s))
  # one covariate with the second factor: the comparisons at the quartiles
  v$covariates <- "x"
  s1 <- run_analysis(d, v, analysis_options())
  expect_false(is.null(s1$t2b$at))
  gr_check_ancova(s1, gr_run(s1))
})

## --- Multiple regression -----------------------------------------------------------------

test_that("multiple regression with the factors of the design: terms, coefficients, VIF", {
  s <- run_analysis(gr_t2b_example(),
                    gr_t2b_vars(covariates = c(GR_T2B_X, "AGV inicial (mg/L)"),
                                lm_kind = "regression", reg_factors = TRUE),
                    analysis_options(t2b = list(standardize = TRUE)))
  expect_identical(s$t2b$kind, "regression")
  out <- gr_run(s)
  gr_check_regression(s, out)
  expect_identical(names(out$res), "regresion")
})

test_that("multiple regression without factors, two responses, one exploratory", {
  d <- gr_t2b_sim(seed = 5, n = 8)
  d$x2 <- round(d$x^2 + stats::rnorm(nrow(d), 0, 0.5), 3)
  o <- analysis_options()
  o$roles <- list(y2 = "exploratory")
  v <- list(responses = c("y", "y2"), group = "g", factor2 = "f2", id_col = "id",
            covariates = c("x", "x2"), lm_kind = "regression", reg_factors = FALSE)
  s <- run_analysis(d, v, o)
  gr_check_regression(s, gr_run(s))
  # with both factors, the primary family of one response
  v$reg_factors <- TRUE
  s2 <- run_analysis(d, v, analysis_options())
  expect_true(any(nzchar(s2$t2b$coefs$Level)))
  gr_check_regression(s2, gr_run(s2))
})

## --- Three factors -----------------------------------------------------------------------

test_that("three factors, two units per cell: the classical type III F", {
  s <- run_analysis(gr_t2b_example(),
                    gr_t2b_vars(factor2 = "temperatura", factor3 = "pretratamiento"),
                    analysis_options())
  expect_identical(s$t2b$kind, "threeway")
  expect_identical(unique(s$t2b$table$Test_reason), "pairs")
  out <- gr_run(s)
  gr_check_threeway(s, out)
  expect_identical(names(out$res), "tres_factores")
})

test_that("three factors: Welch-James with three units per cell, and the reduced model", {
  set.seed(21)
  g <- expand.grid(A = c("a1", "a2", "a3"), B = c("b1", "b2"), C = c("c1", "c2"),
                   r = 1:3, stringsAsFactors = FALSE)
  g$id <- paste0("u", seq_len(nrow(g)))
  g$y <- round(10 + (g$A == "a2") * 2 + (g$B == "b2") + stats::rnorm(nrow(g), 0,
                                                                       ifelse(g$C == "c1", 1, 2)), 4)
  g$y2 <- round(g$y + stats::rnorm(nrow(g)), 4)
  o <- analysis_options()
  o$reference_level <- "a2"
  v <- list(responses = c("y", "y2"), group = "A", factor2 = "B", factor3 = "C",
            id_col = "id")
  s <- run_analysis(g, v, o)
  expect_identical(unique(s$t2b$table$Test_type), "welch_james")
  gr_check_threeway(s, gr_run(s))
  # one unit per cell of a 2 x 2 x 3: the three-factor interaction left out
  g1 <- g[g$r == 1 & g$A != "a3", ]
  s1 <- run_analysis(g1, list(responses = "y", group = "B", factor2 = "C", factor3 = "A",
                              id_col = "id"), analysis_options())
  expect_true(isTRUE(s1$t2b$model$Reduced))
  expect_identical(unique(s1$t2b$table$Test_reason), "reduced")
  gr_check_threeway(s1, gr_run(s1))
})

## Numora tanda 4 (N15): the reproducible R script of Export.
##
## For each design the script and the analysed data are written to a temporary
## folder and the script runs in a SEPARATE R process (Rscript --vanilla), with
## no Numora loaded; its `resultados` must give the numbers of the app's tables:
## estimate, interval, level, p and adjusted p.

## The helpers that write, run and compare the script are in helper-guion-r.R.

gr_check_oneway <- function(state, out, tol = 1e-8) {
  ow <- state$oneway
  uf <- out$res$un_factor
  na_ok <- if (identical(ow$estimand, "rank")) c("CI_low", "CI_high") else character(0)
  gr_compare(ow$global, uf$global, "Parameter",
             c("Test", "k", "N", "Statistic", "df1", "df2", "P_value", "Estimate",
               "CI_low", "CI_high", "Conf_level", "P_adj", "Family_size",
               "P_adjust_method"), tol, na_ok, "global")
  if (!is.null(ow$posthoc_all)) {
    gr_compare(ow$posthoc_all, uf$pares, c("Parameter", "Contrast"),
               c("Estimate", "CI_low", "CI_high", "Statistic", "df", "P_adjusted",
                 "Method"), tol, na_ok, "pairs")
  } else expect_null(uf$pares)
  if (!is.null(ow$control)) {
    gr_compare(ow$control, uf$control, c("Parameter", "Contrast"),
               c("Estimate", "CI_low", "CI_high", "Conf_level", "P_value",
                 "P_adjusted"), tol, character(0), "control")
  } else expect_null(uf$control)
}

bmp <- function() example_csv("bmp.csv")
BMP_RESP <- c("BMP (NmL CH4/g SV)", "k (1/d)", "eliminacion SV (%)")

test_that("one factor, means (Welch ANOVA, Games-Howell): the script gives the app's numbers", {
  s <- run_analysis(bmp(), gr_vars(BMP_RESP[1:2], "material", "botella"),
                    analysis_options())
  out <- gr_run(s)
  gr_check_oneway(s, out)
  # the script says what it is and what it does not redo
  expect_true(any(grepl(paste0("Numora ", APP_VERSION), out$text, fixed = TRUE)))
  expect_true(any(grepl("^semilla <- 1234 ", out$text)))
  expect_true(any(grepl("NO rehace", out$text, fixed = TRUE)))
  expect_false(any(grepl("library(", out$text, fixed = TRUE) |
                    grepl("require(", out$text, fixed = TRUE)))
  expect_false(any(grepl("numora", out$text[grepl("source\\(", out$text)])))
})

test_that("one factor, two groups: the family-level interval (Holm and BH) is redone", {
  d <- bmp()
  lv <- unique(d$material)
  d <- d[d$material %in% lv[1:2], ]
  o <- analysis_options()
  o$roles <- list(`eliminacion SV (%)` = "exploratory")
  s <- run_analysis(d, gr_vars(BMP_RESP, "material", "botella"), o)
  expect_true(any(!is.na(s$oneway$global$CI_type)))
  gr_check_oneway(s, gr_run(s))
})

test_that("one factor, trimmed means and ranks", {
  for (est in c("trimmed", "rank")) {
    s <- run_analysis(bmp(), gr_vars(BMP_RESP[1:2], "material", "botella"),
                      analysis_options(estimand = est))
    gr_check_oneway(s, gr_run(s))
  }
  d <- bmp(); lv <- unique(d$material)
  s <- run_analysis(d[d$material %in% lv[1:2], ],
                    gr_vars(BMP_RESP, "material", "botella"),
                    analysis_options(estimand = "rank"))
  gr_check_oneway(s, gr_run(s))
})

test_that("one factor, each treatment against the control", {
  d <- bmp()
  ref <- unique(d$material)[1]
  o <- analysis_options()
  o$comparisons <- "control"
  o$reference_level <- ref
  s <- run_analysis(d, gr_vars(BMP_RESP[1:2], "material", "botella"), o)
  expect_false(is.null(s$oneway$control))
  gr_check_oneway(s, gr_run(s))
})

test_that("two factors: Welch-James terms, simple effects and interaction contrasts", {
  d <- example_csv("bmp_tres_inoculos.csv")
  o <- analysis_options()
  o$modules <- c(o$modules, "twoway")
  s <- run_analysis(d, gr_vars("BMP (NmL CH4/g SV)", "inoculo", "botella",
                               factor2 = "sustrato"), o)
  expect_false(is.null(s$twoway$table))
  out <- gr_run(s)
  gr_check_oneway(s, out)
  df <- out$res$dos_factores
  gr_compare(s$twoway$table, df$terminos, c("Parameter", "Term_key"),
             c("Df", "Df_res", "F_value", "P_value", "Test_type", "P_adj"),
             what = "terms")
  gr_compare(s$twoway$contrasts, df$contrastes, c("Parameter", "Family", "At", "Contrast"),
             c("Estimate", "SE", "df", "CI_low", "CI_high", "P_value", "P_adj"),
             what = "contrasts")
  # with a cell of one unit: the classical F
  d1 <- d[!duplicated(paste(d$inoculo, d$sustrato)) |
            !(d$inoculo == d$inoculo[1] & d$sustrato == d$sustrato[1]), ]
  s1 <- run_analysis(d1, gr_vars("BMP (NmL CH4/g SV)", "inoculo", "botella",
                                 factor2 = "sustrato"), o)
  expect_identical(unique(s1$twoway$table$Test_type), "classical")
  gr_compare(s1$twoway$table, gr_run(s1)$res$dos_factores$terminos,
             c("Parameter", "Term_key"), c("F_value", "P_value", "P_adj"),
             what = "classical")
  # two responses of the same family: the contrasts corrected across them (NA-5)
  d2 <- d
  set.seed(3)
  d2[["BMP 2"]] <- d2[["BMP (NmL CH4/g SV)"]] + stats::rnorm(nrow(d2), 0, 20)
  s2 <- run_analysis(d2, gr_vars(c("BMP (NmL CH4/g SV)", "BMP 2"), "inoculo", "botella",
                                 factor2 = "sustrato"), o)
  expect_true(all(s2$twoway$contrasts$Family_responses == 2L))
  gr_compare(s2$twoway$contrasts, gr_run(s2)$res$dos_factores$contrastes,
             c("Parameter", "Family", "At", "Contrast"),
             c("Estimate", "P_value", "CI_low", "CI_high", "P_adj", "Family_size", "P_adjust_method"),
             what = "contrasts of two responses")
})

test_that("the same units under several conditions (paired), every estimand and the log scale", {
  d <- example_csv("reactores_antes_despues.csv")
  v <- gr_vars(c("CH4 en el biogás (%)", "productividad de CH4 (L/L·d)"),
               "condición", "reactor", unit_class = "paired")
  for (est in c("mean", "trimmed", "rank")) {
    s <- run_analysis(d, v, analysis_options(estimand = est))
    expect_false(is.null(s$paired))
    out <- gr_run(s)
    gr_compare(s$paired$contrasts, out$res$pareado$contrastes,
               c("Parameter", "Contrast"),
               c("n_pairs", "Estimate", "P_value", "P_adj", "CI_low", "CI_high",
                 "Conf_level"), what = paste("paired", est))
  }
  o <- analysis_options(); o$paired_scale <- "log"
  s <- run_analysis(d, v, o)
  gr_compare(s$paired$contrasts, gr_run(s)$res$pareado$contrastes,
             c("Parameter", "Contrast"),
             c("Estimate", "P_value", "P_adj", "CI_low", "CI_high"), what = "paired log")
})

test_that("curves of several units over time (mixed model with nlme)", {
  d <- example_csv("reactores_curvas.csv")
  v <- gr_vars(c("rendimiento de CH4 (mL/g SV)", "pH"), "condición", "reactor",
               unit_class = "curves")
  s <- run_analysis(d, v, analysis_options())
  expect_false(is.null(s$curves))
  out <- gr_run(s)
  gr_compare(s$curves$contrasts, out$res$curvas$contrastes,
             c("Parameter", "Question", "Contrast"),
             c("Method", "Estimate", "P_value", "P_adj", "CI_low", "CI_high",
               "Conf_level"), tol = 1e-6, what = "curves")
})

test_that("what the script does not redo is listed, and a new section registers itself", {
  s <- run_analysis(bmp(), gr_vars(BMP_RESP[1:2], "material", "botella"),
                    analysis_options())
  cv <- rscript_coverage(s)
  expect_true(length(cv$covered) >= 1)
  expect_true(any(grepl("sensibilidad", cv$uncovered)))
  # a section registered by another file appears in the script
  old <- .rscript_env$sections
  on.exit(.rscript_env$sections <- old)
  rscript_helper("hola_prueba", "hola_prueba <- function() 42")
  rscript_register("prueba", covers = "independence", title = "Prueba",
                   code = function(state) "resultados$prueba <- list(x = data.frame(v = hola_prueba()))",
                   helpers = "hola_prueba", order = 99)
  txt <- rscript_build(s)
  expect_true(any(grepl("hola_prueba <- function", txt, fixed = TRUE)))
  expect_false(any(grepl("autocorrelación de orden 1", txt, fixed = TRUE)))
  expect_identical(gr_run(s)$res$prueba$x$v, 42)
})

## --- Un salto de línea en el nombre de una columna (NC-2) ----------------------------

test_that("a line break in a column name never reaches the R script as code (NC-2)", {
  f <- csv_of(c("\"Trat\namiento\";\"CH4\r\n(mL)\"", "A;1,5", "A;2,5", "B;3,5", "B;4,5", "C;5,5", "C;6,5"))
  r <- read_dataset(f)
  expect_identical(names(r), c("Trat amiento", "CH4 (mL)"))
  expect_identical(clean_column_names(c("a\tb", " c\r\n d ", "e")), c("a b", "c d", "e"))
  set.seed(2)
  d <- data.frame(g = rep(c("A", "B", "C"), each = 4), y = stats::rnorm(12))
  names(d)[1] <- "g\nstop('inyectado')"
  st <- run_analysis(d, one_way_vars(group = names(d)[1]))
  txt <- rscript_build(st)
  expect_false(any(grepl("^stop\\('inyectado'\\)", txt)))
  expect_true(any(grepl("frente a «g stop('inyectado')»", txt, fixed = TRUE)))
})


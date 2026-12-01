## ---------------------------------------------------------------------------
## test-guion-r-categorical.R -- the reproducible R script of categorical,
## binomial and count responses (rscript_categorical.R; tanda 2a, N17).
##
## For each type of response the script and the analysed data are written to a
## temporary folder and the script runs in a SEPARATE R process (gr_run(),
## helper-guion-r.R); its `resultados$categorica` must give the numbers of
## state$categorical: global test, pairs (estimate, interval, p, adjusted p,
## method) and the description of each condition.
## ---------------------------------------------------------------------------

gr_check_categorical <- function(state, out, tol = 1e-8) {
  cx <- state$categorical
  sc <- out$res$categorica
  expect_false(is.null(sc))
  gr_compare(cx$global, sc$global, "Parameter",
             c("Model", "Test", "Statistic", "df1", "df2", "P_value", "P_chisq",
               "P_fisher", "Min_expected", "N_small", "N_cells", "Effect", "N",
               "Dispersion", "Dispersion_p", "Quasi", "Event", "Family", "P_adj",
               "P_adjust_method", "m"), tol, what = "global")
  if (!is.null(cx$contrasts)) {
    gr_compare(cx$contrasts, sc$pares, c("Parameter", "Contrast"),
               c("Group_a", "Group_b", "n_a", "n_b", "Measure", "Estimate", "CI_low",
                 "CI_high", "P_value", "Test", "Status", "Min_expected", "OR", "OR_low",
                 "OR_high", "RR", "RR_low", "RR_high", "Family", "P_adj",
                 "P_adjust_method", "m", "Conf_level", "CI_type"), tol, what = "pairs")
  } else expect_null(sc$pares)
  key <- c("Parameter", "Group", if ("Category" %in% names(cx$desc)) "Category")
  gr_compare(cx$desc, sc$descriptiva, key,
             setdiff(names(cx$desc), key), tol, what = "desc")
  # the script names what it does and uses no package beyond base R and stats
  expect_true(any(grepl("RESPUESTAS CATEGÓRICAS", out$text, fixed = TRUE)))
  expect_false(any(grepl("library(", out$text, fixed = TRUE) |
                    grepl("require(", out$text, fixed = TRUE)))
  expect_false(any(grepl("sin sección en el guion", out$text, fixed = TRUE)))
}

placas <- function() example_csv("placas_fitotoxicidad.csv")
cat_vars <- function(responses, group, type, id_col = NULL, ...) {
  c(list(responses = responses, group = group, id_col = id_col, response_type = type),
    list(...))
}

## --- categorical --------------------------------------------------------------

test_that("categorical, two categories with small counts (Fisher): the script gives the app's numbers", {
  s <- run_analysis(placas(), cat_vars("contaminación", "tratamiento", "categorical",
                                       id_col = "placa"), analysis_options())
  expect_true(any(s$categorical$global$Test %in% "fisher"))
  gr_check_categorical(s, gr_run(s))
})

test_that("categorical, χ² with large counts, several categories and two families", {
  set.seed(11)
  g <- rep(c("control", "A", "B"), each = 40)
  p2 <- c(control = 0.3, A = 0.6, B = 0.45)[g]
  d <- data.frame(
    u = paste0("u", seq_along(g)), g = g,
    crece = ifelse(stats::runif(length(g)) < p2, "sí", "no"),
    color = sample(c("blanco", "verde", "negro"), length(g), replace = TRUE,
                   prob = c(0.5, 0.3, 0.2)),
    stringsAsFactors = FALSE)
  o <- analysis_options()
  o$roles <- list(color = "exploratory")
  s <- run_analysis(d, cat_vars(c("crece", "color"), "g", "categorical", id_col = "u"), o)
  expect_true(all(s$categorical$global$Test == "chisq"))
  gr_check_categorical(s, gr_run(s))
})

test_that("categorical, each condition against the control with the Holm level of the family", {
  d <- placas()
  o <- analysis_options()
  o$comparisons <- "control"
  o$reference_level <- "agua"
  d$crecimiento <- rep(c("no", "sí", "no", "sí", "sí", "sí", "no", "sí"), 4)
  s <- run_analysis(d, cat_vars(c("contaminación", "crecimiento"), "tratamiento",
                                "categorical", id_col = "placa"), o)
  expect_true(any(!is.na(s$categorical$contrasts$CI_type)))
  gr_check_categorical(s, gr_run(s))
})

test_that("the export card names the section and its limits in both languages", {
  s <- run_analysis(placas(), cat_vars("contaminación", "tratamiento", "categorical",
                                       id_col = "placa"), analysis_options())
  sec <- .rscript_env$sections$categorical
  expect_identical(tr("rs_sec_categorical", "es"), sec$title)
  lim <- sec$limits(s)
  expect_true(all(names(lim) %in% names(I18N)))
  for (lang in c("es", "en")) {
    ct <- rscript_coverage_text(s, lang)
    expect_true(tr("rs_sec_categorical", lang) %in% ct$covered)
    expect_true(all(vapply(names(lim), tr, "", lang) %in% ct$uncovered))
  }
})

## --- binomial -----------------------------------------------------------------

test_that("binomial with a column of trials (quasibinomial): the script gives the app's numbers", {
  s <- run_analysis(placas(), cat_vars("germinadas", "tratamiento", "binomial",
                                       id_col = "placa", trials_col = "semillas"),
                    analysis_options())
  gr_check_categorical(s, gr_run(s))
})

test_that("binomial 0/1 without trials, with a block and a condition without events", {
  set.seed(5)
  g <- rep(c("ctl", "x", "y", "z"), each = 8)
  pr <- c(ctl = 0.5, x = 0.8, y = 0.3, z = 0)[g]
  d <- data.frame(u = paste0("u", seq_along(g)), g = g,
                  lote = rep(c("L1", "L2"), 16),
                  y = as.integer(stats::runif(length(g)) < pr),
                  stringsAsFactors = FALSE)
  s <- run_analysis(d, cat_vars("y", "g", "binomial", id_col = "u", block = "lote"),
                    analysis_options())
  expect_true(any(s$categorical$contrasts$Status == "separated"))
  gr_check_categorical(s, gr_run(s))
})

## --- counts -------------------------------------------------------------------

test_that("counts (quasi-Poisson): the script gives the app's numbers", {
  s <- run_analysis(placas(), cat_vars("colonias de hongos", "tratamiento", "count",
                                       id_col = "placa"), analysis_options())
  gr_check_categorical(s, gr_run(s))
})

test_that("counts with exposure, a block, BH in the exploratory family and a condition without events", {
  set.seed(3)
  g <- rep(c("ctl", "a", "b", "c"), each = 6)
  mu <- c(ctl = 10, a = 18, b = 6, c = 0)[g]
  vol <- rep(c(1, 2.5, 0.5), 8)
  d <- data.frame(u = paste0("u", seq_along(g)), g = g, vol = vol,
                  lote = rep(c("L1", "L2", "L3"), each = 2, times = 4),
                  n1 = stats::rpois(length(g), mu * vol),
                  n2 = stats::rnbinom(length(g), size = 4, mu = (mu + 2) * vol),
                  stringsAsFactors = FALSE)
  o <- analysis_options()
  o$roles <- list(n1 = "exploratory", n2 = "exploratory")
  s <- run_analysis(d, cat_vars(c("n1", "n2"), "g", "count", id_col = "u",
                                exposure_col = "vol", block = "lote"), o)
  expect_true(any(s$categorical$contrasts$Status == "separated"))
  expect_true(any(s$categorical$contrasts$P_adjust_method == "BH"))
  gr_check_categorical(s, gr_run(s))
})

test_that("counts that vary less than Poisson keep the Poisson errors (dispersion floored at 1)", {
  d <- data.frame(u = paste0("u", 1:12), g = rep(c("a", "b", "c"), each = 4),
                  y = c(10, 10, 11, 10, 14, 15, 14, 15, 9, 10, 10, 9),
                  stringsAsFactors = FALSE)
  s <- run_analysis(d, cat_vars("y", "g", "count", id_col = "u"), analysis_options())
  expect_lt(s$categorical$global$Dispersion, 1)
  gr_check_categorical(s, gr_run(s))
})

test_that("categorical, a large r × c table: Fisher by Monte Carlo with the seed of Numora", {
  set.seed(2)
  g <- rep(paste0("c", 1:8), each = 30)
  d <- data.frame(u = paste0("u", seq_along(g)), g = g,
                  tipo = sample(paste0("t", 1:8), length(g), replace = TRUE),
                  stringsAsFactors = FALSE)
  s <- run_analysis(d, cat_vars("tipo", "g", "categorical", id_col = "u"),
                    analysis_options(seed = 99))
  expect_identical(s$categorical$global$Test, "fisher_mc")
  out <- gr_run(s)
  expect_true(any(grepl("^semilla <- 99 ", out$text)))
  gr_check_categorical(s, out)
})

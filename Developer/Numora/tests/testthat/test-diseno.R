## The design fixes of the to-do list (Numora A1, A5, A7, B2, B4): the sample size
## counted in units and never in rows, the second factor analysed with the
## two-way model by default, the positive control that is not proposed as the
## reference level, and the analysis panel.
##
## También: la unidad experimental, el tamaño, el equilibrio y la confianza, la
## confianza con dispersiones que crecen (NA-3) y el control de validación
## fuera de las comparaciones (N10).

bottles <- function() {
  read_dataset(file.path(numora_root(), "ejemplos", "bottles_6x5.csv"))
}
unit_vars <- function(response, group, id_col = NULL, unit_class = NULL,
                      factor2 = NULL) {
  list(responses = response, group = group, factor2 = factor2, id_col = id_col,
       order_col = NULL, unit_class = unit_class, censored_na = character(0))
}

# Two crossed factors, five units per cell; "empty" leaves one cell empty.
two_factor_data <- function(empty = FALSE, seed = 3) {
  set.seed(seed)
  d <- expand.grid(rep = 1:5, f = c("x", "y"), g = c("a", "b"),
                   stringsAsFactors = FALSE)
  d$y <- stats::rnorm(nrow(d), 10 + 2 * (d$g == "b") + 3 * (d$f == "y"))
  if (empty) d <- d[!(d$g == "b" & d$f == "y"), ]
  d[c("g", "f", "y")]
}

## --- A1: the N is the number of units, never the number of rows ----------------

test_that("six bottles sampled five times are never analysed as 30 units", {
  d <- bottles()
  st <- detect_unit_structure(d, "botella", "tratamiento")
  expect_identical(st$status, "nested_time")
  expect_identical(st$n_units, 6L)
  expect_identical(st$max_per_unit, 5L)
  # No classification turns the rows into units: the "biological" and
  # "independent" answers used to give N = 30 and a Welch p < 0.001 for the
  # pH. Only the curves are offered (Numora 1.0.1), and they count bottles.
  expect_identical(unit_classes_for(st$status), "curves")
  r <- run_analysis(d, unit_vars("pH", "tratamiento", "botella", "curves"))
  expect_identical(r$curves$fits$n_units, 6L)
  expect_identical(r$curves$fits$df, 4L)
  for (cls in c(list(NULL), as.list(setdiff(UNIT_CLASSES, "curves")))) {
    dec <- unit_decision(st, cls)
    expect_identical(dec$action, "block")
    expect_identical(keys_in(dec$issues), "val_unit_time_course")
    expect_error(run_analysis(d, unit_vars("pH", "tratamiento", "botella", cls)),
                 "time course of a single unit")
  }
  txt <- issue_text(unit_decision(st, "biological")$issues[[1]], "es")
  expect_match(txt, "B1, B2, B3", fixed = TRUE)
  expect_match(txt, "pseudorreplicación", fixed = TRUE)
  expect_match(txt, "construye un valor por unidad", fixed = TRUE)
  expect_match(txt, "«Curvas»", fixed = TRUE)

  # Without the time columns nothing says the rows are a curve; they are still
  # rows of six bottles, and averaged they are six units, not thirty.
  flat <- d[setdiff(names(d), c("fecha", "hora", "tiempo_d"))]
  sf <- detect_unit_structure(flat, "botella", "tratamiento")
  expect_identical(sf$status, "nested")
  expect_false("independent" %in% unit_classes_for(sf$status))
  for (cls in c("technical", "biological")) {
    r <- run_analysis(flat, unit_vars("pH", "tratamiento", "botella", cls))
    expect_identical(r$oneway$global$N, 6L)
    expect_identical(nrow(r$data), 6L)
  }
  expect_error(run_analysis(flat, unit_vars("pH", "tratamiento", "botella",
                                            "independent")))
})

test_that("biological replicates are averaged per identifier and say so", {
  d <- sim_groups(n = c(20, 20))
  d$id <- paste(d$g, rep(1:10, 4))
  st <- detect_unit_structure(d, "id", "g")
  expect_identical(st$n_units, 20L)
  expect_identical(st$n_repeated_units, 20L)
  expect_identical(st$max_per_unit, 2L)
  dec <- unit_decision(st, "biological")
  expect_identical(dec$action, "aggregate")
  expect_identical(dec$issues[[1]]$level, "info")
  expect_match(issue_text(dec$issues[[1]], "en"), "one value per experimental unit",
               fixed = TRUE)

  r <- run_analysis(d, unit_vars("y", "g", "id", "biological"))
  expect_identical(r$oneway$global$N, 20L)
  expect_identical(r$unit$decision$args, list(n_before = 40L, n_after = 20L))
  expect_equal(sort(r$data$y), sort(as.numeric(tapply(d$y, d$id, mean))))
  rat <- Filter(function(n) identical(n$key, "rat_unit_biological"),
                r$oneway$results$y$rationale)
  expect_length(rat, 1)
  expect_match(issue_text(rat[[1]], "en"), "(40 rows, 20 units)", fixed = TRUE)
  expect_match(unit_sentence(r, "es"), "(40 filas, 20 unidades)", fixed = TRUE)
})

test_that("a label reused across conditions is a unit per condition, once", {
  # The numbering starts again in every treatment: one row per label and
  # condition, so each pair is a unit.
  d <- sim_groups(n = c(6, 6))
  d$id <- rep(1:6, 2)
  st <- detect_unit_structure(d, "id", "g")
  expect_identical(st$status, "crossed")
  expect_identical(st$max_per_unit, 1L)
  expect_identical(unit_decision(st, "independent")$action, "warn")
  r <- run_analysis(d, unit_vars("y", "g", "id", "independent"))
  expect_identical(r$oneway$global$N, 12L)

  # The same, with every pair sampled twice: the pairs are six units per
  # group, not twelve, and the override is refused.
  d2 <- rbind(d, d)
  s2 <- detect_unit_structure(d2, "id", "g")
  expect_identical(s2$status, "crossed")
  expect_identical(s2$max_per_unit, 2L)
  expect_identical(s2$n_repeated_units, 12L)
  dec <- unit_decision(s2, "independent")
  expect_identical(dec$action, "block")
  expect_identical(keys_in(dec$issues), "val_unit_override_repeats")
  expect_match(issue_text(dec$issues[[1]], "en"), "up to 2; e.g. 1, 2, 3",
               fixed = TRUE)
  expect_error(run_analysis(d2, unit_vars("y", "g", "id", "independent")),
               "pseudoreplication")
})

test_that("readings of bottles numbered again in every treatment: rename them (F-2)", {
  # F-2 (auditoría del 18-10): Botella 1 to 3 in A and other Botellas 1 to 3
  # in B, three readings each. Neither crossed class is right: the block says
  # how to give every bottle its own label, and pairing warns that it pairs
  # the bottles that share a number.
  set.seed(202)
  d <- data.frame(Tratamiento = rep(c("A", "B"), each = 9),
                  Botella = rep(rep(1:3, each = 3), 2))
  d$y <- 10 + rep(stats::rnorm(6), each = 3) + stats::rnorm(18, 0, 0.2)
  st <- detect_unit_structure(d, "Botella", "Tratamiento")
  expect_identical(st$status, "crossed")
  dec <- unit_decision(st, "independent")
  expect_identical(dec$action, "block")
  expect_match(issue_text(dec$issues[[1]], "es"), "(A1, A2, A3, B1…)", fixed = TRUE)
  expect_match(issue_text(dec$issues[[1]], "en"), "give every unit its own label",
               fixed = TRUE)
  pd <- unit_decision(st, "paired")
  pa <- Filter(function(i) identical(i$key, "val_paired_aggregated"), pd$issues)
  expect_length(pa, 1)
  expect_identical(pa[[1]]$level, "warning")
  expect_match(issue_text(pa[[1]], "es"), "no es un diseño pareado", fixed = TRUE)

  # Renamed, they are six bottles with technical readings: N = 6 and the p of
  # Welch's test on the bottle means.
  d$Botella <- paste0(d$Tratamiento, d$Botella)
  expect_identical(detect_unit_structure(d, "Botella", "Tratamiento")$status, "nested")
  r <- run_analysis(d, unit_vars("y", "Tratamiento", "Botella", "technical"))
  expect_identical(r$oneway$global$N, 6L)
  m <- stats::aggregate(y ~ Tratamiento + Botella, d, mean)
  expect_equal(r$oneway$global$P_value,
               stats::oneway.test(y ~ Tratamiento, m, var.equal = FALSE)$p.value)
})

test_that("the variables step says that repeated identifiers are one unit", {
  d <- sim_groups(n = c(6, 6))
  d$id <- paste(d$g, rep(1:3, 4))
  rv <- shiny::reactiveValues(lang = "es", raw = d, data = d, manifest = NULL,
                              vars = NULL)
  shiny::testServer(mod_variables_server, args = list(rv = rv), {
    session$setInputs(responses = "y", group = "g", factor2 = "", order_col = "",
                      id_col = "id")
    html <- as.character(output$unit$html)
    expect_match(html, "data-i18n=\"unit_nested_not_id\"", fixed = TRUE)
    expect_match(html, "value=\"biological\"", fixed = TRUE)
    expect_no_match(html, "value=\"independent\"", fixed = TRUE)
  })
  for (key in c("val_unit_time_course", "val_unit_override_repeats",
                "unit_nested_not_id", "unit_class_biological_sub",
                "val_unit_biological", "rat_unit_biological")) {
    expect_false(identical(tr(key, "es"), tr(key, "en")), info = key)
  }
  expect_match(tr("vars_id_help", "es"), "nunca el de filas", fixed = TRUE)
})

## --- A5: a second factor is analysed, not pooled ------------------------------

test_that("with a second factor the default is the two-way model", {
  d <- two_factor_data()
  v <- unit_vars("y", "g", factor2 = "f")
  expect_true(twoway_feasible(d, v))
  expect_identical(default_modules(d, v), c("desc", "diag", "twoway"))
  expect_identical(default_modules(d, unit_vars("y", "g")),
                   c("desc", "diag", "oneway"))
  expect_true(is.na(twoway_feasible(d, unit_vars("y", "g"))))

  # The one-way comparison, when asked for, says that it pools the levels.
  iss <- factor2_pooling_issues(d, v, c("desc", "diag", "oneway"))
  expect_identical(keys_in(iss), "val_oneway_pools_factor2")
  expect_identical(iss[[1]]$level, "warning")
  expect_match(issue_text(iss[[1]], "es"), "juntando los de f", fixed = TRUE)
  expect_length(factor2_pooling_issues(d, v, c("desc", "diag", "twoway")), 0)
  expect_length(factor2_pooling_issues(d, unit_vars("y", "g"), "oneway"), 0)

  st <- run_analysis(d, v, analysis_options(modules = default_modules(d, v)))
  expect_false(is.null(st$twoway))
  expect_false("val_oneway_pools_factor2" %in% keys_in(st$issues))
  pooled <- run_analysis(d, v)  # the one-way default of analysis_options()
  expect_true("val_oneway_pools_factor2" %in% keys_in(pooled$issues))
})

test_that("without a possible two-way model, the pooling is said with its reason", {
  d <- two_factor_data(empty = TRUE)
  v <- unit_vars("y", "g", factor2 = "f")
  expect_false(twoway_feasible(d, v))
  expect_identical(default_modules(d, v), c("desc", "diag", "oneway"))
  iss <- factor2_pooling_issues(d, v, default_modules(d, v))
  expect_identical(keys_in(iss),
                   c("val_oneway_pools_factor2_forced", "val_twoway_empty_cell"))
  expect_identical(vapply(iss, `[[`, "", "level"), c("warning", "info"))
  st <- run_analysis(d, v, analysis_options(modules = default_modules(d, v)))
  expect_true(all(c("val_oneway_pools_factor2_forced", "val_twoway_empty_cell") %in%
                    keys_in(st$issues)))
  expect_false(has_errors(st$issues))
})

test_that("the analysis step proposes the two-way model and states what runs", {
  d <- two_factor_data()
  rv <- shiny::reactiveValues(data = d, raw = d, lang = "es", manifest = NULL,
                              vars = unit_vars("y", "g", factor2 = "f"))
  shiny::testServer(mod_analysis_server, args = list(rv = rv), {
    session$flushReact()
    expect_true(twoway_ok())
    # the proposal was made for this second factor
    expect_identical(session$env$modules_proposed, "f TRUE")
    expect_identical(default_modules(analysis_data(), rv$vars),
                     c("desc", "diag", "twoway"))

    # (testServer has no browser to apply the proposal: it is set here)
    session$setInputs(modules = c("desc", "diag", "twoway"), estimand = "mean")
    note <- tr("an_twoway_default", "es", g = "g", f2 = "f")
    expect_match(as.character(output$body$html), note, fixed = TRUE)
    line <- as.character(output$modules_line$html)
    expect_match(line, tr("an_twoway", "es"), fixed = TRUE)
    expect_no_match(line, tr("an_oneway", "es"), fixed = TRUE)
    expect_false("val_oneway_pools_factor2" %in% keys_in(issues()))
    session$setInputs(run = 1)
    expect_false(is.null(rv$results$twoway))

    session$setInputs(modules = c("desc", "diag", "oneway"))
    expect_true("val_oneway_pools_factor2" %in% keys_in(issues()))
    expect_no_match(as.character(output$body$html), note, fixed = TRUE)
    session$setInputs(run = 2)
    expect_true("val_oneway_pools_factor2" %in% keys_in(rv$results$issues))
  })
})

## --- A7: the positive control validates the assay, it is not the reference ----

test_that("an Excel for Numora does not propose its positive control as reference", {
  old <- setwd(numora_root())
  d <- tryCatch(bx_load(file.path("ejemplos", "biotracker_bmp.xlsx")),
                finally = setwd(old))
  m <- bx_manifest(d)
  expect_identical(as.character(m$numora$positive_controls), "Celulosa")
  lv <- levels(as_ordered_factor(d$Tratamiento))
  def <- default_reference(lv, m)
  expect_false(identical(def$level, "Celulosa"))
  expect_identical(def$positive, "Celulosa")

  a <- labelled_bmp()
  def <- default_reference(levels(as_ordered_factor(a$data$Tratamiento)), a$manifest)
  expect_identical(def$level, "Lodo A")
  expect_identical(def$source, "first")
  expect_identical(def$positive, "Celulosa")
})

test_that("the reference falls on the negative control, never on a positive one", {
  # A level named as a positive control is skipped.
  lv <- c("Control positivo", "Control negativo", "Dosis 1")
  expect_identical(looks_like_positive_control(lv), c(TRUE, FALSE, FALSE))
  def <- default_reference(lv)
  expect_identical(def$level, "Control negativo")
  expect_identical(def$source, "name")
  expect_identical(def$positive, "Control positivo")
  expect_identical(default_reference(c("Positive control", "B"))$level, "B")
  # Only positive controls: one of them is still proposed.
  expect_identical(default_reference("Control positivo")$level,
                   "Control positivo")
  # Nothing is added when there is no positive control.
  expect_identical(default_reference(c("Control", "A")),
                   list(level = "Control", source = "name"))
})

test_that("the analysis step compares every pair of a BMP test", {
  a <- labelled_bmp()
  rv <- shiny::reactiveValues(data = a$data, raw = a$data, vars = a$vars,
                              lang = "es", manifest = a$manifest)
  shiny::testServer(mod_analysis_server, args = list(rv = rv), {
    session$flushReact()
    expect_identical(reference_default()$level, "Lodo A")
    # not "name": the observer proposes every pair
    expect_false(identical(reference_default()$source, "name"))
    expect_identical(session$env$proposed, "first Lodo A")
    html <- as.character(output$reference_ui$html)
    expect_match(html, "<option value=\"Lodo A\" selected>", fixed = TRUE)
    expect_match(html, tr("an_reference_positive", "es", levels = "Celulosa"),
                 fixed = TRUE)
    session$setInputs(modules = c("desc", "diag", "oneway"), estimand = "mean",
                      comparisons = "all", run = 1)
    expect_identical(rv$results$options$reference_level, "Lodo A")
    expect_null(rv$results$oneway$control)
    contr <- rv$results$oneway$posthoc_all
    expect_false(is.null(contr))
  })
})

## --- B2 and B4: the analysis panel --------------------------------------------

test_that("the permutation slider has no thousands separator", {
  html <- as.character(mod_analysis_ui("an"))
  slider <- regmatches(html, regexpr("<input[^>]*id=\"an-n_perm\"[^>]*>", html))
  expect_length(slider, 1)
  expect_match(slider, "data-prettify-separator=\"\"", fixed = TRUE)
  expect_match(slider, "data-from=\"4999\"", fixed = TRUE)
  expect_match(slider, "data-max=\"9999\"", fixed = TRUE)
})

test_that("the analysis panel starts with the question and keeps Run in reach", {
  html <- as.character(mod_analysis_ui("an"))
  at <- function(pattern) regexpr(pattern, html, fixed = TRUE)[1]
  question <- at("data-i18n=\"an_question\"")
  estimand <- at("id=\"an-estimand\"")
  modules <- at("id=\"an-modules\"")
  alpha <- at("id=\"an-alpha\"")
  seed <- at("id=\"an-seed\"")
  line <- at("id=\"an-modules_line\"")
  run <- at("id=\"an-run\"")
  expect_true(all(c(question, estimand, modules, alpha, seed, line, run) > 0))
  expect_true(question < estimand && estimand < modules)
  expect_true(modules < alpha && alpha < seed && seed < line && line < run)
  # the modules and the fine settings are folded, closed by default
  expect_match(html, "id=\"an-more\"", fixed = TRUE)
  expect_match(html, "data-value=\"modules\"", fixed = TRUE)
  expect_match(html, "data-value=\"advanced\"", fixed = TRUE)
  expect_no_match(html, "accordion-collapse collapse show", fixed = TRUE)
  # the options and their defaults are the same
  expect_match(html, "value=\"desc\" checked", fixed = TRUE)
  expect_match(html, "value=\"oneway\" checked", fixed = TRUE)
  expect_no_match(html, "value=\"twoway\" checked", fixed = TRUE)
  expect_match(html, "data-from=\"0.05\"", fixed = TRUE)
  expect_identical(tr("an_advanced", "en"), "Advanced options")
})

## --- La unidad experimental, el tamaño, el equilibrio y la confianza -----------------

## The experimental unit, sample size, balance and the confidence grade.

test_that("the structure of the unit identifier is detected", {
  g <- c("a", "a", "b", "b")
  s <- function(id) detect_unit_structure(data.frame(id = id, g = g), "id", "g")$status
  expect_identical(detect_unit_structure(data.frame(g = g), NULL, "g")$status, "no_id")
  expect_identical(s(1:4), "unique")
  expect_identical(s(c(1, 1, 2, 2)), "nested")    # repeated within a condition
  expect_identical(s(c(1, 2, 1, 2)), "crossed")   # the same unit in two conditions
})

## RF-53: the size of a design is its units.
test_that("the figures of step 2 count units when there is an identifier", {
  b <- read_dataset(ej_numora("bottles_6x5.csv"), "bottles_6x5.csv")
  u <- design_units(b, list(id_col = "botella", group = "tratamiento"))
  expect_identical(u$n, 6L); expect_identical(u$rows, 30L)
  expect_identical(u$each, 5L); expect_identical(u$min, 3L)
  expect_null(design_units(b, list(id_col = NULL, group = "tratamiento")))
  expect_null(design_units(b, list(id_col = "", group = "tratamiento")))
  u2 <- design_units(b[-1, ], list(id_col = "botella", group = "tratamiento"))
  expect_identical(u2$each, 0L); expect_identical(u2$rows, 29L)
})

test_that("an identifier left unchosen that repeats within a condition is named in a warning (NA-1, 16-10)", {
  # 3 bottles per treatment, 3 readings of each: 18 rows, 6 units.
  d <- data.frame(Tratamiento = rep(c("A", "B"), each = 9),
                  Botella = rep(paste0("B", 1:6), each = 3),
                  y = c(10, 10.2, 9.9, 12, 12.1, 11.8, 8, 8.3, 8.1,
                        11, 11.2, 10.9, 13, 13.1, 12.8, 9, 9.2, 9.1))
  st <- detect_unit_structure(d, NULL, "Tratamiento")
  expect_identical(st$status, "no_id")
  expect_identical(st$candidates, "Botella")
  iss <- unit_decision(st)$issues
  expect_identical(vapply(iss, function(i) i$key, ""), "val_unit_no_id_candidate")
  expect_identical(iss[[1]]$level, "warning")
  expect_match(issue_text(iss[[1]], "es"), "Botella parece serlo", fixed = TRUE)
  # a label that never repeats within a condition (one row per bottle): the note
  d1 <- d[!duplicated(d$Botella), ]
  st1 <- detect_unit_structure(d1, NULL, "Tratamiento")
  expect_identical(st1$candidates, character(0))
  expect_identical(unit_decision(st1)$issues[[1]]$key, "val_unit_no_id")
  expect_identical(unit_decision(st1)$issues[[1]]$level, "info")
  # with the column chosen, the readings are averaged into 6 units, as before
  expect_identical(detect_unit_structure(d, "Botella", "Tratamiento")$status, "nested")
})

## RF-24: the same thirty rows with names that say nothing.
test_that("an identifier is found by its content when no name says so", {
  b <- read_dataset(ej_numora("bottles_6x5.csv"), "bottles_6x5.csv")
  y <- "CH4 acumulado (mL)"
  d <- b[, c("botella", "tratamiento", "tiempo_d", y)]
  names(d)[c(1, 3)] <- c("nombre", "incubación (d)")
  st <- detect_unit_structure(d, NULL, "tratamiento", skip = y)
  expect_identical(st$candidates, "nombre")
  expect_identical(c(st$cand_rows, st$cand_units), c(30L, 6L))
  s <- run_analysis(d, list(responses = y, group = "tratamiento", factor2 = NULL,
                            id_col = NULL, order_col = NULL, unit_class = NULL))
  expect_true("val_unit_no_id_candidate" %in% vapply(s$issues, function(i) i$key, ""))
  expect_identical(s$oneway$global$Confidence[1], "low")
  # the label as a number, and technical replicates without any time
  d2 <- d; d2$nombre <- match(d$nombre, unique(d$nombre))
  expect_identical(detect_unit_structure(d2, NULL, "tratamiento", skip = y)$candidates, "nombre")
  t3 <- data.frame(trat = rep(c("A", "B"), each = 9), tubo = rep(letters[1:6], each = 3), y = 1:18 / 7)
  expect_identical(detect_unit_structure(t3, NULL, "trat", skip = "y")$candidates, "tubo")
  # columns that are not: a response that repeats, a factor that crosses the
  # condition, a batch with one label per condition, a comment now and then
  f <- data.frame(trat = rep(c("A", "B"), each = 4), conteo = rep(c(5, 6, 9, 10), each = 2),
                  operario = rep(c("x", "z"), 4), lote = rep(c("L1", "L2"), each = 4),
                  nota = c("ojo", NA, NA, NA, "ojo2", NA, NA, NA), y = 1:8 / 3)
  expect_identical(detect_unit_structure(f, NULL, "trat", skip = c("y", "conteo"))$candidates, character(0))
  # none of the examples of the app gets a warning it did not have
  for (n in c("bmp.csv", "placas_fitotoxicidad.csv", "ensayo_inhibicion.csv", "botellas_metanol_dosis.csv",
              "bmp_codigestion.csv", "bmp_inoculo_covariable.csv", "bmp_tres_inoculos.csv")) {
    e <- read_dataset(ej_numora(n), n)
    for (g in group_candidates(e)) {
      num <- names(e)[vapply(e, is.numeric, NA)]
      expect_identical(content_id_candidates(e, g, num), character(0))
    }
  }
})

test_that("the unchosen identifier reaches the result, the methods and the confidence (F-1, 18-10)", {
  # 3 treatments x 3 bottles x 3 readings, labels B1...B9, no identifier chosen
  set.seed(101)
  ub <- rnorm(9, 0, 1)[rep(1:9, each = 3)]
  d <- data.frame(Tratamiento = rep(c("A", "B", "C"), each = 9),
                  Botella = rep(paste0("B", 1:9), each = 3),
                  y = 10 + ub + rnorm(27, 0, 0.2))
  st <- detect_unit_structure(d, NULL, "Tratamiento")
  expect_identical(c(st$cand_rows, st$cand_units), c(27L, 9L))
  txt <- issue_text(unit_decision(st)$issues[[1]], "es")
  expect_match(txt, "27 filas en vez de las 9 unidades que da Botella", fixed = TRUE)
  expect_match(issue_text(unit_decision(st)$issues[[1]], "en"), "27 rows instead of the 9 units that Botella gives", fixed = TRUE)
  s <- run_analysis(d, list(responses = "y", group = "Tratamiento", factor2 = NULL,
                            id_col = NULL, order_col = NULL, unit_class = NULL))
  expect_true("val_unit_no_id_candidate" %in% vapply(s$issues, function(i) i$key, ""))
  expect_true(any(grepl("conf_pseudoreplication", unlist(s$oneway$global$Confidence_reasons), fixed = TRUE)))
  expect_identical(s$oneway$global$Confidence[1], "low")
  m <- unit_sentence(s, "es")
  expect_match(m, "aunque Botella parecía serlo: con Botella habría 9 unidades", fixed = TRUE)
  expect_match(m, "(27 filas)", fixed = TRUE)
  expect_match(unit_sentence(s, "en"), "with Botella there would be 9 units", fixed = TRUE)
  # with the column chosen as technical replicates, 9 units and no warning
  s2 <- run_analysis(d, list(responses = "y", group = "Tratamiento", factor2 = NULL,
                             id_col = "Botella", order_col = NULL, unit_class = "technical"))
  expect_identical(s2$oneway$global$N[1], 9L)
  expect_false("val_unit_no_id_candidate" %in% vapply(s2$issues, function(i) i$key, ""))
  expect_false(any(grepl("conf_pseudoreplication", unlist(s2$oneway$global$Confidence_reasons), fixed = TRUE)))
  # a label that never repeats within a condition: no warning, as before
  s3 <- run_analysis(d[!duplicated(d$Botella), ], list(responses = "y", group = "Tratamiento", factor2 = NULL,
                                                       id_col = NULL, order_col = NULL, unit_class = NULL))
  expect_false("val_unit_no_id_candidate" %in% vapply(s3$issues, function(i) i$key, ""))
  expect_identical(unit_sentence(s3, "es"), tr("meth_unit_no_id", "es"))
})

test_that("unclassified or repeated-measures repetition blocks the analysis", {
  g <- c("a", "a", "b", "b")
  nested  <- detect_unit_structure(data.frame(id = c(1, 1, 2, 2), g = g), "id", "g")
  crossed <- detect_unit_structure(data.frame(id = c(1, 2, 1, 2), g = g), "id", "g")
  expect_identical(unit_decision(nested, NULL)$action, "block")
  expect_identical(unit_decision(nested, "repeated")$action, "block")
  expect_identical(unit_decision(nested, "technical")$action, "aggregate")
  # Biological replicates of an identified unit are averaged like technical
  # ones (the N is the number of identifiers), and rows that repeat within one
  # condition are never counted as separate units (to-do A1).
  expect_identical(unit_decision(nested, "biological")$action, "aggregate")
  expect_identical(unit_decision(nested, "independent")$action, "block")
  # the same unit under two conditions cannot be averaged or called a replicate
  expect_identical(unit_decision(crossed, NULL)$action, "block")
  expect_identical(unit_decision(crossed, "technical")$action, "block")
  expect_identical(unit_decision(crossed, "independent")$action, "warn")
})

test_that("run_analysis refuses repeated identifiers that were not classified", {
  d <- sim_groups(n = c(6, 6))
  d$id <- rep(1:6, 2)  # every unit in both groups
  expect_error(run_analysis(d, one_way_vars(id_col = "id")))
  # since 3.0.0 the same units under both conditions are analysed paired (the
  # old class "repeated" of a crossed identifier reads as "paired")
  st <- run_analysis(d, one_way_vars(id_col = "id", unit_class = "repeated"))
  expect_identical(st$unit$decision$action, "paired")
  expect_false(is.null(st$paired))
})

test_that("technical replicates are averaged into one value per unit", {
  d <- sim_groups(n = c(12, 12))
  d$id <- paste(d$g, rep(1:4, 6))  # three replicates of four units per group
  st <- run_analysis(d, one_way_vars(id_col = "id", unit_class = "technical"))
  expect_identical(st$oneway$global$N, 8L)
  expect_equal(sort(st$data$y), sort(as.numeric(tapply(d$y, d$id, mean))))
  expect_match(vapply(st$oneway$results$y$rationale, `[[`, "", "key"),
               "rat_unit_technical", all = FALSE)
})

test_that("biological replicates are averaged: the N is the number of identifiers", {
  # They used to be analysed row by row with a lower grade (40 rows as N);
  # the identifier is the experimental unit, so its rows are averaged into one
  # value (to-do A1).
  d <- sim_groups(n = c(20, 20))
  d$id <- paste(d$g, rep(1:10, 4))
  st <- run_analysis(d, one_way_vars(id_col = "id", unit_class = "biological"))
  expect_identical(st$oneway$global$N, 20L)
  expect_identical(st$unit$decision$action, "aggregate")
  expect_false(grepl("conf_pseudoreplication",
                     st$oneway$global$Confidence_reasons))
})

test_that("sample-size tiers and imbalance levels have the documented limits", {
  expect_identical(size_tier(2), "insufficient")
  expect_identical(size_tier(3), "very_small")
  expect_identical(size_tier(5), "very_small")
  expect_identical(size_tier(6), "small")
  expect_identical(size_tier(14), "small")
  expect_identical(size_tier(15), "moderate")
  expect_identical(size_tier(49), "moderate")
  expect_identical(size_tier(50), "large")
  expect_identical(imbalance_level(1), "balanced")
  expect_identical(imbalance_level(1.5), "mild")
  expect_identical(imbalance_level(2), "moderate")
  expect_identical(imbalance_level(4), "high")
})

test_that("the confidence grade names its reasons", {
  row <- data.frame(Test = "welch_t", n_min = 4, Imbalance = 1, Estimand = "mean",
                    Influence = 0.2, Max_skew = 0.1, N_extreme = 0L)
  cg <- grade_confidence(row)
  expect_identical(cg$level, "low")
  expect_identical(cg$reasons, "conf_tiny_group")

  row$n_min <- 40
  expect_identical(grade_confidence(row)$level, "high")
  row$Imbalance <- 2.5
  expect_identical(grade_confidence(row)$level, "moderate")
  expect_identical(grade_confidence(row, sens_status = "sens_reversed")$level, "low")
})

test_that("rank tests with unequal spreads and unequal sizes are flagged", {
  d <- sim_groups(n = c(8, 24), mean = 0, sd = c(3, 1), seed = 3)
  rank <- run_analysis(d, one_way_vars(), analysis_options(estimand = "rank"))
  g <- rank$oneway$global
  expect_gt(g$Var_ratio, 4)
  expect_match(g$Confidence_reasons, "conf_rank_spread")
  keys <- vapply(rank$oneway$results$y$rationale, `[[`, "", "key")
  expect_true("rat_rank_spread" %in% keys)

  # the mean estimand does not assume equal spreads: nothing to flag
  mean <- run_analysis(d, one_way_vars())
  expect_no_match(mean$oneway$global$Confidence_reasons, "conf_rank_spread")
  expect_false(rank_spread_risk("rank", 1, 9))
})

test_that("a highly unbalanced design is flagged, and still analysed with Welch", {
  d <- sim_groups(n = c(5, 30), mean = c(0, 1))
  st <- run_analysis(d, one_way_vars())
  g <- st$oneway$global
  expect_identical(g$Test, "welch_t")
  expect_equal(g$Imbalance, 6)
  expect_match(g$Confidence_reasons, "conf_severe_imbalance")
  keys <- vapply(st$oneway$results$y$rationale, `[[`, "", "key")
  expect_true(all(c("rat_imb_high", "rat_imb_welch") %in% keys))
})

## Rows placed in time: a time, date or order column.

test_that("a time column turns rows without a repeated identifier into a question", {
  g <- rep(c("a", "b"), each = 4)
  d <- data.frame(g = g, dia = rep(c(0, 7), 4), y = 1:8)
  s <- function(id_col, df = d, ...) {
    detect_unit_structure(df, id_col, "g", ...)$status
  }
  expect_identical(s(NULL), "no_id_time")
  expect_identical(detect_unit_structure(d, NULL, "g")$time_cols, "dia")
  d$code <- paste0("s", 1:8)
  expect_identical(s("code"), "unique_time")
  d$bottle <- rep(1:4, each = 2)
  expect_identical(s("bottle"), "nested_time")
  # the same bottle in both groups stays a crossed design
  d$cross <- rep(1:2, 4)
  expect_identical(s("cross"), "crossed")

  # a time column that does not vary says nothing about independence
  one <- data.frame(g = g, dia = 21, y = 1:8)
  expect_identical(detect_unit_structure(one, NULL, "g")$status, "no_id")
  one$bottle <- rep(1:4, each = 2)
  expect_identical(detect_unit_structure(one, "bottle", "g")$status, "nested")

  # the sampling-order column chosen by the user counts whatever its name
  x <- data.frame(g = g, k = rep(1:2, 4), y = 1:8)
  expect_identical(detect_unit_structure(x, NULL, "g")$status, "no_id")
  expect_identical(detect_unit_structure(x, NULL, "g", order_col = "k")$status,
                   "no_id_time")
  # the identifier itself is never its own time column
  expect_identical(detect_unit_structure(x, "k", "g", order_col = "k")$status,
                   "crossed")
})

test_that("only a declaration lets rows placed in time be analysed", {
  # Numora 2.7.0: or one reactor through its stages (test-un-reactor.R).
  expect_identical(unit_classes_for("no_id_time"), c("rows_independent", "single_unit"))
  expect_identical(unit_classes_for("unique_time"), c("rows_independent", "single_unit"))
  # A time course is never turned into units: only the curves are offered
  # (Numora 1.0.1).
  expect_identical(unit_classes_for("nested_time"), "curves")
  expect_true("technical" %in% unit_classes_for("nested"))
  expect_length(unit_classes_for("unique"), 0)
  expect_true(all(unlist(lapply(c("nested", "nested_time", "crossed",
                                  "no_id_time", "unique_time"),
                                unit_classes_for)) %in% UNIT_CLASSES))

  st <- list(status = "no_id_time", time_cols = c("fecha", "dia"))
  expect_identical(unit_decision(st)$action, "block")
  expect_identical(unit_decision(st, "technical")$action, "block")
  dec <- unit_decision(st, "rows_independent")
  expect_identical(dec$action, "declared")
  expect_identical(dec$rationale, "rat_unit_rows_declared")
  expect_identical(dec$args$cols, "fecha, dia")
  expect_identical(dec$issues[[1]]$level, "warning")
  expect_identical(dec$issues[[1]]$key, "val_unit_rows_declared")
  expect_match(issue_text(dec$issues[[1]], "en"), "fecha, dia", fixed = TRUE)
  # a declaration made for rows is no answer to a repeated identifier
  nested <- list(status = "nested_time", n_repeated = 2, max_per_id = 3,
                 examples = c("B1", "B2"), time_cols = "dia")
  expect_identical(unit_decision(nested, "rows_independent")$action, "block")
  expect_identical(unit_decision(nested, "biological")$action, "block")
})

test_that("rows declared independent lower the confidence grade", {
  row <- data.frame(Test = "welch_t", n_min = 40, Imbalance = 1,
                    Estimand = "mean", Influence = 0.2, Max_skew = 0.1,
                    N_extreme = 0L)
  expect_identical(grade_confidence(row)$level, "high")
  cg <- grade_confidence(row, unit_action = "declared")
  expect_identical(cg$level, "low")
  expect_identical(cg$reasons, "conf_rows_declared")

  d <- sim_groups(n = c(10, 10))
  d$dia <- rep(1:5, 4)
  expect_error(run_analysis(d, one_way_vars()), "placed in time")
  st <- run_analysis(d, one_way_vars(unit_class = "rows_independent"))
  expect_identical(st$oneway$global$N, 20L)
  expect_identical(st$oneway$global$Confidence, "low")
  expect_match(unit_sentence(st, "es"), "declaración expresa")
})
## --- Datos positivos con una dispersión que crece entre grupos (NA-3) ----------------

na3_conf <- function(d, estimand = "mean") {
  g <- run_analysis(d, one_way_vars(), analysis_options(estimand = estimand))$oneway$global
  list(level = g$Confidence, reasons = strsplit(g$Confidence_reasons, ";", fixed = TRUE)[[1]],
       row = g)
}

test_that("the validation has the scenario of skewed groups of growing spread, and runs it (NA-3)", {
  for (lang in c("es", "en")) {
    why <- explain("global_test", lang)$why
    expect_match(why, "131")
    expect_match(why, "12 %|12%")
  }
  expect_match(explain("global_test", "es")$why, "logaritmo", fixed = TRUE)
  # a few replicates of S56, in another process, written to the temporary folder
  script <- file.path(tests_dir(), "simulation", "validate_engine.R")
  txt <- tempfile("s56_", fileext = ".txt")
  csv <- sub("[.]txt$", ".csv", txt)
  status <- system2(rscript_path(),
                    shQuote(c(script, "--reps=20", "--chunk=10", "--cores=2",
                              "--scenario=S56", paste0("--txt=", txt),
                              paste0("--out=", csv))),
                    stdout = FALSE, stderr = FALSE)
  expect_identical(status, 0L)
  res <- if (file.exists(csv)) utils::read.csv(csv, stringsAsFactors = FALSE) else data.frame()
  expect_true(nrow(res) >= 4 && all(res$Scenario == "S56"))
  expect_setequal(res$Metric, c("typeI", "fwer", "simcov", "info"))
  expect_true(all(res$R[res$Metric == "typeI"] == 20))
  # the diagnostic confidence of its false positives (NA-3, decision of 17-10)
  expect_true(all(c("confidence low, among the Welch false positives",
                    "reason conf_skew_spread, over every replicate") %in% res$Item))
  every <- res$Value[res$Item == "reason conf_skew_spread, over every replicate"]
  expect_true(every > 0 && every <= 1)
  unlink(c(txt, csv))
})

test_that("positive data with a spread that grows lower the confidence to «baja», with 5 per group (NA-3)", {
  # lognormal-like: every value > 0, variance ratio far above 4, CV above 50 %
  d <- data.frame(g = rep(c("A", "B", "C"), each = 5),
                  y = c(9.1, 10.2, 11.0, 9.6, 10.4, 5.2, 8.1, 14.9, 7.0, 12.3,
                        2.1, 3.5, 30.2, 5.0, 8.8))
  cf <- na3_conf(d)
  expect_true(cf$row$Min_value > 0)
  expect_gte(cf$row$Var_ratio, SKEW_SPREAD_VAR_RATIO)
  expect_gt(cf$row$Max_cv, SKEW_SPREAD_CV)
  expect_true(is.na(cf$row$Max_skew))              # 5 per group: no skewness
  expect_identical(cf$level, "low")
  expect_true("conf_skew_spread" %in% cf$reasons)
  # the text proposes the log scale, in both languages
  expect_match(tr("conf_skew_spread", "es"), "logaritmo", fixed = TRUE)
  expect_match(tr("conf_skew_spread", "en"), "logarithm", fixed = TRUE)
  # the means only: the ranks and the trimmed means keep their grade
  expect_false("conf_skew_spread" %in% na3_conf(d, "rank")$reasons)
  expect_false("conf_skew_spread" %in% na3_conf(d, "trimmed")$reasons)
  # the CV is SD / mean of each group, and the minimum that of the response
  dg <- distribution_diagnostics(d$y, d$g)
  cv <- tapply(d$y, d$g, stats::sd) / tapply(d$y, d$g, mean)
  expect_equal(dg$max_cv, max(cv))
  expect_equal(dg$min_value, min(d$y))
})

test_that("unequal variances with CV below 50 %, or a value <= 0, do not lower it (NA-3)", {
  # normal-like, variance ratio above 4, every CV below 50 %
  d <- data.frame(g = rep(c("A", "B", "C"), each = 5),
                  y = c(100, 101, 99, 100.5, 99.5, 95, 105, 90, 110, 100,
                        80, 120, 70, 130, 100))
  cf <- na3_conf(d)
  expect_gte(cf$row$Var_ratio, SKEW_SPREAD_VAR_RATIO)
  expect_lt(cf$row$Max_cv, SKEW_SPREAD_CV)
  expect_false("conf_skew_spread" %in% cf$reasons)
  expect_false(identical(cf$level, "low"))
  # a value of 0 (or below): not lognormal data, whatever the spread
  z <- data.frame(g = rep(c("A", "B", "C"), each = 5),
                  y = c(0, 10.2, 11.0, 9.6, 10.4, 5.2, 8.1, 14.9, 7.0, 12.3,
                        2.1, 3.5, 30.2, 5.0, 8.8))
  cz <- na3_conf(z)
  expect_identical(cz$row$Min_value, 0)
  expect_gte(cz$row$Var_ratio, SKEW_SPREAD_VAR_RATIO)
  expect_gt(cz$row$Max_cv, SKEW_SPREAD_CV)
  expect_false("conf_skew_spread" %in% cz$reasons)
  neg <- z
  neg$y[1] <- -1
  expect_false("conf_skew_spread" %in% na3_conf(neg)$reasons)
  # the rule itself, and a row without the new fields
  expect_true(skew_spread_risk("mean", 0.1, 4, 0.51))
  expect_false(skew_spread_risk("mean", 0.1, 3.9, 0.9))
  expect_false(skew_spread_risk("mean", 0.1, 10, 0.5))
  expect_false(skew_spread_risk("rank", 0.1, 10, 0.9))
  expect_false(skew_spread_risk("mean", NULL, 10, 0.9))
  expect_true(all(c("Min_value", "Max_cv") %in% names(empty_global("y"))))
})

## --- El control de validación fuera de las comparaciones (N10) -----------------------

test_that("the positive control of a BMP test is left out of the comparisons by default", {
  st <- bmp_run(responses = "vs_removal")
  expect_identical(st$validation$status, "out")
  expect_identical(st$validation$levels, "Celulosa")
  g <- st$oneway$global
  # two groups left: Welch's t, and the interval of Lodo B - Lodo A is the
  # narrower one of the pair alone
  expect_identical(g$k, 2L)
  expect_identical(g$Test, "welch_t")
  expect_equal(g$Estimate, -7.866667, tolerance = 1e-5)
  expect_equal(c(g$CI_low, g$CI_high), c(-11.93063, -3.802699), tolerance = 1e-5)
  expect_equal(g$P_value, 0.005862457, tolerance = 1e-6)
  expect_false("Celulosa" %in% st$oneway$desc$Group)
  expect_null(st$oneway$posthoc)
  # described apart, with no test
  vt <- st$validation$table
  expect_identical(vt$Group, "Celulosa")
  expect_identical(vt$n, 3L)
  expect_equal(vt$Mean, 86.4, tolerance = 1e-9)
  expect_equal(vt$SD, stats::sd(c(86.2, 88.1, 84.9)))
  expect_false(any(c("P_value", "p") %in% names(vt)))
  # said in the issues, the provenance, the methods and the report
  keys <- vapply(st$issues, function(i) i$key, character(1))
  expect_true("val_validation_out" %in% keys)
  expect_identical(st$provenance$validation_controls$status, "out")
  for (lang in c("es", "en")) {
    pt <- provenance_table(st$provenance, lang)
    expect_true(tr("prov_validation", lang) %in% pt[[1]])
    expect_match(methods_paragraph(st, lang), "Holliger et al., 2016", fixed = TRUE)
    expect_match(validation_note_text(st, lang), "Celulosa", fixed = TRUE)
    tab <- table_validation(st, lang)
    expect_identical(names(tab)[2], "Tratamiento")
    expect_identical(tab[[2]], "Celulosa")
    expect_true(tr("res_validation", lang) %in% names(all_tables(st, lang)))
  }
  expect_true("holliger2016" %in% report_refs_used(st))
  expect_match(analysis_record_json(st), "validation_controls", fixed = TRUE)
})

test_that("Holliger et al. (2016), a BMP guideline, is cited only with the data of a BMP test", {
  # The removal of solids alone is still a BMP test: the file has the BMP.
  expect_true(bmp_assay(bmp_run(responses = "vs_removal")))
  set.seed(4)
  d <- data.frame(Botella = sprintf("B%02d", 1:9),
                  Tratamiento = rep(c("Etanol (control +)", "Metanol 15 mM", "Metanol 30 mM"), each = 3),
                  `CO2 producido (mg)` = c(rnorm(3, 145, 4), rnorm(3, 100, 4), rnorm(3, 170, 4)),
                  check.names = FALSE, stringsAsFactors = FALSE)
  v <- list(responses = "CO2 producido (mg)", group = "Tratamiento", factor2 = NULL,
            id_col = "Botella", order_col = NULL, unit_class = NULL)
  st <- run_analysis(d, v, analysis_options(n_perm = 0, validation = "Etanol (control +)"))
  expect_identical(st$validation$status, "out")
  expect_false(bmp_assay(st))
  for (lang in c("es", "en")) {
    m <- methods_paragraph(st, lang)
    expect_match(m, tr("meth_validation_out", lang, levels = "Etanol (control +)"), fixed = TRUE)
    expect_false(grepl("Holliger", m, fixed = TRUE))
  }
  expect_false("holliger2016" %in% report_refs_used(st))
  # In a CSV a BMP is found by its name or by its unit of methane per solids.
  expect_true(bmp_assay(list(data = data.frame(`BMP (NmL CH4/g SV)` = 1, check.names = FALSE))))
  expect_true(bmp_assay(list(data = data.frame(`CH4 (mL/g VS)` = 1, check.names = FALSE))))
  expect_false(bmp_assay(list(data = data.frame(`CH4 consumido (mg)` = 1, `SSV (g/L)` = 1,
                                                check.names = FALSE))))
})

test_that("with the cellulose in the comparisons the interval of the sludges is wider", {
  inc <- bmp_run(analysis_options(validation_in_family = TRUE),
                 responses = "vs_removal")
  out <- bmp_run(responses = "vs_removal")
  expect_identical(inc$validation$status, "in_family")
  expect_true("val_validation_in_family" %in%
                vapply(inc$issues, function(i) i$key, character(1)))
  ph <- inc$oneway$posthoc
  ab <- ph[ph$Contrast == "Lodo B − Lodo A", ]
  expect_equal(c(ab$CI_low, ab$CI_high), c(-13.08654, -2.64679), tolerance = 1e-4)
  g <- out$oneway$global
  expect_lt(g$CI_high - g$CI_low, ab$CI_high - ab$CI_low)
  expect_null(inc$validation$table)
  # none marked: the three groups as before 2.6.0
  none <- bmp_run(analysis_options(validation = character(0)),
                  responses = "vs_removal")
  expect_identical(none$validation$status, "none")
  expect_identical(none$oneway$global$k, 3L)
})

test_that("a reference control stays, a validation control that is the reference too", {
  st <- bmp_run(analysis_options(reference_level = "Celulosa"),
                responses = "vs_removal")
  expect_identical(st$validation$status, "none")
  expect_identical(st$validation$reference_kept, "Celulosa")
  iss <- Filter(function(i) identical(i$key, "val_validation_reference"), st$issues)
  expect_length(iss, 1)
  expect_identical(iss[[1]]$level, "warning")
  expect_match(issue_text(iss[[1]], "es"), "Celulosa", fixed = TRUE)
  expect_identical(st$oneway$global$k, 3L)
  # a blank, the reference, is never set aside
  sp <- validation_split(data.frame(g = c("Blanco", "A", "B", "C")), "g",
                         validation = c("Blanco", "C"), reference = "Blanco")
  expect_identical(sp$levels, "C")
  expect_identical(sp$reference_kept, "Blanco")
  expect_identical(sort(unique(sp$data$g)), c("A", "B", "Blanco"))
})

test_that("with fewer than two groups left the validation control stays", {
  d <- data.frame(g = rep(c("Control positivo", "Lodo"), each = 3),
                  y = c(80, 82, 81, 50, 52, 49))
  sp <- validation_split(d, "g")
  expect_identical(sp$status, "too_few")
  expect_identical(nrow(sp$data), 6L)
  expect_identical(validation_issues(sp, "g")[[1]]$key, "val_validation_too_few")
  expect_identical(validation_issues(sp, "g")[[1]]$level, "warning")
})

test_that("whether the validation selector is shown is a reactive, read by the run (NC-15)", {
  three <- sim_groups(n = c(5, 5, 5), mean = c(0, 1, 2))
  rv <- shiny::reactiveValues(data = three, raw = three, vars = one_way_vars(),
                              lang = "es", manifest = NULL)
  shiny::testServer(mod_analysis_server, args = list(rv = rv), {
    # true before anything was drawn: no render has to run first
    expect_true(validation_shown())
    rv$data <- three[three$g != "c", ]
    rv$raw <- rv$data
    session$flushReact()
    expect_false(validation_shown())
  })
})

## --- El paso 2 no propone el factor como respuesta (NB-9) ----------------------------

test_that("step 2 never proposes the factor, nor a variable of the design, as the response (NB-9)", {
  dose <- data.frame(Dosis = rep(c(0, 0.5, 1, 2), each = 3),
                     CH4_mL = c(231, 245, 238, 210, 222, 215, 180, 176, 190, 120, 131, 127))
  expect_identical(default_group(dose), "Dosis")
  expect_identical(default_responses(dose), "CH4_mL")
  dose$CH4_mL[1] <- 231.2
  expect_identical(default_responses(dose), "CH4_mL")
  sel <- validate_selection(dose, default_responses(dose), default_group(dose))
  expect_false("val_group_is_response" %in% vapply(sel, function(i) i$key, character(1)))
  # a concentration constant within each treatment is the design
  conc <- data.frame(Tratamiento = rep(c("C", "T1", "T2"), each = 4),
                     Conc_g_L = rep(c(0.5, 1.5, 3), each = 4),
                     DQO = c(812, 790, 805, 799, 700, 712, 690, 705, 610, 620, 598, 615))
  expect_identical(default_group(conc), "Tratamiento")
  expect_identical(default_responses(conc), "DQO")
  expect_identical(default_responses(conc, max_n = 3), "DQO")
  # without a factor, as before
  expect_identical(default_responses(conc, group = NULL), "Conc_g_L")
  expect_identical(default_responses(conc, group = ""), "Conc_g_L")
  expect_true(constant_within_levels(conc$Conc_g_L, conc$Tratamiento))
  expect_false(constant_within_levels(conc$DQO, conc$Tratamiento))
  expect_false(constant_within_levels(c(1, 2, 3), c("a", "b", "c")))   # no level with two
})


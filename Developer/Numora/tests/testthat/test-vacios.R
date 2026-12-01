## ---------------------------------------------------------------------------
## test-vacios.R -- los estados vacíos a los que se puede llegar: una respuesta
## con un solo valor, exclusiones que lo quitan todo, un grupo sin valores, filas
## sin identificador (N6) y la condición que falta en las celdas combinadas.
## ---------------------------------------------------------------------------

## Empty and single-value states a user can reach: a response with one value
## in a group, exclusions that remove every row while the stability filter is
## on, and a sensitivity filter that leaves no estimable contrast. Each one
## used to end in an R error or in a methods sentence that claimed too much.

# The shared state of app.R, already holding a data set.
rv_with <- function(df, vars = NULL) {
  numora_rv(df, vars, source_name = "x.csv", source_hash = NA)
}
issue_keys <- function(iss) vapply(iss, function(i) paste0(i$level, ":", i$key), "")

## --- a response with a single value -------------------------------------------------

# Blanks without a treatment, and the optical density read in one treated
# bottle only: 'od' has a single value that also has a group.
one_value <- data.frame(
  tratamiento = c(NA, NA, NA, "ctrl", "ctrl", "ctrl", "luz", "luz", "luz"),
  biomasa = c(0.01, 0.02, 0.015, 1.2, 1.4, 1.3, 2.1, 2.3, 2.0),
  od = c(0.05, 0.06, 0.04, 0.9, NA, NA, NA, NA, NA))

test_that("a response with one value is reported as too few levels, not as an R error", {
  iss <- validate_selection(one_value, c("biomasa", "od"), "tratamiento")
  k <- issue_keys(iss)
  expect_true("warning:val_levels_dropped" %in% k)
  expect_true("error:val_not_enough_levels" %in% k)
  expect_false("error:val_response_constant" %in% k)
  # A constant response is still a constant response.
  const <- data.frame(g = rep(c("a", "b"), each = 3), y = 5)
  expect_true("error:val_response_constant" %in% issue_keys(validate_selection(const, "y", "g")))
})

test_that("steps 2 and 4 show the problem instead of an error", {
  vars <- list(responses = c("biomasa", "od"), group = "tratamiento", factor2 = NULL,
               order_col = NULL, id_col = NULL, unit_class = NULL, censored_na = character(0))
  rv <- rv_with(one_value)
  shiny::testServer(mod_variables_server, args = list(rv = rv), {
    session$setInputs(responses = c("biomasa", "od"), group = "tratamiento",
                      factor2 = "", order_col = "", id_col = "")
    expect_true(is.character(output$body$html))
  })
  rv <- rv_with(one_value, vars)
  shiny::testServer(mod_analysis_server, args = list(rv = rv), {
    expect_match(output$body$html, tr("val_not_enough_levels", "es", col = "od"), fixed = TRUE)
    session$setInputs(modules = c("desc", "diag", "oneway"), run = 1)
    expect_null(rv$results)
  })
})

## --- the filter preview when the exclusions remove every row ------------------------

test_that("compare_filters on no rows gives an empty table, not an error", {
  d <- data.frame(tratamiento = rep(c("ctrl", "luz"), each = 3), biomasa = 1:6)
  cf <- compare_filters(d[0, ], "biomasa", "tratamiento", threshold = NA)
  expect_identical(nrow(cf), 0L)
  expect_true(all(c("n_none", "n_diff", "n_tail") %in% names(cf)))
  expect_null(table_filter_preview(cf, "tratamiento", "es"))
  # With rows nothing changes: no threshold still reads as NA for "diff".
  cf <- compare_filters(d, "biomasa", "tratamiento", threshold = NA)
  expect_identical(cf$n_diff, c(NA_integer_, NA_integer_))
})

test_that("step 3: a rule that removes every row keeps the preview and says why", {
  set.seed(4)
  d <- data.frame(tratamiento = rep(c("ctrl", "luz"), each = 6), dia = rep(1:6, 2),
                  biomasa = round(c(stats::rnorm(6, 1), stats::rnorm(6, 2)), 2))
  vars <- list(responses = "biomasa", group = "tratamiento", factor2 = NULL,
               order_col = NULL, id_col = NULL, unit_class = NULL, censored_na = character(0))
  rv <- rv_with(d, vars)
  shiny::testServer(mod_filter_server, args = list(rv = rv), {
    session$setInputs(enabled = TRUE, role = "sensitivity", method = "tail", ref = "biomasa",
                      by = "tratamiento", n_tail = 5, k = 2.5, threshold = NA,
                      filter_reason = "startup_artefact")
    session$setInputs(rule_col = "biomasa", rule_op = "gt", rule_value = 0,
                      rule_reason = "outside_range")
    session$setInputs(rule_add = 1)
    expect_identical(nrow(pre_filtered()), 0L)
    # Nothing to preview (an empty table, no error); the alert says why.
    expect_null(tryCatch(output$preview_tab, error = function(e) conditionMessage(e)))
    expect_true("error:val_filter_removes_all" %in% issue_keys(issues()))
  })
})

## --- a sensitivity filter that leaves no estimable contrast -------------------------

sens_filter_run <- function(n_tail, modules = c("desc", "diag", "oneway")) {
  set.seed(21)
  d <- data.frame(tratamiento = rep(c("ctrl", "luz", "co2"), each = 6), dia = rep(1:6, 3),
                  biomasa = round(c(stats::rnorm(6, 1, .2), stats::rnorm(6, 1.6, .2),
                                    stats::rnorm(6, 2.1, .2)), 2))
  vars <- list(responses = "biomasa", group = "tratamiento", factor2 = NULL,
               order_col = "dia", id_col = NULL, unit_class = "rows_independent",
               censored_na = character(0))
  rv <- rv_with(d, vars)
  shiny::testServer(mod_filter_server, args = list(rv = rv), {
    session$setInputs(enabled = TRUE, role = "sensitivity", method = "tail", ref = "biomasa",
                      by = "tratamiento", n_tail = n_tail, k = 2.5, threshold = NA)
    session$setInputs(apply = 1)
  })
  shiny::testServer(mod_analysis_server, args = list(rv = rv), {
    session$setInputs(modules = modules, estimand = "mean")
    session$setInputs(run = 1)
  })
  shiny::isolate(rv$results)
}

test_that("a sensitivity filter keeping one row per condition is not claimed as evaluated", {
  st <- sens_filter_run(n_tail = 1)
  expect_false("filter" %in% st$sensitivity$long$Scenario)
  s <- data_handling_sentence(st, "es")
  expect_match(s, tr("meth_filter_not_evaluable", "es", by = "tratamiento", kept = 3, total = 18),
               fixed = TRUE)
  expect_no_match(s, "se repitió la estimación", fixed = TRUE)
  expect_match(data_handling_sentence(st, "en"), "left no estimable contrast", fixed = TRUE)
  expect_match(methods_paragraph(st, "es"), "no se evaluó", fixed = TRUE)
})

test_that("an evaluated sensitivity filter, or no sensitivity analysis, keeps its sentence", {
  st <- sens_filter_run(n_tail = 3)
  expect_true("filter" %in% st$sensitivity$long$Scenario)
  expect_match(data_handling_sentence(st, "es"), "se repitió la estimación", fixed = TRUE)
  st <- sens_filter_run(n_tail = 3, modules = "desc")
  expect_null(st$sensitivity)
  expect_match(data_handling_sentence(st, "es"), "se repitió la estimación", fixed = TRUE)
})
## --- Filas sin identificador (N6) ----------------------------------------------------

## N6 (Numora 2.4.0): rows without an identifier. With an identifier column
## chosen, a row whose identifier is empty used to count as one more unit, with
## no warning: A1 x2, A2 x2, A3 and an empty row gave N = 4 instead of 3, and a
## sheet with merged cells (the identifier only in the first row of each unit)
## brought the pseudoreplication back. Now those rows are left out with a
## warning that says how many and which, and the user can fill the identifier
## down, which is recorded in the provenance and the methods paragraph.

id_vars <- function(unit_class = NULL, id_fill = FALSE) {
  list(responses = "y", group = "g", factor2 = NULL, id_col = "id",
       order_col = NULL, unit_class = unit_class, censored_na = character(0),
       id_fill = id_fill)
}

# The control of the report: A1 x2, A2 x2, A3 and a row without identifier,
# and a treatment with three units.
control_data <- function() {
  data.frame(
    g  = c(rep("control", 6), rep("trat", 5)),
    id = c("A1", "A1", "A2", "A2", "A3", "", "B1", "B1", "B2", "B2", "B3"),
    y  = c(10, 11, 12, 13, 14, 99, 20, 21, 22, 23, 24),
    stringsAsFactors = FALSE)
}

# A sheet with merged cells: the identifier only in the first row of each unit.
merged_data <- function() {
  data.frame(
    g  = rep(c("control", "trat"), each = 6),
    id = c("A1", NA, "A2", NA, "A3", NA, "B1", NA, "B2", NA, "B3", NA),
    y  = c(10, 12, 20, 22, 30, 32, 40, 42, 50, 52, 60, 62),
    stringsAsFactors = FALSE)
}

test_that("a row without identifier is not a unit: N = 3, with a warning", {
  d <- control_data()
  st <- detect_unit_structure(d, "id", "g")
  expect_identical(st$status, "nested")
  expect_identical(st$n_missing_id, 1L)
  expect_identical(st$missing_rows, "6")
  expect_identical(st$n_units, 6L)

  dec <- unit_decision(st, "technical")
  expect_identical(dec$action, "aggregate")
  expect_true("val_unit_missing_id" %in% keys_in(dec$issues))
  w <- dec$issues[[match("val_unit_missing_id", keys_in(dec$issues))]]
  expect_identical(w$level, "warning")
  expect_match(issue_text(w, "es"), "1 fila no tiene identificador (fila 6)",
               fixed = TRUE)
  expect_match(issue_text(w, "en"), "1 row has no identifier (row 6)",
               fixed = TRUE)

  # Unclassified, the analysis is still blocked by the repetition, and the
  # warning goes with it (after the error, which stays the first issue).
  un <- unit_decision(st)
  expect_identical(un$action, "block")
  expect_identical(un$issues[[1]]$level, "error")
  expect_true("val_unit_missing_id" %in% keys_in(un$issues))

  r <- run_analysis(d, id_vars("technical"))
  desc <- r$oneway$desc
  expect_identical(as.integer(desc$n[desc$Group == "control"]), 3L)
  expect_identical(as.integer(r$oneway$global$N), 6L)
  # the row left out does not reach the mean (99 would have pulled it up)
  expect_equal(desc$Mean[desc$Group == "control"], mean(c(10.5, 12.5, 14)))
  expect_true("val_unit_missing_id" %in% keys_in(r$issues))
  expect_identical(r$unit$decision$args$n_before, 10L)
  expect_identical(r$unit$decision$args$n_after, 6L)
  expect_identical(r$provenance$experimental_unit$rows_without_id, 1L)
  expect_identical(r$provenance$experimental_unit$rows_id_filled, 0L)
  expect_match(unit_sentence(r, "es"),
               "1 fila sin identificador de unidad se excluyó del análisis.",
               fixed = TRUE)
  expect_match(unit_sentence(r, "en"),
               "1 row without a unit identifier was excluded from the analysis.",
               fixed = TRUE)
})

test_that("with unique identifiers, the rows without one are left out too", {
  d <- control_data()
  d <- d[!duplicated(d$id) | d$id == "", ]      # A1, A2, A3, "", B1, B2, B3
  st <- detect_unit_structure(d, "id", "g")
  expect_identical(st$status, "unique")
  dec <- unit_decision(st)
  expect_identical(dec$action, "none")
  expect_identical(keys_in(dec$issues), "val_unit_missing_id")
  r <- run_analysis(d, id_vars())
  expect_identical(as.integer(r$oneway$global$N), 6L)
  expect_identical(nrow(r$data), 6L)
  expect_match(unit_sentence(r, "es"), tr("meth_unit_unique", "es"),
               fixed = TRUE)
  expect_match(unit_sentence(r, "es"), "se excluyó del análisis", fixed = TRUE)

  # Without an identifier column nothing changes: every row is a unit.
  r0 <- run_analysis(d, id_vars(), analysis_options())
  expect_identical(nrow(r0$data), 6L)
  none <- modifyList(id_vars(), list(id_col = NULL))
  expect_identical(nrow(run_analysis(d, none)$data), 7L)
  expect_identical(unit_sentence(run_analysis(d, none), "es"),
                   tr("meth_unit_no_id", "es"))
})

test_that("an identifier column without any identifier blocks the analysis", {
  d <- control_data()
  d$id <- ""
  st <- detect_unit_structure(d, "id", "g")
  expect_identical(st$n_rows, 0L)
  dec <- unit_decision(st)
  expect_identical(dec$action, "block")
  expect_identical(keys_in(dec$issues), "val_unit_all_missing_id")
  expect_error(run_analysis(d, id_vars()), "None of the 11 rows")
})

test_that("the warning names at most ten rows", {
  d <- data.frame(g = rep(c("a", "b"), each = 15), id = "", y = 1:30,
                  stringsAsFactors = FALSE)
  d$id[c(1, 16)] <- c("a1", "b1")
  d$id[c(2, 17)] <- c("a2", "b2")
  st <- detect_unit_structure(d, "id", "g")
  expect_identical(st$n_missing_id, 26L)
  expect_length(st$missing_rows, 10L)
  txt <- issue_text(missing_id_issues(st)[[1]], "en")
  expect_match(txt, "26 rows have no identifier (rows 3, 4, 5", fixed = TRUE)
  expect_match(txt, "12…)", fixed = TRUE)
})

test_that("merged cells: filling the identifier down is the user's choice", {
  d <- merged_data()
  # By default the rows without identifier are left out: one row per unit.
  r <- run_analysis(d, id_vars())
  expect_identical(nrow(r$data), 6L)
  expect_true("val_unit_missing_id" %in% keys_in(r$issues))
  expect_equal(r$oneway$desc$Mean[r$oneway$desc$Group == "control"], 20)

  # Filled down, every unit has two rows, averaged as technical replicates.
  f <- fill_down_ids(d, "id", "g")
  expect_identical(attr(f, "id_filled"), 6L)
  expect_identical(f$id, rep(c("A1", "A2", "A3", "B1", "B2", "B3"), each = 2))
  st <- detect_unit_structure(f, "id", "g")
  expect_identical(st$status, "nested")
  expect_identical(st$n_filled, 6L)
  expect_identical(st$n_missing_id, 0L)
  expect_identical(keys_in(missing_id_issues(st)), "val_unit_id_filled")
  expect_identical(missing_id_issues(st)[[1]]$level, "info")

  v <- id_vars("technical", id_fill = TRUE)
  rf <- run_analysis(d, v)
  expect_identical(nrow(rf$data), 6L)
  expect_identical(as.integer(rf$oneway$global$N), 6L)
  expect_equal(rf$oneway$desc$Mean[rf$oneway$desc$Group == "control"], 21)
  expect_true("val_unit_id_filled" %in% keys_in(rf$issues))
  expect_false("val_unit_missing_id" %in% keys_in(rf$issues))
  expect_identical(rf$provenance$experimental_unit$rows_id_filled, 6L)
  expect_identical(rf$provenance$experimental_unit$rows_without_id, 0L)
  expect_true(isTRUE(rf$provenance$variables$id_fill))
  expect_match(unit_sentence(rf, "es"),
               "6 filas sin identificador (celdas combinadas) recibieron",
               fixed = TRUE)
  expect_match(unit_sentence(rf, "en"), "(12 rows, 6 units)", fixed = TRUE)
  expect_match(analysis_record_json(rf), "\"rows_id_filled\": 6", fixed = TRUE)

  # Filled down but not classified, the repetition still has to be classified.
  expect_error(run_analysis(d, id_vars(id_fill = TRUE)))
})

test_that("the fill never crosses a condition and follows the loaded file", {
  # An empty cell after a change of condition is not a merged cell: it stays
  # empty, and so do the rows below it.
  d <- data.frame(g = c("a", "a", "b", "b", "b"),
                  id = c("1", "", "", "", "3"), y = 1:5,
                  stringsAsFactors = FALSE)
  f <- fill_down_ids(d, "id", "g")
  expect_identical(f$id, c("1", "1", "", "", "3"))
  expect_identical(attr(f, "id_filled"), 1L)
  # a row without condition is not filled, and does not break the run
  d2 <- data.frame(g = c("a", NA, "a"), id = c("1", "", ""), y = 1:3,
                   stringsAsFactors = FALSE)
  expect_identical(fill_down_ids(d2, "id", "g")$id, c("1", "", "1"))
  # numeric identifiers keep their type
  d3 <- data.frame(g = "a", id = c(7, NA, 8, NA), y = 1:4)
  expect_identical(fill_down_ids(d3, "id", "g")$id, c(7, 7, 8, 8))
  # without a condition, the whole column is one run
  expect_identical(fill_down_ids(d3, "id")$id, c(7, 7, 8, 8))

  # The first row of a unit excluded in cleaning still passes its identifier
  # on: the fill follows the loaded file, not the rows that were kept.
  raw <- merged_data()
  kept <- raw[-3, ]                      # the row that names A2
  alone <- fill_down_ids(kept, "id", "g")
  expect_identical(alone$id[3], "A1")    # would join A2's replicate to A1
  mapped <- fill_down_ids(kept, "id", "g", raw = raw)
  expect_identical(mapped$id[3], "A2")
  expect_identical(attr(mapped, "id_filled"), 6L)
  r <- run_analysis(kept, id_vars("technical", id_fill = TRUE), raw = raw)
  ctl <- r$oneway$desc[r$oneway$desc$Group == "control", ]
  expect_identical(as.integer(ctl$n), 3L)
  expect_equal(ctl$Mean, mean(c(11, 22, 31)))

  # A table whose row names do not match the loaded one is filled on its own.
  other <- kept
  rownames(other) <- NULL
  expect_identical(fill_down_ids(other, "id", "g", raw = raw)$id[3], "A1")
  # nothing asked, nothing filled
  expect_identical(with_id_fill(raw, id_vars()), raw)
})

test_that("the variables step warns and offers the fill down", {
  d <- merged_data()
  rv <- shiny::reactiveValues(lang = "es", raw = d, data = d, manifest = NULL,
                              vars = NULL)
  shiny::testServer(mod_variables_server, args = list(rv = rv), {
    session$setInputs(responses = "y", group = "g", factor2 = "", order_col = "",
                      id_col = "id")
    html <- as.character(output$unit$html)
    expect_match(html, "id_fill\"", fixed = TRUE)
    expect_match(html, tr("unit_fill_down", "es"), fixed = TRUE)
    expect_true("val_unit_missing_id" %in% keys_in(issues()))
    expect_false(isTRUE(rv$vars$id_fill))
    expect_match(as.character(output$alerts$html), "6 filas no tienen identificador",
                 fixed = TRUE)

    session$setInputs(id_fill = TRUE)
    expect_true(rv$vars$id_fill)
    expect_identical(unit_structure()$status, "nested")
    expect_identical(unit_structure()$n_filled, 6L)
    expect_true("val_unit_id_filled" %in% keys_in(issues()))
    expect_false("val_unit_missing_id" %in% keys_in(issues()))
    # the box stays, ticked, so that it can be unticked
    html <- as.character(output$unit$html)
    expect_match(html, "id_fill\"", fixed = TRUE)
    expect_match(html, "checked", fixed = TRUE)

    # without an identifier column there is nothing to fill
    session$setInputs(id_col = "")
    expect_false(rv$vars$id_fill)
  })

  # A file whose identifiers are all there: no box.
  full <- control_data()[-6, ]
  rv2 <- shiny::reactiveValues(lang = "en", raw = full, data = full,
                               manifest = NULL, vars = NULL)
  shiny::testServer(mod_variables_server, args = list(rv = rv2), {
    session$setInputs(responses = "y", group = "g", factor2 = "", order_col = "",
                      id_col = "id")
    expect_no_match(as.character(output$unit$html), "id_fill\"",
                    fixed = TRUE)
    expect_false("val_unit_missing_id" %in% keys_in(issues()))
  })
})

test_that("the analysis step counts the units with an identifier", {
  d <- control_data()
  rv <- shiny::reactiveValues(lang = "es", raw = d, data = d, manifest = NULL,
                              vars = id_vars("technical"))
  shiny::testServer(mod_analysis_server, args = list(rv = rv), {
    session$flushReact()
    expect_identical(nrow(analysis_data()), 6L)
    expect_true("val_unit_missing_id" %in% keys_in(issues()))
  })
  m <- merged_data()
  kept <- m[-3, ]
  rv2 <- shiny::reactiveValues(lang = "es", raw = m, data = kept, manifest = NULL,
                               vars = id_vars("technical", id_fill = TRUE))
  shiny::testServer(mod_analysis_server, args = list(rv = rv2), {
    session$flushReact()
    a <- analysis_data()
    expect_identical(nrow(a), 6L)
    expect_identical(a$.n_rows[a$id == "A2"], 1L)
    expect_identical(unit()$structure$n_filled, 6L)
  })
})

test_that("the texts of N6 are in Spanish and English", {
  keys <- c("val_unit_missing_id", "val_unit_missing_id_sing",
            "val_unit_id_filled", "val_unit_id_filled_sing",
            "val_unit_all_missing_id", "unit_fill_down",
            "unit_fill_down_sub", "meth_unit_id_filled",
            "meth_unit_id_filled_sing", "meth_unit_missing_id",
            "meth_unit_missing_id_sing")
  expect_bilingual(keys)
  same <- vapply(keys, function(k) identical(tr(k, "es"), tr(k, "en")), logical(1))
  expect_identical(keys[same], character(0))
})

## --- step 3: the stability filter by unit uses the same identifiers -----------

# Two bottles per treatment sampled on three days, the bottle only in the
# first row of each one (merged cells).
merged_course <- function() {
  d <- expand.grid(dia = 1:3, bot = 1:2, g = c("a", "b"),
                   stringsAsFactors = FALSE)
  d$id <- ifelse(d$dia == 1, paste0(d$g, d$bot), NA_character_)
  d$y <- seq_len(nrow(d)) * 1.5
  d[c("g", "id", "dia", "y")]
}
course_vars <- function(id_fill) {
  list(responses = "y", group = "g", factor2 = NULL, order_col = "dia",
       id_col = "id", unit_class = NULL, censored_na = character(0),
       id_fill = id_fill)
}
filter_state <- function(d, vars) {
  shiny::reactiveValues(lang = "es", raw = d, data = d, source_name = NULL,
                        source_hash = NULL, manifest = NULL, vars = vars,
                        exclusions = NULL, filter = NULL, filter_summary = NULL,
                        results = NULL, current_plots = NULL, run_error = NULL,
                        goto = NULL, clean_pending = NULL, results_stale = NULL)
}

test_that("the filter by unit follows the filled identifiers", {
  d <- merged_course()
  applied <- NULL
  rv <- filter_state(d, course_vars(TRUE))
  shiny::testServer(mod_filter_server, args = list(rv = rv), {
    session$setInputs(enabled = TRUE, role = "qc", filter_reason = "startup_artefact",
                      method = "tail", ref = "y", by = "g", n_tail = 1, k = 2.5,
                      threshold = NA)
    # the filled bottles repeat: the last sampling of EACH bottle is kept
    expect_identical(filter_unit(), "id")
    kept <- candidate()
    expect_identical(nrow(kept), 4L)
    expect_true(all(kept$dia == 3))
    # the rows keep their loaded identifier; the analysis fills it again
    expect_true(all(is.na(kept$id)))
    session$setInputs(apply = 1)
    expect_identical(nrow(rv$data), 4L)
    applied <<- rv$data
  })
  r <- run_analysis(applied, course_vars(TRUE), raw = d)
  expect_identical(as.integer(r$oneway$global$N), 4L)
  expect_identical(sort(r$data$id), c("a1", "a2", "b1", "b2"))
  expect_equal(r$data$y, d$y[d$dia == 3])
})

test_that("without the fill, the filter leaves out the rows without identifier", {
  d <- merged_course()
  rv <- filter_state(d, course_vars(FALSE))
  shiny::testServer(mod_filter_server, args = list(rv = rv), {
    session$setInputs(enabled = TRUE, role = "sensitivity", method = "tail",
                      ref = "y", by = "g", n_tail = 1, k = 2.5, threshold = NA)
    # the identifiers that are there never repeat: no unit to follow
    expect_null(filter_unit())
    kept <- sensitivity_candidate()
    # the last row with an identifier of each condition, never an empty one
    expect_identical(nrow(kept), 2L)
    expect_false(anyNA(kept$id))
    expect_identical(kept$id, c("a2", "b2"))
    # the preview counts the same rows
    expect_match(as.character(output$preview_tab), "<td", fixed = TRUE)
  })
  # The sensitivity run of the analysis leaves them out too.
  dd <- control_data()
  f <- list(enabled = TRUE, role = "sensitivity", method = "tail", ref = "y",
            by = "g", n_tail = 3)
  r <- run_analysis(dd, id_vars("technical"), filter = f)
  expect_true("filter" %in% r$sensitivity$scenarios)
  # the last three rows with an identifier (A2, A2, A3), never the empty one
  expect_equal(r$sensitivity$summary$Max_excluded, 33.3, tolerance = 0.05)
})
## --- Un grupo sin ningún valor de la respuesta (NB-4) --------------------------------

test_that("a group with no value of a response is named, not lost without a word (NB-4)", {
  d <- data.frame(g = rep(c("Control", "T1", "T2"), each = 4),
                  y = c(1:8, rep(NA, 4)), z = 1:12)
  st <- run_analysis(d, one_way_vars(responses = c("y", "z")))
  key_args <- function(r) {
    hit <- Filter(function(n) identical(n$key, "note_levels_no_values"), r$notes)
    if (length(hit)) hit[[1]]$args$levels else NULL
  }
  res <- st$oneway$results
  expect_identical(key_args(res[[1]]), "T2")
  expect_null(key_args(res[[2]]))   # z has a value in every group
  for (lang in c("es", "en")) {
    txt <- paste(notes_as_text(st$oneway$notes, lang, source = st), collapse = " ")
    expect_match(txt, tr("note_levels_no_values", lang, levels = "T2"), fixed = TRUE)
  }
})

## --- Rellenar hacia abajo la condición (NB-13) ---------------------------------------

merged_conditions <- function() {
  data.frame(id = c(NA, paste0("u", 1:7), NA),
             g = c(NA, "A", NA, NA, "B", "", NA, "C", NA),
             y = c(NA, 1, 2, 3, 4, 5, 6, 7, NA), stringsAsFactors = FALSE)
}

test_that("«Rellenar hacia abajo» fills each empty condition with the row above, logged (NB-13)", {
  d <- merged_conditions()
  d <- d[-1, ]                       # the first row of a sheet with a title
  d <- rbind(data.frame(id = "u0", g = NA, y = 0.5, stringsAsFactors = FALSE), d)
  # leading empty cell (nothing above) and a row empty from end to end: kept
  expect_identical(editor_fill_down_rows(d, "g"), c(3L, 4L, 6L, 7L))
  res <- editor_fill_down(d, "g", reason = "combinadas")
  expect_identical(res$n, 4L)
  expect_identical(res$df$g, c(NA, "A", "A", "A", "B", "B", "B", "C", NA))
  log <- attr(res$df, "numora_edits")
  expect_identical(log$After, c("A", "A", "B", "B"))
  expect_identical(log$Before, c("NA", "NA", "", "NA"))
  expect_identical(unique(log$Reason), "combinadas")
  # the warning is gone, and nothing is filled while nobody asks
  expect_true("val_group_missing_rows" %in% keys_in(validate_selection(d, "y", "g")))
  expect_false("val_group_missing_rows" %in% keys_in(validate_selection(res$df[-1, ], "y", "g")))
  expect_identical(editor_fill_down(res$df, "g")$n, 0L)
  # a numeric condition (a dose) is filled as a number
  dn <- data.frame(dose = c(0.5, NA, NA, 1e-4, NA), y = 1:5)
  expect_equal(editor_fill_down(dn, "dose")$df$dose, c(0.5, 0.5, 0.5, 1e-4, 1e-4))
})

test_that("step 2 offers the button under the warning, says how many rows, and fills only when pressed (NB-13)", {
  d <- merged_conditions()[2:8, ]
  rv <- shiny::reactiveValues(raw = d, data = d, lang = "es", manifest = NULL,
                              vars = NULL, filter = NULL)
  shiny::testServer(mod_variables_server, args = list(rv = rv), {
    session$setInputs(responses = "y", group = "g", factor2 = "", order_col = "", id_col = "")
    session$flushReact()
    expect_true("val_group_missing_rows" %in% keys_in(issues()))
    html <- as.character(output$fill_down$html)
    expect_match(html, "Rellenar hacia abajo (4 filas)", fixed = TRUE)
    expect_match(html, "rellenará 4 filas", fixed = TRUE)
    expect_true(anyNA(rv$raw$g))                       # nothing done yet
    session$setInputs(fill_down_go = 1)
    session$flushReact()
    expect_identical(rv$raw$g, c("A", "A", "A", "B", "B", "B", "C"))
    expect_identical(rv$data$g, rv$raw$g)
    expect_identical(nrow(attr(rv$raw, "numora_edits")), 4L)
    expect_identical(rv$editor_reload, 1)
    expect_false("val_group_missing_rows" %in% keys_in(issues()))
    expect_false(grepl("fill_down_go", as.character(output$fill_down$html %||% ""),
                       fixed = TRUE))
  })
})


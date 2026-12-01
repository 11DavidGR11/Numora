## Reading the cells of a file and the structure of its columns: censored
## values, decimal commas, stray text, times, dates, identifiers, and what the
## engine does with them. The files are synthetic (see
## tests/fixtures/io/make_fixtures.R): one example per kind of reactor that
## BioTracker exports, shipped with the application in Numora/ejemplos,
## and one fixture per problem of the cells, in tests/fixtures/io.

REACTOR_EXAMPLES <- c("bottles_6x5.csv", "continuous_reactor.csv", "bmp.csv")
fixture <- function(name, ...) {
  dir <- if (name %in% REACTOR_EXAMPLES) {
    file.path(numora_root(), "ejemplos")
  } else file.path("..", "fixtures", "io")
  read_dataset(file.path(dir, name), ...)
}
vars_for <- function(response, group, id_col = NULL, unit_class = NULL,
                     censored_na = character(0)) {
  list(responses = response, group = group, factor2 = NULL, id_col = id_col,
       order_col = NULL, unit_class = unit_class, censored_na = censored_na)
}

test_that("one synthetic example of each reactor travels with the application", {
  dir <- file.path(numora_root(), "ejemplos")
  expect_true(all(file.exists(file.path(dir, REACTOR_EXAMPLES))))
  readme <- readLines(file.path(dir, "README.md"), encoding = "UTF-8")
  for (f in REACTOR_EXAMPLES) {
    expect_true(any(grepl(f, readme, fixed = TRUE)), info = f)
  }
  expect_true(any(grepl("inventados", readme)))
})

## --- the cells of a numeric column --------------------------------------------

test_that("every usual way of writing a censored value is recognised", {
  cens <- c("<0,5", "< 0.5", "<LD", "<LOD", "BDL", "n.d.", "nd", "ND", "<LOQ",
            "> 2000", "≤0.1", "n.q.", "no detectado", "No detectable",
            "below LOD", "bajo LD", "trazas", "LOQ")
  expect_identical(cell_kinds(cens), rep("censored", length(cens)))
  comma <- c("12,5", "-3,2", "0,5", "1.234,5", "2,5e-3")
  expect_identical(cell_kinds(comma), rep("comma", length(comma)))
  expect_identical(cell_kinds(c("1.5", " 2 ", "1e-3", "-0.25")),
                   rep("number", 4))
  expect_identical(cell_kinds(c("", "  ", NA)), rep("missing", 3))
  # words that are not limits, and a thousands separator without decimals
  expect_identical(cell_kinds(c("error", "-", "Lodo", "control", "1,234,5")),
                   rep("text", 5))
  expect_identical(cell_kinds(c(1.5, NA)), c("number", "missing"))
  expect_identical(cell_kinds(as.Date("2026-01-01")), "text")
})

test_that("the audit counts every kind of cell and keeps the examples as written", {
  a <- numeric_audit(c("1", "2,5", "<0,5", "< 0.5", "n.d.", "error", "", NA))
  expect_identical(c(a$n_number, a$n_comma, a$n_censored, a$n_limit, a$n_text,
                     a$n_missing), c(1L, 1L, 3L, 2L, 1L, 2L))
  expect_identical(a$ex_censored, c("<0,5", "< 0.5", "n.d."))
  expect_identical(numeric_audit(c("a", "b", "c", "d"), max_examples = 2)$ex_text,
                   c("a", "b"))
  expect_identical(quote_examples(c("<LD", "n.d.")), "\"<LD\", \"n.d.\"")
  expect_identical(quote_examples(character(0)), "")
})

test_that("a column is numeric-like only when it holds figures", {
  expect_true(numeric_like(c(1, 2)))
  expect_true(numeric_like(c("<0,5", "1.2", "3")))
  expect_true(numeric_like(c("12,5", "13,1")))
  expect_true(numeric_like(c("1", "2", "3", "error")))
  expect_true(numeric_like(c("<0,5", "<0,5")))       # a limit is a figure
  expect_false(numeric_like(c("n.d.", "nd")))        # but "not detected" is not
  expect_false(numeric_like(c("A", "B", "C")))
  expect_false(numeric_like(c("1", "a", "b")))
  expect_false(numeric_like(as.Date("2026-01-01") + 0:2))
})

test_that("censored values are never replaced by a number", {
  x <- as_numeric_response(c("<0,5", "2", "n.d.", "BDL", "<LD"))
  expect_identical(is.na(x), c(TRUE, FALSE, TRUE, TRUE, TRUE))
  expect_equal(x[2], 2)
})

## --- step 1: the censored and stray-text columns ------------------------------

test_that("censored values and stray text are reported column by column", {
  d <- fixture("censored.csv")
  expect_true(is.numeric(d[["CH4 (mL)"]]))
  expect_identical(column_type(d[["H2S (ppm)"]]), "type_text_censored")
  # the columns are still offered as responses: they no longer vanish
  expect_true(all(c("CH4 (mL)", "H2S (ppm)", "NH4 (mg/L)") %in%
                    response_candidates(d)))

  p <- cell_problems(d)
  expect_setequal(p$column, c("H2S (ppm)", "NH4 (mg/L)"))
  expect_identical(p$n_censored[p$column == "H2S (ppm)"], 4L)
  expect_identical(p$n_text[p$column == "NH4 (mg/L)"], 2L)
  expect_identical(p$ex_text[p$column == "NH4 (mg/L)"], "\"error\", \"-\"")

  iss <- validate_dataset(d)
  cens <- Filter(function(i) i$key == "val_censored_cells", iss)
  expect_length(cens, 1)
  expect_identical(cens[[1]]$level, "warning")
  expect_identical(cens[[1]]$args$col, "H2S (ppm)")
  expect_identical(cens[[1]]$args$n, 4L)
  expect_match(issue_text(cens[[1]], "es"), "valores censurados (n = 4;",
               fixed = TRUE)
  expect_match(issue_text(cens[[1]], "en"), "\"<0,5\"", fixed = TRUE)
  txt <- Filter(function(i) i$key == "val_text_cells_na", iss)
  expect_identical(txt[[1]]$args$n, 2L)
  expect_false("val_time_columns" %in% keys_in(iss))
})

test_that("the response choices carry the problems of their cells", {
  d <- fixture("censored.csv")
  ch <- response_choices(d, c("CH4 (mL)", "H2S (ppm)", "NH4 (mg/L)"), "es")
  expect_identical(unname(ch), c("CH4 (mL)", "H2S (ppm)", "NH4 (mg/L)"))
  expect_identical(names(ch)[1], "CH4 (mL)")
  expect_match(names(ch)[2], "censurados: 4", fixed = TRUE)
  expect_match(names(ch)[3], "no numéricos: 2", fixed = TRUE)
  expect_match(names(response_choices(d, "H2S (ppm)", "en")), "censored: 4")
})

test_that("a single censored value does not read as a wrong plural", {
  d <- data.frame(g = rep(c("a", "b"), each = 3),
                  y = c("1.2", "<LD", "1.5", "2.1", "2.4", "2.2"))
  txt <- issue_text(response_cell_issues(d, "y")[[1]], "es")
  expect_match(txt, "(n = 1;", fixed = TRUE)
  expect_no_match(txt, "1 valores")
})

## --- step 2 and the engine: a censored response is blocked --------------------

test_that("a censored response blocks its analysis until it is declared missing", {
  d <- fixture("censored.csv")
  h2s <- "H2S (ppm)"
  blocked <- response_cell_issues(d, h2s)
  expect_true(has_errors(blocked))
  expect_identical(keys_in(blocked), "val_response_censored")
  expect_match(issue_text(blocked[[1]], "es"), "resuélvelos en origen")

  declared <- response_cell_issues(d, h2s, censored_na = h2s)
  expect_false(has_errors(declared))
  expect_identical(keys_in(declared), "val_response_censored_na")
  expect_identical(declared[[1]]$level, "warning")

  # stray text is read as missing, with its count
  nh4 <- response_cell_issues(d, "NH4 (mg/L)")
  expect_identical(keys_in(nh4), "val_response_text_na")
  expect_identical(nh4[[1]]$args$n, 2L)
  expect_length(response_cell_issues(d, "CH4 (mL)"), 0)

  expect_true(has_errors(validate_selection(d, h2s, "tratamiento")))
  expect_false(has_errors(validate_selection(d, h2s, "tratamiento",
                                             censored_na = h2s)))
  expect_false(has_errors(validate_selection(d, "NH4 (mg/L)", "tratamiento")))
})

test_that("the engine refuses censored values, and reports them once declared", {
  d <- fixture("censored.csv")
  h2s <- "H2S (ppm)"
  expect_error(run_analysis(d, vars_for(h2s, "tratamiento")), "censored")

  st <- run_analysis(d, vars_for(h2s, "tratamiento", censored_na = h2s))
  expect_identical(st$oneway$global$N, 8L)     # 12 rows, 4 censored left out
  expect_true("val_response_censored_na" %in% keys_in(st$issues))
  # nothing was put in their place: the analysed values are the 8 figures
  y <- as_numeric_response(st$data[[h2s]])
  expect_identical(sum(!is.na(y)), 8L)
  expect_identical(cell_kinds(st$data[[h2s]])[is.na(y)], rep("censored", 4))
  expect_equal(sum(st$oneway$global$N), sum(!is.na(y)))

  nh4 <- run_analysis(d, vars_for("NH4 (mg/L)", "tratamiento"))
  expect_identical(nh4$oneway$global$N, 10L)
  expect_true("val_response_text_na" %in% keys_in(nh4$issues))
})

## --- decimal commas -------------------------------------------------------------

test_that("decimal commas block the column until the file is read with ','", {
  # Read with "." chosen by hand: the decimal mark is now detected by default
  # (dec = "auto", test-datos.R), which reads these numbers as numbers.
  d <- fixture("decimal_comma.csv", dec = ".")
  expect_true(is.character(d[["ST (%)"]]))
  expect_identical(column_type(d[["ST (%)"]]), "type_text_comma")
  iss <- validate_dataset(d)
  comma <- Filter(function(i) i$key == "val_decimal_comma_cells", iss)
  expect_length(comma, 2)
  expect_identical(comma[[1]]$args$n, 10L)
  expect_identical(keys_in(response_cell_issues(d, "ST (%)")),
                   "val_response_decimal_comma")
  expect_error(run_analysis(d, vars_for("ST (%)", "tratamiento")),
               "decimal mark")
  expect_identical(default_responses(d), character(0))

  d2 <- fixture("decimal_comma.csv", dec = ",")
  expect_true(is.numeric(d2[["ST (%)"]]))
  expect_equal(d2[["ST (%)"]][1], 12.08)
  expect_length(cell_problems(d2)$column, 0)
  # one response is ticked (NC-3, Numora 1.2.0); the candidates, in order
  expect_identical(default_responses(d2), "ST (%)")
  expect_setequal(default_responses(d2, max_n = 3), c("ST (%)", "SV (%ST)"))
  expect_equal(fixture("decimal_comma.csv")[["ST (%)"]], d2[["ST (%)"]])
})

test_that("a censored value below row 1000 of a workbook is not a silent NA", {
  d <- fixture("late_censored.xlsx")
  expect_identical(nrow(d), 1200L)
  expect_true(is.character(d$y))
  p <- cell_problems(d)
  expect_identical(p$n_censored, 1L)
  expect_identical(p$ex_censored, "\"<0,5\"")
  expect_identical(cell_kinds(d$y[1100]), "censored")
})

## --- times, dates, orders and identifiers ---------------------------------------

test_that("time, date and order columns are recognised by name", {
  time <- c("tiempo_d", "Time (h)", "t_d", "t", "t (h)", "hora", "Día",
            "days", "Elapsed time")
  for (nm in time) expect_identical(time_kind(nm, 1:3), "time", info = nm)
  for (nm in c("fecha", "Date", "Sampling date"))
    expect_identical(time_kind(nm, 1:3), "date", info = nm)
  for (nm in c("SamplingDay", "n_muestreo", "orden", "Cycle"))
    expect_identical(time_kind(nm, 1:3), "order", info = nm)
  # times that are results, not the time axis of the experiment
  results <- c("lag_time_d", "CH4_per_day", "orden_reaccion", "HRT_d", "pH",
               "T90", "time_to_90pct", "k (1/d)", "tasa (mL/d)", "tratamiento")
  for (nm in results) expect_true(is.na(time_kind(nm, 1:3)), info = nm)
  # a bare capital T heads a temperature; the place, the method or the volume
  # of a sampling is a factor or a measurement, not a time
  for (nm in c("T", "Tª", "Punto de muestreo", "Sampling site",
               "Tipo de muestreo", "Volumen muestreo (mL)")) {
    expect_true(is.na(time_kind(nm, 1:3)), info = nm)
  }
  for (nm in c("t", "T (h)", "T_d")) {
    expect_identical(time_kind(nm, 1:3), "time", info = nm)
  }
})

test_that("time and date columns are recognised by content", {
  expect_identical(time_kind("x", as.Date("2026-01-01") + 0:2), "date")
  expect_identical(time_kind("x", as.POSIXct("2026-01-01 10:00", tz = "UTC")),
                   "date")
  expect_identical(time_kind("x", as.difftime(1:3, units = "days")), "time")
  expect_identical(time_kind("x", c("2026-03-02", "2026-03-05")), "date")
  expect_identical(time_kind("x", c("02/03/2026", "05/03/2026 10:15")), "date")
  expect_identical(time_kind("x", c("10:00", "10:15", "9:50")), "time")
  expect_true(is.na(time_kind("x", c("A", "B"))))
  expect_true(is.na(time_kind("x", 1:3)))

  d <- fixture("bottles_6x5.csv")
  expect_identical(time_columns(d),
                   c(fecha = "date", hora = "time", tiempo_d = "time"))
  # the sampling-order column chosen by the user counts whatever its name
  expect_identical(time_columns(d, extra = "pH")[["pH"]], "order")
  expect_identical(name_tokens("SamplingDay (h)"), c("sampling", "day", "h"))
})

test_that("identifiers are recognised by name and by content", {
  d <- fixture("bottles_6x5.csv")
  expect_identical(id_columns(d), "botella")
  expect_identical(id_columns(fixture("continuous_reactor.csv")), "sample_id")
  expect_identical(id_columns(fixture("bmp.csv")), "botella")
  expect_identical(id_columns(fixture("censored.csv")), "replica")

  # a row index and a code on every row
  x <- data.frame(n = 1:6, code = paste0("S", 1:6), g = rep(c("a", "b"), 3),
                  y = c(1.1, 2.3, 3.2, 4.8, 5.1, 6.6))
  expect_setequal(id_columns(x), c("n", "code"))

  # a column that follows labels over shared sampling times is an identifier
  u <- data.frame(unit = rep(c("u1", "u2", "u3"), each = 3), dia = rep(1:3, 3),
                  g = rep(c("a", "a", "b"), each = 3))
  expect_identical(id_columns(u), "unit")
  expect_true(follows_units_over_time(u$unit, u["dia"]))
  expect_false(follows_units_over_time(u$g, u["dia"]))

  # a clock time that differs on every row cannot tell a bottle from a
  # treatment; a column named as a factor is never an identifier
  j <- d
  j$tiempo_d <- j$tiempo_d + 0.001 * seq_len(nrow(j))
  j$fecha <- NULL; j$hora <- NULL
  expect_identical(id_columns(j), "botella")
  expect_false(follows_units_over_time(j$tratamiento, j["tiempo_d"]))
  expect_false("etapa" %in% id_columns(fixture("continuous_reactor.csv")))
})

test_that("times, dates and identifiers are never pre-selected", {
  d <- fixture("bottles_6x5.csv")
  expect_identical(default_responses(d), "CH4 acumulado (mL)")   # one ticked (NC-3)
  expect_identical(default_responses(d, max_n = 3), c("CH4 acumulado (mL)", "pH"))
  expect_identical(default_group(d), "tratamiento")

  c <- fixture("continuous_reactor.csv")
  expect_identical(default_responses(c, max_n = 3), c("CH4 (%)", "pH"))   # AGV is blocked
  expect_identical(default_group(c), "etapa")

  b <- fixture("bmp.csv")
  expect_identical(default_responses(b), "BMP (NmL CH4/g SV)")
  expect_identical(default_responses(b, max_n = 3),
                   c("BMP (NmL CH4/g SV)", "CH4 neto (NmL)", "CH4 bruto (NmL)"))
  expect_identical(default_group(b), "material")

  expect_identical(default_responses(fixture("censored.csv")), "CH4 (mL)")
  expect_identical(default_group(fixture("censored.csv")), "tratamiento")

  # nothing safe to guess: bottles and times only
  only <- data.frame(botella = rep(c("B1", "B2", "B3"), each = 2),
                     dia = rep(c(0, 7), 3), y = c(1.2, 3.4, 1.1, 3.9, 1.5, 3.1))
  expect_identical(default_group(only), "")
  expect_identical(default_responses(only), "y")
  # a factor with one row per level is not a sensible guess either
  expect_identical(default_group(data.frame(g = c("a", "b", "c"),
                                            y = c(1.5, 2.5, 3.5))), "")
})

test_that("the time columns are reported in step 1", {
  iss <- validate_dataset(fixture("bottles_6x5.csv"))
  tc <- Filter(function(i) i$key == "val_time_columns", iss)
  expect_length(tc, 1)
  expect_identical(tc[[1]]$level, "info")
  expect_identical(tc[[1]]$args$cols, "fecha, hora, tiempo_d")
  expect_false(has_errors(iss))
})

## --- the 6 bottles x 5 samplings ----------------------------------------------

test_that("6 bottles sampled 5 times are not analysed as 30 units", {
  d <- fixture("bottles_6x5.csv")
  ch4 <- "CH4 acumulado (mL)"

  # without an identifier: blocked, with the reason. The bottle column follows
  # the same six labels through the five samplings, so declaring every row an
  # independent unit is refused and the analyst is pointed to that column.
  st <- detect_unit_structure(d, NULL, "tratamiento")
  expect_identical(st$status, "units_over_time")
  expect_identical(st$time_cols, c("fecha", "hora", "tiempo_d"))
  expect_identical(st$unit_cols, "botella")
  expect_identical(unit_classes_for(st$status), character(0))
  for (cls in list(NULL, "rows_independent", "independent")) {
    dec <- unit_decision(st, cls)
    expect_identical(dec$action, "block")
    expect_identical(keys_in(dec$issues), "val_unit_units_over_time")
  }
  expect_match(issue_text(dec$issues[[1]], "en"),
               "Point to botella as the unit identifier", fixed = TRUE)
  expect_match(unit_status_text(st, "es"), "B1, B2, B3", fixed = TRUE)
  for (cls in list(NULL, "rows_independent")) {
    expect_error(run_analysis(d, vars_for(ch4, "tratamiento", unit_class = cls)),
                 "follows the same units")
  }
  # a sample code on every row does not hide the bottles either
  coded <- d
  coded$muestra <- sprintf("M%02d", seq_len(nrow(d)))
  sc <- detect_unit_structure(coded, "muestra", "tratamiento")
  expect_identical(sc$status, "units_over_time")
  expect_identical(unit_decision(sc, "rows_independent")$action, "block")
  expect_error(run_analysis(coded, vars_for(ch4, "tratamiento", "muestra",
                                            "rows_independent")))

  # with the bottle as identifier: each bottle is a time course
  sb <- detect_unit_structure(d, "botella", "tratamiento")
  expect_identical(sb$status, "nested_time")
  expect_identical(sb$n_ids, 6L)
  expect_identical(sb$max_per_id, 5L)
  expect_false("technical" %in% unit_classes_for(sb$status))
  # A time course is blocked whatever else it is called, and the message
  # points to the curves or to an endpoint. The "biological" and "independent"
  # classifications used to analyse the 30 rows as units (to-do A1): no
  # classification does now; only the curves are offered (Numora 1.0.1).
  expect_identical(unit_classes_for(sb$status), "curves")
  for (cls in list(NULL, "technical", "repeated", "biological",
                   "independent")) {
    dec <- unit_decision(sb, cls)
    expect_identical(dec$action, "block")
    expect_identical(keys_in(dec$issues), "val_unit_time_course")
    expect_error(run_analysis(d, vars_for(ch4, "tratamiento", "botella", cls)),
                 "time course of a single unit")
  }
  expect_match(issue_text(unit_decision(sb, "repeated")$issues[[1]], "es"),
               "BioTracker o a mano")

  # the endpoint -- the last sampling of every bottle -- is 6 units
  last <- d[d$tiempo_d == max(d$tiempo_d), ]
  se <- detect_unit_structure(last, "botella", "tratamiento")
  expect_identical(se$status, "unique")
  end <- run_analysis(last, vars_for(ch4, "tratamiento", "botella"))
  expect_identical(end$oneway$global$N, 6L)
  expect_identical(end$unit$decision$action, "none")
  expect_no_match(end$oneway$global$Confidence_reasons, "conf_rows_declared")
})

test_that("rows placed in time can be declared independent when nothing contradicts it", {
  # Destructive sampling: one bottle opened per treatment and sampling day,
  # with no column that comes back at every sampling.
  set.seed(7)
  des <- data.frame(tratamiento = rep(c("A", "B"), each = 8),
                    dia = rep(c(0, 3, 7, 14), 4),
                    y = round(c(rnorm(8, 10), rnorm(8, 12)), 2))
  st <- detect_unit_structure(des, NULL, "tratamiento")
  expect_identical(st$status, "no_id_time")
  expect_identical(st$time_cols, "dia")
  expect_identical(unit_decision(st)$action, "block")
  expect_match(unit_status_text(st, "es"), "6 botellas muestreadas 5 veces")
  expect_error(run_analysis(des, vars_for("y", "tratamiento")),
               "placed in time")

  # declared independent: every row analysed, with low confidence and the
  # declaration in the issues, the rationale and the methods
  decl <- run_analysis(des, vars_for("y", "tratamiento",
                                     unit_class = "rows_independent"))
  g <- decl$oneway$global
  expect_identical(g$N, 16L)
  expect_identical(g$Confidence, "low")
  expect_match(g$Confidence_reasons, "conf_rows_declared")
  expect_identical(decl$unit$decision$action, "declared")
  expect_true("val_unit_rows_declared" %in% keys_in(decl$issues))
  rat <- vapply(decl$oneway$results[["y"]]$rationale, `[[`, "", "key")
  expect_true("rat_unit_rows_declared" %in% rat)
  expect_match(unit_sentence(decl, "en"), "explicit declaration")
})

test_that("only labels that come back at shared times follow units over time", {
  b <- fixture("bottles_6x5.csv")
  tc <- c("fecha", "hora", "tiempo_d")
  expect_identical(unit_columns_over_time(b, tc, exclude = "tratamiento"),
                   "botella")
  # a clock time of the day is no evidence: replicate injections of one
  # sample are written at different minutes too
  expect_identical(unit_columns_over_time(b, "hora", exclude = "tratamiento"),
                   character(0))
  # a measurement is never a label, even when its values repeat
  m <- data.frame(dia = rep(c(1, 2, 3), 2), x = rep(c(1.5, 2.5), each = 3))
  expect_identical(unit_columns_over_time(m, "dia"), character(0))
  m$x <- rep(c(1, 2), each = 3)
  expect_identical(unit_columns_over_time(m, "dia"), "x")
  m$x <- rep(c(TRUE, FALSE), each = 3)
  expect_identical(unit_columns_over_time(m, "dia"), character(0))

  # two continuous reactors sampled on the same days: the experiment column
  # is the unit, and the stages of one reactor cannot be declared independent
  r <- fixture("continuous_reactor.csv")
  expect_identical(detect_unit_structure(r, NULL, "etapa")$status,
                   "no_id_time")
  other <- r
  other$experimento <- "R2"
  s2 <- detect_unit_structure(rbind(r, other), NULL, "etapa")
  expect_identical(s2$status, "units_over_time")
  expect_identical(s2$unit_cols, "experimento")
  expect_identical(s2$examples, c("R1", "R2"))
})

test_that("a sensitivity scenario holding the time courses is left out", {
  d <- fixture("bottles_6x5.csv")
  last <- d[d$tiempo_d == max(d$tiempo_d), ]
  v <- vars_for("CH4 acumulado (mL)", "tratamiento", "botella")
  dec <- unit_decision(detect_unit_structure(last, "botella", "tratamiento"))
  expect_null(prepare_analysis_data(d, v, dec))
  expect_identical(nrow(prepare_analysis_data(last, v, dec)), 6L)

  # the full data (30 rows) would have been a scenario of the endpoint analysis
  st <- run_analysis(last, v, raw = d)
  expect_identical(st$oneway$global$N, 6L)
  # with 3 + 3 bottles the trimmed (robust) scenario is left out by design
  # (SMALL_N_MAX), so only the absence of full_data is checked
  expect_false("full_data" %in% st$sensitivity$scenarios)
})

## --- the other reactors ----------------------------------------------------------

test_that("one continuous reactor: unique samples placed in time need a declaration", {
  d <- fixture("continuous_reactor.csv")
  st <- detect_unit_structure(d, "sample_id", "etapa")
  expect_identical(st$status, "unique_time")
  expect_identical(st$time_cols,
                   c("fecha", "hora", "tiempo_d", "tiempo_etapa_h"))
  # Numora 2.7.0: or one reactor through its stages (test-un-reactor.R).
  expect_identical(unit_classes_for(st$status), c("rows_independent", "single_unit"))
  expect_identical(keys_in(unit_decision(st)$issues), "val_unit_unique_time")
  expect_error(run_analysis(d, vars_for("CH4 (%)", "etapa", "sample_id")))
  expect_identical(unit_decision(st, "rows_independent")$action, "declared")
  # the censored fatty acids are found as well
  expect_identical(cell_problems(d)$column, "AGV (mg/L)")
  expect_identical(cell_problems(d)$n_censored, 2L)
})

test_that("a BMP test, one row per bottle, runs without any declaration", {
  d <- fixture("bmp.csv")
  expect_length(time_columns(d), 0)
  expect_identical(detect_unit_structure(d, NULL, "material")$status, "no_id")
  expect_identical(detect_unit_structure(d, "botella", "material")$status,
                   "unique")
  st <- run_analysis(d, vars_for("BMP (NmL CH4/g SV)", "material", "botella"))
  expect_identical(st$oneway$global$N, 12L)
  expect_identical(st$unit$decision$action, "none")
})

## --- step 2 in the interface ------------------------------------------------------

# The updates the module sends to its selectors, captured from the test
# session instead of a browser.
selector_updates <- function(df, manifest = NULL,
                             responses = "CH4 acumulado (mL)",
                             group = "tratamiento") {
  rv <- shiny::reactiveValues(raw = NULL, lang = "es", manifest = manifest,
                              vars = NULL)
  box <- new.env()
  box$sent <- list()
  shiny::testServer(mod_variables_server, args = list(rv = rv), {
    root <- session$rootScope()
    unlockBinding("sendInputMessage", root)
    root$sendInputMessage <- function(inputId, message) {
      box$sent[[inputId]] <- message
    }
    rv$raw <- df
    session$flushReact()
    session$setInputs(responses = responses, group = group,
                      id_col = "", factor2 = "", order_col = "")
    box$vars <- rv$vars
    box$unit <- output$unit
  })
  box
}

test_that("step 2 pre-selects no time or identifier, and nothing under a manifest", {
  d <- fixture("bottles_6x5.csv")
  plain <- selector_updates(d)
  expect_identical(plain$sent$responses$value, "CH4 acumulado (mL)")   # one (NC-3)
  expect_identical(plain$sent$group$value, "tratamiento")
  expect_identical(plain$vars$censored_na, character(0))
  # the unit card points to the bottle column, and offers no declaration
  expect_match(plain$unit$html, "Indica botella como identificador",
               fixed = TRUE)
  expect_no_match(plain$unit$html, "unit_class")
  # rows that nothing ties together over time are offered the declaration
  reactor <- selector_updates(fixture("continuous_reactor.csv"),
                              responses = "CH4 (%)", group = "etapa")
  expect_identical(reactor$sent$group$value, "etapa")
  expect_match(reactor$unit$html, "unit_class")
  expect_match(reactor$unit$html, "Cada fila es una unidad experimental")
})

## --- Inf, -Inf y NaN son valores que faltan (NB-5) -----------------------------------

test_that("Inf, -Inf and NaN are missing values, said with Numora's own words (NB-5)", {
  expect_identical(as_numeric_response(c("1", "inf", "-Inf", "NaN", "2.5")),
                   c(1, NA, NA, NA, 2.5))
  expect_identical(as_numeric_response(c(1, Inf, -Inf, NaN, NA)), c(1, NA, NA, NA, NA))
  expect_identical(cell_kinds(c("1", "Inf", "x", "")),
                   c("number", "nonfinite", "text", "missing"))
  expect_identical(nonfinite_cells(c(1, Inf, NaN, 2))$n, 2L)
  expect_identical(nonfinite_cells(c("a", "b"))$n, 0L)

  csv <- tempfile(fileext = ".csv")
  writeLines(c("g,y", "A,1.2", "A,1.5", "A,inf", "A,1.4", "B,2.1", "B,2.2", "B,2.6",
               "C,3.0", "C,NaN", "C,3.3", "C,-Inf", "C,3.1"), csv)
  d <- read_dataset(csv, "x.csv")
  unlink(csv)
  keys <- function(iss) vapply(iss, function(i) i$key, character(1))
  ds <- validate_dataset(d)
  expect_true("val_nonfinite_cells" %in% keys(ds))
  sel <- validate_selection(d, "y", "g")
  expect_true("val_response_nonfinite_na" %in% keys(sel))
  expect_false(has_errors(sel))
  hit <- Filter(function(i) identical(i$key, "val_response_nonfinite_na"), sel)[[1]]
  expect_identical(hit$args$n, 3L)
  expect_match(issue_text(hit, "es"), "infinitos o indefinidos", fixed = TRUE)
  expect_match(issue_text(hit, "en"), "infinite or undefined", fixed = TRUE)
  # the analysis runs without them, and the R script reads them the same way
  st <- run_analysis(d, one_way_vars())
  expect_identical(st$oneway$global$N, 9L)
  expect_true(is.finite(st$oneway$global$P_value))
  out <- gr_run(st)
  expect_true(any(grepl("x[!is.finite(x)] <- NA", out$text, fixed = TRUE)))
  gr_compare(st$oneway$global, out$res$un_factor$global, "Parameter",
             c("N", "P_value", "Estimate"), 1e-8, character(0), "NB-5")
})


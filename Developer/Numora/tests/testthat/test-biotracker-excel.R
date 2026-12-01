## N1: the "Excel for Numora" that BioTracker exports (data_bt_excel.R).
##
## fixtures/biotracker-excel holds three files exported by BioTracker 2.4.0
## from its synthetic examples: Botellas.xlsx (15 bottles x 8 samplings),
## Airlift.xlsx (one reactor, 18 samplings, stages) and BMP.xlsx (9 bottles,
## one row each). The other cases (a study with two experiments, the CSV,
## the English version, cell states, blanks and an error stamp) are built
## here from them, the way BioTracker writes them.

bx_fixture <- function(name) file.path("..", "fixtures", "biotracker-excel", name)

# The sheets of a workbook, as data frames (notes without a header).
bx_sheets <- function(path) {
  sh <- readxl::excel_sheets(path)
  stats::setNames(lapply(sh, function(s) {
    as.data.frame(suppressMessages(readxl::read_excel(
      path, sheet = s, col_names = !s %in% c("notas", "notes"))),
      check.names = FALSE, stringsAsFactors = FALSE)
  }), sh)
}

# Write sheets back as BioTracker does (write_numora_excel()).
bx_write <- function(sheets, file = tempfile(fileext = ".xlsx")) {
  wb <- openxlsx::createWorkbook()
  for (s in names(sheets)) {
    openxlsx::addWorksheet(wb, s)
    x <- sheets[[s]]
    if (s %in% c("notas", "notes")) x <- as.character(x[[1]])
    openxlsx::writeData(wb, s, x, na.string = "")
  }
  openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
  file
}

# The data sheet as the CSV of BioTracker (UTF-8, ",", empty cells).
bx_write_csv <- function(df, file = tempfile(fileext = ".csv")) {
  utils::write.table(df, file, sep = ",", na = "", row.names = FALSE,
                     fileEncoding = "UTF-8")
  file
}

# The same sheets in English.
bx_english <- function(sheets) {
  es <- BX_COLUMNS$es; en <- BX_COLUMNS$en
  d <- sheets$datos
  names(d) <- ifelse(names(d) %in% es, en[match(names(d), es)], names(d))
  names(d) <- sub(" · estado$", " · state", names(d))
  d[[en[["role"]]]] <- c(Tratamiento = "Treatment", "Control positivo" = "Positive control",
                         "Control negativo" = "Negative control", Blanco = "Blank")[d[[en[["role"]]]]]
  v <- sheets$variables
  names(v) <- c("Column", "Variable", "Unit", "Group", "Description")
  m <- sheets$manifiesto
  names(m) <- c("Field", "Value")
  m$Field <- c("Export", "Export date", "Software", "Calculation version", "File schema",
               "Policy fingerprint", "Experiment", "Identifier", "Experiment SHA-256 (JSON)",
               "Audit trail chain (SHA-256 head, sealed entries)", "R")[seq_len(nrow(m))]
  list(data = d, variables = v, notes = sheets$notas, manifest = m)
}

## --- recognition --------------------------------------------------------------

test_that("the three exports of BioTracker are recognised, and other files are not", {
  for (f in c("Botellas.xlsx", "Airlift.xlsx", "BMP.xlsx")) {
    df <- read_dataset(bx_fixture(f), f)
    expect_true(is_bt_excel(df), info = f)
    expect_identical(bx_language(df), "es", info = f)
    d <- bx_load(bx_fixture(f))
    src <- bt_source_of(d)
    expect_identical(src$kind, BX_KIND)
    expect_identical(src$format, "xlsx")
    expect_length(src$experiments, 1L)
    expect_match(src$experiments[[1]]$sha256, "^[0-9a-f]{64}$")
    expect_match(src$biotracker$version, "^2[.]4")
  }
  expect_false(is_bt_excel(make_demo_data()))
  expect_false(is_bt_excel(read_dataset(file.path("..", "fixtures", "io", "short_header.csv"))))
  expect_null(bx_open(make_demo_data()))
  expect_null(bx_source(make_demo_data()))
})

## --- bottles: unit, factor, time, pseudoreplication ---------------------------------

test_that("bottles: the unit is the bottle, the factor the treatment, the time the day", {
  d <- bx_load(bx_fixture("Botellas.xlsx"))
  src <- bt_source_of(d)
  p <- bx_defaults(d)
  expect_identical(p$id_col, "Unidad")
  expect_identical(p$group, "Tratamiento")
  expect_identical(p$order_col, "Día")
  expect_identical(p$factor2, "")
  # The generic guess would have taken the sample for the unit.
  expect_identical(id_columns(d)[1], "Muestra")
  expect_false(any(c("Muestra", "Muestreo", "Fecha", "Hora") %in% p$id_col))
  expect_false(any(p$responses %in% src$fixed))
  # What was consumed, not the composition of the headspace that opens the
  # file («CH4 espacio de cabeza (%)», the proposal up to 2.0.0).
  expect_identical(p$responses, "CH4 consumido (mg)")
  expect_identical(src$n_units, 15L)

  # The rows of a bottle are its time course: blocked, with the way out.
  st <- detect_unit_structure(d, p$id_col, p$group, p$order_col)
  expect_identical(st$status, "nested_time")
  expect_identical(unit_decision(st)$action, "block")
  hint <- bx_unit_hint(src, st)
  expect_identical(hint[[1]]$key, "bx_reduce_hint")
  expect_match(issue_text(hint[[1]], "es"), "Últimas observaciones", fixed = TRUE)
  expect_match(issue_text(hint[[1]], "en"), "Last observations", fixed = TRUE)
  v <- list(responses = "CH4 consumido (mg)", group = p$group, factor2 = NULL,
            order_col = p$order_col, id_col = p$id_col, unit_class = NULL)
  expect_error(run_analysis(d, v), "time")

  # The last sampling of each bottle (step 3, "tail" with one observation)
  # gives one row per bottle, and the analysis runs with the bottles as units.
  f <- filter_stable(d, "CH4 consumido (mg)", by = "Tratamiento", method = "tail",
                     n_tail = 1, order_col = "Día", unit = "Unidad")
  expect_identical(nrow(f$data), 15L)
  expect_identical(bt_source_of(f$data)$kind, BX_KIND)
  st <- run_analysis(f$data, v, analysis_options(n_perm = 99, validation = character(0)), raw = d)
  expect_identical(sum(st$oneway$desc$n), 15L)
  expect_identical(st$provenance$source$kind, BX_KIND)

  # Pseudoreplication is said in the data step, in both languages.
  keys <- vapply(bx_issues(d), function(i) i$key, "")
  expect_true("bx_pseudorep" %in% keys)
  expect_false("bx_single_unit" %in% keys)
  txt <- issue_text(bx_issues(d)[[which(keys == "bx_pseudorep")]], "en")
  expect_match(txt, "not independent replicates", fixed = TRUE)
  expect_match(txt, "(Unidad)", fixed = TRUE)
})

test_that("labels and units come from the variables sheet", {
  d <- bx_load(bx_fixture("Botellas.xlsx"))
  m <- bx_manifest(d)
  expect_identical(response_label(m, "CH4 consumido (mg)", "es"), "CH4 consumido")
  expect_identical(response_unit(m, "CH4 consumido (mg)"), "mg")
  expect_identical(response_label(m, "CH4 consumido (% del inicial) (%)", "en"),
                   "CH4 consumido (% del inicial)")
  expect_identical(response_unit(m, "pH (laboratorio)"), "")
  expect_identical(column_axis_label(m, "Velocidad CH4 (mg·h-1)", "es"),
                   "Velocidad CH4 (mg·h-1)")
  expect_identical(column_axis_label(m, "SSV (por OD) (g·L-1)", "es", pretty = TRUE),
                   "SSV (por OD) (g·L⁻¹)")
  # Any other column keeps its name.
  expect_identical(column_label(m, "Tratamiento", "es"), "Tratamiento")
  vt <- bx_variables_table(bt_source_of(d), "es")
  expect_identical(nrow(vt), 12L)
  expect_true("Descripción" %in% names(vt))
})

## --- a single reactor: its stages (Numora 2.7.0) --------------------------------------

test_that("a single reactor: the stage is proposed, for «One reactor», and it says why", {
  d <- bx_load(bx_fixture("Airlift.xlsx"))
  p <- bx_defaults(d)
  expect_identical(p$id_col, "Unidad")
  # Before 2.7.0 nothing was proposed: the stages of one reactor had no
  # correct analysis. Now step 2 offers «One reactor: describe its stages».
  expect_identical(p$group, "Etapa")
  st <- detect_unit_structure(d, p$id_col, p$group, p$order_col)
  expect_identical(unit_classes_for(st$status, st)[1], "single_unit")
  expect_identical(p$order_col, "Día")
  # The generic guess proposed the stage.
  expect_identical(default_group(d), "Etapa")
  keys <- vapply(bx_issues(d), function(i) i$key, "")
  expect_true(all(c("bx_pseudorep", "bx_single_unit") %in% keys))
})

test_that("the steady-state period column of BioTracker 2.5 is a fixed column, never a response", {
  sh <- bx_sheets(bx_fixture("Airlift.xlsx"))
  d0 <- sh$datos
  k <- match("Estado estacionario", names(d0))
  per <- ifelse(d0[["Estado estacionario"]] %in% "Sí", paste(d0$Etapa, "· EE 1"), "")
  sh$datos <- data.frame(d0[seq_len(k)], "Tramo de estado estacionario" = per, d0[-seq_len(k)],
                         check.names = FALSE, stringsAsFactors = FALSE)
  f <- bx_write(sh)
  d <- bx_load(f, "Airlift.xlsx")
  resp <- vapply(bt_source_of(d)$responses, function(r) r$column, "")
  expect_false("Tramo de estado estacionario" %in% resp)
  expect_identical(sort(resp), sort(vapply(bt_source_of(bx_load(bx_fixture("Airlift.xlsx")))$responses, function(r) r$column, "")))
  expect_identical(bx_defaults(d)$group, "Etapa")
})

## --- BMP: one row per bottle, the whole route -------------------------------------------

test_that("BMP: one row per bottle, analysed, and the origin reaches the report", {
  d <- bx_load(bx_fixture("BMP.xlsx"))
  src <- bt_source_of(d)
  p <- bx_defaults(d)
  expect_identical(p$id_col, "Unidad")
  expect_identical(p$group, "Tratamiento")
  expect_identical(p$order_col, "")
  # Nothing here is «consumido» or «producido»: the first parameter, as before.
  expect_identical(p$responses, "BMP (NmL CH4/g SV)")
  expect_identical(detect_unit_structure(d, p$id_col, p$group)$status, "unique")
  v <- list(responses = "BMP (NmL CH4/g SV)", group = "Tratamiento", factor2 = NULL,
            order_col = NULL, id_col = "Unidad", unit_class = NULL)
  st <- run_analysis(d, v, analysis_options(n_perm = 99, validation = character(0)), source_name = "BMP.xlsx")
  expect_identical(sum(st$oneway$desc$n), 9L)
  expect_identical(response_label(st, "BMP (NmL CH4/g SV)", "es"), "BMP")
  expect_identical(response_unit(st, "BMP (NmL CH4/g SV)"), "NmL CH4/g SV")

  sha <- src$experiments[[1]]$sha256
  pt <- provenance_table(st$provenance, "es")
  expect_true(sha %in% pt[[2]])
  expect_true(any(grepl("Ejemplo - BMP", pt[[2]], fixed = TRUE)))
  html <- report_origin_html(st, "es")
  expect_match(html, tr("bx_origin", "es"), fixed = TRUE)
  expect_match(html, sha, fixed = TRUE)
  expect_match(html, "Ejemplo - BMP: purín de cerdo", fixed = TRUE)
  # its quotes escaped, as every text of the report (NC-5, Numora 1.2.0)
  expect_match(report_origin_html(st, "en"), html_escape(tr("bx_variables", "en")), fixed = TRUE)
  # The analysis record carries the origin; there is no return record for it.
  rec <- jsonlite::fromJSON(analysis_record_json(st), simplifyVector = FALSE)
  expect_identical(rec$source$kind, BX_KIND)
  expect_identical(rec$source$experiments[[1]]$sha256, sha)
})

## --- a study: several experiments ------------------------------------------------------

test_that("two experiments that reuse unit codes: the unit is experiment + unit", {
  s <- bx_sheets(bx_fixture("Airlift.xlsx"))
  a <- s$datos
  b <- a
  b$Experimento <- "Ejemplo - Airlift: segundo reactor"
  b$`Ectoína intracelular (mg/L)` <- b$`Ectoína intracelular (mg/L)` * 1.2
  s$datos <- rbind(a, b)
  m2 <- s$manifiesto
  m2$Valor[m2$Campo == "Experimento"] <- "Ejemplo - Airlift: segundo reactor"
  m2$Valor[m2$Campo == "Identificador"] <- "ejair2"
  m2$Valor[m2$Campo == "SHA-256 del experimento (JSON)"] <- strrep("ab", 32)
  s$manifiesto <- rbind(s$manifiesto, m2)
  f <- bx_write(s)
  d <- bx_load(f)
  src <- bt_source_of(d)
  expect_true(src$unit_combined)
  expect_identical(src$unit_col, "Experimento · Unidad")
  expect_identical(names(d)[match("Unidad", names(d)) + 1], "Experimento · Unidad")
  expect_identical(src$n_units, 2L)
  expect_length(src$experiments, 2L)
  p <- bx_defaults(d)
  expect_identical(p$id_col, "Experimento · Unidad")
  # One reactor per experiment and no treatment: the experiment is the factor.
  expect_identical(p$group, "Experimento")
  keys <- vapply(bx_issues(d), function(i) i$key, "")
  expect_true(all(c("bx_combined_unit", "bx_single_unit") %in% keys))
  ot <- bx_origin_table(src, "es")
  expect_match(ot[[2]][3], "ejair2", fixed = TRUE)
  expect_match(ot[[2]][4], strrep("ab", 32), fixed = TRUE)

  # Two bottle experiments with the same codes and treatments: the treatment
  # is the factor and each bottle of each experiment is a unit.
  s <- bx_sheets(bx_fixture("Botellas.xlsx"))
  b <- s$datos
  b$Experimento <- "Botellas: repetición"
  s$datos <- rbind(s$datos, b)
  d <- bx_load(bx_write(s))
  p <- bx_defaults(d)
  expect_identical(p$group, "Tratamiento")
  expect_identical(p$id_col, "Experimento · Unidad")
  expect_identical(bt_source_of(d)$n_units, 30L)
  st <- detect_unit_structure(d, p$id_col, p$group, p$order_col)
  expect_identical(st$status, "nested_time")
  expect_identical(st$n_units, 30L)

  # Different codes in each experiment: no column is added.
  s <- bx_sheets(bx_fixture("BMP.xlsx"))
  b <- s$datos
  b$Experimento <- "Otro BMP"
  b$Unidad <- paste0(b$Unidad, "b")
  s$datos <- rbind(s$datos, b)
  d <- bx_load(bx_write(s))
  expect_false(bt_source_of(d)$unit_combined)
  expect_identical(bx_defaults(d)$id_col, "Unidad")
})

## --- the CSV and the English version ------------------------------------------------------

test_that("the CSV (data only) is recognised, with labels and units from its headers", {
  s <- bx_sheets(bx_fixture("Botellas.xlsx"))
  f <- bx_write_csv(s$datos)
  d <- bx_load(f, "Botellas.csv")
  src <- bt_source_of(d)
  expect_identical(src$format, "csv")
  expect_length(src$experiments, 0L)
  expect_identical(src$experiment_name, "Ejemplo - Botellas: salinidad y consumo de metano")
  p <- bx_defaults(d)
  expect_identical(c(p$id_col, p$group, p$order_col), c("Unidad", "Tratamiento", "Día"))
  m <- bx_manifest(d)
  expect_identical(response_label(m, "CH4 consumido (mg)", "es"), "CH4 consumido")
  expect_identical(response_unit(m, "Velocidad CH4 (mg·h-1)"), "mg·h-1")
  # "pH (laboratorio)" is not a unit; "(%)" after "(% del inicial)" is.
  expect_identical(response_unit(m, "pH (laboratorio)"), "")
  expect_identical(response_label(m, "pH (laboratorio)", "es"), "pH (laboratorio)")
  expect_identical(response_unit(m, "CH4 consumido (% del inicial) (%)"), "%")
  expect_identical(bx_split_header("OD600"), list(label = "OD600", unit = ""))
  # RF-36: a percentage that says of what, and a short word that is no unit
  expect_identical(bx_split_header("CH4 consumido (% del inicial)"),
                   list(label = "CH4 consumido (% del inicial)", unit = "%"))
  expect_identical(bx_split_header("CH4 consumed (% of initial)")$unit, "%")
  expect_identical(bx_split_header("pH (lab)"), list(label = "pH (lab)", unit = ""))
  expect_identical(bx_split_header("ORP (mV)"), list(label = "ORP", unit = "mV"))
  expect_identical(bx_split_header("T80 (d)")$unit, "d")
  expect_identical(bx_split_header("Temperatura (ºC)")$unit, "ºC")
  expect_identical(bx_split_header("Sobrepresión máx. (mbar)")$unit, "mbar")
  ot <- bx_origin_table(src, "en")
  expect_identical(ot[[2]][1], tr("bx_kind_csv", "en"))
})

test_that("the English version is recognised the same way", {
  en <- bx_english(bx_sheets(bx_fixture("Botellas.xlsx")))
  d <- bx_load(bx_write(en))
  src <- bt_source_of(d)
  expect_identical(src$lang, "en")
  p <- bx_defaults(d)
  expect_identical(c(p$id_col, p$group, p$order_col), c("Unit", "Treatment", "Day"))
  expect_match(src$experiments[[1]]$sha256, "^[0-9a-f]{64}$")
  expect_identical(src$experiments[[1]]$id, "ejbotnac")
  expect_identical(response_unit(bx_manifest(d), "CH4 consumido (mg)"), "mg")
  expect_identical(detect_unit_structure(d, p$id_col, p$group, p$order_col)$status,
                   "nested_time")
  # The English CSV too.
  d2 <- bx_load(bx_write_csv(en$data), "Bottles.csv")
  expect_identical(bx_defaults(d2)$id_col, "Unit")
})

## --- cell states, blanks and the error stamp ------------------------------------------------

# A BMP export with the cell states, a blank and the stamp of a calculation
# with errors, in the language `lang`.
bx_states_file <- function(lang = "es") {
  s <- bx_sheets(bx_fixture("BMP.xlsx"))
  d <- s$datos
  h <- "BMP (NmL CH4/g SV)"
  blank <- d[1, ]
  blank$Unidad <- "BLK1"; blank$Tratamiento <- "Inóculo"; blank$Papel <- "Blanco"
  d <- rbind(d, blank)
  st <- rep("", nrow(d))
  d[[h]][2] <- NA; st[2] <- "censurado (< LD)"
  d[[h]][6] <- NA; st[6] <- "no válido"
  st[4] <- "extrapolado"
  st[7] <- "imputado (heredado de una entrada)"
  at <- match(h, names(d))
  d <- data.frame(d[seq_len(at)], `BMP (NmL CH4/g SV) · estado` = st,
                  d[-seq_len(at)], check.names = FALSE, stringsAsFactors = FALSE)
  s$datos <- d
  s$notas <- data.frame(x = c("RESULTADO CON ERRORES EN LOS DATOS (2): corrígelos antes de usar estos números.",
                              as.character(s$notas[[1]])))
  if (lang == "en") {
    s <- bx_english(s)
    s$data[["BMP (NmL CH4/g SV) · state"]] <-
      c("", "censored (< LOD)", "", "extrapolated", "", "invalid",
        "imputed (inherited from an input)", rep("", nrow(s$data) - 7))
    s$notes <- data.frame(x = "RESULT WITH DATA ERRORS (2): fix them before using these numbers.")
  }
  bx_write(s)
}

test_that("the state columns mark censored values, are never offered, and are reported", {
  f <- bx_states_file()
  d <- bx_load(f)
  src <- bt_source_of(d)
  h <- "BMP (NmL CH4/g SV)"
  sc <- "BMP (NmL CH4/g SV) · estado"
  expect_identical(as.character(src$state_columns), sc)
  expect_identical(bx_hidden_columns(src), sc)
  # The empty censored cell is written back as "< LD": the censored-value
  # mechanism of Numora finds it.
  expect_identical(d[[h]][2], "< LD")
  expect_true(is.na(d[[h]][6]))
  expect_equal(as.numeric(d[[h]][1]), 353.1596, tolerance = 1e-4)
  cp <- cell_problems(d[h])
  expect_identical(cp$n_censored, 1L)
  expect_true(h %in% response_candidates(d))
  expect_false(sc %in% setdiff(response_candidates(d), bx_hidden_columns(src)))
  expect_false(sc %in% bx_defaults(d)$responses)
  expect_false(h %in% bx_defaults(d)$responses)          # blocked until declared
  iss <- response_cell_issues(d, h)
  expect_true(has_errors(iss))
  expect_false(has_errors(response_cell_issues(d, h, censored_na = h)))
  v <- list(responses = h, group = "Tratamiento", factor2 = NULL, order_col = NULL,
            id_col = "Unidad", unit_class = NULL, censored_na = h)
  st <- run_analysis(d, v, analysis_options(n_perm = 99, validation = character(0)))
  # 9 bottles, 1 censored and 1 invalid: 2 + 2 + 3.
  expect_identical(sort(as.integer(st$oneway$desc$n)), c(2L, 2L, 3L))

  r <- Filter(function(x) x$column == h, src$responses)[[1]]
  expect_identical(c(r$censored_n, r$invalid_n), c(1L, 1L))
  expect_identical(sort(names(r$states)), c("extrapolado", "imputado (heredado de una entrada)"))
  keys <- vapply(bx_issues(d), function(i) i$key, "")
  expect_true(all(c("bx_seal", "bx_censored", "bx_invalid", "bx_states", "bx_blanks_out") %in% keys))
  seal <- bx_issues(d)[[which(keys == "bx_seal")]]
  expect_identical(seal$level, "warning")
  expect_match(issue_text(seal, "es"), "RESULTADO CON ERRORES", fixed = TRUE)
  expect_match(bx_origin_table(src, "es")[[2]][10], "RESULTADO CON ERRORES", fixed = TRUE)
  vt <- bx_variables_table(src, "es")
  expect_match(vt[[6]][1], "1 censurado (< LD); 1 no válido; extrapolado (1)", fixed = TRUE)

  # The blank is left out unless asked for.
  expect_identical(nrow(d), 9L)
  expect_false("Blanco" %in% d$Papel)
  d2 <- bx_load(f, blanks = TRUE)
  expect_identical(nrow(d2), 10L)
  expect_true("bx_blanks_in" %in% vapply(bx_issues(d2), function(i) i$key, ""))
  expect_match(bx_origin_table(bt_source_of(d2), "es")[[2]][9], "1 fila incluida", fixed = TRUE)

  # In English: "< LOD", "Blank", "RESULT WITH DATA ERRORS".
  de <- bx_load(bx_states_file("en"))
  se <- bt_source_of(de)
  expect_identical(de[[h]][2], "< LOD")
  expect_identical(cell_problems(de[h])$n_censored, 1L)
  expect_identical(nrow(de), 9L)
  expect_true(nzchar(se$seal))
  expect_identical(bx_hidden_columns(se), "BMP (NmL CH4/g SV) · state")
})

test_that("a censored state with its limit is written back as \"<limit>\"", {
  # BioTracker (review of 13-10-2026, Q-5): "censurado (< 0,5)" carries the
  # limit of that value; each cell keeps its own instead of a common "< LD".
  s <- bx_sheets(bx_fixture("BMP.xlsx"))
  d <- s$datos
  h <- "BMP (NmL CH4/g SV)"
  st <- rep("", nrow(d))
  d[[h]][2] <- NA; st[2] <- "censurado (< 0,5)"
  d[[h]][3] <- NA; st[3] <- "censurado (< 10)"
  d[[h]][5] <- NA; st[5] <- "censurado (< LD)"
  at <- match(h, names(d))
  s$datos <- data.frame(d[seq_len(at)], `BMP (NmL CH4/g SV) · estado` = st,
                        d[-seq_len(at)], check.names = FALSE, stringsAsFactors = FALSE)
  x <- bx_load(bx_write(s))
  expect_identical(x[[h]][c(2, 3, 5)], c("<0.5", "<10", "< LD"))
  expect_identical(cell_problems(x[h])$n_censored, 3L)
  r <- Filter(function(z) z$column == h, bt_source_of(x)$responses)[[1]]
  expect_identical(r$censored_n, 3L)
  expect_null(r$.lim)
  # Different limits are known as such: not a tie below one common limit.
  x2 <- x; x2[[h]][5] <- "<1"
  expect_identical(censored_rank_plan(x2[[h]])$reason, "different_ld")
  # In English, "censored (< 0.5)".
  s2 <- bx_english(s)
  s2$data[["BMP (NmL CH4/g SV) · state"]] <- c("", "censored (< 0.5)", rep("", nrow(s2$data) - 2))
  s2$data[[h]][3] <- 1; s2$data[[h]][5] <- 1
  xe <- bx_load(bx_write(s2))
  expect_identical(xe[[h]][2], "<0.5")
})

test_that("the positive control is never proposed as the reference", {
  s <- bx_sheets(bx_fixture("BMP.xlsx"))
  s$datos$Papel[s$datos$Tratamiento == unique(s$datos$Tratamiento)[3]] <- "Control positivo"
  d <- bx_load(bx_write(s))
  lv <- unique(d$Tratamiento)
  m <- bx_manifest(d)
  expect_identical(as.character(unlist(m$numora$positive_controls)), lv[3])
  expect_identical(positive_control_levels(lv, m), lv[3])
  expect_false(identical(default_reference(lv, m)$level, lv[3]))
})

## --- the interface ------------------------------------------------------------------------

bx_html <- function(x) {
  if (is.null(x)) "" else if (is.character(x)) paste(x, collapse = "") else as.character(x$html %||% x)
}

test_that("step 1 says it is an Excel for Numora, with its origin and its notes", {
  rv <- numora_rv()
  shiny::testServer(mod_data_server, args = list(rv = rv), {
    session$setInputs(file = upload_df(bx_fixture("Botellas.xlsx")))
    expect_identical(nrow(rv$raw), 120L)
    expect_identical(bx_source(rv$manifest)$kind, BX_KIND)
    body <- bx_html(output$body)
    expect_match(body, "data-i18n=\"bx_origin\"", fixed = TRUE)
    expect_match(bx_html(output$bx_origin), "d13e5ed359b16b06", fixed = TRUE)
    expect_match(bx_html(output$bx_variables), "CH4 consumido", fixed = TRUE)
    expect_match(bx_html(output$bx_proposal), "unidad experimental = Unidad; factor = Tratamiento; tiempo = Día",
                 fixed = TRUE)
    expect_match(bx_html(output$alerts), "no son réplicas independientes", fixed = TRUE)

    # A generic file afterwards: no origin card, no manifest.
    session$setInputs(file = upload_df(file.path("..", "fixtures", "io", "short_header.csv")))
    expect_null(rv$manifest)
    expect_null(bt_source_of(rv$raw))
    expect_no_match(bx_html(output$body), "bx_origin", fixed = TRUE)
  })

  # The blanks: left out, and back in when asked for.
  f <- bx_states_file()
  rv <- numora_rv()
  shiny::testServer(mod_data_server, args = list(rv = rv), {
    session$setInputs(file = upload_df(f, "BMP estados.xlsx"))
    expect_identical(nrow(rv$raw), 9L)
    expect_match(bx_html(output$body), "bx_blanks", fixed = TRUE)
    expect_match(bx_html(output$alerts), "RESULTADO CON ERRORES", fixed = TRUE)
    session$setInputs(bx_blanks = TRUE)
    expect_identical(nrow(rv$raw), 10L)
    expect_identical(rv$source_name, "BMP estados.xlsx")
    expect_true(bt_source_of(rv$raw)$blanks_included)
    expect_match(bx_html(output$alerts), "El blanco está incluido (1 fila", fixed = TRUE)
    session$setInputs(bx_blanks = FALSE)
    expect_identical(nrow(rv$raw), 9L)
  })
})

test_that("step 2 points to one value per unit, and the state columns are not offered", {
  d <- bx_load(bx_fixture("Botellas.xlsx"))
  p <- bx_defaults(d)
  rv <- shiny::reactiveValues(lang = "es", raw = d, data = d, manifest = bx_manifest(d),
                              vars = NULL)
  shiny::testServer(mod_variables_server, args = list(rv = rv), {
    session$setInputs(responses = p$responses, group = p$group, factor2 = "",
                      order_col = p$order_col, id_col = p$id_col)
    expect_identical(rv$vars$id_col, "Unidad")
    a <- bx_html(output$alerts)
    expect_match(a, "Últimas observaciones", fixed = TRUE)
    expect_match(bx_html(output$unit), "serie temporal", fixed = TRUE)
    # Labels of the package mode reach the design table.
    expect_identical(names(design_table())[1], "Tratamiento")
    # RF-53: the figures count units; the rows, in small print
    n <- length(unique(d$Unidad)); k <- nrow(d)
    expect_identical(design_table()[[tr("tbl_units", "es")]],
                     as.integer(tapply(d$Unidad, factor(d$Tratamiento, design_table()[[1]]), function(x) length(unique(x)))))
    sh <- bx_html(output$shape)
    expect_match(sh, paste0('<div class="stat-value">', n, "</div>"), fixed = TRUE)
    expect_false(grepl(paste0('<div class="stat-value">', k, "</div>"), sh, fixed = TRUE))
    expect_match(sh, paste0(k, " filas"), fixed = TRUE)
    expect_match(bx_html(output$design_note), tr("vars_design_units", "es"), fixed = TRUE)
  })
})

## RF-55: in bottles, the reference is the normal condition of the culture.
test_that("a file of bottles proposes the positive control and leaves the control without inoculum out", {
  d <- bx_load(ej_numora("biotracker_salinidad.xlsx"), "biotracker_salinidad.xlsx")
  m <- bx_manifest(d)
  lv <- unique(as.character(d$Tratamiento))
  def <- default_reference(lv, m)
  pos <- lv[startsWith(lv, "Control positivo")]
  sin <- lv[startsWith(lv, "Control sin in")]
  expect_length(pos, 1L); expect_length(sin, 1L)
  expect_identical(def$level, pos)
  expect_identical(def$source, "culture")
  expect_identical(def$validation, sin)
  # what the step proposes to set aside follows the reference
  one <- d[!duplicated(d$Unidad), ]
  val <- default_validation(lv, m, pos)
  s <- validation_split(one, "Tratamiento", validation = val, reference = pos)
  expect_identical(s$levels, sin)
  expect_identical(s$reference_kept, pos)
  expect_false(sin %in% s$data$Tratamiento)
  expect_identical(default_validation(lv, m, sin), pos)
  # the engine, given nothing, sets aside the positive control alone, unless it
  # is the reference: BioTracker keeps the control without inoculum in
  man <- list(numora = bt_source_of(d)["positive_controls"])
  expect_identical(validation_split(one, "Tratamiento", reference = pos, manifest = man)$status, "none")
  # in the app, also for the curves, which have no selector
  p <- bx_defaults(d)
  v <- list(responses = p$responses[1], group = p$group, factor2 = NULL, id_col = p$id_col,
            order_col = p$order_col, unit_class = "curves")
  rv <- shiny::reactiveValues(lang = "es", raw = d, data = d, manifest = m, vars = v, filter = NULL)
  shiny::testServer(mod_analysis_server, args = list(rv = rv), {
    session$flushReact()
    expect_true(is_curves())
    html <- bx_html(output$reference_ui)
    expect_match(html, tr("an_reference_culture", "es"), fixed = TRUE)
    expect_match(html, tr("an_reference_no_inoculum", "es", levels = sin), fixed = TRUE)
    session$setInputs(modules = "oneway", estimand = "mean", comparisons = "all", reference = pos)
    session$setInputs(run = 1)
    expect_false(is.null(rv$results$curves))
    said <- Filter(function(i) identical(i$key, "val_validation_out_curves"), rv$results$issues)
    expect_length(said, 1L)
    expect_identical(said[[1]]$args$levels, sin)
  })
  # a negative control with inoculum stays in the comparisons
  b <- bx_load(ej_numora("biotracker_botellas.xlsx"), "biotracker_botellas.xlsx")
  db <- default_reference(unique(as.character(b$Tratamiento)), bx_manifest(b))
  expect_identical(db$source, "culture")
  expect_length(db$validation, 0L)
  # the cellulose of a BMP is never the reference
  p <- bx_load(ej_numora("biotracker_bmp.xlsx"), "biotracker_bmp.xlsx")
  dp <- default_reference(unique(as.character(p$Tratamiento)), bx_manifest(p))
  expect_false(identical(dp$source, "culture"))
  expect_identical(dp$positive, "Celulosa")
  expect_identical(dp$validation, "Celulosa")
})

test_that("a value derived from a censored input is censored, without the input's limit (BC-1, 16-10)", {
  s <- bx_sheets(bx_fixture("BMP.xlsx"))
  d <- s$datos
  h <- "BMP (NmL CH4/g SV)"
  st <- rep("", nrow(d))
  d[[h]][2] <- NA; st[2] <- "censurado (< LD) (heredado de una entrada)"
  d[[h]][3] <- NA; st[3] <- "censurado (< 0,5) (heredado de una entrada)"
  d[[h]][5] <- NA                                   # empty, with no state: missing
  at <- match(h, names(d))
  s$datos <- data.frame(d[seq_len(at)], `BMP (NmL CH4/g SV) · estado` = st,
                        d[-seq_len(at)], check.names = FALSE, stringsAsFactors = FALSE)
  dd <- bx_load(bx_write(s))
  # It used to come as missing, and the mean of the rest came out higher.
  expect_identical(dd[[h]][c(2, 3)], c("< LD", "< LD"))
  expect_true(is.na(dd[[h]][5]))
  expect_identical(cell_problems(dd[h])$n_censored, 2L)
  r <- Filter(function(x) x$column == h, bt_source_of(dd)$responses)[[1]]
  expect_identical(r$censored_n, 2L)
})

## --- Un Excel para Numora sin sus columnas de estado (NB-4, NC-9) --------------------

au_bx_open <- function(path) {
  df <- read_dataset(path, basename(path))
  bx <- bx_open(df, path, basename(path))
  bx_dataset(bx)
}

test_that("an Excel for Numora without its state columns warns about the < LD values (NB-4)", {
  src_file <- file.path("..", "fixtures", "biotracker-excel", "BMP.xlsx")
  sh <- readxl::excel_sheets(src_file)
  sheets <- stats::setNames(lapply(sh, function(s) {
    as.data.frame(suppressMessages(readxl::read_excel(
      src_file, sheet = s, col_names = !s %in% c("notas", "notes"))),
      check.names = FALSE, stringsAsFactors = FALSE)
  }), sh)
  dat <- sheets[["datos"]]
  dat <- dat[, !endsWith(names(dat), " · estado"), drop = FALSE]
  resp <- vapply(bx_source(au_bx_open(src_file))$responses, `[[`, "", "column")
  dat[[resp[1]]][2] <- NA
  sheets[["datos"]] <- dat
  write_book <- function(sheets) {
    f <- tempfile(fileext = ".xlsx")
    wb <- openxlsx::createWorkbook()
    for (s in names(sheets)) {
      openxlsx::addWorksheet(wb, s)
      x <- sheets[[s]]
      if (s %in% c("notas", "notes")) x <- as.character(x[[1]])
      openxlsx::writeData(wb, s, x, na.string = "")
    }
    openxlsx::saveWorkbook(wb, f, overwrite = TRUE)
    f
  }
  # the notes of BioTracker say that the state columns were left out
  sheets[["notas"]] <- data.frame(x = c(as.character(sheets[["notas"]][[1]]),
    "Sin las columnas «· estado»: un valor censurado (< LD) o no válido sale vacío, sin decir por qué; imputado, extrapolado o heredado de una entrada sale con su número."))
  d <- au_bx_open(write_book(sheets))
  iss <- bx_issues(d)
  i <- iss[[which(keys_in(iss) == "bx_no_states")]]
  expect_identical(i$level, "warning")
  expect_match(i$args$cols, paste0(resp[1], " (1)"), fixed = TRUE)
  # BioTracker since SC-215: no < LD in any variable, so nothing censored was left out
  sheets[["notas"]] <- data.frame(x = "Sin las columnas «· estado»: un valor no válido sale vacío, sin decir por qué. Ninguna variable tiene valores < LD, imputados ni extrapolados.")
  expect_false("bx_no_states" %in% keys_in(bx_issues(au_bx_open(write_book(sheets)))))
  # a workbook with no such note (nothing had a state) says nothing
  sheets[["notas"]] <- data.frame(x = "Notas")
  expect_false(any(c("bx_no_states", "bx_no_states_csv") %in% keys_in(bx_issues(au_bx_open(write_book(sheets))))))
  # its CSV, which has no notes, says it when a response has empty cells
  f <- tempfile(fileext = ".csv")
  utils::write.table(dat, f, sep = ",", na = "", row.names = FALSE, fileEncoding = "UTF-8")
  expect_true("bx_no_states_csv" %in% keys_in(bx_issues(au_bx_open(f))))
})

test_that("a file with the columns of an Excel for Numora that fails to open says so (NC-9)", {
  d <- data.frame(Experimento = "E", Unidad = c("U1", "U2"), Tratamiento = c("A", "B"),
                  Papel = "Muestra", y = c(1, 2), stringsAsFactors = FALSE)
  expect_true(is_bt_excel(d))
  i <- bx_open_issues(d, "subscript out of bounds")
  expect_identical(keys_in(i), "bx_open_failed")
  expect_match(issue_text(i[[1]], "es"), "no se pudo abrir como tal (subscript out of bounds)", fixed = TRUE)
  expect_identical(bx_open_issues(d, NULL), list())
  expect_identical(bx_open_issues(data.frame(y = 1), "x"), list())
})


## ---------------------------------------------------------------------------
## data_bt_excel.R -- the "Excel for Numora" that BioTracker exports. (UTF-8)
##
## The export of BioTracker for Numora is a plain workbook (or a CSV with its
## data sheet only):
##
##   datos / data           one row per sampling (a reactor), per bottle and
##                          sampling (bottles) or per bottle (BMP), with fixed
##                          columns (Muestra, Experimento, Unidad, Tratamiento,
##                          Papel, Etapa, Estado estacionario, Muestreo, Fecha,
##                          Hora, Día; in English Sample, Experiment, Unit...)
##                          and then one column per parameter, "Label (unit)",
##                          followed by "<header> · estado" when a cell of it
##                          has a QC state. A censored (< LD) or invalid value
##                          comes EMPTY; the other states keep the number.
##   variables              Columna, Variable, Unidad, Grupo, Descripción
##   notas / notes          the scope, the pseudoreplication warning and, when
##                          the calculation had errors, a stamp in capitals
##   manifiesto / manifest  Campo / Valor: version, experiment, SHA-256...
##
## The file is recognised by its fixed columns (so the CSV and the English
## version are recognised too) and opened like any other file, with what the
## rest of the workbook says turned into what Numora already knows:
##
##   * the experimental unit is the Unidad column (or, when several
##     experiments reuse the same unit codes, a column "Experimento · Unidad"
##     built here), never a sample, a sampling, a date or a clock time;
##   * the factor is the treatment when it has two levels or more; otherwise,
##     with several experiments (one reactor each), the experiment; never the
##     stage of a reactor;
##   * the time is the Día column;
##   * the "· estado" columns are never responses nor factors: an empty cell
##     whose state is "censored" is written back as "< LD" so that the
##     censored-value mechanism of Numora (step 2) sees it, and the other
##     states are reported;
##   * each response takes its label and unit from the variables sheet (from
##     its header in a CSV), so that tables, figures and reports use them;
##   * the rows of the blanks (Papel = Blanco) are left out unless asked for.
##
## Everything travels in an origin block (kind "biotracker_excel") stored in
## the "bt_source" attribute of the data and in
## rv$manifest$numora$source: the labels, the provenance record and the report
## read it from there.
## ---------------------------------------------------------------------------

BX_KIND <- "biotracker_excel"

# The sheets of the workbook, by language.
BX_SHEETS <- list(
  es = c(data = "datos", variables = "variables", notes = "notas",
         manifest = "manifiesto"),
  en = c(data = "data", variables = "variables", notes = "notes",
         manifest = "manifest"))

# The fixed columns of the data sheet, in the order of the file.
BX_COLUMNS <- list(
  es = c(sample = "Muestra", experiment = "Experimento", unit = "Unidad",
         treatment = "Tratamiento", role = "Papel", stage = "Etapa",
         steady = "Estado estacionario",
         period = "Tramo de estado estacionario",
         phase = "Fase de crecimiento", sampling = "Muestreo",
         date = "Fecha", time = "Hora", day = "Día"),
  en = c(sample = "Sample", experiment = "Experiment", unit = "Unit",
         treatment = "Treatment", role = "Role", stage = "Stage",
         steady = "Steady state", period = "Steady-state period",
         phase = "Growth phase",
         sampling = "Sampling", date = "Date",
         time = "Time", day = "Day"))

# The columns every data sheet has, whatever the kind of experiment.
BX_REQUIRED <- c("experiment", "unit", "treatment", "role")

# "<header> · estado": the QC state of the cells of <header>.
BX_STATE_SUFFIX <- c(es = " · estado", en = " · state")

# The column built when several experiments reuse the same unit codes.
BX_COMBINED_UNIT <- c(es = "Experimento · Unidad", en = "Experiment · Unit")

# What a censored cell becomes, so that numeric_audit() finds it.
BX_CENSORED_CELL <- c(es = "< LD", en = "< LOD")

# Words of BioTracker (numora_state_words(), numora_role_words()).
BX_STATE_CENSORED <- c("censurado (< LD)", "censored (< LOD)")
# The censored state with its own limit (BioTracker 2.0.0, review of
# 13-10-2026): "censurado (< 0,5)", "censored (< 0.5)". The cell is written
# back as "<0.5", so each value keeps its limit instead of one assumed common
# to the column.
BX_STATE_CENSORED_LIM <- "^(censurado|censored) \\(< *([0-9][0-9.,]*([eE][-+]?[0-9]+)?)\\)$"
BX_STATE_INVALID <- c("no válido", "invalid")
BX_INHERITED <- c(" (heredado de una entrada)", " (inherited from an input)")
BX_ROLE_BLANK <- c("Blanco", "Blank")
BX_ROLE_POSITIVE <- c("Control positivo", "Positive control")

BX_ROLE_NEGATIVE <- c("Control negativo", "Negative control")

# The fields of the manifest sheet (Campo / Valor), in both languages.
BX_MANIFEST_FIELDS <- list(
  export = c("Exportación", "Export"),
  exported_at = c("Fecha de la exportación", "Export date"),
  software = c("Programa", "Software"),
  calc_version = c("Versión de cálculo", "Calculation version"),
  experiment = c("Experimento", "Experiment"),
  id = c("Identificador", "Identifier"),
  sha256 = c("SHA-256 del experimento (JSON)", "Experiment SHA-256 (JSON)"))

# The first line of the notes when the calculation had errors
# (export_seal_text() of BioTracker).
BX_SEAL_PATTERN <- "^(RESULTADO|RESULT|PARTIAL|ERROR)"

# The note of BioTracker when the "· estado" columns were left out of the
# export (numora_excel_drop_states(), BioTracker 1.7): «Sin las columnas
# «· estado»: ...», «Without the “· state” columns: ...».
BX_NO_STATES_PATTERN <- "^(Sin las columnas .{1,8}estado|Without the .{1,8}state)"
# Since BioTracker SC-215 (BB-6) the state columns of the variables with < LD,
# imputed or extrapolated values are always kept, and the note says when none
# had any: then nothing censored was left out.
BX_NO_CENSORED_PATTERN <- "(Ninguna variable tiene valores < LD|No variable has < LOD)"

## ---------------------------------------------------------------------------
## Recognition
## ---------------------------------------------------------------------------

#' The language of an Excel for Numora ("es" or "en"), or NA when the table
#' is not one: it has the fixed columns Experimento, Unidad, Tratamiento and
#' Papel (Experiment, Unit, Treatment, Role).
bx_language <- function(df) {
  if (!is.data.frame(df)) return(NA_character_)
  for (l in names(BX_COLUMNS)) {
    if (all(BX_COLUMNS[[l]][BX_REQUIRED] %in% names(df))) return(l)
  }
  NA_character_
}

#' Is this table the data of an Excel for Numora of BioTracker?
is_bt_excel <- function(df) !is.na(bx_language(df))

#' The origin block of an Excel for Numora, NULL for anything else (a
#' package, a generic file, NULL).
bx_source <- function(x) {
  src <- if (is.data.frame(x)) bt_source_of(x) else label_source_block(x)
  if (is.list(src) && identical(src$kind, BX_KIND)) src
}

## ---------------------------------------------------------------------------
## The other sheets
## ---------------------------------------------------------------------------

#' Read one sheet of the workbook, or NULL when it is not there.
bx_read_sheet <- function(path, sheets, names, col_names = TRUE) {
  hit <- intersect(names, sheets)
  if (!length(hit)) return(NULL)
  out <- tryCatch(
    suppressMessages(readxl::read_excel(path, sheet = hit[1],
                                        col_names = col_names)),
    error = function(e) NULL)
  if (is.null(out)) return(NULL)
  as.data.frame(out, stringsAsFactors = FALSE, check.names = FALSE)
}

#' The experiments of the manifest sheet: one list per experiment (the sheet
#' of a study repeats the Campo / Valor block once per experiment).
bx_parse_manifest <- function(man) {
  if (!is.data.frame(man) || ncol(man) < 2 || !nrow(man)) return(list())
  f <- trimws(as.character(man[[1]]))
  v <- trimws(as.character(man[[2]]))
  v[is.na(v)] <- ""
  starts <- which(f %in% BX_MANIFEST_FIELDS$export)
  if (!length(starts)) starts <- 1L
  ends <- c(starts[-1] - 1L, length(f))
  lapply(seq_along(starts), function(i) {
    rows <- starts[i]:ends[i]
    get <- function(key) {
      hit <- rows[f[rows] %in% BX_MANIFEST_FIELDS[[key]]]
      if (length(hit)) v[hit[1]] else ""
    }
    list(name = get("experiment"), id = get("id"), sha256 = get("sha256"),
         exported_at = get("exported_at"), software = get("software"),
         calc_version = get("calc_version"))
  })
}

# Units without a digit, a slash or a symbol, lower case.
BX_UNIT_WORDS <- c(
  "ng", "ug", "mg", "g", "kg", "nl", "ul", "ml", "dl", "l", "nml", "m", "cm", "mm", "nm",
  "mol", "mmol", "umol", "nmol", "um", "meq", "eq", "n", "bar", "mbar", "atm", "pa", "hpa",
  "kpa", "mpa", "psi", "mmhg", "k", "c", "f", "v", "mv", "kv", "a", "ma", "w", "kw", "wh",
  "kwh", "j", "kj", "mj", "cal", "kcal", "s", "ms", "min", "h", "d", "rpm", "hz", "x g",
  "ntu", "fnu", "ufc", "cfu", "nmp", "mpn", "ppm", "ppb", "ppt", "psu", "da", "kda", "pb",
  "bp", "kb", "db", "u.a.", "a.u.", "ua", "au", "log", "pulsos", "pulses")

#' Label and unit of a header "Label (unit)", for a CSV without its
#' variables sheet.
#'
#' The last parenthesis is taken for a unit only when it looks like one: it
#' holds a digit or one of "/ · % º ° µ", or it is a known unit word ("mg",
#' "mbar", "d"). "pH (laboratorio)" and "pH (lab)" keep their parenthesis as
#' part of the label; "CH4 consumido (% del inicial)", whose label BioTracker
#' ends with the unit and what it is a percentage of, keeps it too, with the
#' unit "%" (RF-36 of the review of 13-11-2026).
bx_split_header <- function(header) {
  m <- regmatches(header, regexec("^(.*\\S)\\s*\\(([^()]*)\\)$", header))[[1]]
  if (length(m) != 3) return(list(label = header, unit = ""))
  u <- trimws(m[3])
  if (grepl("^% +(del?|of) ", u)) return(list(label = header, unit = "%"))
  looks_unit <- nzchar(u) && (grepl("[0-9/·%º°µ]", u) || tolower(u) %in% BX_UNIT_WORDS)
  if (!looks_unit) return(list(label = header, unit = ""))
  list(label = m[2], unit = u)
}

## ---------------------------------------------------------------------------
## Opening the file
## ---------------------------------------------------------------------------

#' Turn the data of an Excel for Numora into what Numora needs.
#'
#' @param df the data sheet (or the CSV) as read by read_dataset().
#' @param path the file on disk (for the other sheets of a workbook).
#' @param name the name of the file.
#' @return NULL when `df` is not an Excel for Numora; otherwise list(data =
#'   every row, blanks included, source = the origin block, lang). Use
#'   bx_dataset() to get the rows to analyse.
bx_open <- function(df, path = NULL, name = basename(path %||% ""),
                    sheet = NULL) {
  lang <- bx_language(df)
  if (is.na(lang)) return(NULL)
  cols <- BX_COLUMNS[[lang]]
  fixed <- intersect(unname(cols), names(df))
  col <- function(key) if (cols[[key]] %in% names(df)) cols[[key]]

  ext <- file_extension(name)
  is_book <- ext %in% c("xlsx", "xls", "xlsm") && !is.null(path)
  sheets <- if (is_book) list_sheets(path, name) else character(0)
  other <- function(key, col_names = TRUE) {
    if (!is_book) return(NULL)
    bx_read_sheet(path, sheets, c(BX_SHEETS$es[[key]], BX_SHEETS$en[[key]]),
                  col_names = col_names)
  }
  vars_sheet <- other("variables")
  notes_sheet <- other("notes", col_names = FALSE)
  experiments <- bx_parse_manifest(other("manifest"))

  ## --- the state columns -----------------------------------------------------
  suffixes <- unname(BX_STATE_SUFFIX)
  is_state <- vapply(names(df), function(nm) {
    any(vapply(suffixes, function(s) endsWith(nm, s) &&
                 substr(nm, 1, nchar(nm) - nchar(s)) %in% names(df), logical(1)))
  }, logical(1))
  state_cols <- names(df)[is_state]
  state_base <- vapply(state_cols, function(nm) {
    for (s in suffixes) if (endsWith(nm, s)) return(substr(nm, 1, nchar(nm) - nchar(s)))
    nm
  }, character(1))

  ## --- the responses and their labels -----------------------------------------
  params <- setdiff(names(df), c(fixed, state_cols))
  vs <- NULL
  if (is.data.frame(vars_sheet) && ncol(vars_sheet) >= 3) {
    vs <- vars_sheet
    vs[] <- lapply(vs, function(x) { x <- as.character(x); x[is.na(x)] <- ""; trimws(x) })
  }
  info <- lapply(params, function(h) {
    row <- if (!is.null(vs)) which(vs[[1]] == h) else integer(0)
    if (length(row)) {
      r <- vs[row[1], ]
      lab <- if (nzchar(r[[2]])) r[[2]] else h
      list(label = lab, unit = r[[3]],
           group = if (ncol(vs) >= 4) r[[4]] else "",
           description = if (ncol(vs) >= 5) r[[5]] else "")
    } else {
      c(bx_split_header(h), list(group = "", description = ""))
    }
  })
  names(info) <- params

  ## --- the states of the cells ------------------------------------------------
  censored_word <- BX_CENSORED_CELL[[lang]]
  responses <- lapply(params, function(h) {
    st <- state_cols[state_base == h]
    s <- if (length(st)) as.character(df[[st[1]]]) else rep(NA_character_, nrow(df))
    s[is.na(s)] <- ""
    s <- trimws(s)
    inherited <- Reduce(`|`, lapply(BX_INHERITED, function(x) endsWith(s, x)),
                        rep(FALSE, length(s)))
    base <- s
    for (x in BX_INHERITED) base <- sub(x, "", base, fixed = TRUE)
    value_na <- is.na(df[[h]])
    lim <- rep(NA_real_, length(base))
    has_lim <- grepl(BX_STATE_CENSORED_LIM, base)
    lim[has_lim] <- suppressWarnings(as.numeric(gsub(",", ".", fixed = TRUE,
      sub(BX_STATE_CENSORED_LIM, "\\2", base[has_lim]))))
    # A value derived from a censored input (a mass, a net production) comes
    # empty with the state inherited: it is censored too, without a limit of
    # its own (the one in the state is the input's, in its unit). It used to
    # be read as missing, and the mean of the rest came out higher (BC-1 of
    # the audit of 16-10-2026).
    lim[inherited] <- NA_real_
    censored <- (base %in% BX_STATE_CENSORED | has_lim) & value_na
    invalid <- base %in% BX_STATE_INVALID
    other <- nzchar(s) & !censored & !invalid
    list(column = h, label_es = info[[h]]$label, label_en = info[[h]]$label,
         unit = info[[h]]$unit, group = info[[h]]$group,
         description = info[[h]]$description,
         state_column = if (length(st)) st[1] else "",
         censored_n = sum(censored), invalid_n = sum(invalid),
         states = if (any(other)) as.list(table(s[other])) else list(),
         .censored = which(censored), .lim = lim[censored])
  })
  names(responses) <- params

  # A censored cell comes empty: it is written back as "< LD" so that the
  # censored-value card of step 2 finds it and nothing treats it as missing
  # without the analyst saying so; with its limit in the state, as "<0.5".
  for (r in responses) {
    if (!length(r$.censored)) next
    x <- df[[r$column]]
    txt <- if (is.numeric(x)) format_plain_number(x) else as.character(x)
    txt[r$.censored] <- ifelse(is.finite(r$.lim),
                               paste0("<", format_plain_number(r$.lim)),
                               censored_word)
    df[[r$column]] <- txt
  }
  responses <- lapply(responses, function(r) { r$.censored <- NULL; r$.lim <- NULL; r })

  ## --- the experimental unit ------------------------------------------------------
  unit_col <- cols[["unit"]]
  exp_col <- col("experiment")
  exps <- unique(stats::na.omit(as.character(df[[exp_col]])))
  combined <- FALSE
  if (length(exps) > 1) {
    per_unit <- tapply(as.character(df[[exp_col]]), as.character(df[[unit_col]]),
                       function(x) length(unique(stats::na.omit(x))))
    if (any(per_unit > 1, na.rm = TRUE)) {
      combined <- TRUE
      new <- BX_COMBINED_UNIT[[lang]]
      val <- ifelse(is.na(df[[exp_col]]) | is.na(df[[unit_col]]), NA_character_,
                    paste(df[[exp_col]], df[[unit_col]], sep = " · "))
      at <- match(unit_col, names(df))
      df <- data.frame(df[seq_len(at)], stats::setNames(list(val), new),
                       df[-seq_len(at)], check.names = FALSE,
                       stringsAsFactors = FALSE)
      unit_col <- new
    }
  }

  ## --- the notes ------------------------------------------------------------------
  notes <- if (is.data.frame(notes_sheet) && ncol(notes_sheet)) {
    x <- trimws(as.character(notes_sheet[[1]]))
    x[!is.na(x) & nzchar(x)]
  } else character(0)
  seal <- notes[grepl(BX_SEAL_PATTERN, notes)]

  role <- col("role")
  roles <- if (!is.null(role)) trimws(as.character(df[[role]])) else character(0)
  positive <- if (!is.null(role)) {
    unique(stats::na.omit(c(
      as.character(df[[cols[["treatment"]]]][roles %in% BX_ROLE_POSITIVE]))))
  } else character(0)
  # the negative controls: only an experiment of bottles has that role
  negative <- if (!is.null(role)) {
    unique(stats::na.omit(c(
      as.character(df[[cols[["treatment"]]]][roles %in% BX_ROLE_NEGATIVE]))))
  } else character(0)

  first <- if (length(experiments)) experiments[[1]] else list()
  sw <- first$software %||% ""
  src <- list(
    kind = BX_KIND,
    schema = "biotracker-excel",
    format = if (is_book) "xlsx" else "csv",
    lang = lang,
    file = name,
    sheet = if (is_book) as.character(sheet %||% sheets[1]) else "",
    sheets = I(sheets),
    experiments = experiments,
    experiment_names = I(exps),
    experiment_name = paste(exps, collapse = "; "),
    experiment_id = paste(vapply(experiments, function(e) e$id, ""), collapse = ", "),
    created_at = first$exported_at %||% "",
    biotracker = list(name = if (nzchar(sw)) sub(" .*$", "", sw) else "BioTracker",
                      version = if (grepl(" ", sw)) sub("^[^ ]+ ", "", sw) else "",
                      calc_version = first$calc_version %||% ""),
    columns = as.list(cols[cols %in% names(df)]),
    unit_col = unit_col,
    unit_combined = combined,
    experiment_col = exp_col,
    treatment_col = col("treatment"),
    role_col = role,
    stage_col = col("stage"),
    day_col = col("day"),
    fixed = I(c(fixed, if (combined) unit_col)),
    state_columns = I(state_cols),
    responses = unname(responses),
    positive_controls = I(positive),
    negative_controls = I(negative),
    notes = I(notes),
    seal = paste(seal, collapse = " "),
    n_blank = sum(roles %in% BX_ROLE_BLANK),
    factors = I(character(0))
  )
  list(data = df, source = src, lang = lang)
}

#' Write numbers as text without losing digits ("0.1", "12.345678").
format_plain_number <- function(x) {
  # 15 significant digits: the number read back is the same, without the
  # noise of its binary form.
  ifelse(is.na(x), NA_character_, as.character(signif(x, 15)))
}

#' The rows to analyse: without the blanks unless `blanks` is TRUE, with the
#' origin block (for this selection) in the "bt_source" attribute.
bx_dataset <- function(opened, blanks = FALSE) {
  df <- opened$data
  src <- opened$source
  role <- src$role_col
  if (!isTRUE(blanks) && !is.null(role) && src$n_blank > 0) {
    keep <- !(trimws(as.character(df[[role]])) %in% BX_ROLE_BLANK)
    keep[is.na(keep)] <- TRUE
    df <- df[keep, , drop = FALSE]
    rownames(df) <- NULL
  }
  src$blanks_included <- isTRUE(blanks)
  ids <- df[[src$unit_col]]
  src$n_units <- length(unique(stats::na.omit(ids)))
  src$n_rows <- nrow(df)
  attr(df, "bt_source") <- src
  df
}

#' What rv$manifest holds for an Excel for Numora: the origin block and the
#' positive and negative controls, which default_reference() reads. There is
#' no fixed selection: the variables step proposes (bx_defaults()) and the
#' analyst can change anything.
bx_manifest <- function(df) {
  src <- bt_source_of(df)
  list(numora = list(source = src, positive_controls = src$positive_controls,
                     negative_controls = src$negative_controls))
}

## ---------------------------------------------------------------------------
## What the variables step proposes
## ---------------------------------------------------------------------------

#' Columns that are never a response or a factor: the QC states.
bx_hidden_columns <- function(src) {
  if (is.null(src)) character(0) else as.character(unlist(src$state_columns))
}

#' The proposed selection for an Excel for Numora.
#'
#' Unit: the Unidad column (Experimento · Unidad when several experiments
#' reuse the codes). Factor: the treatment when it has two levels or more;
#' otherwise, with several experiments, the experiment; otherwise, with ONE
#' unit sampled through several stages, the stage (one reactor, Numora 2.7.0:
#' step 2 then offers «One reactor: describe its stages»). Never the stage
#' of several units, which would be repeated measures.
#' Time (the order of the samplings): Día. Responses: as for any file,
#' among the parameter columns, but what was consumed or produced first when
#' there is one (Numora 2.0.0): in bottles the file starts with the
#' composition of the headspace, in %, a state that the treatment does not
#' set, and «CH4 espacio de cabeza (%)» was proposed instead of «CH4
#' consumido (mg)». A percentage («% del inicial») is not taken first.
#'
#' @return list(responses, group, factor2, order_col, id_col); "" where
#'   nothing is proposed.
bx_defaults <- function(df, src = bt_source_of(df)) {
  levels_of <- function(col) {
    if (is.null(col) || !col %in% names(df)) return(0L)
    x <- trimws(as.character(df[[col]]))
    length(unique(x[!is.na(x) & nzchar(x)]))
  }
  grp <- group_candidates(df)
  group <- if (levels_of(src$treatment_col) >= 2 && src$treatment_col %in% grp) {
    src$treatment_col
  } else if (levels_of(src$experiment_col) >= 2 && src$experiment_col %in% grp) {
    src$experiment_col
  } else if (levels_of(src$unit_col) == 1 && levels_of(src$stage_col) >= 2 &&
             src$stage_col %in% grp) {
    src$stage_col
  } else ""
  day <- src$day_col
  order_col <- if (!is.null(day) && day %in% names(df) && is.numeric(df[[day]]) &&
                   length(unique(stats::na.omit(df[[day]]))) > 1) day else ""
  params <- vapply(src$responses, function(r) r$column, character(1))
  units <- vapply(src$responses, function(r) r$unit %||% "", character(1))
  made <- params[grepl("consumid|producid|consumed|produced", params,
                       ignore.case = TRUE) & units != "%"]
  # Only the parameters are looked at: none of them is the factor.
  resp <- if (length(made)) default_responses(df[intersect(made, names(df))], group = NULL)
  if (!length(resp)) resp <- default_responses(df[intersect(params, names(df))], group = NULL)
  list(responses = resp, group = group, factor2 = "", order_col = order_col,
       id_col = src$unit_col)
}

## ---------------------------------------------------------------------------
## What the data step says
## ---------------------------------------------------------------------------

#' The notes of an Excel for Numora for the data step: the pseudoreplication
#' warning, the error stamp of BioTracker, the blanks, the unit built from
#' experiment and unit, and the states of the cells.
bx_issues <- function(df) {
  src <- bx_source(df)
  if (is.null(src)) return(list())
  out <- list()
  add <- function(...) out[[length(out) + 1]] <<- issue(...)
  add("warning", "bx_pseudorep", unit = src$unit_col)
  if (nzchar(src$seal %||% "")) add("warning", "bx_seal", seal = src$seal)
  # One unit per condition (a single reactor, or one reactor per experiment):
  # nothing to compare, whatever the number of rows.
  d <- bx_defaults(df, src)
  per_level <- if (nzchar(d$group)) {
    tapply(as.character(df[[src$unit_col]]), as.character(df[[d$group]]),
           function(x) length(unique(stats::na.omit(x))))
  }
  if (!length(per_level) || max(per_level, na.rm = TRUE) < 2) {
    add("warning", "bx_single_unit", unit = src$unit_col)
  }
  if (isTRUE(src$unit_combined)) {
    add("info", "bx_combined_unit", col = src$unit_col,
        unit = src$columns$unit, exp = src$experiment_col)
  }
  if ((src$n_blank %||% 0) > 0) {
    if (isTRUE(src$blanks_included)) {
      add("warning", "bx_blanks_in", n = src$n_blank, role = src$role_col)
    } else {
      add("info", "bx_blanks_out", n = src$n_blank, role = src$role_col)
    }
  }
  # Without the "· estado" columns a censored (< LD) value comes as an empty
  # cell, and Numora can only read it as missing (Numora 1.2.0, NB-4 / BB-6):
  # said when the notes of BioTracker say they were left out, or when a CSV
  # (which has no notes) has none and its responses have empty cells.
  if (!length(src$state_columns)) {
    removed <- any(grepl(BX_NO_STATES_PATTERN, unlist(src$notes))) &&
      !any(grepl(BX_NO_CENSORED_PATTERN, unlist(src$notes)))
    blanks <- vapply(src$responses, function(r) {
      x <- df[[r$column]]
      if (is.null(x)) 0L else sum(is.na(x) | !nzchar(trimws(as.character(x))))
    }, integer(1))
    cols <- vapply(src$responses, `[[`, "", "column")[blanks > 0]
    if (removed || (identical(src$format, "csv") && length(cols))) {
      add("warning", if (removed) "bx_no_states" else "bx_no_states_csv",
          cols = if (length(cols)) paste0(cols, " (", blanks[blanks > 0], ")", collapse = "; ")
                 else "-")
    }
  }
  for (r in src$responses) {
    if (r$censored_n > 0) add("info", "bx_censored", col = r$column, n = r$censored_n,
                              cell = BX_CENSORED_CELL[[src$lang]])
    if (r$invalid_n > 0) add("info", "bx_invalid", col = r$column, n = r$invalid_n)
    if (length(r$states)) {
      st <- unlist(r$states)
      add("info", "bx_states", col = r$column,
          states = paste0(names(st), " (", st, ")", collapse = "; "))
    }
  }
  out
}

#' The step-2 note of an Excel for Numora whose units are followed over time:
#' how to reach one value per unit with what Numora offers.
bx_unit_hint <- function(src, structure) {
  if (is.null(src) || !identical(structure$status, "nested_time")) return(list())
  list(issue("info", "bx_reduce_hint", unit = src$unit_col))
}

## ---------------------------------------------------------------------------
## Tables of the origin (data step, report, provenance)
## ---------------------------------------------------------------------------

#' Two-column table describing an Excel for Numora.
bx_origin_table <- function(src, lang = DEFAULT_LANG) {
  exps <- src$experiments %||% list()
  exp_txt <- if (length(exps)) {
    vapply(exps, function(e) {
      if (nzchar(e$id)) paste0(e$name, " (", e$id, ")") else e$name
    }, character(1))
  } else as.character(unlist(src$experiment_names))
  sha <- vapply(exps, function(e) e$sha256, character(1))
  bt <- src$biotracker %||% list()
  rows <- c(
    bx_item_kind = tr(if (identical(src$format, "csv")) "bx_kind_csv" else "bx_kind_xlsx", lang),
    bx_item_file = bt_chr(src$file) %|e|% "-",
    mf_item_experiment = paste(exp_txt, collapse = "; ") %|e|% "-",
    bx_item_sha = if (length(sha) && any(nzchar(sha))) paste(sha[nzchar(sha)], collapse = "; ") else "-",
    mf_item_created = bt_chr(src$created_at) %|e|% "-",
    mf_item_biotracker = if (nzchar(bt_chr(bt$version))) {
      paste0(bt_chr(bt$name) %|e|% "BioTracker", " ", bt_chr(bt$version),
             if (nzchar(bt_chr(bt$calc_version))) {
               paste0(" (", tr("mf_calc", lang), " ", bt_chr(bt$calc_version), ")")
             })
    } else "-",
    mf_item_unit = bt_chr(src$unit_col),
    mf_item_n_units = bt_chr(src$n_units),
    bx_item_blanks = if ((src$n_blank %||% 0) > 0) {
      tr(if (isTRUE(src$blanks_included)) "bx_blanks_kept" else "bx_blanks_left",
         lang, n = src$n_blank)
    } else "-",
    bx_item_seal = bt_chr(src$seal) %|e|% tr("bx_no_seal", lang)
  )
  data.frame(Item = tr_vec(names(rows), lang), Value = unname(rows),
             stringsAsFactors = FALSE, check.names = FALSE) |>
    stats::setNames(c(tr("prov_item", lang), tr("prov_value", lang)))
}

#' One row per parameter of an Excel for Numora: label, unit, group,
#' description and the states of its cells.
bx_variables_table <- function(src, lang = DEFAULT_LANG) {
  resp <- src$responses
  if (!length(resp)) return(NULL)
  state_txt <- function(r) {
    parts <- c(
      if (r$censored_n > 0) tr("bx_state_censored", lang, n = r$censored_n),
      if (r$invalid_n > 0) tr("bx_state_invalid", lang, n = r$invalid_n),
      if (length(r$states)) {
        st <- unlist(r$states)
        paste0(names(st), " (", st, ")")
      })
    if (length(parts)) paste(parts, collapse = "; ") else "-"
  }
  out <- data.frame(
    a = vapply(resp, function(r) bt_chr(r$column), character(1)),
    b = vapply(resp, function(r) bt_chr(r$label_es), character(1)),
    c = vapply(resp, function(r) pretty_unit(bt_chr(r$unit) %|e|% "-"), character(1)),
    d = vapply(resp, function(r) bt_chr(r$group) %|e|% "-", character(1)),
    e = vapply(resp, function(r) bt_chr(r$description) %|e|% "-", character(1)),
    f = vapply(resp, state_txt, character(1)),
    stringsAsFactors = FALSE, check.names = FALSE)
  stats::setNames(out, tr_vec(c("bx_col_column", "bx_col_label", "mf_col_unit",
                                "bx_col_group", "bx_col_description",
                                "bx_col_states"), lang))
}

## ---------------------------------------------------------------------------
## Origin, labels and units (shared by the tables, the figures, the report
## and the provenance record)
## ---------------------------------------------------------------------------

#' A text that is empty falls back on another.
`%|e|%` <- function(a, b) if (length(a) && nzchar(a)) a else b

#' A scalar from a JSON field: first element as text, "" when absent.
bt_chr <- function(x) {
  if (is.null(x) || !length(x)) return("")
  x <- unlist(x, use.names = FALSE)
  if (!length(x) || is.na(x[1])) "" else as.character(x[1])
}

#' The origin block a dataset carries, if it came from an Excel for Numora.
#'
#' bx_dataset() stores the block as the "bt_source" attribute of the data.
#' Row subsets keep it, so build_provenance() finds it in the data the analysis
#' received without the pipeline having to pass it along.
bt_source_of <- function(df) {
  if (is.null(df)) return(NULL)
  attr(df, "bt_source", exact = TRUE)
}

#' The responses of the origin block behind any object that may carry one:
#' rv$manifest, an analysis state, its provenance or the block itself.
bt_responses_of <- function(x) {
  if (is.null(x) || !is.list(x)) return(NULL)
  pick <- function(obj, key) if (is.list(obj)) obj[[key, exact = TRUE]]
  src <- pick(pick(x, "numora"), "source") %||%
    pick(pick(x, "provenance"), "source") %||%
    pick(x, "source")
  if (!is.null(src)) x <- src
  pick(x, "responses")
}

#' Unit of measurement of one or more responses.
#'
#' The unit comes from the Excel for Numora (its variables sheet, or the
#' header of its CSV); any other file has none, and the result is then "".
#' Tables, figures and reports can use it without knowing where the data came
#' from:
#'
#'   response_unit(rv$manifest, "BMP (NmL CH4/g SV)")
#'   response_unit(rv$results, "BMP (NmL CH4/g SV)")
#'   response_unit(c(bmp = "NmL CH4/g SV"), "bmp")
#'
#' @param x rv$manifest, an analysis state, a provenance record, an origin
#'   block, or a named character vector column -> unit.
#' @param response one or more column names.
#' @return character vector as long as `response`, "" where no unit is known.
response_unit <- function(x, response) {
  response <- as.character(response)
  if (!length(response)) return(character(0))
  units <- if (is.character(x) && !is.null(names(x))) {
    x
  } else {
    resp <- bt_responses_of(x)
    if (is.list(resp) && !is.data.frame(resp) && length(resp)) {
      stats::setNames(vapply(resp, function(r) bt_chr(r$unit), character(1)),
                      vapply(resp, function(r) bt_chr(r$column), character(1)))
    } else character(0)
  }
  out <- unname(units[response])
  out[is.na(out)] <- ""
  out
}

#' Readable label of one or more responses in the interface language (the
#' column name when the Excel gives none, or for any other file).
response_label <- function(x, response, lang = DEFAULT_LANG) {
  response <- as.character(response)
  resp <- bt_responses_of(x)
  if (!is.list(resp) || is.data.frame(resp) || !length(resp)) return(response)
  key <- if (identical(lang, "en")) "label_en" else "label_es"
  lab <- stats::setNames(vapply(resp, function(r) bt_chr(r[[key]]), character(1)),
                         vapply(resp, function(r) bt_chr(r$column), character(1)))
  out <- unname(lab[response])
  ifelse(is.na(out) | !nzchar(out), response, out)
}

#' A label followed by its unit in parentheses, when there is one and the
#' label does not already end with it, alone or first: "CH4 consumed (% of
#' initial)", not "... (% of initial) (%)" (27-10-2026, BioTracker decision
#' D b).
with_unit <- function(label, unit) {
  unit <- rep_len(as.character(unit %||% ""), length(label))
  unit[is.na(unit)] <- ""
  last <- ifelse(grepl("\\([^()]*\\)$", label), sub("^.*(\\([^()]*\\))$", "\\1", label), "")
  shown <- nzchar(unit) & (last == paste0("(", unit, ")") | startsWith(last, paste0("(", unit, " ")))
  ifelse(!nzchar(unit) | shown, label, paste0(label, " (", unit, ")"))
}

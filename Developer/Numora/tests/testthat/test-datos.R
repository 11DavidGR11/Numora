## The data fixes: a CSV saved by Excel in Spanish (encoding, separator and
## decimal mark detected) and one that it opens, the error of a file that
## cannot be read, the rule of "Usable as factor", results that no longer match
## the selection, cleaning changes that were not applied, the stability filter
## within each experimental unit and the step-2 wording of the messages that
## pointed to step 2.

io_fixture <- function(name) file.path("..", "fixtures", "io", name)
io_example <- function(name) file.path(numora_root(), "ejemplos", name)

## --- A8: reading a CSV of Excel in Spanish ------------------------------------------

test_that("the encoding of a text file is read from its bytes", {
  enc <- function(...) detect_text_encoding(as.raw(c(...)))
  expect_identical(enc(0xEF, 0xBB, 0xBF, 0x61), "UTF-8-BOM")
  expect_identical(enc(0xFF, 0xFE, 0x61, 0x00), "UTF-16LE")
  expect_identical(enc(0xFE, 0xFF, 0x00, 0x61), "UTF-16BE")
  expect_identical(enc(0x61, 0x3B, 0x62), "UTF-8")                 # plain ASCII
  expect_identical(enc(0x52, 0xC3, 0xA9, 0x70), "UTF-8")           # "Rép" in UTF-8
  expect_identical(enc(0x52, 0xE9, 0x70), "windows-1252")          # "Rép" in ANSI
  expect_error(enc(0x61, 0x00, 0x62), "not_text")
  expect_identical(detect_text_encoding(raw(0)), "UTF-8")
})

test_that("Excel in Spanish: Windows-1252 and UTF-8 with BOM load with numbers and accents", {
  for (f in c("excel_es_ansi.csv", "excel_es_utf8_bom.csv")) {
    d <- read_dataset(io_fixture(f), f)
    expect_identical(names(d), c("Tratamiento", "Réplica", "Metano (mL)", "pH",
                                 "Observación"), info = f)
    expect_true(is.numeric(d[["Metano (mL)"]]), info = f)
    expect_equal(d[["Metano (mL)"]][1:2], c(152.3, 148.9), info = f)
    expect_equal(d$pH[9], 7.18, info = f)
    expect_identical(unique(d$Tratamiento),
                     c("Control", "Digestión térmica", "Ultrasonidos"), info = f)
    expect_true(all(validUTF8(d$Observación)), info = f)
    expect_identical(nrow(d), 9L, info = f)
    info <- attr(d, "read_info")
    expect_identical(info$sep, ";", info = f)
    expect_identical(info$dec, ",", info = f)
    # Nothing is left to fix in step 1.
    expect_length(cell_problems(d)$column, 0)
  }
  expect_identical(attr(read_dataset(io_fixture("excel_es_ansi.csv")), "read_info")$encoding,
                   "windows-1252")
  expect_identical(attr(read_dataset(io_fixture("excel_es_utf8_bom.csv")), "read_info")$encoding,
                   "UTF-8-BOM")
  # Chosen by hand, the old way, it reads the same.
  d <- read_dataset(io_fixture("excel_es_ansi.csv"), sep = ";", dec = ",")
  expect_equal(d[["Metano (mL)"]][3], 155.1)
  # A decimal point chosen by hand keeps the numbers as text, as before.
  d <- read_dataset(io_fixture("excel_es_utf8_bom.csv"), sep = ";", dec = ".")
  expect_identical(column_type(d[["Metano (mL)"]]), "type_text_comma")
})

test_that("the separator and the decimal mark are found in the file", {
  expect_identical(guess_separator(c("a;b;c", "1;2;3")), ";")
  expect_identical(guess_separator(c("", "a\tb", "1\t2")), "\t")
  # What is between quotes does not count.
  expect_identical(guess_separator(c("\"CH4 (mL, 35 C)\";\"pH, final\";g", "1;2;a")), ";")
  expect_identical(guess_separator(character(0)), ",")
  expect_identical(guess_decimal(c("a,b", "1.5,2"), ","), ".")
  expect_identical(guess_decimal(c("a;b", "1,5;2", "2,25;3"), ";"), ",")
  expect_identical(guess_decimal(c("a;b", "1.5;2", "2.25;3"), ";"), ".")
  expect_identical(guess_decimal(c("a;b", "\"1,5\";x", "-0,25;1.234,5"), ";"), ",")
  # No decimals at all: ";" goes with the comma, anything else with the point.
  expect_identical(guess_decimal(c("a;b", "1;2"), ";"), ",")
  expect_identical(guess_decimal(c("a\tb", "1\t2"), "\t"), ".")

  # An English CSV with Windows line ends is still an English CSV.
  f <- tempfile(fileext = ".csv")
  writeBin(charToRaw("g,y\r\na,1.5\r\na,2.5\r\nb,3.25\r\n"), f)
  d <- read_dataset(f)
  expect_identical(d$y, c(1.5, 2.5, 3.25))
  expect_identical(attr(d, "read_info")[c("sep", "dec")], list(sep = ",", dec = "."))
})

test_that("a file that cannot be read says why, with its name", {
  txt <- function(e, name = "datos.csv") read_failure_text(read_failure(e, name), "es")
  expect_match(txt(simpleError("empty_file")), tr("dat_err_empty", "es"), fixed = TRUE)
  expect_match(txt(simpleError("not_text")), tr("dat_err_not_text", "es"), fixed = TRUE)
  expect_match(txt(simpleError("unsupported_extension:docx"), "informe.docx"),
               tr("err_unsupported", "es"), fixed = TRUE)
  expect_match(txt(simpleError("more columns than column names")),
               tr("dat_err_columns", "es"), fixed = TRUE)
  other <- txt(simpleError("algo raro"))
  expect_match(other, "«datos.csv»", fixed = TRUE)
  expect_match(other, "detalle: algo raro", fixed = TRUE)
  expect_match(read_failure_text(read_failure(simpleError("x"), "a.csv"), "en"),
               "\"a.csv\" could not be read", fixed = TRUE)
})

test_that("a path too long for Windows, or a file that is gone, is said as such (not «empty»)", {
  long <- file.path(tempdir(), paste(rep("carpeta_con_un_nombre_bastante_largo", 8),
                                     collapse = "/"), "datos.csv")
  expect_true(long_windows_path(long, windows = TRUE))
  expect_false(long_windows_path(long, windows = FALSE))
  expect_false(long_windows_path(file.path(tempdir(), "datos.csv"), windows = TRUE))
  # Up to 2.0.0 a CSV there was read as empty, and an Excel book sent the
  # user to check the format, the sheet and the separator.
  for (f in c("datos.csv", "datos.xlsx")) {
    p <- file.path(dirname(long), f)
    expect_error(read_dataset(p, f),
                 if (.Platform$OS.type == "windows") "path_too_long" else "file_not_found",
                 fixed = TRUE)
  }
  expect_error(read_dataset(tempfile(fileext = ".csv")), "file_not_found", fixed = TRUE)
  txt <- function(msg, lang = "es") read_failure_text(read_failure(simpleError(msg), "datos.csv"), lang)
  expect_match(txt("path_too_long"), "«datos.csv». Su ruta es demasiado larga para Windows", fixed = TRUE)
  expect_match(txt("path_too_long", "en"), "Its path is too long for Windows", fixed = TRUE)
  expect_match(txt("file_not_found"), tr("dat_err_not_found", "es"), fixed = TRUE)
  expect_false(grepl(tr("dat_err_empty", "es"), txt("path_too_long"), fixed = TRUE))
  # A record to reopen, the same.
  expect_error(reopen_read(tempfile(fileext = ".json")), "file_not_found", fixed = TRUE)
  expect_match(read_failure_text(reopen_failure(simpleError("path_too_long"), "a.json"), "es"),
               tr("dat_err_long_path", "es"), fixed = TRUE)
})

test_that("step 1: the file on screen is always the one named, and says how it was read", {
  empty <- tempfile(fileext = ".csv"); writeBin(raw(0), empty)
  binary <- tempfile(fileext = ".csv"); writeBin(as.raw(c(0x50, 0x4B, 0x00, 0x03)), binary)
  ragged <- tempfile(fileext = ".csv"); writeBin(charToRaw("a;b\n1;2;3;4\n5;6;7;8\n"), ragged)
  rv <- numora_rv()
  shiny::testServer(mod_data_server, args = list(rv = rv), {
    session$setInputs(file = upload_df(io_fixture("excel_es_ansi.csv")))
    expect_identical(nrow(rv$raw), 9L)
    expect_true(is.numeric(rv$raw[["Metano (mL)"]]))
    # How it was read is shown, and does not travel with the data.
    expect_null(attr(rv$raw, "read_info"))
    expect_match(html_of(output$read_info_ui), "Windows-1252", fixed = TRUE)
    expect_match(html_of(output$read_info_ui), "«;»", fixed = TRUE)
    rv$vars <- list(responses = "pH", group = "Tratamiento")

    # A file that cannot be read replaces the previous one: no table of the
    # previous file under the name of this one.
    session$setInputs(file = upload_df(binary, "roto.csv"))
    expect_null(rv$raw)
    expect_null(rv$data)
    expect_null(rv$vars)
    expect_null(rv$source_name)
    a <- html_of(output$alerts)
    expect_match(a, "«roto.csv»", fixed = TRUE)
    expect_match(a, tr("dat_err_not_text", "es"), fixed = TRUE)
    expect_null(tryCatch(output$read_info_ui, error = function(e) NULL))

    session$setInputs(file = upload_df(empty, "vacio.csv"))
    expect_match(html_of(output$alerts), tr("dat_err_empty", "es"), fixed = TRUE)
    # Rows with more fields than the header load, and the columns without a
    # name are named and said (B6).
    session$setInputs(file = upload_df(ragged, "desigual.csv"))
    expect_identical(names(rv$raw), c("a", "b", "V3", "V4"))
    expect_identical(nrow(rv$raw), 2L)
    expect_match(html_of(output$read_info_ui),
                 "La cabecera tiene 2 nombres y los datos, 4 columnas", fixed = TRUE)
    session$setInputs(file = upload_df(empty, "vacio.csv"))
    expect_match(html_of(output$alerts), tr("dat_err_empty", "es"), fixed = TRUE)

    # A good file again, and the error goes.
    session$setInputs(file = upload_df(io_fixture("excel_es_utf8_bom.csv")))
    expect_identical(nrow(rv$raw), 9L)
    expect_no_match(html_of(output$alerts), "no se ha podido", fixed = TRUE)
    expect_match(html_of(output$read_info_ui), "BOM", fixed = TRUE)
    # The decimal mark by hand still wins.
    session$setInputs(dec = ".")
    expect_identical(column_type(rv$raw[["Metano (mL)"]]), "type_text_comma")
    session$setInputs(dec = "auto")
    expect_true(is.numeric(rv$raw[["Metano (mL)"]]))
    # The format controls offer "Automatic" first, and it is the default.
    ui <- html_of(output$text_options_ui)
    expect_match(ui, "value=\"auto\" checked", fixed = TRUE)
    # The rule of "Usable as factor" is explained under the column table.
    expect_match(html_of(output$body), tr("dat_factor_rule", "es"), fixed = TRUE)
    # A file whose header names every column says nothing about it.
    expect_no_match(html_of(output$read_info_ui), "La cabecera tiene", fixed = TRUE)
  })
})

## --- B6: a header with fewer names than the rows have fields ------------------------

# A delimited text file written to a temporary file and read as the interface
# reads it.
read_text <- function(text, ...) {
  f <- tempfile(fileext = ".csv")
  writeBin(charToRaw(enc2utf8(text)), f)
  read_dataset(f, ...)
}

test_that("a header with one name fewer names the first columns, never the row names", {
  d <- read_dataset(io_fixture("short_header.csv"))
  # read.table() used to take the bottle codes for row names and move every
  # name one column to the left.
  expect_identical(names(d), c("botella", "tratamiento", "CH4 (mL)", "V4"))
  expect_identical(d$botella, sprintf("B%d", 1:6))
  expect_identical(d$tratamiento, rep(c("Control", "FeCl3"), each = 3))
  expect_equal(d[["CH4 (mL)"]], c(152.3, 148.9, 155.1, 181.4, 176.0, 184.7))
  expect_equal(d$V4, c(7.12, 7.08, 7.15, 7.31, 7.27, 7.35))
  expect_identical(rownames(d), as.character(1:6))
  expect_true(.row_names_info(d) < 0)          # automatic row names
  info <- attr(d, "read_info")
  expect_identical(info[c("sep", "dec")], list(sep = ";", dec = ","))
  expect_identical(info$n_names, 3L)
  expect_identical(info$unnamed, "V4")
})

test_that("any number of missing names, repeated first values and long late rows", {
  # A repeated first value made read.table() fail on duplicate row names.
  d <- read_text("a,b\nx,1,2\nx,3,4\n")
  expect_identical(names(d), c("a", "b", "V3"))
  expect_identical(d$a, c("x", "x"))
  expect_identical(d$V3, c(2L, 4L))
  expect_identical(attr(d, "read_info")$unnamed, "V3")
  # Two names fewer failed with "more columns than column names".
  d <- read_text("a\n1,2,3\n4,5,6\n")
  expect_identical(names(d), c("a", "V2", "V3"))
  expect_identical(d$V3, c(3L, 6L))
  expect_identical(attr(d, "read_info")$n_names, 1L)
  # A row with more fields below the fifth line used to wrap its last field
  # into a new row: the size of the table is now that of its longest row.
  d <- read_text("a,b\n1,2\n3,4\n5,6\n7,8\n9,10\n11,12,13\n")
  expect_identical(nrow(d), 6L)
  expect_identical(names(d), c("a", "b", "V3"))
  expect_identical(d$V3, c(NA, NA, NA, NA, NA, 13L))
  # A header name V3 already taken: the unnamed column is made unique, and
  # the note names it as it is.
  d <- read_text("V3,b\n1,2,3\n")
  expect_identical(names(d), c("V3", "b", "V3.1"))
  expect_identical(attr(d, "read_info")$unnamed, "V3.1")
  # A separator inside a quoted name still belongs to the name.
  d <- read_text("\"CH4 (mL, 35 C)\";pH\n1,5;7,1;x\n")
  expect_identical(names(d), c("CH4 (mL, 35 C)", "pH", "V3"))
  expect_equal(d[["CH4 (mL, 35 C)"]], 1.5)
  # Blank lines before the header are skipped, as the separator guess does.
  d <- read_text("  \n\na,b\n1,2\n")
  expect_identical(names(d), c("a", "b"))
  expect_identical(nrow(d), 1L)
  expect_identical(attr(d, "read_info")$unnamed, character(0))
})

test_that("rows shorter than the header and the usual files read as before", {
  d <- read_text("a,b,c\n1,2\n3,4,5\n")
  expect_identical(names(d), c("a", "b", "c"))
  expect_identical(d$c, c(NA, 5L))
  expect_identical(attr(d, "read_info")$unnamed, character(0))
  expect_identical(attr(d, "read_info")$n_names, 3L)
  d <- read_text("a,b\n")
  expect_identical(names(d), c("a", "b"))
  expect_identical(nrow(d), 0L)
  # Every fixture and example whose header names all its columns reads
  # exactly as read.table(header = TRUE) read it.
  old_read <- function(path) {
    txt <- read_text_file(path)
    sep <- guess_separator(txt$lines)
    dec <- guess_decimal(txt$lines, sep)
    df <- utils::read.table(text = txt$text, header = TRUE, sep = sep, dec = dec,
                            na.strings = c("", "NA", "na", "N/A"), quote = "\"",
                            comment.char = "", check.names = FALSE,
                            stringsAsFactors = FALSE, fill = TRUE,
                            encoding = "UTF-8")
    names(df) <- make.unique(trimws(names(df)))
    df
  }
  files <- c(io_fixture(c("censored.csv", "decimal_comma.csv", "excel_es_ansi.csv",
                          "excel_es_utf8_bom.csv")),
             io_example(c("bmp.csv", "bottles_6x5.csv", "continuous_reactor.csv")))
  for (f in files) {
    d <- read_dataset(f)
    expect_identical(attr(d, "read_info")$unnamed, character(0), info = f)
    attr(d, "read_info") <- NULL
    expect_identical(d, old_read(f), info = f)
  }
})

test_that("step 1 says which columns had no name in the header", {
  info <- attr(read_dataset(io_fixture("short_header.csv")), "read_info")
  expect_identical(read_header_note(info, "es"),
                   "La cabecera tiene 3 nombres y los datos, 4 columnas: la columna sin nombre se llama V4.")
  expect_identical(read_header_note(info, "en"),
                   "The header has 3 names but the data have 4 columns: the column without a name is called V4.")
  info <- attr(read_text("a\n1,2,3\n"), "read_info")
  expect_identical(read_header_note(info, "es"),
                   "La cabecera tiene 1 nombre y los datos, 3 columnas: las 2 columnas sin nombre se llaman V2 y V3.")
  expect_identical(read_header_note(info, "en"),
                   "The header has 1 name but the data have 3 columns: the 2 columns without a name are called V2 and V3.")
  # Nothing to say when the header names every column (or for an old record).
  expect_null(read_header_note(attr(read_text("a,b\n1,2\n"), "read_info"), "es"))
  expect_null(read_header_note(list(encoding = "UTF-8", sep = ",", dec = "."), "es"))

  rv <- numora_rv()
  shiny::testServer(mod_data_server, args = list(rv = rv), {
    session$setInputs(file = upload_df(io_fixture("short_header.csv")))
    expect_identical(names(rv$raw), c("botella", "tratamiento", "CH4 (mL)", "V4"))
    ui <- html_of(output$read_info_ui)
    expect_match(ui, "«;»", fixed = TRUE)
    expect_match(ui, read_header_note(info = list(n_names = 3L, unnamed = "V4"), "es"),
                 fixed = TRUE)
  })
})

## --- A8: a CSV that Excel in Spanish opens ---------------------------------------------

test_that("the Excel-in-Spanish CSV uses ';', decimal commas and a BOM", {
  df <- data.frame(Grupo = c("Digestión", "Control"), n = c(6L, 6L),
                   media = c(1.5, 2.25), p = c("0.016", "< 0.001"),
                   IC = c("[0.31, 2.88]", "[1.20, 3.40]"), pct = c("5.6 %", "0.0 %"),
                   texto = c("a.b", NA), stringsAsFactors = FALSE, check.names = FALSE)
  lines_of <- function(f) {
    b <- readBin(f, "raw", file.size(f))
    expect_identical(b[1:3], as.raw(c(0xEF, 0xBB, 0xBF)))
    x <- strsplit(rawToChar(b[-(1:3)]), "\r?\n")[[1]]
    Encoding(x) <- "UTF-8"
    x
  }
  es <- tempfile(fileext = ".csv")
  write_table_csv(df, es, style = "excel_es")
  l <- lines_of(es)
  expect_identical(l[1], "\"Grupo\";\"n\";\"media\";\"p\";\"IC\";\"pct\";\"texto\"")
  expect_identical(l[2], "\"Digestión\";6;1,5;\"0,016\";\"[0.31, 2.88]\";\"5,6 %\";\"a.b\"")
  expect_identical(l[3], "\"Control\";6;2,25;\"< 0,001\";\"[1.20, 3.40]\";\"0,0 %\";")
  # Numora reads it back as it was written.
  back <- read_dataset(es, "t.csv")
  expect_identical(back$media, c(1.5, 2.25))
  expect_identical(back$Grupo, c("Digestión", "Control"))

  # The standard CSV is what it was.
  std <- tempfile(fileext = ".csv")
  write_table_csv(df, std)
  l <- lines_of(std)
  expect_identical(l[1], "\"Grupo\",\"n\",\"media\",\"p\",\"IC\",\"pct\",\"texto\"")
  expect_identical(l[2], "\"Digestión\",6,1.5,\"0.016\",\"[0.31, 2.88]\",\"5.6 %\",\"a.b\"")
  expect_identical(write_table_csv(df, std, style = "standard"), std)
  expect_error(write_table_csv(df, std, style = "otro"))

  expect_identical(decimal_comma_text(c("0.5", "-1.25", "≤ 0.05", ".5", "1e-3", "12",
                                        "0.1 - 0.2", NA)),
                   c("0,5", "-1,25", "≤ 0,05", ",5", "1e-3", "12", "0.1 - 0.2", NA))
  expect_identical(decimal_comma_text(1.5), 1.5)
  expect_identical(csv_style_default("es"), "excel_es")
  expect_identical(csv_style_default("en"), "standard")
})

test_that("step 6 offers both CSV formats, the language's first, and writes the chosen one", {
  d <- sim_groups(n = c(5, 5, 5), mean = c(0, 1, 2))
  st <- run_analysis(d, one_way_vars(), analysis_options())
  rv <- numora_rv(d, one_way_vars())
  rv$results <- st
  shiny::testServer(mod_export_server, args = list(rv = rv), {
    body <- html_of(output$body)
    expect_match(body, tr("dat_csv_excel_es", "es"), fixed = TRUE)
    expect_match(body, tr("dat_csv_standard", "es"), fixed = TRUE)
    expect_match(body, "value=\"excel_es\" checked", fixed = TRUE)
    session$setInputs(table = names(tables())[2], csv_style = "excel_es")
    f <- output$csv
    first <- readLines(f, n = 1, encoding = "UTF-8", warn = FALSE)
    expect_match(first, ";", fixed = TRUE)
    session$setInputs(csv_style = "standard")
    f <- output$csv
    first <- readLines(f, n = 1, encoding = "UTF-8", warn = FALSE)
    expect_no_match(first, ";", fixed = TRUE)
  })
  rv$lang <- "en"
  shiny::testServer(mod_export_server, args = list(rv = rv), {
    expect_match(html_of(output$body), "value=\"standard\" checked", fixed = TRUE)
  })
})

## --- B9: "Usable as factor" ---------------------------------------------------------------

test_that("the identifier and continuous measurements are not factors", {
  expect_true(usable_as_factor(c("a", "a", "b", "b")))
  expect_true(usable_as_factor(c(0, 0, 50, 50, 100, 100)))          # a dose
  expect_true(usable_as_factor(c(25L, 25L, 35L, 35L)))              # a temperature
  expect_true(usable_as_factor(c(TRUE, TRUE, FALSE, FALSE)))
  expect_false(usable_as_factor(c(1.5, 1.5, 2.25, 2.25)))           # decimals
  expect_false(usable_as_factor(c("0,5", "0,5", "1,5", "1,5")))     # decimals as text
  expect_false(usable_as_factor(c("B1", "B1", "B2", "B2"), is_id = TRUE))
  expect_false(usable_as_factor(c("a", "b", "c")))                  # one row per level
  expect_false(usable_as_factor(c("a", "a", "a", "b")))             # one level repeated
  expect_false(usable_as_factor(rep(1:20, 2)))                      # too many levels
  expect_false(usable_as_factor(c("x", "x", NA)))                   # one level

  d <- read_dataset(io_example("bottles_6x5.csv"))
  p <- column_profile(d, id_cols = id_columns(d))
  usable <- stats::setNames(p$Usable_as_group, p$Column)
  expect_false(usable[["botella"]])
  expect_false(usable[["pH"]])
  expect_false(usable[["CH4 acumulado (mL)"]])
  expect_false(usable[["tiempo_d"]])
  expect_false(usable[["experimento"]])
  expect_true(usable[["tratamiento"]])
  expect_true(usable[["papel"]])
  # A column declared as the identifier in step 2 is not a factor either.
  p <- column_profile(d, id_cols = "papel")
  expect_false(p$Usable_as_group[p$Column == "papel"])
  # Without identifiers the old count rule still decides the rest.
  expect_identical(column_profile(d)$Usable_as_group[p$Column == "tratamiento"], TRUE)

  d <- read_dataset(io_fixture("excel_es_ansi.csv"))
  p <- column_profile(d, id_cols = id_columns(d))
  expect_identical(p$Column[p$Usable_as_group], "Tratamiento")
})

## --- A4: the last N of each experimental unit ------------------------------------------

# 2 conditions x 3 bottles x 6 samplings, in the order of a bottle-by-bottle
# export: all the rows of B1, then all of B2...
by_bottle <- function() {
  d <- expand.grid(dia = 1:6, botella = sprintf("B%d", 1:6), stringsAsFactors = FALSE)
  d$tratamiento <- ifelse(d$botella %in% c("B1", "B2", "B3"), "ctrl", "luz")
  d$y <- d$dia * 10 + match(d$botella, sprintf("B%d", 1:6))
  d[, c("botella", "tratamiento", "dia", "y")]
}

test_that("'tail' keeps the last N rows of every unit, not of the condition", {
  d <- by_bottle()
  # Without a unit (the old behaviour): the last 2 rows of each condition are
  # those of its last bottle.
  old <- filter_stable(d, "y", "tratamiento", method = "tail", n_tail = 2)$data
  expect_identical(unique(old$botella), c("B3", "B6"))
  new <- filter_stable(d, "y", "tratamiento", method = "tail", n_tail = 2,
                       unit = "botella")
  expect_identical(nrow(new$data), 12L)
  expect_identical(as.vector(table(new$data$botella)), rep(2L, 6))
  expect_true(all(new$data$dia %in% 5:6))
  # The summary is still per condition.
  expect_identical(new$summary$tratamiento, c("ctrl", "luz"))
  expect_identical(new$summary$n_after, c(6L, 6L))
  expect_identical(new$summary$n_removed, c(12L, 12L))
  # The same with the sampling order given and the rows shuffled.
  set.seed(3)
  s <- d[sample(nrow(d)), ]
  sh <- filter_stable(s, "y", "tratamiento", method = "tail", n_tail = 2,
                      order_col = "dia", unit = "botella")$data
  expect_true(all(sh$dia %in% 5:6))
  expect_identical(nrow(sh), 12L)
  # A unit column that is not in the data is ignored.
  expect_identical(filter_stable(d, "y", "tratamiento", method = "tail", n_tail = 2,
                                 unit = "nada")$data, old)
})

test_that("'diff' compares consecutive rows of the same unit; MAD stays per condition", {
  d <- data.frame(botella = rep(c("B1", "B2"), each = 4), tratamiento = "ctrl",
                  y = c(10, 50, 51, 52, 52.5, 90, 91, 92))
  old <- filter_stable(d, "y", "tratamiento", method = "diff", threshold = 5)$data
  # B2's first row was compared with B1's last one.
  expect_true(5L %in% as.integer(rownames(old)))
  new <- filter_stable(d, "y", "tratamiento", method = "diff", threshold = 5,
                       unit = "botella")$data
  expect_identical(as.integer(rownames(new)), c(3L, 4L, 7L, 8L))
  mad_a <- filter_stable(d, "y", "tratamiento", method = "mad", k = 1)
  mad_b <- filter_stable(d, "y", "tratamiento", method = "mad", k = 1, unit = "botella")
  expect_identical(mad_a, mad_b)

  cf <- compare_filters(by_bottle(), "y", "tratamiento", n_tail = 2, unit = "botella")
  expect_identical(cf$n_tail, c(6L, 6L))
  expect_identical(cf$n_none, c(18L, 18L))
})

bottle_vars <- function(id = "botella") {
  list(responses = "y", group = "tratamiento", factor2 = NULL, order_col = "dia",
       id_col = id, unit_class = NULL, censored_na = character(0))
}

test_that("step 3 filters within the declared unit, records it and says so", {
  d <- by_bottle()
  rv <- numora_rv(d, bottle_vars())
  shiny::testServer(mod_filter_server, args = list(rv = rv), {
    session$setInputs(enabled = TRUE, role = "sensitivity", method = "tail", ref = "y",
                      by = "tratamiento", n_tail = 2, k = 2.5, threshold = NA)
    expect_identical(filter_unit(), "botella")
    expect_identical(nrow(sensitivity_candidate()), 12L)
    expect_true("dat_filter_unit_on" %in% keys_in(issues()))
    session$setInputs(apply = 1)
    expect_identical(rv$filter$by, c("tratamiento", "botella"))
    expect_identical(rv$filter$unit, "botella")
    expect_identical(rv$filter$kept, 12L)
    # The call of pipeline.R (by, without unit) keeps the same rows.
    again <- filter_stable(d, "y", rv$filter$by, method = "tail",
                           n_tail = rv$filter$n_tail, order_col = "dia")$data
    expect_identical(again, sensitivity_candidate())
    s <- filter_sentence(list(filter = rv$filter), "es")
    expect_match(s, "últimas de su unidad experimental (botella)", fixed = TRUE)
    expect_match(s, "(tratamiento)", fixed = TRUE)
    expect_no_match(s, "tratamiento x botella", fixed = TRUE)
    expect_match(filter_sentence(list(filter = rv$filter), "en"),
                 "last 2 of their experimental unit (botella)", fixed = TRUE)
    # MAD compares the values of a condition: no unit.
    session$setInputs(method = "mad")
    expect_false(any(c("dat_filter_unit_on", "dat_filter_unit_none") %in% keys_in(issues())))
  })

  # Without an identifier the app says so, and the condition is used.
  rv <- numora_rv(d, bottle_vars(id = NULL))
  shiny::testServer(mod_filter_server, args = list(rv = rv), {
    session$setInputs(enabled = TRUE, role = "sensitivity", method = "tail", ref = "y",
                      by = "tratamiento", n_tail = 2, k = 2.5, threshold = NA)
    expect_null(filter_unit())
    iss <- issues()
    expect_true("dat_filter_unit_none" %in% keys_in(iss))
    expect_identical(iss[[match("dat_filter_unit_none", keys_in(iss))]]$level, "warning")
    expect_identical(nrow(sensitivity_candidate()), 4L)
    session$setInputs(apply = 1)
    expect_identical(rv$filter$by, "tratamiento")
    expect_null(rv$filter$unit)
    expect_match(filter_sentence(list(filter = rv$filter), "es"),
                 "últimas de su condición", fixed = TRUE)
  })

  # An identifier with one row per unit: the rows are the units.
  d1 <- d
  d1$muestra <- paste(d1$botella, d1$dia)
  rv <- numora_rv(d1, bottle_vars(id = "muestra"))
  shiny::testServer(mod_filter_server, args = list(rv = rv), {
    session$setInputs(enabled = TRUE, role = "sensitivity", method = "tail", ref = "y",
                      by = "tratamiento", n_tail = 2, k = 2.5, threshold = NA)
    expect_null(filter_unit())
    expect_true("dat_filter_unit_single" %in% keys_in(issues()))
    expect_identical(nrow(sensitivity_candidate()), 4L)
  })
})

## --- A3: cleaning changes that were not applied ------------------------------------------

test_that("an exclusion left without applying is flagged, not lost in silence", {
  d <- by_bottle()
  rv <- numora_rv(d, bottle_vars())
  shiny::testServer(mod_filter_server, args = list(rv = rv), {
    session$flushReact()
    expect_null(rv$clean_pending)
    expect_false(unapplied())

    session$setInputs(manual_reason = QC_REASONS[1], rows_tab_rows_selected = 2)
    session$setInputs(manual_exclude = 1)
    expect_true(unapplied())
    expect_identical(rv$clean_pending, list(now = 36L, after = 35L, total = 36L))
    expect_true("dat_clean_unapplied" %in% keys_in(issues()))

    session$setInputs(apply = 1)
    expect_null(rv$clean_pending)
    expect_identical(nrow(rv$data), 35L)
    expect_false("dat_clean_unapplied" %in% keys_in(issues()))

    # Putting the row back is a change too.
    session$setInputs(manual_include = 1)
    expect_identical(rv$clean_pending, list(now = 35L, after = 36L, total = 36L))
    session$setInputs(manual_exclude = 2)
    expect_null(rv$clean_pending)
    # So is another reason for the same rows.
    session$setInputs(manual_reason = QC_REASONS[2])
    expect_false(is.null(rv$clean_pending))
    session$setInputs(manual_reason = QC_REASONS[1])
    expect_null(rv$clean_pending)

    # A sensitivity filter changes no row of the primary analysis, and is
    # still a pending change.
    session$setInputs(enabled = TRUE, role = "sensitivity", method = "tail", ref = "y",
                      by = "tratamiento", n_tail = 2, k = 2.5, threshold = NA)
    p <- rv$clean_pending
    expect_identical(p$after, p$now)
    expect_match(as.character(pending_clean_note(p, "es")),
                 "no cambian el número de filas", fixed = TRUE)
    session$setInputs(apply = 2)
    expect_null(rv$clean_pending)
    # The parameter of another criterion does not matter...
    session$setInputs(k = 3)
    expect_null(rv$clean_pending)
    # ...that of the one in use does.
    session$setInputs(n_tail = 3)
    expect_false(is.null(rv$clean_pending))
    # And the rows on screen are those of the last Apply.
    expect_identical(nrow(rv$data), 35L)
  })
})

test_that("the pending note and the stale note show where the analysis is", {
  p <- list(now = 36L, after = 35L, total = 36L)
  note <- as.character(pending_clean_note(p, "es"))
  expect_match(note, tr("dat_clean_pending", "es", now = 36, after = 35, total = 36),
               fixed = TRUE)
  expect_match(note, "nav_goto[^,]*, [^,]*filter")
  expect_match(note, tr("dat_go_filter", "es"), fixed = TRUE)
  expect_null(pending_clean_note(NULL))

  expect_null(step_state_notes(p, NULL, "vars"))
  expect_null(step_state_notes(p, NULL, "filter"))
  expect_null(step_state_notes(NULL, NULL, "analysis"))
  expect_null(step_state_notes(p, NULL, NULL))
  for (step in c("analysis", "results", "export")) {
    expect_match(as.character(step_state_notes(p, NULL, step)), "Depuración", fixed = TRUE)
  }
  s <- as.character(step_state_notes(NULL, "dat_stale_vars", "results", "es"))
  expect_match(s, tr("dat_stale_vars", "es"), fixed = TRUE)
  expect_match(s, tr("dat_go_analysis", "es"), fixed = TRUE)
  s <- as.character(step_state_notes(NULL, "dat_stale_options", "analysis", "en"))
  expect_match(s, tr("dat_stale_options", "en"), fixed = TRUE)
  expect_no_match(s, tr("dat_go_analysis", "en"), fixed = TRUE)

  # Step 4 no longer claims that anything excluded was discounted.
  expect_match(tr("an_summary_help", "es"), "aplicadas en el paso 3", fixed = TRUE)
  expect_no_match(tr("an_summary_help", "es"), "filas excluidas", fixed = TRUE)
})

test_that("the signatures compare what matters", {
  expect_identical(exclusion_signature(c(3, 1), "contamination", list()),
                   exclusion_signature(c(1L, 3L), "contamination", NULL))
  # Without rows the reason does not matter.
  expect_identical(exclusion_signature(NULL, "", list()),
                   exclusion_signature(integer(0), "contamination", list()))
  f <- list(enabled = TRUE, role = "sensitivity", method = "tail", ref = "y",
            by = "g", n_tail = 5L, k = 2.5, threshold = NA)
  expect_identical(filter_signature(f),
                   filter_signature(modifyList(f, list(k = 4, n_tail = 5, kept = 3))))
  expect_false(identical(filter_signature(f), filter_signature(modifyList(f, list(n_tail = 4)))))
  expect_identical(filter_signature(NULL), list(enabled = FALSE))
  expect_identical(filter_signature(list(enabled = FALSE, method = "tail")),
                   list(enabled = FALSE))
})

## --- A2: results that no longer match the selection -----------------------------------

test_that("changing the variables or an option after running discards the results", {
  rv <- numora_rv(data.frame(a = 1), list(responses = "y", group = "g"))
  server <- function(input, output, session) watch_stale_results(input, rv)
  shiny::testServer(server, {
    session$setInputs(`analysis-alpha` = 0.05, `analysis-seed` = 1234,
                      `analysis-modules` = c("desc", "oneway"), `analysis-more` = "modules")
    rv$results <- list(run = 1)
    session$flushReact()

    # The run button, a selector that appears, the state of a table, the open
    # panels of the "more" accordion and an input of another step are not
    # options of the analysis.
    session$setInputs(`analysis-run` = 1, `analysis-role_2` = "primary",
                      `analysis-tab_rows_current` = 1:3, `data-dec` = ",",
                      `analysis-more` = c("modules", "advanced"))
    expect_false(is.null(rv$results))
    expect_null(rv$results_stale)

    session$setInputs(`analysis-alpha` = 0.01)
    expect_null(rv$results)
    expect_identical(rv$results_stale, "dat_stale_options")

    # A new run is computed for the current options.
    rv$results <- list(run = 2)
    session$flushReact()
    expect_null(rv$results_stale)
    session$setInputs(`analysis-modules` = "desc")
    expect_null(rv$results)

    rv$results <- list(run = 3)
    session$flushReact()
    # Writing the same variables again changes nothing...
    rv$vars <- list(responses = "y", group = "g")
    session$flushReact()
    expect_false(is.null(rv$results))
    # ...another response, another factor or another identifier does.
    rv$vars <- list(responses = c("y", "z"), group = "g")
    session$flushReact()
    expect_null(rv$results)
    expect_identical(rv$results_stale, "dat_stale_vars")

    rv$results <- list(run = 4)
    session$flushReact()
    rv$vars <- list(responses = c("y", "z"), group = "g", id_col = "botella")
    session$flushReact()
    expect_null(rv$results)

    # A new file: the note goes with the old data.
    rv$raw <- data.frame(b = 2)
    session$flushReact()
    expect_null(rv$results_stale)
  })
})

## --- B10: step 2 does not send the user to step 2 ------------------------------------

test_that("the step-2 wording of the messages does not point to step 2", {
  here <- grep("_here$", names(I18N), value = TRUE)
  # Seven: the time course per identifier is blocked with a sentence that does
  # not point to step 2 (A1), so it has no "_here" variant.
  expect_true(length(here) >= 7)
  ph <- function(x) sort(unique(regmatches(x, gregexpr("[{][a-z_]+[}]", x))[[1]]))
  for (k in here) {
    base <- sub("_here$", "", k)
    expect_false(is.null(I18N[[base]]), info = k)
    # The same values fill both wordings.
    expect_identical(ph(I18N[[k]][["es"]]), ph(I18N[[base]][["es"]]), info = k)
    expect_no_match(I18N[[k]][["es"]], "paso 2", fixed = TRUE)
    expect_no_match(I18N[[k]][["en"]], "step 2", fixed = TRUE)
  }
  iss <- list(issue("error", "val_unit_no_id_time", cols = "dia"),
              issue("warning", "val_no_order_column"))
  out <- in_this_step(iss)
  expect_identical(keys_in(out), c("val_unit_no_id_time_here", "val_no_order_column"))
  expect_identical(out[[1]]$level, "error")
  expect_identical(out[[1]]$args, list(cols = "dia"))
})

test_that("step 2 words its own messages for step 2, step 4 keeps pointing there", {
  d <- read_dataset(io_example("bottles_6x5.csv"))
  attr(d, "read_info") <- NULL
  rv <- numora_rv()
  shiny::testServer(mod_variables_server, args = list(rv = rv), {
    rv$raw <- d
    session$flushReact()
    session$setInputs(responses = "pH", group = "tratamiento", factor2 = "",
                      order_col = "", id_col = "")
    k <- keys_in(issues())
    expect_true(any(grepl("_here$", k)))
    expect_false(any(c("val_unit_units_over_time", "val_unit_no_id_time") %in% k))
    alerts <- html_of(output$alerts)
    expect_no_match(alerts, "en el paso 2", fixed = TRUE)
    session$setInputs(id_col = "botella")
    k <- keys_in(issues())
    # A time course per identifier is blocked whatever the class (A1); its
    # sentence does not send the user to step 2, so it has no "_here" variant.
    expect_true("val_unit_time_course" %in% k)
    expect_no_match(html_of(output$alerts), "en el paso 2", fixed = TRUE)
  })
  st <- detect_unit_structure(d, "botella", "tratamiento", NULL)
  expect_identical(keys_in(unit_decision(st)$issues), "val_unit_time_course")
  expect_no_match(tr("val_unit_time_course", "es", n = 6, max = 5, ids = "B1", cols = "dia"),
                  "en el paso 2", fixed = TRUE)
})

## --- Etiquetas de los grupos: números como texto, variantes y filas sin condición (NB-2, NA-7, NB-13) ---

test_that("labels «01», «02», «10», «20» keep their four groups and their 12 units (NB-2)", {
  x <- rep(c("01", "02", "10", "20"), each = 3)
  f <- as_ordered_factor(x)
  expect_identical(levels(f), c("01", "02", "10", "20"))
  expect_false(anyNA(f))
  set.seed(2)
  d <- data.frame(g = x, y = stats::rnorm(12) + rep(1:4, each = 3),
                  stringsAsFactors = FALSE)
  st <- run_analysis(d, one_way_vars())
  expect_identical(st$oneway$global$k, 4L)
  expect_identical(st$oneway$global$N, 12L)
  expect_setequal(st$oneway$desc$Group, c("01", "02", "10", "20"))
})

test_that("doses «0.5», «1.0», «1.5» stay three groups: an ANOVA, not a t test (NB-2)", {
  set.seed(1)
  d <- data.frame(g = rep(c("0.5", "1.0", "1.5"), each = 4),
                  y = stats::rnorm(12) + rep(1:3, each = 4), stringsAsFactors = FALSE)
  st <- run_analysis(d, one_way_vars())
  expect_identical(st$oneway$global$Test, "welch_anova")
  expect_identical(st$oneway$global$N, 12L)
  expect_identical(levels(as_ordered_factor(d$g)), c("0.5", "1.0", "1.5"))
  # ordered by value, ties by text; no label is ever lost
  expect_identical(levels(as_ordered_factor(c("10", "9", "1.0", "1", "0.50"))),
                   c("0.50", "1", "1.0", "9", "10"))
})

test_that("«1» and «1.0», «Control» and «control» are named as variants (NB-2, NA-7)", {
  expect_identical(label_variants(c("1", "1", "1.0", "2")), list(c("1", "1.0")))
  v <- label_variants(c("Control", "Control", "control", "Lodo  A", "lodo a", "B"))
  expect_length(v, 2)
  expect_identical(v[[1]], c("Control", "control"))
  expect_identical(label_variants(c(1, 2, 2)), list())
  d <- data.frame(g = c("Control", "Control", "control", "T", "T", "T"),
                  y = c(1, 2, 3, 4, 5, 6), stringsAsFactors = FALSE)
  iss <- validate_selection(d, "y", "g")
  expect_true("val_label_variants" %in% keys_in(iss))
  txt <- issue_text(iss[[which(keys_in(iss) == "val_label_variants")]], "es")
  expect_match(txt, "\"Control\" / \"control\"", fixed = TRUE)
  expect_true("val_label_variants" %in% keys_in(validate_dataset(d)))
})

test_that("a CSV drops the blanks around a label: «Control » is «Control» (NA-7)", {
  f <- csv_of(c("g;y", "Control ;1,5", "Control;2,5", "T;3,5", "T;4,5"))
  r <- read_dataset(f)
  expect_identical(unique(r$g), c("Control", "T"))
  expect_true(is.numeric(r$y))
})

test_that("the merge of near-identical labels changes the cells and logs each one (NA-7)", {
  d <- data.frame(g = c("Control", "Control", "control", "T", "T", "T"),
                  y = c(1, 2, 3, 4, 5, 6), stringsAsFactors = FALSE)
  res <- editor_merge_variants(d, reason = "unir")
  expect_identical(res$n, 1L)
  expect_identical(res$df$g, c("Control", "Control", "Control", "T", "T", "T"))
  log <- attr(res$df, "numora_edits")
  expect_identical(log$Before, "control")
  expect_identical(log$After, "Control")
  expect_identical(log$Reason, "unir")
  expect_identical(label_variants(res$df$g), list())
})

test_that("rows with values and no condition are counted (NB-13)", {
  d <- data.frame(g = c("A", NA, NA, "B", NA, NA), y = c(1, 2, 3, 4, 5, 6),
                  stringsAsFactors = FALSE)
  iss <- validate_selection(d, "y", "g")
  i <- iss[[which(keys_in(iss) == "val_group_missing_rows")]]
  expect_identical(i$args$n, 4L)
  expect_match(issue_text(i, "es"), "^4 filas tienen valores pero no condición en g")
})

## --- Punto de miles y coma decimal en un CSV (NB-3, NB-1, NB-9) ----------------------

test_that("a thousands point is read as Excel in Spanish writes it, and said (NB-3)", {
  f <- csv_of(c("Grupo;CH4;DQO", "C;1.234;12.500", "C;987;13.000", "C;1.105;11.250",
                "T;2.345,5;10.000", "T;2.100;9.500", "T;2.050;9.750"))
  r <- read_dataset(f)
  expect_identical(attr(r, "read_info")$dec, ",")
  expect_equal(r$CH4, c(1234, 987, 1105, 2345.5, 2100, 2050))
  expect_equal(mean(r$CH4[1:3]), 1108.667, tolerance = 1e-6)
  expect_equal(r$DQO, c(12500, 13000, 11250, 10000, 9500, 9750))
  iss <- read_issues(attr(r, "read_info"))
  expect_identical(keys_in(iss), c("dat_thousands_read", "dat_thousands_read"))
  expect_identical(iss[[1]]$level, "warning")
  expect_match(issue_text(iss[[2]], "es"), "En DQO, 6 celdas llevaban punto de miles")
})

test_that("«;» without decimals and «12.500» take the comma as decimal mark (NB-3)", {
  f <- csv_of(c("Grupo;DQO", "C;12.500", "C;13.000", "T;10.000", "T;9.500"))
  r <- read_dataset(f)
  expect_identical(attr(r, "read_info")$dec, ",")
  expect_equal(r$DQO, c(12500, 13000, 10000, 9500))
  # a real decimal point is still one
  f2 <- csv_of(c("Grupo;Y", "C;12.5", "C;13.25", "T;10.125", "T;9.5"))
  expect_equal(read_dataset(f2)$Y, c(12.5, 13.25, 10.125, 9.5))
})

test_that("«0.123» in a file with «;» is a decimal point, not 123 (NB-1, 16-10)", {
  f <- csv_of(c("Grupo;Y", "C;0.123", "C;0.250", "T;0.375", "T;0.500"))
  r <- read_dataset(f)
  expect_identical(attr(r, "read_info")$dec, ".")
  expect_equal(r$Y, c(0.123, 0.25, 0.375, 0.5))
  expect_false("dat_thousands_read" %in% keys_in(read_issues(attr(r, "read_info"))))
  # in a file with decimal commas, «0.123» is still 0.123 and «1.234», 1234
  f2 <- csv_of(c("Grupo;Y;Z", "C;0.123;1,5", "C;0,25;2,5", "T;0,375;3,5", "T;1.234;4,5"))
  r2 <- read_dataset(f2)
  expect_identical(attr(r2, "read_info")$dec, ",")
  expect_equal(as_numeric_response(r2$Y), c(0.123, 0.25, 0.375, 1234))
  expect_equal(r2$Z, c(1.5, 2.5, 3.5, 4.5))
})

test_that("a word in a column with decimal commas no longer blocks it (NB-9)", {
  f <- csv_of(c("g;y", "A;1,5", "A;2,5", "A;error", "B;3,5", "B;4,5", "B;1.234,5"))
  r <- read_dataset(f)
  expect_true(is.character(r$y))
  expect_equal(as_numeric_response(r$y), c(1.5, 2.5, NA, 3.5, 4.5, 1234.5))
  iss <- response_cell_issues(r, "y")
  expect_identical(keys_in(iss), "val_response_text_na")
  expect_false(has_errors(iss))
  # a censored value is still found as one
  f2 <- csv_of(c("g;y", "A;1,5", "A;<0,5", "B;3,5", "B;4,5"))
  r2 <- read_dataset(f2)
  expect_identical(keys_in(response_cell_issues(r2, "y")), "val_response_censored")
})

## --- Coma decimal sin comillas y título encima de la cabecera (NB-2, NB-3) -----------

test_that("a decimal comma without quotes is said, and the cut column is not proposed (NB-2)", {
  csv <- tempfile(fileext = ".csv")
  writeLines(c("Grupo,Y", "A,12,5", "A,13,1", "A,14,0", "B,15,2", "B,16,3", "B,17,1"), csv)
  d <- read_dataset(csv, "x.csv")
  expect_identical(d$Y, 12:17)                    # read as before: nothing is guessed
  cs <- attr(d, "read_info")$comma_split
  expect_identical(cs$n, 6L)
  expect_identical(cs$total, 6L)
  expect_identical(cs$example, "A,12,5")
  expect_identical(cs$cols, "Y")
  expect_identical(cs$extra, "V3")
  expect_identical(comma_split_columns(d), c("Y", "V3"))
  # step 1: a warning that says why and what to do
  iss <- read_issues(attr(d, "read_info"))
  expect_length(iss, 1)
  expect_identical(iss[[1]]$level, "warning")
  expect_identical(iss[[1]]$key, "dat_comma_split")
  es <- issue_text(iss[[1]], "es")
  expect_match(es, "la columna Y puede haber perdido los decimales, que han ido a V3", fixed = TRUE)
  expect_match(es, "«A,12,5»", fixed = TRUE)
  expect_match(issue_text(iss[[1]], "en"), "column Y may have lost its decimals", fixed = TRUE)
  # step 2: Y is offered, flagged, and not ticked
  expect_identical(default_responses(d), character(0))
  ch <- response_choices(d, c("Y", "V3"), "es")
  expect_identical(unname(ch), c("Y", "V3"))
  expect_match(names(ch)[1], tr("vars_flag_comma_split", "es"), fixed = TRUE)
  # two columns cut: the plural
  csv2 <- tempfile(fileext = ".csv")
  writeLines(c("Grupo,Y,Z", "A,12,5,3,1", "B,13,1,4,2"), csv2)
  i2 <- read_issues(attr(read_dataset(csv2, "x.csv"), "read_info"))
  expect_match(issue_text(i2[[1]], "es"), "las columnas Y, Z pueden haber perdido", fixed = TRUE)
  unlink(c(csv, csv2))
})

test_that("nothing is said of a file read as it was meant (NB-2)", {
  read <- function(lines) {
    csv <- tempfile(fileext = ".csv")
    writeLines(lines, csv)
    on.exit(unlink(csv))
    read_dataset(csv, "x.csv")
  }
  quoted <- read(c("Grupo,Y", "A,\"12,5\"", "B,\"13,1\""))
  expect_null(attr(quoted, "read_info")$comma_split)
  expect_null(attr(quoted, "comma_split"))
  expect_length(read_issues(attr(quoted, "read_info")), 0)
  # a column without a name that holds text, and one row in five with digits
  expect_null(attr(read(c("Grupo,Y", "A,12,x", "B,13,y")), "read_info")$comma_split)
  expect_null(attr(read(c("g,y", "A,1.5", "A,2.5", "B,3.5", "B,4.5", "C,5,5")),
                   "read_info")$comma_split)
  # with «;» the comma is the decimal mark
  semi <- read(c("Grupo;Y", "A;12,5", "B;13,1"))
  expect_equal(semi$Y, c(12.5, 13.1))
  expect_null(attr(semi, "read_info")$comma_split)
  expect_null(comma_split_info(data.frame(a = 1, b = 2, c = 3), 2L, ";"))
})

test_that("the header is found below a title, and nothing moves without one (NB-3)", {
  cells <- list(c("Ensayo BMP 2026 - lodo", NA, NA), c(NA, NA, NA),
                c("Tratamiento", "Fecha", "CH4"), c("A", "01/01/2026", "1,5"))
  expect_identical(guess_header_row(cells), 3L)
  expect_identical(header_title(cells, 3L), "Ensayo BMP 2026 - lodo")
  expect_true(is.na(guess_header_row(list(c("g", "y"), c("a", "1")))))      # header in row 1
  expect_true(is.na(guess_header_row(list(c(NA, NA), c("g", "y")))))        # empty rows only
  expect_true(is.na(guess_header_row(list("y", "1", "2"))))                 # one column
  expect_true(is.na(guess_header_row(list("Título", c("1", "2,5", "3")))))  # numbers below
  expect_true(is.na(guess_header_row(list("y", "1", "2,5", "3", c("Nota", "revisado")))))  # one column, a note below
  expect_identical(guess_header_row(list("Ensayo", "16/10/2026", c("g", "y"), c("a", "1"))), 3L)  # title and date
  expect_true(is.na(guess_header_row(list())))
  expect_null(header_title(cells, NA_integer_))
  long <- header_title(list(strrep("x", 100), c("a", "b")), 2L)
  expect_identical(nchar(long), 80L)
  # a quoted name across lines (NC-2) leaves the header where it was
  expect_length(text_header_cells(c("\"Nombre", "largo\";y", "1;2")), 0)
  # the box: a whole number from 1, or empty
  expect_identical(header_row_value(3), 3L)
  expect_identical(header_row_value(NA), NA_integer_)
  expect_identical(header_row_value(NULL), NA_integer_)
  expect_identical(header_row_value(0), NA_integer_)
  expect_identical(header_row_value(2.5), NA_integer_)
})

test_that("a text file with a title is read from its header, and the guess is said (NB-3)", {
  csv <- tempfile(fileext = ".csv")
  writeLines(c("Ensayo BMP 2026 - lodo;;", "", "Tratamiento;Fecha;CH4",
               "A;01/01/2026;1,5", "B;02/01/2026;2,5"), csv)
  d <- read_dataset(csv, "x.csv")
  expect_identical(names(d), c("Tratamiento", "Fecha", "CH4"))
  expect_equal(d$CH4, c(1.5, 2.5))
  hi <- attr(d, "header_info")
  expect_identical(hi$row, 3L)
  expect_true(hi$auto)
  expect_identical(hi$title, "Ensayo BMP 2026 - lodo")
  for (lang in c("es", "en")) {
    iss <- header_issues(hi)
    expect_length(iss, 1)
    expect_match(issue_text(iss[[1]], lang), "Ensayo BMP 2026 - lodo", fixed = TRUE)
    expect_match(issue_text(iss[[1]], lang), tr("data_header_row", lang), fixed = TRUE)
  }
  # written in the box: row 1 is the header, title and all, and nothing is said
  d1 <- read_dataset(csv, "x.csv", header_row = 1)
  expect_identical(names(d1)[1], "Ensayo BMP 2026 - lodo")
  expect_false(attr(d1, "header_info")$auto)
  expect_length(header_issues(attr(d1, "header_info")), 0)
  # a title right above the header
  writeLines(c("Ensayo BMP 2026 - lodo", "Tratamiento;CH4", "A;1,5", "B;2,5"), csv)
  expect_identical(names(read_dataset(csv, "x.csv")), c("Tratamiento", "CH4"))
  # a file with its header in row 1 carries no header_info
  writeLines(c("g;y", "a;1", "b;2"), csv)
  expect_null(attr(read_dataset(csv, "x.csv"), "header_info"))
  unlink(csv)
})

test_that("a sheet with a title above the table is read from its header (NB-3)", {
  f <- tempfile(fileext = ".xlsx")
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "s")
  openxlsx::writeData(wb, "s", "Ensayo BMP 2026 - lodo", startRow = 1, startCol = 1)
  openxlsx::writeData(wb, "s", data.frame(Tratamiento = rep(c("A", "B"), each = 3),
                                          CH4 = c(1.5, 2, 3, 4, 5, 6)), startRow = 3)
  openxlsx::saveWorkbook(wb, f, overwrite = TRUE)
  d <- read_dataset(f, "x.xlsx")
  expect_identical(names(d), c("Tratamiento", "CH4"))
  expect_true(is.numeric(d$CH4))
  expect_identical(attr(d, "header_info")$row, 3L)
  expect_identical(attr(d, "header_info")$title, "Ensayo BMP 2026 - lodo")
  expect_identical(names(read_dataset(f, "x.xlsx", header_row = 1))[1], "Ensayo BMP 2026 - lodo")
  expect_identical(names(read_dataset(f, "x.xlsx", header_row = 3)), c("Tratamiento", "CH4"))
  unlink(f)
})

## --- La copia de la subida y su límite (NC-8, NC-12) ---------------------------------

test_that("the copy of an upload is deleted only inside a folder of the temporary folder (NC-12)", {
  dir <- file.path(tempdir(), "subida_prueba")
  dir.create(dir, showWarnings = FALSE)
  f <- file.path(dir, "0.csv"); writeLines("a", f)
  expect_true(drop_upload_copy(f))
  expect_false(file.exists(f))
  g <- tempfile(fileext = ".csv"); writeLines("a", g)          # directly in tempdir: kept
  expect_false(drop_upload_copy(g))
  expect_true(file.exists(g))
  h <- file.path(numora_root(), "R", "DESCRIPTION")             # anywhere else: kept
  expect_false(drop_upload_copy(h))
  expect_true(file.exists(h))
})

test_that("the page refuses a file over the limit before sending it, in its language (NC-8)", {
  expect_gte(NUMORA_MAX_UPLOAD_MB, 100)
  app <- readLines(file.path(numora_root(), "R", "app.R"), encoding = "UTF-8")
  expect_true(any(grepl("shiny.maxRequestSize = NUMORA_MAX_UPLOAD_MB", app, fixed = TRUE)))
  js <- as.character(upload_limit_script("data-file"))
  expect_match(js, "data-file", fixed = TRUE)
  expect_match(js, as.character(NUMORA_MAX_UPLOAD_MB), fixed = TRUE)
  expect_match(js, "dat_too_big", fixed = TRUE)
  for (lang in c("es", "en")) {
    expect_match(tr("dat_too_big", lang, file = "x.xlsx", size = 600,
                    max = NUMORA_MAX_UPLOAD_MB), "x.xlsx", fixed = TRUE)
  }
})

## --- Los ejemplos --------------------------------------------------------------------

test_that("every example that ships is listed, labelled and described", {
  ex <- numora_examples(examples_dir(numora_root()))
  expect_identical(ex$id[ex$kind == "csv"],
                   c("bmp.csv", "bmp_cinetica.csv", # tanda 2a
                     "bmp_codigestion.csv",
                     "bmp_inoculo_covariable.csv",  # tanda 2b (N19)
                     "bmp_tres_inoculos.csv",
                     "botellas_metanol_dosis.csv", "bottles_6x5.csv",
                     "continuous_reactor.csv",
                     "ensayo_inhibicion.csv", "placas_fitotoxicidad.csv", # tanda 2a
                     "reactores_antes_despues.csv",
                     "reactores_curvas.csv"))
  # The example of the "Sensitivity" tab: 5 or more units in every group.
  cod <- utils::read.csv(ex$path[ex$id == "bmp_codigestion.csv"],
                         check.names = FALSE)
  expect_true(all(table(cod$mezcla) >= DIAG_MIN_N))
  expect_identical(ex$id[ex$kind == "xlsx"],
                   c("biotracker_airlift.xlsx", "biotracker_bmp.xlsx",
                     "biotracker_botellas.xlsx", "biotracker_salinidad.xlsx"))
  expect_true(all(file.exists(ex$path)))
  for (lang in c("es", "en")) {
    lab <- example_label(ex$id, lang)
    expect_true(all(lab != ex$id), info = lang)
    expect_true(all(nzchar(example_description(ex$id, lang))), info = lang)
    ch <- example_choices(ex, lang)
    expect_identical(names(ch), c(tr("ex_group_xlsx", lang), tr("ex_group_csv", lang)))
    expect_identical(unname(unlist(ch)), ex$id)
  }
  expect_identical(example_key("ex_desc", "bmp.csv"), "ex_desc_bmp")
  expect_identical(example_key("ex_desc", "biotracker_bmp.xlsx"), "ex_desc_biotracker_bmp")
  # Something without a text shows its own name, and no description.
  expect_identical(example_label("new.csv"), "new.csv")
  expect_identical(example_description("new.csv"), "")
  # No examples folder, no examples; an empty group is left out.
  expect_identical(nrow(numora_examples(NA_character_)), 0L)
  expect_identical(nrow(numora_examples(file.path(tempdir(), "none"))), 0L)
  only_csv <- ex[ex$kind == "csv", , drop = FALSE]
  expect_identical(names(example_choices(only_csv, "es")), tr("ex_group_csv", "es"))
})

test_that("an example opens by the normal import route", {
  root <- numora_root()
  old <- setwd(root)
  tryCatch(shiny::testServer(mod_data_server, args = list(rv = numora_rv()), {
    html <- as.character(output$example_ui$html)
    expect_match(html, tr("ex_group_csv", "es"), fixed = TRUE)
    expect_match(html, tr("ex_group_xlsx", "es"), fixed = TRUE)

    # A CSV file: read like a file of the user, as a generic dataset.
    session$setInputs(example = "bmp.csv")
    expect_match(as.character(output$example_desc$html),
                 substr(tr("ex_desc_bmp", "es"), 1, 30), fixed = TRUE)
    session$setInputs(example_open = 1)
    expect_identical(rv$source_name, "bmp.csv")
    expect_identical(nrow(rv$raw), 12L)
    expect_null(rv$manifest)
    expect_false(is.na(rv$source_hash))

    # An Excel for Numora: recognised, with its origin and positive control.
    session$setInputs(example = "biotracker_bmp.xlsx")
    session$setInputs(example_open = 2)
    expect_identical(bt_source_of(rv$raw)$kind, BX_KIND)
    expect_identical(as.character(rv$manifest$numora$positive_controls), "Celulosa")
    expect_identical(nrow(rv$raw), 9L)

    # And back to a CSV file: the origin is cleared.
    session$setInputs(example = "continuous_reactor.csv")
    session$setInputs(example_open = 3)
    expect_identical(rv$source_name, "continuous_reactor.csv")
    expect_null(rv$manifest)
  }), finally = setwd(old))
})

test_that("the bottles example is described as it is: 8 samplings, 120 rows", {
  expect_match(tr("ex_desc_biotracker_botellas", "es"), "8 veces: 120 filas", fixed = TRUE)
  expect_match(tr("ex_desc_biotracker_botellas", "en"), "8 times: 120 rows", fixed = TRUE)
})

## --- El filtro guardado se aplica como en el paso 3 (N8) -----------------------------

# Two bottles per condition, four samplings each; the MAD of a condition and
# the MAD of a bottle keep different rows.
bottles <- function() {
  d <- expand.grid(dia = 1:4, bot = 1:2, g = c("a", "b"), stringsAsFactors = FALSE)
  d$id <- paste0(d$g, d$bot)
  d$y <- c(10, 11, 10.5, 30,   20, 21, 20.5, 22,
           12, 13, 12.5, 11,   14, 13.5, 40, 14)
  d[c("g", "id", "dia", "y")]
}

test_that("the stored filter is run as step 3 runs it: condition and unit apart", {
  d <- bottles()
  # As mod_filter.R stores it: the unit at the end of `by`, and in `unit`.
  stored <- list(enabled = TRUE, role = "sensitivity", method = "mad", ref = "y",
                 by = c("g", "id"), unit = "id", k = 2.5)
  step3 <- filter_stable(d, "y", "g", method = "mad", k = 2.5, order_col = "dia",
                         unit = "id")$data
  got <- filter_as_applied(d, stored, "dia")
  expect_identical(rownames(got), rownames(step3))
  # What the pipeline did until 2.3.0: the MAD of each bottle.
  old <- filter_stable(d, "y", c("g", "id"), method = "mad", k = 2.5,
                       order_col = "dia")$data
  expect_false(identical(rownames(old), rownames(step3)))
  # "tail" and "diff" follow the unit in both conventions.
  for (m in c("tail", "diff")) {
    s <- modifyList(stored, list(method = m, n_tail = 2, threshold = 5))
    ref <- filter_stable(d, "y", "g", method = m, n_tail = 2, threshold = 5,
                         order_col = "dia", unit = "id")$data
    expect_identical(rownames(filter_as_applied(d, s, "dia")), rownames(ref))
  }
  # A filter saved without `unit`: `by` as it is.
  legacy <- stored[setdiff(names(stored), "unit")]
  expect_identical(rownames(filter_as_applied(d, legacy, "dia")), rownames(old))
  # A unit that is not a column is ignored.
  expect_identical(rownames(filter_as_applied(d, modifyList(stored, list(unit = "zz",
                                                                          by = "g")),
                                              "dia")),
                   rownames(filter_stable(d, "y", "g", method = "mad", k = 2.5,
                                          order_col = "dia")$data))
})

test_that("the sensitivity scenario of the analysis uses the same rows as step 3", {
  # Without the time column (a time course would block the analysis): the
  # samplings of each bottle are technical replicates, in the order of rows.
  d <- bottles()[c("g", "id", "y")]
  v <- list(responses = "y", group = "g", factor2 = NULL, id_col = "id",
            order_col = NULL, unit_class = "technical",
            censored_na = character(0))
  stored <- list(enabled = TRUE, role = "sensitivity", method = "mad", ref = "y",
                 by = c("g", "id"), unit = "id", k = 2.5)
  r <- run_analysis(d, v, filter = stored)
  expect_true("filter" %in% r$sensitivity$scenarios)
  step3 <- filter_stable(d, "y", "g", method = "mad", k = 2.5, unit = "id")$data
  old <- filter_stable(d, "y", c("g", "id"), method = "mad", k = 2.5)$data
  expect_false(identical(nrow(step3), nrow(old)))
  expected <- prepare_analysis_data(step3, v, r$unit$decision)
  got <- r$sensitivity$long[r$sensitivity$long$Scenario == "filter", ]
  expect_identical(as.integer(got$N), nrow(expected))
  fam <- analyse_family(expected, "y", "g", n_perm = 0)
  expect_equal(got$Estimate, fam$global$Estimate)
})

## --- El editor de datos del paso 1 ---------------------------------------------------

test_that("the editor reads what is typed as the type of the column", {
  expect_equal(editor_coerce(c(1, 2), "3,5")$value, 3.5)
  expect_equal(editor_coerce(c(1, 2), " 4.25 ")$value, 4.25)
  expect_true(is.na(editor_coerce(c(1, 2), "")$value))
  expect_false(editor_coerce(c(1, 2), "abc")$ok)
  expect_equal(editor_coerce(c("a", "b"), "nuevo")$value, "nuevo")
  expect_true(editor_coerce(c(TRUE, FALSE), "false")$ok)
})

test_that("every change is logged, can be undone and never touches the file", {
  d <- three_groups()
  f <- tempfile(fileext = ".csv")
  utils::write.csv(d, f, row.names = FALSE)
  before_disk <- readLines(f)
  r1 <- editor_apply(d, 3, "y", "1,5", "errata del cuaderno")
  expect_true(r1$ok)
  expect_equal(r1$df$y[3], 1.5)
  r2 <- editor_apply(r1$df, 5, "g", "c")
  expect_equal(as.character(r2$df$g[5]), "c")
  log <- attr(r2$df, "numora_edits")
  expect_equal(nrow(log), 2)
  expect_equal(log$Before[1], trimws(format(d$y[3], digits = 15)))
  expect_equal(log$After[1], "1.5")
  expect_equal(log$Reason, c("errata del cuaderno", ""))
  expect_equal(editor_apply(r2$df, 4, "y", "x")$key, "ed_bad_number")
  expect_equal(editor_apply(r2$df, 4, "y", format(d$y[4], digits = 15))$key, "ed_same")
  u <- editor_undo(r2$df)
  expect_equal(as.character(u$df$g[5]), as.character(d$g[5]))
  u2 <- editor_undo(u$df)
  expect_identical(u2$df$y, d$y)
  expect_equal(nrow(attr(u2$df, "numora_edits")), 0)
  expect_true(editor_is_edited(u2$df))
  expect_null(data_edits_of(u2$df))
  expect_equal(editor_undo(u2$df)$key, "ed_none")
  expect_identical(readLines(f), before_disk)
  ## the rows kept by the cleaning step follow the change
  kept <- d[-(1:2), ]
  sy <- editor_sync_data(kept, r1$df, 3, "y")
  expect_equal(sy$y[1], 1.5)
  expect_equal(nrow(attr(sy, "numora_edits")), 1)
})

test_that("the edited cells reach the provenance, the methods and the report", {
  d <- three_groups()
  e <- editor_apply(d, 3, "y", "2", "errata")$df
  s <- run_analysis(e, one_way_vars("y"), analysis_options(), raw = e)
  expect_equal(nrow(s$provenance$data_edits), 1)
  expect_equal(nrow(s$tanda5$edits), 1)
  pt <- provenance_table(s$provenance, "es")
  expect_true(tr("prov_data_edits", "es") %in% pt[[1]])
  expect_match(methods_paragraph(s, "es"), "corrigieron a mano")
  f <- tempfile(fileext = ".html")
  render_report_html(s, f, "es", meta = list(methods = methods_paragraph(s, "es")))
  html <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  expect_match(html, tr("ed_title", "es"), fixed = TRUE)
  expect_match(html, "errata", fixed = TRUE)
  ## the analysis itself used the corrected value
  expect_equal(s$data$y[3], 2)
})

test_that("step 1 edits a cell, keeps the selection and undoes it", {
  d <- three_groups()
  rv <- shiny::reactiveValues(data = d, raw = d, vars = one_way_vars("y"), lang = "es",
                              manifest = NULL, filter = NULL, results = list(x = 1),
                              source_name = "d.csv", source_hash = NA_character_)
  shiny::testServer(mod_data_server, args = list(rv = rv), {
    session$flushReact()
    card <- as.character(output$editor_card$html)
    expect_match(card, "data-i18n=\"ed_lead\"", fixed = TRUE)
    expect_match(card, tr("ed_disk", "es"), fixed = TRUE)
    session$setInputs(ed_reason = "errata")
    ## DataTables counts the columns from the row names (0)
    session$setInputs(ed_table_cell_edit = list(row = 2, col = which(names(d) == "y"), value = "7,25"))
    expect_equal(rv$raw$y[2], 7.25)
    expect_equal(rv$data$y[2], 7.25)
    expect_null(rv$results)
    expect_equal(attr(rv$raw, "numora_edits")$Reason, "errata")
    expect_identical(rv$vars, one_way_vars("y"))
    session$setInputs(ed_table_cell_edit = list(row = 2, col = which(names(d) == "y"), value = "abc"))
    expect_equal(rv$raw$y[2], 7.25)
    session$setInputs(ed_undo = 1)
    expect_identical(rv$raw$y, d$y)
    expect_identical(rv$data$y, d$y)
  })
})


## ---------------------------------------------------------------------------
## data_io.R -- local file reading and column profiling.
##
## PRIVACY: everything here reads from the local file system only. No network
## call, no upload, no cache, no temporary copy outside the R session. The data
## never leaves the machine the application runs on.
##
## The expected shape is LONG FORMAT: one row per observation, one column per
## experimental factor (with the level as a value, never one column per level),
## one column per response variable. A different number of rows per condition is
## fine, and empty cells are fine as long as they are truly empty.
## ---------------------------------------------------------------------------

SUPPORTED_EXTENSIONS <- c("csv", "tsv", "txt", "xlsx", "xls", "xlsm")

# The largest file step 1 accepts, in MB (app.R sets shiny.maxRequestSize):
# far above any table Numora is made for (NC-8).
NUMORA_MAX_UPLOAD_MB <- 500

# The number of rows of an Excel worksheet.
EXCEL_MAX_ROWS <- 1048576L

#' File extension, lower case, without the dot.
file_extension <- function(path) {
  tolower(sub(".*\\.", "", basename(path)))
}

#' TRUE for a path that Windows cannot open without long paths enabled: 260
#' characters or more, the MAX_PATH of the system.
long_windows_path <- function(path, windows = .Platform$OS.type == "windows") {
  isTRUE(windows) &&
    nchar(normalizePath(path, winslash = "\\", mustWork = FALSE), type = "chars") >= 260L
}

#' List the sheets of a workbook (empty for delimited text files).
#'
#' @param path path on disk.
#' @param name original file name, used to detect the format when the path is a
#'   temporary upload without an extension.
list_sheets <- function(path, name = path) {
  if (!file_extension(name) %in% c("xlsx", "xls", "xlsm")) return(character(0))
  tryCatch(readxl::excel_sheets(path), error = function(e) character(0))
}

#' Read a dataset from a local CSV, text or Excel file.
#'
#' A delimited text file is read whatever its encoding (read_text_file()):
#' UTF-8 with or without a byte-order mark, UTF-16 with its mark, and
#' otherwise Windows-1252, which is what Excel in Spanish writes for "CSV
#' (delimitado por comas)", with ";" between fields and a decimal comma. With
#' "auto" the separator and the decimal mark are found in the file itself.
#'
#' @param path path on disk.
#' @param name original file name (used only to detect the format).
#' @param sheet sheet name or index, for workbooks.
#' @param sep field separator, for delimited text ("," ";" "\t" or "auto").
#' @param dec decimal mark, for delimited text ("." "," or "auto").
#' @param na_strings strings to be read as missing.
#' @param header_row the row (of the sheet, or the line of the file) where the
#'   header is; NA finds it: the first row with something on it, or, when that
#'   row holds a single cell (a title), the first row of names below it
#'   (guess_header_row(), NB-3 of the audit of 16-10-2026).
#' @return a plain data.frame. A text file carries how it was read in the
#'   attribute "read_info": list(encoding, sep, dec, n_names, unnamed), where
#'   n_names is the number of names in its header and unnamed the names given
#'   to the columns the header did not name (read_delimited()). A header taken
#'   from below row 1 is said in the attribute "header_info": list(row, auto,
#'   title), with the title found above it when it was found (auto).
read_dataset <- function(path, name = path, sheet = 1, sep = "auto",
                         dec = "auto", na_strings = c("", "NA", "na", "N/A"),
                         header_row = NA) {

  ext <- file_extension(name)
  if (!ext %in% SUPPORTED_EXTENSIONS) {
    stop("unsupported_extension:", ext)
  }
  # A file that is not there. On Windows a path of 260 characters or more
  # (MAX_PATH) cannot be opened unless long paths are enabled in the system,
  # and then readxl said only that it did not exist and a CSV was read as
  # empty (Numora 2.0.0: «El archivo está vacío»). Each is said as what it is.
  if (!file.exists(path)) {
    stop(if (long_windows_path(path)) "path_too_long" else "file_not_found")
  }
  header_row <- suppressWarnings(as.integer(header_row[1]))
  if (!length(header_row) || (!is.na(header_row) && header_row < 1)) header_row <- NA_integer_
  auto <- is.na(header_row)
  title <- NULL

  if (ext %in% c("xlsx", "xls", "xlsm")) {
    if (auto) {
      cells <- excel_header_cells(path, sheet, na_strings)
      header_row <- guess_header_row(cells)
      title <- header_title(cells, header_row)
    }
    # readxl decides the type of every column from the file itself. By default
    # it looks only at the first 1000 rows: a "<0,5" further down a column it
    # took for numeric became NA with a console warning nobody reads. Guessing
    # from every row (an Excel sheet holds at most 1048576) keeps such a column
    # as text, so the censored cell is found and reported instead.
    df <- readxl::read_excel(path, sheet = sheet, na = na_strings,
                             guess_max = EXCEL_MAX_ROWS,
                             skip = if (is.na(header_row)) 0 else header_row - 1L)
    df <- as.data.frame(df, stringsAsFactors = FALSE, check.names = FALSE)
    if (!auto && !ncol(df)) stop("empty_file")
  } else {
    txt <- read_text_file(path)
    if (auto) {
      cells <- text_header_cells(txt$lines, sep)
      header_row <- guess_header_row(cells)
      title <- header_title(cells, header_row)
    }
    # The header is the first line with something on it, from the header row
    # on, for the guesses and for the read alike.
    first <- which(nzchar(trimws(txt$lines)) &
                     seq_along(txt$lines) >= (if (is.na(header_row)) 1L else header_row))[1]
    if (is.na(first)) stop("empty_file")
    lines <- txt$lines[first:length(txt$lines)]
    if (identical(sep, "auto")) sep <- guess_separator(lines)
    if (identical(dec, "auto")) dec <- guess_decimal(lines, sep)
    text <- if (first > 1) paste(lines, collapse = "\n") else txt$text
    df <- read_delimited(text, sep = sep, dec = dec, na_strings = na_strings)
    info <- list(encoding = txt$encoding, sep = sep, dec = dec,
                 n_names = attr(df, "n_names"))
    attr(df, "n_names") <- NULL
    # With a decimal comma, the numbers that read.table() left as text are
    # read cell by cell (NB-3, NB-9).
    if (identical(dec, ",")) {
      cv <- convert_comma_numbers(df)
      df <- cv$data
      info$converted <- cv$converted
    }
  }

  # Text cells lose their leading and trailing blanks, the non-breaking space
  # of Excel too (NA-7): «Control » and «Control» are one condition. readxl
  # already trimmed the ordinary blanks of a workbook; a CSV kept them.
  for (j in seq_along(df)) {
    if (is.character(df[[j]])) df[[j]] <- trimws(df[[j]], whitespace = "[\\h\\v]")
  }

  # Column names are kept exactly as the user wrote them, including spaces and
  # symbols; they are only made unique and non-empty so that they can be used
  # as identifiers by the interface. A line break or another control character
  # (Alt+Enter in an Excel header) becomes a space (NC-2): the name goes into
  # the R script, the report and the comments of both.
  nm <- clean_column_names(names(df))
  nm[is.na(nm) | !nzchar(nm)] <- paste0("V", which(is.na(nm) | !nzchar(nm)))
  names(df) <- make.unique(nm)

  if (!ext %in% c("xlsx", "xls", "xlsm")) {
    # The columns beyond the header, by the names they got just above.
    info$unnamed <- names(df)[seq_along(df) > info$n_names]
    # A decimal comma without quotes in a file separated by "," (NB-2): said in
    # step 1, and the columns it may have cut are not pre-selected (step 2).
    cs <- comma_split_info(df, info$n_names, info$sep)
    if (!is.null(cs)) {
      info$comma_split <- cs
      attr(df, "comma_split") <- cs[c("cols", "extra")]
    }
    attr(df, "read_info") <- info
  }
  if (!is.na(header_row)) {
    attr(df, "header_info") <- list(row = header_row, auto = auto, title = title)
  }
  df
}

#' Rows looked at for a title above the header (guess_header_row()).
HEADER_PROBE_ROWS <- 30L

#' The row of the header when a title sits above it (NB-3 of the audit of
#' 16-10-2026): the first row with something on it holds a single cell, and a
#' row below holds two or more, most of them not numbers (names), with mostly
#' text above it (a title, not the column of a one-column table). Lab sheets
#' often carry «Ensayo BMP 2026 - lodo» in A1 and the table from row 3; read
#' from row 1, the title became the name of the first column and every column
#' text.
#'
#' @param cells one character vector per row, the cells of row 1 first.
#' @return the number of the header row, or NA when the header is the first
#'   row with something on it (nothing to skip but empty rows).
guess_header_row <- function(cells) {
  if (!length(cells)) return(NA_integer_)
  filled <- function(x) { x <- trimws(x); x[!is.na(x) & nzchar(x)] }
  nf <- vapply(cells, function(x) length(filled(x)), integer(1))
  first <- which(nf > 0)[1]
  if (is.na(first) || nf[first] != 1) return(NA_integer_)
  h <- which(nf >= 2 & seq_along(nf) > first)[1]
  if (is.na(h)) return(NA_integer_)
  is_num <- function(x) !is.na(suppressWarnings(as.numeric(gsub(",", ".", x, fixed = TRUE))))
  if (mean(is_num(filled(cells[[h]]))) >= 0.5) return(NA_integer_)
  # a one-column table with a note of two cells below it is not a title: its
  # numbers would be skipped with it
  above <- filled(unlist(cells[first:(h - 1L)], use.names = FALSE))
  if (mean(is_num(above)) > 0.5) return(NA_integer_)
  as.integer(h)
}

#' What sits above the header found by guess_header_row(), in one line.
header_title <- function(cells, row) {
  if (is.na(row) || row < 2) return(NULL)
  x <- trimws(unlist(cells[seq_len(row - 1)], use.names = FALSE))
  x <- x[!is.na(x) & nzchar(x)]
  if (!length(x)) return(NULL)
  x <- paste(x, collapse = " · ")
  if (nchar(x) > 80) paste0(substr(x, 1, 79), "…") else x
}

#' The cells of the first rows of a sheet, at their row numbers (readxl skips
#' the empty rows at the top unless a range is given).
excel_header_cells <- function(path, sheet, na_strings) {
  x <- tryCatch(suppressMessages(readxl::read_excel(
    path, sheet = sheet, col_names = FALSE, col_types = "text", na = na_strings,
    range = readxl::cell_rows(c(1L, HEADER_PROBE_ROWS)), .name_repair = "minimal")),
    error = function(e) NULL)
  if (is.null(x) || !nrow(x) || !ncol(x)) return(list())
  m <- as.matrix(as.data.frame(x, stringsAsFactors = FALSE))
  lapply(seq_len(nrow(m)), function(i) m[i, ])
}

#' The fields of the first lines of a text file, with the separator given or
#' guessed from the lines that have one. A quoted name across lines (NC-2)
#' leaves the header where it was.
text_header_cells <- function(lines, sep = "auto") {
  probe <- lines[seq_len(min(length(lines), HEADER_PROBE_ROWS))]
  if (!length(probe)) return(list())
  if (any(lengths(regmatches(probe, gregexpr("\"", probe, fixed = TRUE))) %% 2 == 1)) {
    return(list())
  }
  bare <- gsub("\"[^\"]*\"", "x", probe)
  if (identical(sep, "auto")) {
    has <- grepl("[,;\t]", bare)
    if (!any(has)) return(list())
    sep <- guess_separator(probe[has])
  }
  strsplit(bare, sep, fixed = TRUE)
}

#' Column names without control characters (line breaks, tabs, carriage
#' returns): each run of them becomes one space, and the name is trimmed.
clean_column_names <- function(nm) {
  nm <- gsub("[[:cntrl:]]+", " ", as.character(nm))
  trimws(gsub("[ ]{2,}", " ", nm))
}

#' A number whose thousands are grouped with dots, with or without a decimal
#' comma: "1.234", "12.500", "1.234.567,5". Never with a leading zero: «0.123»
#' is a decimal point, and it used to be read as 123 in a file with «;»
#' (NB-1 of the audit of 16-10-2026).
THOUSANDS_POINT_PATTERN <- "^[-+]?[1-9][0-9]{0,2}([.][0-9]{3})+(,[0-9]+)?$"

#' The numbers of a file read with a decimal comma that read.table() left as
#' text, read one cell at a time (Numora 1.2.0, NB-3 and NB-9).
#'
#' read.table() turns a column into numbers only when every cell is one. Up to
#' 1.1.0 a column with a single word, a censored value or a thousands point
#' («1.234», which Excel in Spanish writes as it shows it) stayed text; then
#' as.numeric() read «1.234» as 1,234 without a word, and «12,5» blocked the
#' column with the advice to read it again with a comma, which it already was.
#' Now, in such a column, «12,5» is 12.5 and «1.234» or «1.234,5» drop their
#' thousands points. Every other cell is left as it was: a censored value or a
#' word is still found and reported by the validation. A column whose cells
#' are all numbers becomes numeric; otherwise the converted cells are written
#' with a decimal point, so that every later step reads them as numbers.
#'
#' @param df the data as read by read_delimited() with dec = ",".
#' @return list(data, converted): converted is a data frame with one row per
#'   column changed (column, n_thousands, n_comma, examples).
convert_comma_numbers <- function(df) {
  changed <- list()
  for (nm in names(df)) {
    x <- df[[nm]]
    if (!is.character(x)) next
    s <- trimws(x, whitespace = "[\\h\\v]")
    th <- !is.na(s) & grepl(THOUSANDS_POINT_PATTERN, s)
    cm <- !is.na(s) & !th & grepl(COMMA_NUMBER_PATTERN, s)
    if (!any(th | cm)) next
    v <- s
    v[th] <- gsub(".", "", v[th], fixed = TRUE)
    v[th | cm] <- chartr(",", ".", v[th | cm])
    num <- suppressWarnings(as.numeric(v))
    filled <- !is.na(v) & nzchar(v)
    df[[nm]] <- if (all(!is.na(num[filled]))) num else {
      x[th | cm] <- v[th | cm]
      x
    }
    changed[[length(changed) + 1]] <- data.frame(
      column = nm, n_thousands = sum(th), n_comma = sum(cm),
      examples = quote_examples(utils::head(unique(s[th]), 3)),
      stringsAsFactors = FALSE)
  }
  list(data = df, converted = if (length(changed)) do.call(rbind, changed))
}

#' Read delimited text whose first line holds the column names.
#'
#' utils::read.table(header = TRUE) sizes the table from its first five lines
#' only and, when the header has exactly one name fewer than the rows have
#' fields, takes the first column for row names: the values of that column
#' vanished and every name moved one column to the left, without a word (or
#' the read failed on a repeated value, "duplicate 'row.names' are not
#' allowed"). With more names missing it failed ("more columns than column
#' names"), and a longer row below the fifth line was wrapped into a new row.
#'
#' Here the table has as many columns as the longest row of the whole text
#' (count.fields()), the names of the header go to the first columns in their
#' order, and the columns beyond it are left without a name (read_dataset()
#' names them V<n>). Nothing is ever used as row names. Rows shorter than the
#' header are filled with missing values, as before. The header is read as
#' read.table() reads it (surrounding blanks removed), and the rows with the
#' very same arguments as before, so a file whose header names every column is
#' read exactly as it always was.
#'
#' @param text the whole file, UTF-8, header first.
#' @param sep,dec,na_strings as in read_dataset().
#' @return a data.frame with the number of names of the header in the
#'   attribute "n_names".
read_delimited <- function(text, sep, dec, na_strings) {
  widths <- local({
    con <- textConnection(text, encoding = "UTF-8")
    on.exit(close(con))
    utils::count.fields(con, sep = sep, quote = "\"", comment.char = "",
                        blank.lines.skip = TRUE)
  })
  con <- textConnection(text, encoding = "UTF-8")
  on.exit(close(con))
  header <- scan(con, what = "", sep = sep, quote = "\"", nlines = 1,
                 quiet = TRUE, strip.white = TRUE, blank.lines.skip = TRUE,
                 na.strings = character(0), comment.char = "",
                 encoding = "UTF-8")
  # A line that ends inside quotes counts as NA: its record is counted on the
  # line where the quotes close.
  n_col <- max(length(header), widths, na.rm = TRUE)
  # The connection is past the header: the rest are rows.
  df <- utils::read.table(con, header = FALSE,
                          col.names = c(header, rep("", n_col - length(header))),
                          row.names = NULL, sep = sep, dec = dec,
                          na.strings = na_strings, quote = "\"",
                          comment.char = "", check.names = FALSE,
                          stringsAsFactors = FALSE, fill = TRUE,
                          encoding = "UTF-8")
  attr(df, "n_names") <- length(header)
  df
}

#' A decimal comma (or a thousands comma) without quotes in a file separated
#' by "," (NB-2 of the audit of 16-10-2026).
#'
#' «A,12,5» under «Grupo,Y» is read as Y = 12 and a column without a name
#' holding 5: the response loses its decimals. What the file meant cannot be
#' known for sure (12,5, or 12 and 5), so it is not read again: it is said.
#' The signs: "," separates the fields, the header names fewer columns than
#' the rows have, at least half of the rows with data fill the columns without
#' a name, and those cells hold only digits.
#'
#' @param df the table as read, with its final names.
#' @param n_names the number of names in its header.
#' @param sep the field separator used.
#' @return NULL, or list(n, total, example, cols, extra): the rows that fill
#'   the columns without a name, the rows with data, the first of those rows
#'   as the file has it, the named columns read as whole numbers in those rows
#'   (the ones that may have been cut) and the columns without a name.
comma_split_info <- function(df, n_names, sep) {
  if (!identical(sep, ",") || !length(n_names) || is.na(n_names) ||
      n_names < 1 || ncol(df) <= n_names || !nrow(df)) return(NULL)
  cell <- function(v) {
    s <- trimws(as.character(v))
    s[is.na(s)] <- ""
    s
  }
  extra <- names(df)[seq_along(df) > n_names]
  named <- names(df)[seq_len(n_names)]
  all_cells <- do.call(cbind, lapply(df, cell))
  ex_cells <- all_cells[, seq_along(df) > n_names, drop = FALSE]
  filled_in <- function(m) matrix(nzchar(m), nrow = nrow(m))   # nzchar() drops dim
  with_data <- rowSums(filled_in(all_cells)) > 0
  split <- rowSums(filled_in(ex_cells)) > 0
  if (!any(split) || sum(split) < 0.5 * sum(with_data)) return(NULL)
  filled <- ex_cells[split, , drop = FALSE]
  if (!all(grepl("^[0-9]+$", filled[nzchar(filled)]))) return(NULL)
  whole <- vapply(named, function(nm) {
    v <- df[[nm]][split]
    if (is.numeric(v)) {
      v <- v[!is.na(v)]
      length(v) > 0 && all(v == round(v))
    } else {
      s <- cell(v)
      s <- s[nzchar(s)]
      length(s) > 0 && all(grepl("^[+-]?[0-9]+$", s))
    }
  }, logical(1))
  example <- sub(",+$", "", paste(all_cells[which(split)[1], ], collapse = ","))
  if (nchar(example) > 60) example <- paste0(substr(example, 1, 57), "...")
  list(n = sum(split), total = sum(with_data), example = example,
       cols = named[whole], extra = extra)
}

#' The columns a decimal comma without quotes may have cut, and the ones that
#' took its decimals (comma_split_info(), NB-2); none for any other table.
comma_split_columns <- function(df) {
  cs <- attr(df, "comma_split")
  intersect(unique(c(cs$cols, cs$extra)), names(df))
}

#' The encoding of a text file, from its bytes.
#'
#' A byte-order mark decides (UTF-8 or UTF-16). Without one, bytes that are
#' valid UTF-8 are UTF-8 (plain ASCII included); anything else is taken for
#' Windows-1252, the "ANSI" encoding in which Excel on a Spanish (or any
#' western) Windows saves a CSV. Reading such a file as UTF-8 was what failed
#' with "input string 3 is invalid UTF-8". Bytes 0 outside UTF-16 mean the file
#' is not text at all.
#'
#' @param bytes the raw contents of the file.
#' @return "UTF-8-BOM", "UTF-16LE", "UTF-16BE", "UTF-8" or "windows-1252".
detect_text_encoding <- function(bytes) {
  starts <- function(b) {
    length(bytes) >= length(b) && identical(bytes[seq_along(b)], as.raw(b))
  }
  if (starts(c(0xEF, 0xBB, 0xBF))) return("UTF-8-BOM")
  if (starts(c(0xFF, 0xFE))) return("UTF-16LE")
  if (starts(c(0xFE, 0xFF))) return("UTF-16BE")
  if (any(bytes == as.raw(0))) stop("not_text")
  if (validUTF8(rawToChar(bytes))) "UTF-8" else "windows-1252"
}

#' The contents of a delimited text file, as UTF-8 text.
#'
#' @return list(text = the whole file with "\n" line ends, lines = its lines,
#'   encoding = detect_text_encoding()).
read_text_file <- function(path) {
  size <- file.size(path)
  bytes <- if (is.na(size) || size == 0) raw(0) else readBin(path, "raw", size)
  enc <- detect_text_encoding(bytes)
  text <- switch(
    enc,
    "UTF-8-BOM" = rawToChar(bytes[-(1:3)]),
    "UTF-16LE" = , "UTF-16BE" = iconv(list(bytes[-(1:2)]), enc, "UTF-8"),
    "UTF-8" = rawToChar(bytes),
    {
      # Five bytes are undefined in Windows-1252; Latin-1 defines them all.
      s <- rawToChar(bytes)
      out <- iconv(s, "CP1252", "UTF-8")
      if (is.na(out)) iconv(s, "latin1", "UTF-8") else out
    })
  if (is.na(text)) stop("not_text")
  Encoding(text) <- "UTF-8"
  text <- gsub("\r\n?", "\n", text)
  list(text = text, lines = strsplit(text, "\n", fixed = TRUE)[[1]],
       encoding = enc)
}

#' Guess the separator of a delimited text file from its header line.
#'
#' What is inside double quotes does not count: a column called "CH4 (mL, 35
#' ºC)" in a ";" file is still a ";" file.
#'
#' @param lines the lines of the file (read_text_file()).
guess_separator <- function(lines) {
  i <- which(nzchar(trimws(lines)))[1]
  if (is.na(i)) return(",")
  line <- lines[i]
  # A quoted name with a line break (Alt+Enter in an Excel header) spans
  # several lines: the header ends where its quotes close (NC-2).
  while (lengths(regmatches(line, gregexpr("\"", line, fixed = TRUE))) %% 2 == 1 &&
         i < length(lines)) {
    i <- i + 1
    line <- paste(line, lines[i], sep = "\n")
  }
  line <- gsub("\"[^\"]*\"", "", line)
  counts <- c(
    ","  = lengths(regmatches(line, gregexpr(",", line, fixed = TRUE))),
    ";"  = lengths(regmatches(line, gregexpr(";", line, fixed = TRUE))),
    "\t" = lengths(regmatches(line, gregexpr("\t", line, fixed = TRUE)))
  )
  if (max(counts) == 0) return(",")
  names(counts)[which.max(counts)]
}

# A number written with a decimal comma ("12,5", "-0,25", "1.234,5", "2,5E-3")
# and one written with a decimal point ("12.5", ".5", "1e-3" does not count:
# it has no mark).
COMMA_NUMBER_PATTERN <- "^[-+]?([0-9]{1,3}([.][0-9]{3})+|[0-9]*),[0-9]+([eE][-+]?[0-9]+)?$"
POINT_NUMBER_PATTERN <- "^[-+]?([0-9]+[.][0-9]*|[.][0-9]+)([eE][-+]?[0-9]+)?$"

#' Guess the decimal mark of a delimited text file from its cells.
#'
#' With "," between fields the decimal mark is the point. Otherwise the cells
#' of the first rows are counted: more numbers with a decimal comma than with a
#' decimal point make it a comma. A file with no decimals at all is read as
#' the separator suggests (";" goes with the comma in Spanish Excel); its whole
#' numbers are read the same either way.
#'
#' With ";" between fields, numbers whose points ALL group thousands («12.500»,
#' «1.234», never «12.5») are read as Excel in Spanish writes them: the point
#' separates thousands and the decimal mark is the comma (NB-3). Up to 1.1.0
#' they made the point the decimal mark, and 12.500 was read as 12.5.
#'
#' @param lines the lines of the file, header first.
#' @param sep the field separator.
guess_decimal <- function(lines, sep) {
  if (identical(sep, ",")) return(".")
  body <- utils::head(lines[-1], 500)
  body <- body[nzchar(trimws(body))]
  cells <- trimws(gsub("\"", "", unlist(strsplit(body, sep, fixed = TRUE)),
                       fixed = TRUE))
  n_comma <- sum(grepl(COMMA_NUMBER_PATTERN, cells))
  point <- grepl(POINT_NUMBER_PATTERN, cells)
  n_point <- sum(point)
  if (n_comma > n_point) return(",")
  if (identical(sep, ";") && n_point > 0 &&
      all(grepl(THOUSANDS_POINT_PATTERN, cells[point]))) return(",")
  if (n_point > 0) return(".")
  if (identical(sep, ";")) "," else "."
}

#' One-line summary of a dataset: rows, columns, missing values.
dataset_overview <- function(df) {
  list(
    n_rows    = nrow(df),
    n_cols    = ncol(df),
    n_numeric = sum(vapply(df, is.numeric, logical(1))),
    n_missing = sum(is.na(df)),
    pct_missing = if (length(df) && nrow(df)) {
      100 * sum(is.na(df)) / (nrow(df) * ncol(df))
    } else 0
  )
}

#' Per-column profile shown in step 1.
#'
#' Deliberately reports STRUCTURE only (type, counts, number of distinct
#' values). The values themselves are shown separately, in the preview table,
#' where the user decides how many rows to display.
#'
#' @param id_cols the columns that identify the experimental unit (found by
#'   id_columns() or declared in step 2): never a factor.
#' @return data frame with language-neutral Type keys.
column_profile <- function(df, max_levels = 15, id_cols = character(0)) {
  data.frame(
    Column   = names(df),
    Type     = vapply(df, column_type, character(1)),
    N_valid  = vapply(df, function(x) sum(!is.na(x)), integer(1)),
    N_missing = vapply(df, function(x) sum(is.na(x)), integer(1)),
    Pct_missing = vapply(df, function(x) {
      if (!length(x)) 0 else round(100 * sum(is.na(x)) / length(x), 1)
    }, numeric(1)),
    N_unique = vapply(df, function(x) length(unique(x[!is.na(x)])), integer(1)),
    Usable_as_group = vapply(names(df), function(nm) {
      usable_as_factor(df[[nm]], nm %in% id_cols, max_levels)
    }, logical(1), USE.NAMES = FALSE),
    row.names = NULL, stringsAsFactors = FALSE
  )
}

#' Can this column be a grouping factor? The answer of the column table.
#'
#' "Sí" used to mean only "2 to 15 distinct values", so a bottle code and a
#' measured volume with a few decimals were offered as factors too. A column is
#' a factor when it names the condition a row belongs to:
#'   * not the identifier of the experimental unit: comparing bottles compares
#'     units, not treatments;
#'   * 2 to max_levels distinct values, and at least two of them on two rows or
#'     more (with one row per level there is nothing to compare);
#'   * not a continuous measurement: a number, or a text of numbers, with
#'     values that are not whole. Whole numbers (a dose 0, 50, 100; a
#'     temperature 25, 35) are levels and still count.
#'
#' @param x the column.
#' @param is_id is it the identifier of the experimental unit?
#' @param max_levels the most distinct values of a factor.
usable_as_factor <- function(x, is_id = FALSE, max_levels = 15) {
  if (isTRUE(is_id)) return(FALSE)
  v <- x[!is.na(x)]
  u <- length(unique(v))
  if (u < 2 || u > max_levels) return(FALSE)
  if (sum(table(as.character(v)) >= 2) < 2) return(FALSE)
  # A text column counts as numbers when every cell is one, with a decimal
  # point or a decimal comma.
  num <- if (is.numeric(v)) v else if (is.character(v) || is.factor(v)) {
    suppressWarnings(as.numeric(gsub(",", ".", trimws(as.character(v)),
                                     fixed = TRUE)))
  }
  if (is.null(num) || anyNA(num)) return(TRUE)
  all(abs(num - round(num)) <= 1e-9)
}

#' Language-neutral type key for one column.
column_type <- function(x) {
  if (is.numeric(x)) return("type_numeric")
  if (is.logical(x)) return("type_logical")
  if (inherits(x, "Date") || inherits(x, "POSIXt")) return("type_date")
  if (is.factor(x)) return("type_factor")
  # A numeric column the file wrote with censored values or decimal commas is
  # named for what it is, so that the column table already shows why it will
  # need attention.
  if (is.character(x)) {
    a <- numeric_audit(x)
    if (numeric_like(x, a)) {
      if (a$n_censored > 0) return("type_text_censored")
      if (a$n_comma > 0) return("type_text_comma")
    }
  }
  # A text column whose entries are all numbers is worth flagging: it is
  # usually a numeric variable that the file stored with a wrong decimal mark.
  if (numeric_share(x) == 1) return("type_text_numeric")
  "type_text"
}

#' Columns that can be used as a response variable.
#'
#' A text column that is meant to hold numbers is accepted too (numeric_like()):
#' one whose entries are all numbers, and also one holding censored values,
#' decimal commas or a few stray words. Such a column used to vanish from the
#' list without a word; now it is offered, and the validation says what is
#' wrong with it and whether it can be analysed.
response_candidates <- function(df) {
  names(df)[vapply(df, function(x) {
    (is.numeric(x) || numeric_like(x)) &&
      length(unique(x[!is.na(x)])) > 2
  }, logical(1))]
}

#' The text cells of every numeric-like column that are not plain numbers.
#'
#' @return data frame with one row per affected column: column, n_censored,
#'   n_comma, n_text and the quoted examples ex_censored, ex_comma, ex_text.
cell_problems <- function(df) {
  rows <- lapply(names(df), function(nm) {
    x <- df[[nm]]
    if (is.numeric(x) || !(is.character(x) || is.factor(x))) return(NULL)
    a <- numeric_audit(x)
    if (!numeric_like(x, a) || a$n_comma + a$n_censored + a$n_text == 0) {
      return(NULL)
    }
    data.frame(column = nm, n_censored = a$n_censored, n_comma = a$n_comma,
               n_text = a$n_text,
               ex_censored = quote_examples(a$ex_censored),
               ex_comma = quote_examples(a$ex_comma),
               ex_text = quote_examples(a$ex_text),
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) {
    out <- data.frame(column = character(0), n_censored = integer(0),
                      n_comma = integer(0), n_text = integer(0),
                      ex_censored = character(0), ex_comma = character(0),
                      ex_text = character(0), stringsAsFactors = FALSE)
  }
  out
}

#' A sensible initial selection of response variables.
#'
#' Every numeric column is OFFERED as a possible response, because a user may
#' legitimately want to analyse a time or an index. What must not happen is that
#' the application pre-selects them: an experiment index, a sampling time, a
#' date and a bottle number are structural columns, and starting the session
#' with those already ticked invites an analysis nobody meant to run. Columns
#' whose analysis is blocked (censored values, decimal commas) are not ticked
#' either: the step-1 warnings already say what they need.
#'
#' Continuous columns (values that are not whole numbers) with many distinct
#' values are preferred, and the original column order is kept.
#'
#' One response is ticked, not three (Numora 1.2.0, NC-3): every response
#' ticked starts as primary, and three primary responses chosen by the
#' position of their columns (a BMP, its net and its gross methane, almost the
#' same variable) widened the intervals and corrected each p by three without
#' anyone having asked for it. The others are added by the analyst, who then
#' gives each its role.
#'
#' The factor proposed is never ticked as the response too, nor a column that
#' is constant within each of its levels: a dose with decimals (0, 0.5, 1, 2)
#' or the concentration of each treatment is the design, not a result (NB-9 of
#' the audit of 16-10-2026). Nor the columns that a decimal comma without
#' quotes may have cut (comma_split_columns(), NB-2).
#'
#' @param group the factor proposed (default_group()); NULL or "" for none.
default_responses <- function(df, max_n = 1, group = default_group(df)) {
  times <- names(time_columns(df))
  prob <- cell_problems(df)
  blocked <- prob$column[prob$n_censored > 0 | prob$n_comma > 0]
  cand <- setdiff(response_candidates(df),
                  c(times, id_columns(df, times), blocked,
                    comma_split_columns(df)))
  if (length(group) == 1 && !is.na(group) && group %in% names(df)) {
    g <- df[[group]]
    design <- cand[vapply(cand, function(nm) {
      constant_within_levels(as_numeric_response(df[[nm]]), g)
    }, logical(1))]
    cand <- setdiff(cand, c(group, design))
  }
  if (!length(cand)) return(character(0))

  continuous <- cand[vapply(cand, function(nm) {
    x <- as_numeric_response(df[[nm]])
    x <- x[!is.na(x)]
    length(x) > 0 && any(abs(x - round(x)) > 1e-9)
  }, logical(1))]

  pick <- if (length(continuous)) continuous else cand
  utils::head(pick, max_n)        # in the order of the file, so it is predictable
}

#' TRUE when x takes one value within every level of g that has two or more
#' values of it, and at least one level has (a variable of the design, NB-9).
constant_within_levels <- function(x, g) {
  ok <- !is.na(x) & !is.na(g)
  if (!any(ok)) return(FALSE)
  by_level <- split(x[ok], as.character(g[ok]))
  by_level <- by_level[lengths(by_level) >= 2]
  length(by_level) > 0 &&
    all(vapply(by_level, function(v) length(unique(v)) == 1, logical(1)))
}

#' A sensible initial grouping factor, or "" when no column is a safe guess.
#'
#' The first column with 2 to 15 distinct values used to be taken, and in a
#' bottle-by-sampling export that is the bottle number: six bottles are six
#' levels, and a comparison between bottles is a comparison of units, not of
#' treatments. Times, dates, sampling orders and identifiers are therefore
#' never pre-selected, nor a column whose levels hold one row each. Among the
#' rest, a column whose name says it is a treatment, group, condition,
#' material or dose is preferred; otherwise the first one in the file.
default_group <- function(df, max_levels = 15) {
  times <- names(time_columns(df))
  cand <- setdiff(group_candidates(df, max_levels),
                  c(times, id_columns(df, times)))
  cand <- cand[vapply(cand, function(nm) {
    x <- df[[nm]]
    sum(table(x[!is.na(x)]) >= 2) >= 2
  }, logical(1))]
  if (!length(cand)) return("")
  named <- cand[vapply(cand, function(nm) {
    any(name_tokens(nm) %in% GROUP_NAME_WORDS)
  }, logical(1))]
  if (length(named)) named[1] else cand[1]
}

## ---------------------------------------------------------------------------
## Structural columns: times, dates, sampling orders and identifiers
##
## Numora compares independent experimental units. A column that places the
## rows in time is the clearest sign that they may not be: the same bottle
## sampled five times gives five rows, not five bottles. These columns are
## found by their name and by their content, so that the application can keep
## them out of the pre-selection and ask the analyst, before any test, whether
## the rows really are independent units.
## ---------------------------------------------------------------------------

# Words that name the time axis of an experiment (Spanish and English, compared
# without accents or case). A name is split into words at every non-letter and
# at camelCase boundaries: "tiempo_d", "Time (h)", "SamplingDay", "Día".
TIME_NAME_WORDS <- c(
  "tiempo", "time", "times", "hora", "horas", "hour", "hours", "dia", "dias",
  "day", "days", "semana", "semanas", "week", "weeks", "mes", "meses",
  "month", "months", "ano", "anos", "year", "years", "minuto", "minutos",
  "minute", "minutes", "periodo", "period", "timepoint", "timepoints",
  "jornada", "doy", "elapsed", "transcurrido")
DATE_NAME_WORDS <- c("fecha", "fechas", "date", "dates", "datetime",
                     "timestamp")
ORDER_NAME_WORDS <- c("orden", "order", "secuencia", "sequence", "seq",
                      "muestreo", "muestreos", "sampling", "samplings",
                      "ciclo", "ciclos", "cycle", "cycles", "visita", "visit")
# "t" alone, or followed only by a unit: "t", "t_d", "t (h)".
TIME_UNIT_WORDS <- c("s", "min", "h", "d", "dia", "dias", "day", "days",
                     "horas", "hours", "wk")
# A time that is a RESULT, not the axis: a lag phase, a retention time, a rate
# per day, the time to reach 90 %, the order of a reaction, what was consumed
# or produced in a cycle ("Metanol consumido en el ciclo (mg)"). Also the place,
# the method or the volume of a sampling ("punto de muestreo", "sampling
# site", "tipo de muestreo"), which are factors or measurements, not times.
NOT_TIME_NAME_WORDS <- c(
  "lag", "latencia", "latency", "retention", "retencion", "residence",
  "residencia", "hrt", "srt", "trh", "trc", "ebrt", "duration", "duracion",
  "half", "vida", "peak", "pico", "to", "hasta", "doubling", "duplicacion",
  "rate", "tasa", "velocidad", "productivity", "productividad", "per", "por",
  "reaction", "reaccion", "kinetic", "cinetica", "cinetico",
  "punto", "puntos", "point", "points", "site", "sites", "sitio", "sitios",
  "lugar", "location", "localizacion", "ubicacion", "zona", "zone",
  "metodo", "method", "tipo", "type", "volumen", "volume",
  "consumido", "consumida", "consumidos", "consumed", "consumo", "consumption",
  "producido", "producida", "produced", "produccion", "production")

# Words that name the unit a row belongs to.
ID_NAME_WORDS <- c(
  "id", "ids", "identificador", "identifier", "codigo", "code", "sample",
  "muestra", "botella", "botellas", "bottle", "bottles", "frasco", "flask",
  "vial", "reactor", "reactors", "reactores", "replicate", "replica",
  "replicas", "rep", "unit", "units", "unidad", "subject", "sujeto",
  "individuo", "animal", "paciente", "patient")
# Words that name a design factor: "sample_type" is a factor, not an ID.
GROUP_NAME_WORDS <- c(
  "tratamiento", "treatment", "trt", "grupo", "group", "condicion",
  "condition", "material", "sustrato", "substrate", "dosis", "dose", "nivel",
  "level", "factor", "variante", "variant", "inoculo", "inoculum", "cepa",
  "strain", "etapa", "etapas", "stage", "stages", "fase", "fases", "phase",
  "phases")
NOT_ID_NAME_WORDS <- c(GROUP_NAME_WORDS, "tipo", "type", "clase", "class",
                       "kind", "papel", "role")

# Dates and clock times written as text: "2026-01-15", "15/01/2026",
# "15.01.26 10:30", "10:30".
DATE_TEXT_PATTERN <- paste0(
  "^([0-9]{4}[-/.][0-9]{1,2}[-/.][0-9]{1,2}|",
  "[0-9]{1,2}[-/.][0-9]{1,2}[-/.][0-9]{2,4})",
  "([ T][0-9]{1,2}:[0-9]{2}(:[0-9]{2})?)?$")
CLOCK_TEXT_PATTERN <- "^[0-9]{1,2}:[0-9]{2}(:[0-9]{2})?$"

#' The words of a column name, lower case and without accents.
name_tokens <- function(name) {
  x <- strip_accents(as.character(name))
  x <- gsub("([a-z0-9])([A-Z])", "\\1 \\2", x)
  tok <- strsplit(tolower(x), "[^a-z0-9]+")[[1]]
  tok[nzchar(tok)]
}

#' Does a text column hold dates, or clock times of the day, as written text?
#'
#' @param pattern DATE_TEXT_PATTERN or CLOCK_TEXT_PATTERN.
text_matches <- function(x, pattern) {
  if (!is.character(x)) return(FALSE)
  s <- trimws(x[!is.na(x)])
  s <- s[nzchar(s)]
  length(s) >= 2 && mean(grepl(pattern, s)) >= 0.9
}

#' Is this column a time, a date or a sampling order, and which?
#'
#' A bare "t" is a time only in lower case: "T" (or "Tª") is how a sheet
#' usually heads its temperature. With a unit ("T (h)", "T_d") it is a time.
#'
#' @return "date", "time", "order" or NA.
time_kind <- function(name, x) {
  if (inherits(x, c("Date", "POSIXt"))) return("date")
  if (inherits(x, "difftime")) return("time")
  if (text_matches(x, DATE_TEXT_PATTERN)) return("date")
  if (text_matches(x, CLOCK_TEXT_PATTERN)) return("time")
  tok <- name_tokens(name)
  if (!length(tok) || any(tok %in% NOT_TIME_NAME_WORDS)) return(NA_character_)
  if (any(tok %in% DATE_NAME_WORDS)) return("date")
  if (any(tok %in% ORDER_NAME_WORDS)) return("order")
  if (any(tok %in% TIME_NAME_WORDS)) return("time")
  if (tok[1] == "t" && all(tok[-1] %in% TIME_UNIT_WORDS) &&
      (length(tok) > 1 || startsWith(trimws(as.character(name)), "t"))) {
    return("time")
  }
  NA_character_
}

#' Columns that place the rows in time: times, dates and sampling orders.
#'
#' @param df the data.
#' @param extra columns to count as an order whatever their name, such as the
#'   sampling-order column chosen by the user.
#' @return named character vector: the column names, with their kind ("date",
#'   "time" or "order") as values.
time_columns <- function(df, extra = NULL) {
  kinds <- vapply(names(df), function(nm) time_kind(nm, df[[nm]]),
                  character(1))
  out <- kinds[!is.na(kinds)]
  extra <- setdiff(intersect(extra, names(df)), names(out))
  c(out, stats::setNames(rep("order", length(extra)), extra))
}

#' Columns that identify the unit a row belongs to.
#'
#' A column is taken for an identifier when its name says so ("botella",
#' "sample_id", "reactor", "replicate"...), when every row has its own label (a
#' sample code or a row index 1, 2, 3...), or when it follows units over time:
#' several rows per label and never two of them at the same time. A column
#' whose name says it is a design factor ("tratamiento", "etapa", "tipo") is
#' never one: the stages of a continuous reactor, each with its own clock,
#' also look like trajectories.
#'
#' @param time_cols the time columns, from time_columns().
id_columns <- function(df, time_cols = names(time_columns(df))) {
  names(df)[vapply(names(df), function(nm) {
    if (nm %in% time_cols) return(FALSE)
    tok <- name_tokens(nm)
    if (any(tok %in% NOT_ID_NAME_WORDS)) return(FALSE)
    if (any(tok %in% ID_NAME_WORDS)) return(TRUE)
    x <- df[[nm]]
    v <- x[!is.na(x)]
    if (length(v) < 3) return(FALSE)
    if (!anyDuplicated(v)) {
      if ((is.character(v) || is.factor(v)) && !numeric_like(v)) return(TRUE)
      if (is.numeric(v) && all(diff(sort(v)) == 1)) return(TRUE)
    }
    follows_units_over_time(x, df[intersect(time_cols, names(df))])
  }, logical(1))]
}

#' Does a column label trajectories: at least two labels, each on several
#' rows, and within every label no time repeated?
#'
#' Only a time shared by several rows (a sampling day, a date) can tell a
#' bottle from a treatment: with a clock time that differs on every row, the
#' rows of a treatment never share a time either.
#'
#' @param x the candidate column.
#' @param times data frame of time columns.
follows_units_over_time <- function(x, times) {
  ok <- !is.na(x)
  if (length(unique(x[ok])) < 2) return(FALSE)
  for (t in times) {
    keep <- ok & !is.na(t)
    if (sum(keep) < 4 || !anyDuplicated(t[keep])) next
    per <- split(t[keep], as.character(x[keep]))
    if (all(lengths(per) >= 2) &&
        !any(vapply(per, function(v) anyDuplicated(v) > 0, logical(1)))) {
      return(TRUE)
    }
  }
  FALSE
}

#' Columns that follow the same units through time.
#'
#' Six bottles sampled five times hold a column (the bottle) whose labels come
#' back at every sampling: several rows per label, each at a different time,
#' the same times for every label. Rows like these are the same units measured
#' again, whatever the analyst declares, so the declaration that every row is
#' an independent unit is refused when such a column exists and the analyst is
#' pointed to it instead.
#'
#' Only a label can follow a unit: a measurement (a number that is not whole)
#' or a TRUE/FALSE flag is never taken for one. A clock time of the day
#' ("10:15") is no evidence either: the replicate injections of one sample are
#' also written at different minutes. Dates, days and sampling orders are.
#'
#' @param df the rows to look at.
#' @param time_cols the time columns that vary among those rows.
#' @param exclude columns that cannot be the unit: the conditions, the chosen
#'   identifier and every time column.
#' @return the names of the columns that follow units over time.
unit_columns_over_time <- function(df, time_cols, exclude = character(0)) {
  evidence <- Filter(function(t) !text_matches(df[[t]], CLOCK_TEXT_PATTERN),
                     intersect(time_cols, names(df)))
  if (!length(evidence)) return(character(0))
  cand <- setdiff(names(df), c(exclude, time_cols))
  cand[vapply(cand, function(nm) {
    x <- df[[nm]]
    if (is.logical(x)) return(FALSE)
    if (is.numeric(x) && any(abs(x - round(x)) > 1e-9, na.rm = TRUE)) {
      return(FALSE)
    }
    follows_units_over_time(x, df[evidence])
  }, logical(1))]
}

#' Columns that can be used as a grouping factor.
#'
#' @param max_levels above this many distinct values a column is almost
#'   certainly a continuous variable or an identifier, not a factor.
group_candidates <- function(df, max_levels = 15) {
  names(df)[vapply(df, function(x) {
    u <- length(unique(x[!is.na(x)]))
    u >= 2 && u <= max_levels
  }, logical(1))]
}

#' Columns that can be used as a sampling-order variable.
order_candidates <- function(df) {
  names(df)[vapply(df, function(x) {
    is.numeric(x) || inherits(x, "Date") || inherits(x, "POSIXt") ||
      numeric_share(x) == 1
  }, logical(1))]
}

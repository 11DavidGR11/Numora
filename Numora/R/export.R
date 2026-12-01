## ---------------------------------------------------------------------------
## export.R -- local export of tables, figures and the report. (UTF-8)
##
## PRIVACY: every function here writes to a path the user chose through a
## download button. There is no upload, no cloud rendering and no external
## service. The report is one standalone HTML file built in R
## (report_html.R), so opening it later fetches nothing from the internet.
##
## The original workflow this application generalises exported each table as a
## PNG through a headless browser. That was the only step able to reach the
## network (and it silently downloads a browser the first time), so it is not
## used here: tables are exported as CSV and Excel, and figures through the
## local graphics device.
## ---------------------------------------------------------------------------

#' Write one table as CSV, in UTF-8 and with a byte-order mark.
#'
#' The mark is what makes Excel on Windows open an accented CSV correctly. It
#' has to be prepended by hand: "UTF-8-BOM" is an encoding R accepts for reading
#' but not for writing.
#'
#' @param style "standard": "," between fields and "." as decimal mark, what
#'   R, Python and an English Excel read. "excel_es": ";" between fields and
#'   "," as decimal mark, what Excel in Spanish opens in columns. Most cells of
#'   the result tables are formatted text ("0.016", "< 0.001"); those holding a
#'   single number get the decimal comma too, or Excel in Spanish would read
#'   "0.016" as sixteen.
write_table_csv <- function(df, path, style = c("standard", "excel_es")) {
  style <- match.arg(style)
  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp), add = TRUE)
  if (identical(style, "excel_es")) {
    df[] <- lapply(df, decimal_comma_text)
    utils::write.table(df, tmp, sep = ";", dec = ",", row.names = FALSE,
                       na = "", qmethod = "double", fileEncoding = "UTF-8")
  } else {
    utils::write.csv(df, tmp, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  }

  con <- file(path, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(c(as.raw(c(0xEF, 0xBB, 0xBF)),
             readBin(tmp, "raw", file.size(tmp))), con)
  invisible(path)
}

#' The CSV style offered first: the one Excel opens in the language of the page.
csv_style_default <- function(lang = DEFAULT_LANG) {
  if (identical(lang, "es")) "excel_es" else "standard"
}

# A text cell that holds one number with a decimal point, possibly after a
# comparison sign and before a percent sign: "0.016", "< 0.001", "-1.5", "5.6 %".
DECIMAL_POINT_CELL <- "^([<>≤≥=]\\s*)?[-+−]?[0-9]*[.][0-9]+([eE][-+]?[0-9]+)?(\\s*%)?$"

#' The decimal point of the one-number text cells, as a comma; any other cell,
#' and any column that is not text, as it is.
decimal_comma_text <- function(x) {
  if (!is.character(x)) return(x)
  hit <- !is.na(x) & grepl(DECIMAL_POINT_CELL, trimws(x))
  x[hit] <- sub(".", ",", x[hit], fixed = TRUE)
  x
}

#' Make a string usable as a worksheet name (Excel allows 31 characters and
#' forbids a handful of symbols).
sheet_name <- function(x, used = character(0)) {
  # Replaced one by one with fixed = TRUE: inside a bracket expression a
  # backslash is a literal character, so the "]" of an escaped class closes it
  # early and the pattern silently stops matching.
  x <- as.character(x)
  for (ch in c("\\", "/", "?", "*", "[", "]", ":")) {
    x <- gsub(ch, "-", x, fixed = TRUE)
  }
  x <- substr(x, 1, 31)
  if (!nzchar(x)) x <- "Sheet"
  base <- x
  i <- 1
  while (x %in% used) {
    suffix <- paste0("_", i)
    x <- paste0(substr(base, 1, 31 - nchar(suffix)), suffix)
    i <- i + 1
  }
  x
}

#' Write every table of an analysis into one Excel workbook, one sheet each.
write_tables_xlsx <- function(tables, path) {
  wb <- openxlsx::createWorkbook()
  used <- character(0)
  header <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#EEF3F9",
                                  border = "bottom", halign = "center")

  for (nm in names(tables)) {
    tab <- tables[[nm]]
    if (is.null(tab) || !nrow(tab)) next
    sn <- sheet_name(nm, used)
    used <- c(used, sn)
    openxlsx::addWorksheet(wb, sn)
    openxlsx::writeData(wb, sn, tab, headerStyle = header)
    openxlsx::freezePane(wb, sn, firstRow = TRUE)
    openxlsx::setColWidths(wb, sn, cols = seq_along(tab), widths = "auto")
  }

  if (!length(used)) {
    openxlsx::addWorksheet(wb, "empty")
    openxlsx::writeData(wb, "empty", data.frame())
  }
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  invisible(path)
}

#' Render the HTML report locally.
#'
#' The report receives finished tables and plot objects, never the raw data,
#' so it contains exactly what the user saw on screen.
#'
#' One route only (Numora 1.2.0, NC-1): the standalone HTML of
#' render_report_html(), which every design fills. Up to 1.1.0, whenever
#' pandoc could be found (RStudio installed), the report was rendered from
#' inst/report/report.Rmd instead, a template that had never learnt the
#' results of the paired, curves, one-reactor, dose, block, correlation and
#' tanda 2a/2b/3/5 analyses: their report came out with methods, warnings and
#' provenance, and no result, and a failure of that render was dropped
#' without a trace. The template and its route are gone.
#'
#' @param state the analysis state (see mod_analysis.R).
#' @param path destination file.
#' @param lang report language.
#' @param meta list with title, author, dataset name and the options used.
render_report <- function(state, path, lang = DEFAULT_LANG, meta = list()) {
  render_report_html(state, path, lang = lang, meta = meta)
}

#' A file name that says where the data came from, what the file holds and
#' when: {data}_{content}_{yyyy-mm-dd}.{ext}, the way BioTracker names its own
#' downloads, so the outputs of the two applications file side by side. The
#' content is written in the language of the interface (key fn_<prefix>); the
#' data is the stem of the loaded file or package. Safe on every platform:
#' letters, digits and hyphens only, accents folded by hand (iconv's
#' transliteration differs from one system to another).
#'
#' @param prefix what the file holds: table, tables, figure, analysis_record, report.
#' @param label an optional detail (the table or the figure chosen).
#' @param source the name of the loaded file (rv$source_name).
export_filename <- function(prefix, ext, label = NULL, source = NULL, lang = DEFAULT_LANG, date = Sys.Date()) {
  slug <- function(x, n = 60) {
    x <- chartr("\u00e1\u00e9\u00ed\u00f3\u00fa\u00c1\u00c9\u00cd\u00d3\u00da\u00f1\u00d1\u00fc\u00dc\u00e7\u00c7",
                "aeiouAEIOUnNuUcC", as.character(x %||% ""))
    x <- gsub("[^A-Za-z0-9]+", "-", x)
    substr(gsub("^-+|-+$", "", x), 1, n)
  }
  src <- slug(tools::file_path_sans_ext(basename(as.character(source %||% ""))))
  if (!nzchar(src)) src <- APP_NAME
  key <- paste0("fn_", prefix)
  content <- slug(if (is.null(I18N[[key]])) prefix else tr(key, lang))
  parts <- c(src, content, if (!is.null(label)) slug(label, 40), format(as.Date(date)))
  paste0(paste(parts[nzchar(parts)], collapse = "_"), ".", ext)
}

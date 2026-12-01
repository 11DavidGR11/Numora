## ---------------------------------------------------------------------------
## mod_data.R -- step 1: load a dataset. (UTF-8)
##
## Shows the STRUCTURE of the file (rows, columns, types, missing values) plus a
## preview whose length the user controls. Nothing is analysed here and nothing
## is remembered between sessions.
##
## The Excel for Numora that BioTracker exports (or its CSV) is a file like
## any other, recognised by its fixed columns (data_bt_excel.R): its origin
## card says where it comes from, its notes are shown, its blanks are left out
## unless asked for, and the variables step proposes its unit, factor and time.
##
## "Load an example" lists every synthetic example that ships in ejemplos/
## (CSV files and Excel for Numora files exported by BioTracker from its own
## synthetic examples), each with a one-line description, and opens it by the
## same route as a file of the user.
## ---------------------------------------------------------------------------

mod_data_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    # Not a fill container: the steps hold long forms and tall tables, and a
    # fillable main area gives them an inner scrollbar that fights the page.
    fillable = FALSE,
    sidebar = bslib::sidebar(
      width = 340,
      title = i18n("data_title"),

      shiny::fileInput(
        ns("file"), label = i18n("data_file"),
        # .json: an analysis record of Export, reopened (Numora tanda 4, reopen.R)
        accept = c(".csv", ".txt", ".tsv", ".xlsx", ".xls", ".xlsm", ".json"),
        buttonLabel = i18n("data_browse"), placeholder = ""
      ),
      upload_limit_script(ns("file")),
      shiny::uiOutput(ns("sheet_ui")),
      shiny::uiOutput(ns("text_options_ui")),
      shiny::uiOutput(ns("header_row_ui")),
      shiny::uiOutput(ns("read_info_ui")),
      i18n_p("data_file_bt_help"),


      shiny::hr(),
      shiny::uiOutput(ns("example_ui")),

      shiny::hr(),
      i18n_p("privacy_note")
    ),

    shiny::uiOutput(ns("alerts")),
    shiny::uiOutput(ns("body")),
    ## --- Tanda 5: the editor of cells (mod_editor.R) ---
    mod_editor_ui(ns)
  )
}

mod_data_server <- function(id, rv) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    ## --- format-dependent controls ------------------------------------------
    is_excel <- shiny::reactive({
      f <- input$file
      !is.null(f) && file_extension(f$name) %in% c("xlsx", "xls", "xlsm")
    })

    output$sheet_ui <- shiny::renderUI({
      shiny::req(is_excel())
      sheets <- list_sheets(input$file$datapath, input$file$name)
      shiny::req(length(sheets) > 0)
      shiny::selectInput(ns("sheet"), label = i18n("data_sheet"),
                         choices = sheets, selected = sheets[1])
    })

    output$text_options_ui <- shiny::renderUI({
      shiny::req(!is.null(input$file), !is_excel(),
                 file_extension(input$file$name) != "json")   # tanda 4 (reopen.R)
      shiny::tagList(
        shiny::selectInput(
          ns("sep"), label = i18n("data_sep"),
          choices = stats::setNames(
            c("auto", ",", ";", "\t"),
            c(tr("data_sep_auto", rv$lang), ",  (,)", ";  (;)", "tab")),
          selected = "auto"),
        # "Automatic" reads the decimal mark from the cells (guess_decimal()),
        # so a CSV of Excel in Spanish loads with its numbers as numbers.
        shiny::radioButtons(ns("dec"), label = i18n("data_dec"),
                            choiceNames = list(tr("dat_dec_auto", rv$lang),
                                               ". (0.5)", ", (0,5)"),
                            choiceValues = c("auto", ".", ","),
                            selected = "auto", inline = TRUE)
      )
    })

    # The row of the header, for a sheet or a text file with a title above
    # the table (NB-3, 16-10); empty, Numora finds it (guess_header_row()).
    # Drawn again, and so empty again, for every file chosen.
    output$header_row_ui <- shiny::renderUI({
      shiny::req(!is.null(input$file), file_extension(input$file$name) != "json")
      shiny::tagList(
        shiny::numericInput(ns("header_row"), label = i18n("data_header_row"),
                            value = NA, min = 1, step = 1),
        i18n_p("data_header_row_help")
      )
    })
    # The file the header row was written for: the value left from another
    # file is not used for this one before the box is drawn again.
    header_row_file <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$header_row, {
      header_row_file(input$file$datapath)
    }, ignoreInit = TRUE, ignoreNULL = FALSE)

    ## --- reading -------------------------------------------------------------
    read_error <- shiny::reactiveVal(NULL)
    # Where the header was taken from, when not from the first row (NB-3).
    header_info <- shiny::reactiveVal(NULL)
    # How the text file on screen was read (encoding, separator, decimal mark).
    read_info <- shiny::reactiveVal(NULL)

    # Kept apart from the format controls: they are an input of the read, and
    # redrawing them with its result would read the file again.
    output$read_info_ui <- shiny::renderUI({
      info <- read_info()
      shiny::req(info, rv$raw)
      note <- read_header_note(info, rv$lang)
      shiny::tagList(
        shiny::p(class = "text-muted small", read_info_text(info, rv$lang)),
        # Not muted: columns named V4, V5 by the application are worth seeing.
        if (!is.null(note)) shiny::p(class = "small", note)
      )
    })

    # What a read depends on. Selecting a file rebuilds the format controls,
    # which in turn fire their own change events; reading on each of them read
    # the same file two or three times in a row, for a table nobody had looked
    # at yet. Reading is therefore driven by the SIGNATURE of the request, and a
    # repeated signature does nothing.
    read_request <- shiny::reactive({
      f <- input$file
      shiny::req(f)
      list(path = f$datapath, name = f$name,
           sheet = input$sheet %||% 1,
           sep = if (is_excel()) "auto" else (input$sep %||% "auto"),
           dec = if (is_excel()) "." else (input$dec %||% "auto"),
           header_row = if (identical(header_row_file(), f$datapath)) {
             header_row_value(input$header_row)
           } else NA_integer_)
    })

    # A reactive is invalidated whenever one of its inputs fires, even when the
    # value it computes is unchanged, so the signature is compared explicitly.
    last_read <- shiny::reactiveVal(NULL)

    # Shiny keeps a copy of every file chosen in the temporary folder of R
    # until R closes (NC-12): the previous one is deleted when another is
    # chosen, and the last one when the session ends.
    uploaded <- NULL
    shiny::observeEvent(input$file, {
      new <- input$file$datapath
      if (!is.null(uploaded) && !identical(uploaded, new)) drop_upload_copy(uploaded)
      uploaded <<- new
    })
    session$onSessionEnded(function() {
      if (!is.null(uploaded)) drop_upload_copy(uploaded)
    })

    shiny::observe({
      req <- read_request()
      sig <- paste(req$path, req$sheet, req$sep, req$dec, req$header_row, sep = "\r")
      if (identical(sig, shiny::isolate(last_read()))) return(NULL)
      last_read(sig)
      load_file(req$path, req$name, sheet = req$sheet, sep = req$sep,
                dec = req$dec, header_row = req$header_row)
    })

    #' Read a CSV, text or Excel file and store it (a file of the user, or an
    #' example CSV).
    load_file <- function(path, name, sheet = 1, sep = "auto", dec = "auto",
                          header_row = NA_integer_) {
      read_error(NULL)
      bx_error(NULL)
      # Numora tanda 4: an analysis record is reopened, not read as a table
      if (identical(file_extension(name), "json")) return(reopen_file(path, name))
      loaded <- tryCatch(
        read_dataset(path = path, name = name, sheet = sheet,
                     sep = sep, dec = dec, header_row = header_row),
        error = function(e) {
          read_error(read_failure(e, name))
          NULL
        }
      )
      # A file that cannot be read takes the place of the previous one: its
      # name is in the file box, and the table of the previous file must not
      # pass for it.
      if (is.null(loaded)) {
        set_dataset(NULL, NULL, NA_character_)
        return(invisible(NULL))
      }
      # The checksum of the file identifies exactly which input produced the
      # results, and goes into the provenance record of every analysis.
      hash <- tryCatch(unname(tools::md5sum(path)),
                       error = function(e) NA_character_)
      # and its SHA-256, for "For BioTracker" (export_biotracker.R)
      bt_remember_sha256(path, hash)
      info <- attr(loaded, "read_info")
      attr(loaded, "read_info") <- NULL
      hinfo <- attr(loaded, "header_info")
      attr(loaded, "header_info") <- NULL
      # The Excel for Numora of BioTracker (or its CSV) is recognised by its
      # fixed columns: its origin, labels, units and cell states come along,
      # and the variables step proposes its unit, factor and time.
      # A file with the columns of one that cannot be opened as one is loaded
      # as an ordinary table, and that is said (NC-9).
      bx <- tryCatch(bx_open(loaded, path, name, sheet), error = function(e) e)
      if (inherits(bx, "error")) {
        bx_error(conditionMessage(bx))
        bx <- NULL
      } else bx_error(NULL)
      if (!is.null(bx)) {
        data <- bx_dataset(bx, blanks = FALSE)
        set_dataset(data, name, hash, manifest = bx_manifest(data))
        excel_state(bx)
      } else {
        set_dataset(loaded, name, hash)
      }
      read_info(info)
      header_info(hinfo)
    }

    ## --- Excel for Numora of BioTracker ----------------------------------------
    # The file as opened (every row, blanks included); NULL for anything else.
    excel_state <- shiny::reactiveVal(NULL)
    # Why a file with the columns of an Excel for Numora could not be opened
    # as one (NC-9); NULL otherwise.
    bx_error <- shiny::reactiveVal(NULL)

    # The blanks are left out unless the analyst asks for them: the data are
    # rebuilt from the file as opened, and everything downstream starts again.
    shiny::observeEvent(input$bx_blanks, {
      xs <- excel_state()
      shiny::req(xs, rv$raw)
      want <- isTRUE(input$bx_blanks)
      if (identical(want, isTRUE(bt_source_of(rv$raw)$blanks_included))) return(NULL)
      info <- read_info()
      hinfo <- header_info()
      data <- bx_dataset(xs, blanks = want)
      set_dataset(data, rv$source_name, rv$source_hash, manifest = bx_manifest(data))
      excel_state(xs)
      read_info(info)
      header_info(hinfo)
    }, ignoreInit = TRUE)


    ## --- examples ---------------------------------------------------------------
    # The synthetic examples that ship with the application (numora_examples()).
    examples <- numora_examples()

    output$example_ui <- shiny::renderUI({
      if (!nrow(examples)) return(NULL)
      shiny::tagList(
        shiny::selectInput(
          ns("example"), label = i18n("ex_load"),
          choices = example_choices(examples, rv$lang),
          selected = shiny::isolate(input$example)),
        shiny::uiOutput(ns("example_desc")),
        shiny::actionButton(ns("example_open"), label = i18n("ex_open"),
                            class = "btn btn-outline-secondary w-100")
      )
    })

    output$example_desc <- shiny::renderUI({
      i <- match(input$example, examples$id)
      shiny::req(!is.na(i))
      shiny::p(class = "text-muted small", example_description(examples$id[i], rv$lang))
    })

    # The normal import route: an example is read like a file the user selects.
    shiny::observeEvent(input$example_open, {
      i <- match(input$example, examples$id)
      shiny::req(!is.na(i))
      load_file(examples$path[i], examples$id[i])
    }, ignoreInit = TRUE)

    #' Store a freshly loaded dataset and reset everything downstream, so that
    #' results from a previous file can never be shown next to a new one.
    #' `manifest` is bx_manifest() of an Excel for Numora, NULL for any other
    #' file.
    set_dataset <- function(df, name, hash = NA_character_, manifest = NULL) {
      read_info(NULL)
      header_info(NULL)
      rv$raw <- df
      rv$source_name <- name
      rv$source_hash <- hash
      rv$data <- df
      rv$exclusions <- NULL
      rv$filter <- NULL
      rv$filter_summary <- NULL
      rv$results <- NULL
      rv$vars <- NULL
      rv$manifest <- manifest
      rv$restore <- NULL   # Numora tanda 4: nothing reopened (reopen.R)
      if (is.null(bx_source(df))) excel_state(NULL)
    }

    ## --- Numora tanda 4: reopen an analysis record of Export (reopen.R) -------
    # The table, the cleaning, the variables and the options of the record are
    # put back, the analysis runs again with them and the results open. The
    # controls of steps 2 and 4 follow from rv$restore.
    reopen_file <- function(path, name) {
      inp <- tryCatch(reopen_read(path), error = function(e) {
        read_error(reopen_failure(e, name))
        NULL
      })
      if (is.null(inp)) {
        set_dataset(NULL, NULL, NA_character_)
        return(invisible(NULL))
      }
      set_dataset(inp$raw, inp$source_name, inp$source_hash, manifest = inp$manifest)
      rv$data <- inp$data
      rv$exclusions <- inp$exclusions
      rv$filter <- inp$filter
      rv$filter_summary <- inp$filter_summary
      rv$vars <- inp$vars
      rv$restore <- list(at = Sys.time(), file = name, vars = inp$vars,
                         exclusions = inp$exclusions,
                         inputs = reopen_analysis_inputs(inp$options, inp$vars))
      res <- tryCatch(reopen_run(inp), error = function(e) e)
      if (inherits(res, "error")) {
        rv$run_error <- res
        shiny::showNotification(tr("dat_reopen_run_failed", rv$lang,
                                   msg = error_text(res, rv$lang)),
                                type = "error", duration = 15)
        return(invisible(NULL))
      }
      rv$run_error <- NULL
      rv$results <- res
      rv$goto <- "results"
      shiny::showNotification(tr("dat_reopen_ok", rv$lang, file = name),
                              type = "message", duration = 8)
      invisible(NULL)
    }
    ## --- end of the reopened record ------------------------------------------

    ## --- outputs -------------------------------------------------------------
    output$body <- shiny::renderUI({
      if (is.null(rv$raw)) {
        return(hero_box(
          glyph = "▤",
          title = tr("data_empty", rv$lang),
          text = tr("data_hero_text", rv$lang)))
      }
      shiny::tagList(
        if (!is.null(excel_state())) excel_card(),
        step_card(
          "data_overview", icon = "▤",
          shiny::uiOutput(ns("tiles")),
          i18n_p("data_help")
        ),
        step_card(
          "data_columns", icon = "⌗",
          shiny::div(class = "table-scroll", DT::DTOutput(ns("columns"))),
          i18n_p("dat_factor_rule")
        ),
        step_card(
          "data_preview", icon = "☰",
          shiny::sliderInput(ns("preview_n"), label = i18n("data_preview_n"),
                             min = 5, max = 50, value = 10, step = 5,
                             width = "260px"),
          shiny::div(class = "table-scroll", DT::DTOutput(ns("preview")))
        ),
        step_nav(ns("go"))
      )
    })

    #' The origin card of an Excel for Numora: key figures, where the data
    #' come from (experiment, BioTracker, SHA-256), what the variables step
    #' will propose, the blanks and the parameters with their labels, units
    #' and cell states.
    excel_card <- function() {
      src <- bt_source_of(shiny::isolate(rv$raw))
      step_card(
        "bx_origin", icon = "⇲",
        i18n_p("bx_origin_lead"),
        shiny::uiOutput(ns("bx_tiles")),
        shiny::div(class = "table-scroll", shiny::tableOutput(ns("bx_origin"))),
        shiny::uiOutput(ns("bx_proposal")),
        if ((src$n_blank %||% 0) > 0) {
          shiny::checkboxInput(ns("bx_blanks"), label = shiny::textOutput(ns("bx_blanks_label"), inline = TRUE),
                               value = isTRUE(src$blanks_included))
        },
        shiny::tags$h3(class = "h6 mt-3", i18n("bx_variables")),
        shiny::div(class = "table-scroll", shiny::tableOutput(ns("bx_variables")))
      )
    }

    output$bx_tiles <- shiny::renderUI({
      src <- bx_source(rv$raw)
      shiny::req(src)
      stat_row(
        stat_tile("mf_tile_units", src$n_units %||% "-", tone = "accent"),
        stat_tile("bx_tile_experiments", length(unlist(src$experiment_names))),
        stat_tile("bx_tile_parameters", length(src$responses)),
        stat_tile("ov_rows", src$n_rows %||% nrow(rv$raw))
      )
    })

    output$bx_origin <- shiny::renderTable({
      src <- bx_source(rv$raw)
      shiny::req(src)
      bx_origin_table(src, rv$lang)
    }, striped = TRUE, bordered = TRUE, width = "auto")

    output$bx_variables <- shiny::renderTable({
      src <- bx_source(rv$raw)
      shiny::req(src)
      bx_variables_table(src, rv$lang)
    }, striped = TRUE, bordered = TRUE, width = "auto")

    output$bx_blanks_label <- shiny::renderText({
      src <- bx_source(rv$raw)
      shiny::req(src)
      tr("bx_include_blanks", rv$lang, n = src$n_blank)
    })

    output$bx_proposal <- shiny::renderUI({
      src <- bx_source(rv$raw)
      shiny::req(src)
      d <- bx_defaults(rv$raw, src)
      none <- tr("bx_none", rv$lang)
      shiny::p(class = "small mt-2",
               tr("bx_proposal", rv$lang, unit = d$id_col,
                  group = if (nzchar(d$group)) d$group else none,
                  time = if (nzchar(d$order_col)) d$order_col else none))
    })

    output$alerts <- shiny::renderUI({
      if (!is.null(read_error())) {
        return(note_box(read_failure_text(read_error(), rv$lang), "error"))
      }
      shiny::req(rv$raw)
      alert_box(c(header_issues(header_info()), read_issues(read_info()),
                  bx_open_issues(rv$raw, bx_error()),
                  bx_issues(rv$raw), validate_dataset(rv$raw)),
                rv$lang, source = rv$manifest)
    })

    output$tiles <- shiny::renderUI({
      shiny::req(rv$raw)
      ov <- dataset_overview(rv$raw)
      shiny::tagList(
        stat_row(
          stat_tile("ov_rows", ov$n_rows, tone = "accent"),
          stat_tile("ov_cols", ov$n_cols),
          stat_tile("ov_numeric", ov$n_numeric),
          # Empty cells are the one figure here that can be a problem, so it is
          # the one figure that carries a colour.
          stat_tile("ov_missing", ov$n_missing,
                    tone = if (ov$n_missing > 0) "warn" else "ok",
                    hint = paste0(num_fmt(ov$pct_missing, 1, rv$lang), " %"))
        ),
        shiny::div(class = "text-muted small mt-2",
                   shiny::tags$strong(rv$source_name))
      )
    })

    # The identifier of the unit is never a factor: the columns that look like
    # one, and the one declared in step 2.
    output$columns <- DT::renderDT({
      shiny::req(rv$raw)
      ids <- union(id_columns(rv$raw), rv$vars$id_col)
      dt_table(table_columns(column_profile(rv$raw, id_cols = ids), rv$lang),
               page = 10, dom = "tip")
    })

    output$preview <- DT::renderDT({
      shiny::req(rv$raw)
      n <- min(input$preview_n %||% 10, nrow(rv$raw))
      dt_table(utils::head(rv$raw, n), dom = "t")
    })

    ## --- Tanda 5: the editor of cells (mod_editor.R) ---
    mod_editor_server(input, output, session, rv)

    shiny::observeEvent(input$go, {
      rv$goto <- "vars"
    })
  })
}

#' Why a file could not be read, as an issue naming the file.
#'
#' "The file could not be read" alone sent the user to check the separator of
#' a file whose only problem was its encoding. The cases that can be named are
#' named; for any other the message of R is quoted.
#'
#' @param e the condition raised by read_dataset().
#' @param name the name of the file.
read_failure <- function(e, name) {
  msg <- conditionMessage(e)
  detail <- if (grepl("unsupported_extension", msg, fixed = TRUE)) {
    "err_unsupported"
  } else if (identical(msg, "path_too_long")) {
    "dat_err_long_path"
  } else if (identical(msg, "file_not_found")) {
    "dat_err_not_found"
  } else if (grepl("empty_file|no lines available", msg)) {
    "dat_err_empty"
  } else if (grepl("not_text", msg, fixed = TRUE)) {
    "dat_err_not_text"
  } else if (grepl("more columns than column names", msg, fixed = TRUE)) {
    "dat_err_columns"
  } else NULL
  issue("error", "dat_err_read_file", file = name,
        detail = if (is.null(detail)) list(key = "dat_err_other", msg = msg)
                 else list(key = detail))
}

# issue_text() substitutes plain values, and the detail of a read failure is a
# sentence in the language of the page: it is translated when the message is
# shown.
read_failure_text <- function(iss, lang = DEFAULT_LANG) {
  d <- iss$args$detail
  detail <- if (is.list(d)) do.call(tr, c(list(d$key, lang), d[setdiff(names(d), "key")]))
            else d
  tr(iss$key, lang, file = iss$args$file, detail = detail)
}

#' "Read as Windows-1252, with ";" between fields and "," as decimal mark."
read_info_text <- function(info, lang = DEFAULT_LANG) {
  enc <- switch(info$encoding %||% "",
                "UTF-8-BOM" = "dat_enc_utf8_bom", "UTF-16LE" = ,
                "UTF-16BE" = "dat_enc_utf16", "windows-1252" = "dat_enc_cp1252",
                "dat_enc_utf8")
  sep <- if (identical(info$sep, "\t")) tr("dat_tab", lang) else info$sep
  paste(tr("dat_read_info", lang, encoding = tr(enc, lang), sep = sep,
           dec = info$dec),
        tr("dat_read_info_auto", lang))
}

#' A table with the columns of an Excel for Numora (is_bt_excel()) that could
#' not be opened as one: it was loaded as an ordinary table, and the warning
#' says why (Numora 1.2.0, NC-9). Up to 1.1.0 nothing was said.
#'
#' @param df the data loaded.
#' @param err the message of the failure of bx_open(), or NULL.
bx_open_issues <- function(df, err) {
  if (is.null(err) || is.null(df) || !is_bt_excel(df) || !is.null(bx_source(df))) {
    return(list())
  }
  list(issue("warning", "bx_open_failed", msg = err))
}

#' The header found below a title (NB-3 of the audit of 16-10-2026): said, with
#' the title, so that a wrong guess is seen and corrected with «La cabecera está
#' en la fila».
#'
#' @param info the "header_info" of read_dataset(), or NULL.
header_issues <- function(info) {
  if (is.null(info) || !isTRUE(info$auto) || is.null(info$title)) return(list())
  list(issue("warning", "dat_header_found", row = info$row, title = info$title))
}

#' The row of the header written in the box: a whole number from 1, or NA
#' (empty, or anything else: Numora finds it).
header_row_value <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  if (length(x) != 1 || is.na(x) || x < 1 || x != round(x)) return(NA_integer_)
  as.integer(x)
}

#' What the read of a text file did to its numbers (Numora 1.2.0, NB-3): the
#' columns whose thousands points were dropped, one issue per column, and a
#' decimal comma without quotes that cut the numbers in two (NB-2).
#'
#' @param info the "read_info" of read_dataset(), or NULL.
read_issues <- function(info) {
  out <- list()
  # A decimal comma without quotes in a file separated by "," (NB-2): the
  # numbers may have been cut in two.
  cs <- info$comma_split
  if (!is.null(cs)) {
    out <- c(out, list(issue(
      "warning", if (length(cs$cols)) "dat_comma_split" else "dat_comma_split_nocols",
      n = length(cs$cols), rows = cs$n, total = cs$total, example = cs$example,
      cols = paste(cs$cols, collapse = ", "),
      extra = paste(cs$extra, collapse = ", "))))
  }
  cv <- info$converted
  if (is.null(cv) || !nrow(cv)) return(out)
  cv <- cv[cv$n_thousands > 0, , drop = FALSE]
  c(out, lapply(seq_len(nrow(cv)), function(i) {
    issue("warning", "dat_thousands_read", col = cv$column[i],
          n = cv$n_thousands[i], examples = cv$examples[i])
  }))
}

#' "The header has 3 names but the data have 4 columns: the column without a
#' name is called V4.", or NULL when the header named every column.
#'
#' @param info the "read_info" of read_dataset(): n_names and unnamed.
read_header_note <- function(info, lang = DEFAULT_LANG) {
  unnamed <- info$unnamed
  if (!length(unnamed) || is.null(info$n_names)) return(NULL)
  tr("dat_header_short", lang, n = info$n_names,
     cols = info$n_names + length(unnamed),
     unnamed = tr("dat_header_unnamed", lang, n = length(unnamed),
                  names = and_list(unnamed, lang)))
}

## ---------------------------------------------------------------------------
## The examples that ship with Numora
## ---------------------------------------------------------------------------

#' Every example that ships with Numora, for "Load an example": the CSV and
#' Excel files of ejemplos/, read like any file (an Excel for Numora is
#' recognised by its columns).
#'
#' @param dir the examples folder; by default ejemplos/ of the application
#'   (the working directory when it runs).
#' @return data.frame(id, kind, path): `id` is the file name ("bmp.csv"),
#'   `kind` "csv" or "xlsx". No rows when the examples are not there.
numora_examples <- function(dir = examples_dir()) {
  files <- if (is.na(dir)) character(0) else
    # radix: the same order on every system (Linux collates "bmp_" before
    # "bmp.", Windows does not)
    sort(list.files(dir, pattern = "[.](csv|xlsx)$", full.names = TRUE), method = "radix")
  data.frame(id = basename(files), kind = tolower(sub("^.*[.]", "", files)),
             path = files, stringsAsFactors = FALSE)
}

#' The examples folder, or NA when it is not there.
examples_dir <- function(root = NULL) {
  candidates <- c(if (!is.null(root)) file.path(root, "ejemplos"), "ejemplos")
  hit <- candidates[dir.exists(candidates)]
  if (length(hit)) normalizePath(hit[1], winslash = "/") else NA_character_
}

#' The choices of the example selector, grouped into Excel files for Numora
#' (first: the route from BioTracker) and CSV files; each label is the
#' readable name of the example.
example_choices <- function(examples, lang = DEFAULT_LANG) {
  group <- function(kind) {
    x <- examples[examples$kind == kind, , drop = FALSE]
    stats::setNames(as.list(x$id), example_label(x$id, lang))
  }
  out <- list(group("xlsx"), group("csv"))
  names(out) <- c(tr("ex_group_xlsx", lang), tr("ex_group_csv", lang))
  out[lengths(out) > 0]
}

#' The i18n key of an example: "<what>_bmp" for bmp.csv.
example_key <- function(what, id) paste0(what, "_", sub("[.][^.]+$", "", id))

#' Readable name of an example: "bmp.csv: BMP test, one row per bottle" (the
#' file name alone when it has no text).
example_label <- function(id, lang = DEFAULT_LANG) {
  vapply(id, function(x) {
    key <- example_key("ex", x)
    if (is.null(I18N[[key]])) x else paste0(x, ": ", tr(key, lang))
  }, character(1), USE.NAMES = FALSE)
}

#' One line on what an example holds and what it shows ("" when it has none).
example_description <- function(id, lang = DEFAULT_LANG) {
  vapply(example_key("ex_desc", id), function(key) {
    if (is.null(I18N[[key]])) "" else tr(key, lang)
  }, character(1), USE.NAMES = FALSE)
}

## ---------------------------------------------------------------------------
## The upload limit
## ---------------------------------------------------------------------------

#' The warning of a file larger than the upload limit, in the language of the
#' page (NC-8).
#'
#' Shiny refuses such a file with "Maximum upload size exceeded", in English,
#' in the bar of the file box. The browser knows the size before sending
#' anything, so the upload Shiny has just started is stopped and the bar
#' says why, from the dictionary of the page (dat_too_big). The handler is
#' delegated to the document, so it runs after Shiny's own on the box (also
#' when a file is dropped on it).
#'
#' @param id the id of the fileInput, with its namespace.
#' @param max_mb the limit, in MB (app.R gives it to shiny.maxRequestSize).
upload_limit_script <- function(id, max_mb = NUMORA_MAX_UPLOAD_MB) {
  htmltools::tags$script(htmltools::HTML(sprintf("
    (function () {
      var id = '%s', maxMb = %s;
      function start() {
        jQuery(document).on('change', '#' + id, function (e) {
          var files = e.target.files || [];
          var big = Array.prototype.filter.call(files, function (f) {
            return f.size > maxMb * 1048576;
          })[0];
          if (!big) return;
          var $el = jQuery(e.target), up = $el.data('currentUploader');
          if (up) { up.onError = function () {}; up.abort(); }
          $el.val('');
          $el.closest('div.input-group').find('input[type=text]').val('');
          var lang = window.__lang, d = (window.__i18n || {})['dat_too_big'] || {};
          var size = (big.size / 1048576).toFixed(1);
          if (lang === 'es') size = size.replace('.', ',');
          var msg = (d[lang] || d.en || '').split('{size}').join(size)
            .split('{max}').join(String(maxMb)).split('{file}').join(big.name);
          var $box = jQuery('#' + id + '_progress');
          $box.css('visibility', 'visible');
          $box.find('.progress-bar').addClass('progress-bar-danger')
            .css('width', '100%%').text(msg);
        });
      }
      if (window.jQuery) jQuery(start);
      else document.addEventListener('DOMContentLoaded', start);
    })();", id, format(max_mb, scientific = FALSE))))
}

## ---------------------------------------------------------------------------
## The copies of the chosen files
## ---------------------------------------------------------------------------

#' Delete the copy of a chosen file that Shiny keeps (Numora 1.2.0, NC-12):
#' only a file in a folder of its own inside the temporary folder of R, which
#' is where Shiny puts each upload, never a file anywhere else.
#'
#' @return TRUE when the copy was deleted.
drop_upload_copy <- function(path) {
  if (length(path) != 1 || is.na(path) || !file.exists(path)) return(FALSE)
  tmp <- normalizePath(tempdir(), winslash = "/")
  dir <- normalizePath(dirname(path), winslash = "/")
  if (identical(dir, tmp) || !startsWith(dir, paste0(tmp, "/"))) return(FALSE)
  unlink(path) == 0
}

## ---------------------------------------------------------------------------
## mod_editor.R -- correcting cells of the loaded data by hand, in step 1,
## with a log of every change and an undo button. (UTF-8)
##
## The changes live in the session only: the file on disk is never written.
## They are carried by the loaded data as attributes, so that they travel
## with it to the analysis (t5_attach() reads them into the traceability and
## the report):
##   numora_edits      data.frame(Row, Column, Before, After, Reason, Time)
##   numora_edits_old  list of the exact previous values, for the undo
## An edited dataset always carries numora_edits (with no rows after undoing
## every change): that is how the steps tell an edit from a new file, which
## never carries it.
## ---------------------------------------------------------------------------

#' An empty log of edits.
editor_empty_log <- function() {
  data.frame(Row = integer(0), Column = character(0), Before = character(0),
             After = character(0), Reason = character(0), Time = character(0),
             stringsAsFactors = FALSE)
}

#' Is this dataset one edited in Numora (and not a freshly loaded file)?
editor_is_edited <- function(df) {
  !is.null(df) && !is.null(attr(df, "numora_edits", exact = TRUE))
}

#' A cell as text, for the log.
editor_cell_text <- function(x) {
  if (length(x) != 1 || is.na(x)) return("NA")
  if (is.numeric(x)) return(trimws(format(x, digits = 15)))
  as.character(x)
}

#' Read the text typed into a cell as a value of the type of its column.
#'
#' @param col the column (its type decides).
#' @param value the text typed.
#' @return list(ok, value): ok FALSE when the text cannot be a value of the
#'   column (letters in a numeric column). An empty cell, or "NA", is a
#'   missing value.
editor_coerce <- function(col, value) {
  v <- trimws(as.character(value %||% ""))
  empty <- !nzchar(v) || toupper(v) == "NA"
  if (is.numeric(col)) {
    if (empty) return(list(ok = TRUE, value = NA_real_))
    ## the decimal comma of a Spanish keyboard
    num <- suppressWarnings(as.numeric(sub(",", ".", v, fixed = TRUE)))
    if (is.na(num)) return(list(ok = FALSE, value = NULL))
    return(list(ok = TRUE, value = num))
  }
  if (is.logical(col)) {
    if (empty) return(list(ok = TRUE, value = NA))
    b <- as.logical(toupper(v))
    if (is.na(b)) return(list(ok = FALSE, value = NULL))
    return(list(ok = TRUE, value = b))
  }
  if (inherits(col, "Date")) {
    if (empty) return(list(ok = TRUE, value = as.Date(NA)))
    d <- tryCatch(as.Date(v), error = function(e) as.Date(NA))
    if (is.na(d)) return(list(ok = FALSE, value = NULL))
    return(list(ok = TRUE, value = d))
  }
  list(ok = TRUE, value = if (empty) NA_character_ else v)
}

#' Write one value into one cell, keeping the type of the column.
editor_set_cell <- function(df, row, column, value) {
  col <- df[[column]]
  if (is.factor(col)) {
    x <- as.character(col)
    x[row] <- if (is.na(value)) NA_character_ else as.character(value)
    df[[column]] <- factor(x, levels = union(levels(col), stats::na.omit(x)))
  } else {
    if (is.integer(col) && is.double(value) && !is.na(value) && value != round(value)) {
      col <- as.double(col)
    }
    col[row] <- value
    df[[column]] <- col
  }
  df
}

#' Change one cell of a dataset and log the change.
#'
#' @param df the dataset (rv$raw).
#' @param row the row (its position).
#' @param column the name of the column.
#' @param value the text typed.
#' @param reason why (optional).
#' @param time the time of the change, as text.
#' @return list(ok, df, key, args): key names the message ("ed_done",
#'   "ed_bad_number", "ed_same").
editor_apply <- function(df, row, column, value, reason = "",
                         time = format(Sys.time(), "%Y-%m-%d %H:%M:%S")) {
  if (is.null(df) || !column %in% names(df) || row < 1 || row > nrow(df)) {
    return(list(ok = FALSE, df = df, key = "ed_same", args = list()))
  }
  old <- df[[column]][row]
  cv <- editor_coerce(df[[column]], value)
  if (!isTRUE(cv$ok)) {
    return(list(ok = FALSE, df = df, key = "ed_bad_number",
                args = list(value = value, col = column)))
  }
  before <- editor_cell_text(old)
  after <- editor_cell_text(cv$value)
  if (identical(before, after)) return(list(ok = FALSE, df = df, key = "ed_same", args = list()))
  log <- attr(df, "numora_edits", exact = TRUE) %||% editor_empty_log()
  olds <- attr(df, "numora_edits_old", exact = TRUE) %||% list()
  rn <- suppressWarnings(as.integer(rownames(df)[row]))
  df <- editor_set_cell(df, row, column, cv$value)
  log <- rbind(log, data.frame(Row = if (is.na(rn)) as.integer(row) else rn,
                               Column = column, Before = before, After = after,
                               Reason = trimws(reason %||% ""), Time = time,
                               stringsAsFactors = FALSE))
  olds[[length(olds) + 1]] <- list(row = row, column = column, value = old)
  attr(df, "numora_edits") <- log
  attr(df, "numora_edits_old") <- olds
  list(ok = TRUE, df = df, key = "ed_done",
       args = list(row = log$Row[nrow(log)], col = column, before = before, after = after))
}

#' Merge the labels of the possible factors that are written in several ways
#' (label_variants(); Numora 1.2.0, NA-7): every cell of a set takes its most
#' frequent form, each change entered in the log like a cell edited by hand.
#'
#' @return list(df, cells = list of list(row, column) changed, n).
editor_merge_variants <- function(df, reason = "",
                                  time = format(Sys.time(), "%Y-%m-%d %H:%M:%S")) {
  cells <- list()
  for (nm in group_candidates(df)) {
    for (v in label_variants(df[[nm]])) {
      rows <- which(as.character(df[[nm]]) %in% v[-1])
      for (i in rows) {
        res <- editor_apply(df, i, nm, v[1], reason = reason, time = time)
        if (isTRUE(res$ok)) {
          df <- res$df
          cells[[length(cells) + 1]] <- list(row = i, column = nm)
        }
      }
    }
  }
  list(df = df, cells = cells, n = length(cells))
}

#' The cells of a column that «Rellenar hacia abajo» would fill (Numora 1.2.1,
#' NB-13): the empty ones (missing, or blank text) below the first cell with a
#' value, in rows that hold something in another column. A row empty from end
#' to end is not data (a separator, the blank tail of a sheet) and is left as
#' it is. Merged cells of Excel leave exactly this pattern: the condition in
#' the first row of each block and nothing below it.
#'
#' @return the positions of those rows, in order.
editor_fill_down_rows <- function(df, column) {
  if (is.null(df) || !column %in% names(df) || !nrow(df)) return(integer(0))
  x <- df[[column]]
  empty <- is.na(x) | (is.character(x) & !nzchar(trimws(as.character(x))))
  others <- setdiff(names(df), column)
  has_data <- if (length(others)) {
    Reduce(`|`, lapply(df[others], function(v) {
      !is.na(v) & !(is.character(v) & !nzchar(trimws(as.character(v))))
    }))
  } else rep(TRUE, nrow(df))
  first <- which(!empty)[1]
  if (is.na(first)) return(integer(0))
  rows <- which(empty & has_data)
  rows[rows > first]
}

#' Fill down the empty cells of a column, each with the value of the row
#' above (after filling it, so a merged block gets the value of its first
#' row), every change entered in the log like a cell edited by hand. Never run
#' by itself: only from the button of step 2 (NB-13).
#'
#' @return list(df, cells = list of list(row, column) changed, n).
editor_fill_down <- function(df, column, reason = "",
                             time = format(Sys.time(), "%Y-%m-%d %H:%M:%S")) {
  rows <- editor_fill_down_rows(df, column)
  cells <- list()
  for (i in rows) {
    above <- df[[column]][seq_len(i - 1)]
    keep <- !is.na(above) & !(is.character(above) & !nzchar(trimws(as.character(above))))
    if (!any(keep)) next
    value <- editor_cell_text(above[max(which(keep))])
    res <- editor_apply(df, i, column, value, reason = reason, time = time)
    if (isTRUE(res$ok)) {
      df <- res$df
      cells[[length(cells) + 1]] <- list(row = i, column = column)
    }
  }
  list(df = df, cells = cells, n = length(cells))
}

#' Undo the last change of a dataset.
#'
#' @return list(ok, df, key, args).
editor_undo <- function(df) {
  log <- attr(df, "numora_edits", exact = TRUE)
  olds <- attr(df, "numora_edits_old", exact = TRUE)
  if (is.null(log) || !nrow(log) || !length(olds)) {
    return(list(ok = FALSE, df = df, key = "ed_none", args = list()))
  }
  last <- olds[[length(olds)]]
  df <- editor_set_cell(df, last$row, last$column, last$value)
  gone <- log[nrow(log), ]
  attr(df, "numora_edits") <- log[-nrow(log), , drop = FALSE]
  attr(df, "numora_edits_old") <- olds[-length(olds)]
  list(ok = TRUE, df = df, key = "ed_undone",
       args = list(row = gone$Row, col = gone$Column, before = gone$Before))
}

#' The same change on the rows kept by the cleaning step (rv$data), found by
#' their row names (apply_filter() keeps those of the loaded file).
editor_sync_data <- function(data, raw, row, column) {
  if (is.null(data)) return(raw)
  if (identical(dim(data), dim(raw)) && identical(rownames(data), rownames(raw))) {
    ## nothing was set aside: the data are the loaded file
    ed <- raw
  } else {
    ed <- data
    i <- match(rownames(raw)[row], rownames(data))
    if (!is.na(i) && column %in% names(data)) {
      ed <- editor_set_cell(data, i, column, raw[[column]][row])
    }
  }
  attr(ed, "numora_edits") <- attr(raw, "numora_edits", exact = TRUE)
  attr(ed, "numora_edits_old") <- attr(raw, "numora_edits_old", exact = TRUE)
  ed
}

## ---------------------------------------------------------------------------
## The card of step 1
## ---------------------------------------------------------------------------

#' The card of the editor, under the preview of step 1.
mod_editor_ui <- function(ns) shiny::uiOutput(ns("editor_card"))

#' The server side of the editor, inside mod_data_server().
mod_editor_server <- function(input, output, session, rv) {
  ns <- session$ns
  loaded <- shiny::reactiveVal(FALSE)
  reload <- shiny::reactiveVal(0)
  shiny::observe(loaded(!is.null(rv$raw)))
  ## a new file (never one edited here) draws the table again
  shiny::observeEvent(rv$raw, {
    if (!editor_is_edited(rv$raw)) reload(shiny::isolate(reload()) + 1)
  }, ignoreNULL = FALSE)
  ## and so do the cells changed from another step («Rellenar hacia abajo» of
  ## step 2, NB-13)
  shiny::observeEvent(rv$editor_reload, reload(shiny::isolate(reload()) + 1),
                      ignoreInit = TRUE)

  output$editor_card <- shiny::renderUI({
    if (!loaded()) return(NULL)
    step_card(
      "ed_card_title", icon = "☰",
      i18n_p("ed_lead"),
      note_box(tr("ed_disk", rv$lang), "info"),
      shiny::div(class = "d-flex flex-wrap gap-2 align-items-end",
                 shiny::textInput(ns("ed_reason"), i18n("ed_reason"), width = "420px",
                                  placeholder = tr("ed_reason_ph", rv$lang)),
                 shiny::actionButton(ns("ed_undo"), i18n("ed_undo"),
                                     class = "btn-outline-secondary mb-3",
                                     icon = shiny::icon("rotate-left"))),
      shiny::uiOutput(ns("ed_status")),
      shiny::uiOutput(ns("editor_variants")),
      shiny::div(class = "table-scroll", DT::DTOutput(ns("ed_table"))))
  })

  ## labels written in several ways (NA-7): one button merges them
  output$editor_variants <- shiny::renderUI({
    df <- rv$raw
    shiny::req(df)
    iss <- label_variant_issues(df, group_candidates(df))
    if (!length(iss)) return(NULL)
    shiny::div(class = "mb-3",
               shiny::actionButton(ns("ed_merge"), i18n("ed_merge"),
                                   class = "btn-outline-secondary btn-sm"),
               shiny::span(class = "small text-muted ms-2", tr("ed_merge_help", rv$lang)))
  })

  shiny::observeEvent(input$ed_merge, {
    shiny::req(rv$raw)
    res <- editor_merge_variants(rv$raw, reason = tr("ed_merge_reason", rv$lang))
    if (!res$n) return(NULL)
    rv$raw <- res$df
    d <- rv$data
    for (cl in res$cells) d <- editor_sync_data(d, res$df, cl$row, cl$column)
    rv$data <- d
    rv$results <- NULL
    DT::replaceData(proxy, res$df, resetPaging = FALSE, rownames = TRUE)
    shiny::showNotification(tr("ed_merge_done", rv$lang, n = res$n),
                            type = "message", duration = 6, session = session)
  })

  output$ed_table <- DT::renderDT({
    reload()
    df <- shiny::isolate(rv$raw)
    shiny::req(df)
    DT::datatable(
      df, rownames = TRUE, selection = "none",
      editable = list(target = "cell", disable = list(columns = 0)),
      class = "compact stripe hover row-border",
      options = list(dom = "tip", pageLength = 10, scrollX = TRUE,
                     language = dt_language(shiny::isolate(rv$lang))))
  }, server = TRUE)
  proxy <- DT::dataTableProxy("ed_table", session = session)

  output$ed_status <- shiny::renderUI({
    e <- data_edits_of(rv$raw)
    htmltools::tags$p(class = "small text-muted",
                      if (is.null(e)) tr("ed_none", rv$lang) else tr("ed_count", rv$lang, n = nrow(e)))
  })

  commit <- function(res, row, column) {
    rv$raw <- res$df
    rv$data <- editor_sync_data(rv$data, res$df, row, column)
    rv$results <- NULL
    DT::replaceData(proxy, res$df, resetPaging = FALSE, rownames = TRUE)
  }

  shiny::observeEvent(input$ed_table_cell_edit, {
    info <- input$ed_table_cell_edit
    df <- rv$raw
    shiny::req(df)
    row <- as.integer(info$row); column <- names(df)[as.integer(info$col)]
    shiny::req(length(column) == 1, !is.na(column))
    res <- editor_apply(df, row, column, info$value, reason = input$ed_reason)
    if (isTRUE(res$ok)) {
      commit(res, row, column)
      shiny::updateTextInput(session, "ed_reason", value = "")
      shiny::showNotification(do.call(tr, c(list(res$key, rv$lang), res$args)),
                              type = "message", duration = 5, session = session)
    } else {
      ## the cell goes back to what it holds
      DT::replaceData(proxy, df, resetPaging = FALSE, rownames = TRUE)
      if (identical(res$key, "ed_bad_number")) {
        shiny::showNotification(do.call(tr, c(list(res$key, rv$lang), res$args)),
                                type = "warning", duration = 8, session = session)
      }
    }
  })

  shiny::observeEvent(input$ed_undo, {
    shiny::req(rv$raw)
    olds <- attr(rv$raw, "numora_edits_old", exact = TRUE)
    res <- editor_undo(rv$raw)
    if (!isTRUE(res$ok)) {
      shiny::showNotification(tr("ed_none", rv$lang), type = "message", duration = 4,
                              session = session)
      return(NULL)
    }
    last <- olds[[length(olds)]]
    commit(res, last$row, last$column)
    shiny::showNotification(do.call(tr, c(list(res$key, rv$lang), res$args)),
                            type = "message", duration = 5, session = session)
  })
  invisible(NULL)
}

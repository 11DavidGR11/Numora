## ---------------------------------------------------------------------------
## mod_export.R -- step 6: take the results away. (UTF-8)
##
## Everything is produced by the local R session and handed to the browser as a
## download. No rendering service, no upload, no external font or script.
##
## Besides the tables, the figures and the report, every run can be taken away
## as a machine-readable record (JSON): the provenance of the run -- input
## checksum, versions, seed, options, unit decision, exclusions with reasons --
## and every result table, in a form another program can read and audit.
## ---------------------------------------------------------------------------

mod_export_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::uiOutput(ns("body"))
}

mod_export_server <- function(id, rv) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    tables <- shiny::reactive({
      shiny::req(rv$results)
      all_tables(rv$results, rv$lang)
    })

    selected_table <- shiny::reactive({
      shiny::req(tables(), input$table)
      tables()[[input$table]]
    })


    selected_plot <- shiny::reactive({
      p <- rv$current_plots
      shiny::req(p)
      p[[input$figure %||% "groups"]]
    })

    ## --- body ----------------------------------------------------------------
    output$body <- shiny::renderUI({
      if (is.null(rv$results)) return(note_box(tr("res_empty", rv$lang)))

      figure_choices <- stats::setNames(
        c("groups", "interaction", "control", "qq", "residuals"),
        c(tr("res_plots", rv$lang), tr("res_interaction", rv$lang),
          tr("res_control", rv$lang), "Q-Q", tr("res_diagplot", rv$lang)))

      shiny::tagList(
        note_box(tr("exp_intro", rv$lang)),

        # Each card takes the whole width: side by side, the preview of a
        # twelve-column table was squeezed into half the page while the
        # figure card next to it held four inputs and nothing to look at.
        step_card(
          "exp_tables", icon = "⊞",
          shiny::div(
            class = "exp-controls",
            shiny::selectInput(ns("table"), label = i18n("exp_table_which"),
                               choices = names(tables()), width = "100%"),
            # Excel in Spanish opens a "," CSV in one column; the standard one
            # is what other programs read. The default follows the language.
            shiny::radioButtons(
              ns("csv_style"), label = i18n("dat_csv_style"),
              choiceNames = list(tr("dat_csv_excel_es", rv$lang),
                                 tr("dat_csv_standard", rv$lang)),
              choiceValues = c("excel_es", "standard"),
              selected = shiny::isolate(input$csv_style) %||%
                csv_style_default(rv$lang)),
            shiny::div(
              class = "exp-buttons",
              shiny::downloadButton(ns("csv"), label = i18n("exp_csv"),
                                    class = "btn btn-outline-primary"),
              shiny::downloadButton(ns("xlsx"), label = i18n("exp_xlsx"),
                                    class = "btn btn-outline-primary"))
          ),
          shiny::tags$p(class = "exp-preview-note", i18n("exp_preview_rows")),
          shiny::div(class = "table-scroll",
                     shiny::tableOutput(ns("table_preview")))
        ),

        step_card(
          "exp_figures", icon = "◔",
          bslib::layout_columns(
            col_widths = c(4, 8),
            shiny::div(
              shiny::selectInput(ns("figure"), label = i18n("exp_figure_which"),
                                 choices = figure_choices, width = "100%"),
              shiny::fluidRow(
                shiny::column(4, shiny::numericInput(
                  ns("fig_w"), label = i18n("exp_fig_width"), value = 16,
                  min = 5, max = 40, step = 1)),
                shiny::column(4, shiny::numericInput(
                  ns("fig_h"), label = i18n("exp_fig_height"), value = 10,
                  min = 4, max = 30, step = 1)),
                shiny::column(4, shiny::numericInput(
                  ns("fig_dpi"), label = i18n("exp_fig_dpi"), value = 300,
                  min = 72, max = 600, step = 10))
              ),
              shiny::radioButtons(ns("fig_format"), label = i18n("exp_fig_format"),
                                  choices = c("png", "pdf", "svg"),
                                  selected = "png", inline = TRUE),
              shiny::downloadButton(ns("figure_dl"),
                                    label = i18n("exp_download_fig"),
                                    class = "btn btn-outline-primary")
            ),
            # What will be saved, drawn with the width-to-height ratio chosen
            # on the left.
            shiny::div(class = "plot-frame",
                       shiny::plotOutput(ns("figure_preview"), height = "auto"))
          )
        ),

        step_card(
          "exp_report", icon = "❐",
          i18n_p("exp_report_help"),
          shiny::fluidRow(
            shiny::column(6, shiny::textInput(
              ns("title"), label = i18n("exp_report_title"),
              value = tr("exp_report_default", rv$lang))),
            shiny::column(6, shiny::textInput(
              ns("author"), label = i18n("exp_report_author"), value = ""))
          ),
          shiny::downloadButton(ns("report"),
                                label = i18n("exp_download_report"),
                                class = "btn btn-primary")
        ),

        step_card(
          "exp_record", icon = "{ }",
          i18n_p("exp_record_help"),
          # Numora tanda 4: the record can be loaded again (reopen.R)
          if (!is.null(rv$results$reopen)) i18n_p("exp_record_reopen"),
          shiny::downloadButton(ns("record"),
                                label = i18n("exp_download_record"),
                                class = "btn btn-outline-primary"),
          shiny::div(class = "table-scroll mt-3",
                     shiny::tableOutput(ns("provenance")))
        ),

        ## --- For BioTracker: the analysis back to its study (export_biotracker.R)
        step_card(
          "exp_biotracker", icon = "{ }",
          i18n_p("exp_biotracker_help"),
          if (!identical(rv$results$provenance[["source", exact = TRUE]]$kind, BX_KIND)) i18n_p("exp_biotracker_other"),
          shiny::downloadButton(ns("biotracker"),
                                label = i18n("exp_download_biotracker"),
                                class = "btn btn-outline-primary")
        ),

        ## --- Numora tanda 4: the reproducible R script (rscript.R) -----------
        step_card(
          "exp_rscript", icon = "{ }",
          i18n_p("exp_rscript_help"),
          shiny::uiOutput(ns("rscript_coverage")),
          shiny::div(
            class = "exp-buttons",
            shiny::downloadButton(ns("rscript"), label = i18n("exp_download_rscript"),
                                  class = "btn btn-outline-primary"),
            shiny::downloadButton(ns("rscript_data"), label = i18n("exp_download_rdata"),
                                  class = "btn btn-outline-primary"))
        ),
        ## --- end of the R script card -------------------------------------------


        step_card(
          "exp_methods", icon = "¶",
          i18n_p("exp_methods_help"),
          shiny::tags$textarea(
            id = ns("methods_text"), class = "form-control", rows = 7,
            readonly = "readonly", methods_text()),
          # The paragraph exists to be pasted into a manuscript, so the copy is
          # done here rather than left as a selection the user has to make by
          # hand. It runs entirely in the browser: nothing is sent anywhere.
          # The label is rendered server-side, without a data-i18n attribute, so
          # that the translation pass does not undo the "copied" feedback.
          shiny::div(
            class = "mt-2",
            shiny::tags$button(
              type = "button", class = "btn btn-outline-secondary btn-sm",
              onclick = sprintf(copy_script(), ns("methods_text"),
                                tr("exp_copied", rv$lang)),
              tr("exp_copy", rv$lang)
            )
          )
        ),
        step_nav(NULL, back_target = "results")
      )
    })

    methods_text <- function() {
      r <- rv$results
      # Tanda 3: every kind of analysis has its paragraph (methods_paragraph()
      # dispatches); before, one without the one-way comparison (dose, curves,
      # blocks, pairs, one reactor) got an empty box and an empty report section.
      if (is.null(r)) return("")
      methods_paragraph(r, rv$lang)
    }

    output$provenance <- shiny::renderTable({
      shiny::req(rv$results)
      provenance_table(rv$results$provenance, rv$lang)
    }, striped = TRUE, bordered = TRUE, width = "100%")


    output$table_preview <- shiny::renderTable({
      utils::head(selected_table(), 8)
    }, striped = TRUE, bordered = TRUE, width = "100%")

    # The figure that the button below saves, with the proportions chosen.
    preview_id <- paste0("output_", ns("figure_preview"), "_width")
    output$figure_preview <- shiny::renderPlot({
      p <- selected_plot()
      shiny::validate(shiny::need(!is.null(p), tr("exp_fig_unavailable", rv$lang)))
      p
    }, res = 96, height = function() {
      w <- session$clientData[[preview_id]] %||% 640
      ratio <- (input$fig_h %||% 10) / max(1, input$fig_w %||% 16)
      max(200, min(620, round(w * ratio)))
    })

    ## --- downloads ------------------------------------------------------------
    # The files keep the decimal point whatever the language of the screen:
    # they are read by other programs (with_decimal_mark(), utils_format.R).
    export_tables <- function() {
      with_decimal_mark(".", all_tables(rv$results, rv$lang))
    }

    output$csv <- shiny::downloadHandler(
      filename = function() export_filename("table", "csv", input$table, rv$source_name, rv$lang),
      # Built with the decimal point; the "Excel in Spanish" style turns the
      # single numbers into decimal commas (write_table_csv(), export.R).
      content = function(file) {
        write_table_csv(export_tables()[[input$table]], file,
                        style = input$csv_style %||% csv_style_default(rv$lang))
      }
    )

    output$xlsx <- shiny::downloadHandler(
      filename = function() export_filename("tables", "xlsx", source = rv$source_name, lang = rv$lang),
      content = function(file) write_tables_xlsx(export_tables(), file)
    )

    output$figure_dl <- shiny::downloadHandler(
      filename = function() {
        export_filename("figure", input$fig_format %||% "png",
                        paste(input$figure, rv$current_plots$label), rv$source_name, rv$lang)
      },
      content = function(file) {
        p <- selected_plot()
        if (is.null(p)) stop(tr("exp_no_figure", rv$lang), call. = FALSE)
        save_plot(p, file, width_cm = input$fig_w %||% 16,
                  height_cm = input$fig_h %||% 10,
                  dpi = input$fig_dpi %||% 300)
      }
    )

    output$record <- shiny::downloadHandler(
      filename = function() export_filename("analysis_record", "json", source = rv$source_name, lang = rv$lang),
      content = function(file) {
        con <- file(file, open = "wb")
        on.exit(close(con), add = TRUE)
        # Numora tanda 4: with the block that lets Numora reopen it (reopen.R)
        writeBin(charToRaw(enc2utf8(as.character(
          analysis_record_json_reopen(rv$results)))), con)
      }
    )

    output$biotracker <- shiny::downloadHandler(
      filename = function() export_filename("biotracker", "zip", source = rv$source_name, lang = rv$lang),
      content = function(file) write_biotracker_bundle(rv$results, file, plots = rv$current_plots, lang = rv$lang),
      contentType = "application/zip"
    )

    ## --- Numora tanda 4: the reproducible R script and its data (rscript.R) --
    # The script reads the CSV by the name it is downloaded with, so both
    # names come from the same function and the same day.
    output$rscript_coverage <- shiny::renderUI({
      shiny::req(rv$results)
      cv <- rscript_coverage_text(rv$results, rv$lang)
      shiny::tagList(
        if (length(cv$covered)) shiny::tagList(
          shiny::tags$strong(tr("exp_rscript_covers", rv$lang)),
          shiny::tags$ul(lapply(cv$covered, shiny::tags$li))
        ) else shiny::p(tr("exp_rscript_none", rv$lang)),
        if (length(cv$uncovered)) shiny::tagList(
          shiny::tags$strong(tr("exp_rscript_not_covered", rv$lang)),
          shiny::tags$ul(class = "text-muted small",
                         lapply(cv$uncovered, shiny::tags$li))
        )
      )
    })
    output$rscript <- shiny::downloadHandler(
      filename = function() export_filename("rscript", "R", source = rv$source_name, lang = rv$lang),
      content = function(file) {
        write_rscript(rv$results, file,
                      data_file = rscript_data_filename(rv$source_name, rv$lang))
      }
    )
    output$rscript_data <- shiny::downloadHandler(
      filename = function() rscript_data_filename(rv$source_name, rv$lang),
      content = function(file) write_rscript_data(rv$results, file)
    )
    ## --- end of the R script --------------------------------------------------


    output$report <- shiny::downloadHandler(
      filename = function() export_filename("report", "html", source = rv$source_name, lang = rv$lang),
      content = function(file) {
        shiny::withProgress(message = tr("lbl_loading", rv$lang), value = 0.3, {
          render_report(
            state = rv$results, path = file, lang = rv$lang,
            meta = list(
              title = input$title %||% tr("exp_report_default", rv$lang),
              author = input$author %||% "",
              source = rv$results$source_name %||% "",
              methods = methods_text(),
              plots = rv$current_plots
            ))
          shiny::setProgress(1)
        })
      }
    )
  })
}

#' Everything that was removed from the data, in one sentence.
#'
#' Manual exclusions, rule-based exclusions and the stability filter, in the
#' order they were applied. An exclusion that is not declared is not
#' reproducible, so this text goes into the methods paragraph and the report
#' automatically rather than depending on the user remembering it.
#'
#' @return a sentence, or NULL when nothing was removed.
data_handling_sentence <- function(state, lang = DEFAULT_LANG) {
  # `filter_sens`: a second criterion repeated next to the primary analysis
  # (BioTracker's step 1: the n largest with the steady-state mean alongside,
  # or a criterion only as sensitivity), said as such.
  parts <- c(exclusion_sentence(state$exclusions, lang),
             filter_sentence(state, lang),
             if (isTRUE(state$filter_sens$enabled))
               filter_sentence(list(filter = modifyList(state$filter_sens, list(role = "sensitivity"))), lang))
  if (!length(parts)) return(NULL)
  paste(parts, collapse = " ")
}

#' One sentence describing the filter that was actually applied, for the
#' methods paragraph. Returns NULL when no filter was used.
#'
#' The role of the filter changes the sentence completely: as a sensitivity
#' analysis it removed nothing from the primary analysis; as a QC exclusion it
#' did, and the documented reason is part of the sentence.
filter_sentence <- function(state, lang = DEFAULT_LANG) {
  f <- state$filter
  if (is.null(f) || !isTRUE(f$enabled)) return(NULL)
  qc <- isTRUE(f$role %in% c("qc", "endpoint"))
  endpoint <- identical(f$role, "endpoint")
  # The pieces of the sentence are texts of I18N (i18n_frases.R); up to
  # 1.2.1 they were written here in Spanish and English (NC-11). The names
  # of columns go last into tr(), so that no other value is put into them.
  L <- function(key, ...) tr(key, lang, ...)
  # "tail" and "diff" follow each experimental unit when one was declared
  # (f$unit, also the last column of f$by); the condition is the rest of f$by.
  unit <- f$unit
  # A relative clause, so that it reads after "the observations ..." in both
  # sentences below.
  # The period criteria: which period of each unit (and stage) was kept.
  pick <- switch(f$which %||% "last",
    all = L("fs_pick_all"),
    n = L("fs_pick_n", n_period = f$which_n %||% 1),
    L("fs_pick_last"))
  of_unit <- paste0(
    " ", if (length(unit)) L("fs_of_unit", unit = unit) else L("fs_of_condition"),
    if (length(f$stage_col)) paste0(" ", L("fs_and_stage")))
  crit <- if (isTRUE(f$method == "periods")) {
    x <- if (identical(f$thr_unit, "abs")) localise_decimal(as.character(f$threshold), lang)
         else L("fs_pct", x = f$threshold)
    trend <- if (is.finite(f$max_trend %||% NA)) L("fs_trend", trend = f$max_trend) else ""
    L("fs_crit_periods", n_min = f$n_min %||% 3, x = x, trend = trend,
      pick = pick, of_unit = of_unit)
  } else if (isTRUE(f$method == "bt")) {
    L("fs_crit_bt", pick = pick, of_unit = of_unit)
  } else if (isTRUE(f$method == "top")) {
    one <- identical(as.numeric(f$n_top %||% 3), 1)
    L(paste0(if (identical(f$top_dir, "min")) "fs_crit_top_min" else "fs_crit_top_max", if (one) "_one"), n_top = f$n_top %||% 3, of_unit = of_unit)
  } else if (length(unit) && f$method %in% c("tail", "diff")) switch(
    f$method,
    diff = L("fs_crit_diff_unit", threshold = f$threshold, unit = unit),
    tail = L(if (identical(as.numeric(f$n_tail), 1)) "fs_crit_tail_unit_one" else "fs_crit_tail_unit", n_tail = f$n_tail, unit = unit)
  ) else switch(
    f$method,
    mad  = L("fs_crit_mad", k_mad = f$k),
    diff = L("fs_crit_diff", threshold = f$threshold),
    tail = L("fs_crit_tail", n_tail = f$n_tail)
  )
  by <- paste(setdiff(f$by, unit), collapse = " x ")
  # A sensitivity filter that left no estimable contrast (e.g. one observation
  # per condition) is dropped from the sensitivity table: the sentence must not
  # claim that the estimate was repeated. Without a sensitivity analysis at all
  # (only descriptives) there is nothing to check.
  if (!qc && !is.null(state$sensitivity) &&
      !"filter" %in% (state$sensitivity$long$Scenario %||% character(0))) {
    return(tr("meth_filter_not_evaluable", lang, by = by,
              kept = f$kept %||% "-", total = f$total %||% "-"))
  }
  counts <- !is.null(f$kept) && !is.null(f$total)
  count_text <- function(key, before, after = "") {
    if (counts) paste0(before, L(key, kept = f$kept, total = f$total), after) else ""
  }
  reason <- if (valid_reason(f$reason)) tr(paste0("qc_", f$reason), lang)
            else tr("qc_none", lang)
  if (endpoint) {
    L("fs_endpoint",
      how = L(switch(f$method %||% "", tail = "fs_endpoint_tail",
                     top = if (identical(f$top_dir, "min")) "fs_endpoint_top_min" else "fs_endpoint_top_max",
                     "fs_endpoint_steady")),
      counts = count_text("fs_counts_rows", " (", ")"),
      reduced = if (isTRUE(f$reduce)) L("fs_reduced") else "",
      crit = crit, by = by)
  } else if (qc) {
    L("fs_qc", reason = reason, counts = count_text("fs_counts_initial", ", "),
      crit = crit, by = by)
  } else {
    L("fs_sens", counts = count_text("fs_counts_of", " (", ")"), crit = crit, by = by)
  }
}

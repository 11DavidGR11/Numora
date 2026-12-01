## ---------------------------------------------------------------------------
## results_registry.R -- ONE registry of the result sections of every design
## (NC-16 and NC-6 of the audit of 04-10-2026). (UTF-8)
##
## Each design says here, once, what its results are: the component of the
## result state that holds them, its title, its cards, its tables with their
## help, its figure and what goes into the analysis record (JSON). The three
## places that show a result read this registry instead of keeping lists of
## their own that fell out of step:
##
##   - the results page (mod_results.R): results_screen_server() and
##     results_screen_body() draw a design from its entry;
##   - the HTML report (report_html.R) and the tables of the CSV and Excel
##     files (all_tables(), tables.R): results_report_html() and
##     results_tables();
##   - the analysis record (provenance.R): results_record() gives every
##     registered section that is present, so a new design cannot be left out.
##
##   results_register(
##     id        = "reactor",             # unique name; the key in the record
##     component = "reactor",             # state[[component]] holds the result
##     slot      = "design",              # "design": before the one-way results;
##                                        # "complement": after them; "core": only
##                                        # the record (the one-way flow draws itself)
##     title     = "rx_rep_title",        # i18n key (or function(x) -> key)
##     lead      = "rx_rep_lead",
##     note      = function(st, x, lang) list(text = "...", level = "warning"),
##     cards     = function(x, lang, source, pretty_units) "<html>",
##     tables    = list(list(key = "rx_tab_stages", help = "rx_tab_stages_help",
##                           out = "rx_stages_tab", plain = FALSE,
##                           fun = function(x, lang, st) data.frame)),
##     figure    = function(st, x, response, ylab, lang) ggplot,
##     prefix    = "rx",                  # output ids of the figure on screen
##     record    = function(st, x) list(...),  # language-neutral: codes, numbers
##     order     = 10)
##
## A design with a page of its own (tanda 2a, tanda 2b, tanda 5) gives
## `report`, `all_tables`, `screen_server` and `screen_body` functions instead
## of tables and figure; it is still one entry, read by the same three places.
## ---------------------------------------------------------------------------

# The registry lives in an environment created once, whatever the order in
# which the files that use it are sourced (as the registry of the R script).
if (!exists(".results_env", inherits = FALSE) || !is.environment(.results_env)) {
  .results_env <- new.env(parent = emptyenv())
}
if (is.null(.results_env$sections)) .results_env$sections <- list()

#' Register the results of one design.
#'
#' @param id unique name; registering it again replaces it. It is also the key
#'   of the section in the analysis record (unless `record_key` says another).
#' @param component name of the component of the result state that holds it.
#' @param slot "design", "complement" or "core" (see the header).
#' @param applies function(state): whether the section is shown; by default,
#'   whether the component is present.
#' @param title,lead i18n keys of the title and the lead paragraph, or
#'   functions of the component returning them.
#' @param note function(state, x, lang) returning list(text, level) or NULL:
#'   the caveat above the cards.
#' @param cards function(x, lang, source, pretty_units) returning HTML.
#' @param tables list of tables: key (title), help (or NULL), fun(x, lang,
#'   state), out (output id on screen), plain (a plain table rather than a
#'   DT one), when (function(x): whether it is shown), heading (FALSE: the
#'   table is the whole section and takes no heading of its own).
#' @param figure function(state, x, response, ylab, lang) returning a ggplot.
#' @param prefix prefix of the output ids of the figure on screen.
#' @param record function(state, x) returning the language-neutral record of
#'   the section, or NULL.
#' @param record_key name of the section in the record (default: `id`).
#' @param record_always TRUE: the key is written (as null) even when the
#'   section is absent; the records of version 2 had their keys always.
#' @param report,all_tables,screen_server,screen_body,screen_from a design
#'   with a page of its own: report(state, lang, html_table, pretty, p_html)
#'   returns HTML, all_tables(state, lang) a named list of tables,
#'   screen_server(input, output, session, res, rv, dt) registers its outputs
#'   and returns its figure (a reactive), screen_body(r, ns, lang, extra)
#'   draws its page; screen_from names another entry whose page it shares.
#' @param order sections are shown in increasing order.
results_register <- function(id, component = id, slot = "design", applies = NULL,
                             title = NULL, lead = NULL, note = NULL, cards = NULL,
                             tables = list(), figure = NULL, prefix = NULL,
                             record = NULL, record_key = id, record_always = FALSE,
                             report = NULL, all_tables = NULL, screen_server = NULL,
                             screen_body = NULL, screen_from = NULL, order = 100) {
  stopifnot(is.character(id), length(id) == 1, nzchar(id),
            slot %in% c("design", "complement", "core"))
  if (is.null(applies)) {
    applies <- function(state) !is.null(state[[component]])
  }
  .results_env$sections[[id]] <- list(
    id = id, component = component, slot = slot, applies = applies,
    title = title, lead = lead, note = note, cards = cards, tables = tables,
    figure = figure, prefix = prefix, record = record, record_key = record_key,
    record_always = record_always, report = report, all_tables = all_tables,
    screen_server = screen_server, screen_body = screen_body,
    screen_from = screen_from, order = order)
  invisible(id)
}

#' The registered sections, in order; `slot` keeps only those of one slot.
results_sections <- function(slot = NULL) {
  s <- .results_env$sections
  if (!is.null(slot)) s <- Filter(function(e) e$slot %in% slot, s)
  if (!length(s)) return(list())
  s[order(vapply(s, function(e) e$order, numeric(1)), names(s))]
}

#' The sections of one slot present in a result.
results_present <- function(state, slot = NULL) {
  Filter(function(e) isTRUE(e$applies(state)), results_sections(slot))
}

# A key given as a string or as a function of the component.
results_key <- function(k, x) if (is.function(k)) k(x) else k

# The tables of a section that apply to its component.
results_section_tables <- function(sec, x) {
  Filter(function(t) is.null(t$when) || isTRUE(t$when(x)), sec$tables)
}

## ---------------------------------------------------------------------------
## The record: language-neutral, data frames and numbers only
## ---------------------------------------------------------------------------

#' A result component as plain data for the JSON record: data frames, numbers,
#' codes and lists of them; fitted models, figures, functions and the fields
#' named in `drop` (per-row data a reader can rebuild) are left out.
record_strip <- function(x, drop = character(0)) {
  if (is.null(x)) return(NULL)
  if (is.data.frame(x)) return(as.data.frame(x, stringsAsFactors = FALSE))
  if (is.factor(x)) return(as.character(x))
  if (is.atomic(x)) return(if (is.null(attr(x, "class")) || inherits(x, c("numeric", "integer"))) unclass(x) else NULL)
  if (!is.list(x) || (!is.null(attr(x, "class")) && !identical(class(x), "list"))) return(NULL)
  keep <- if (is.null(names(x))) seq_along(x) else which(!names(x) %in% drop)
  out <- lapply(x[keep], record_strip, drop = drop)
  out[!vapply(out, is.null, logical(1))]
}

#' The record of every registered section of a result, in order: a named
#' list for analysis_record_json() (provenance.R).
results_record <- function(state) {
  out <- list()
  for (sec in results_sections()) {
    if (is.null(sec$record)) next
    present <- isTRUE(sec$applies(state))
    val <- if (present) sec$record(state, state[[sec$component]])
    if (!is.null(val) || isTRUE(sec$record_always)) {
      out[sec$record_key] <- list(val)
    }
  }
  out
}

## ---------------------------------------------------------------------------
## The report and the exported tables
## ---------------------------------------------------------------------------

#' The HTML of the sections of one slot for the report.
#' `html_table` and `p_html` are the report's own writers (with the units).
results_report_html <- function(state, lang, slot, html_table, pretty = TRUE,
                                p_html = NULL) {
  if (is.null(p_html)) {
    p_html <- function(x, cls = NULL) {
      if (is.null(x) || !nzchar(x)) return("")
      paste0("<p", if (!is.null(cls)) paste0(" class='", cls, "'"), ">",
             html_escape(x), "</p>")
    }
  }
  unlist(lapply(results_present(state, slot), function(sec) {
    if (is.function(sec$report)) return(sec$report(state, lang, html_table, pretty, p_html))
    if (!length(sec$tables)) return(NULL)
    results_section_html(sec, state, lang, html_table, pretty, p_html)
  }))
}

# One section drawn from its entry: the caveat, the cards, each table with its
# heading and help, then one figure per response.
results_section_html <- function(sec, st, lang, html_table, pretty, p_html) {
  x <- st[[sec$component]]
  L <- function(k) tr(k, lang)
  h3 <- function(k) paste0("<h3>", html_escape(L(k)), "</h3>")
  note <- if (is.function(sec$note)) sec$note(st, x, lang)
  tabs <- unlist(lapply(results_section_tables(sec, x), function(t) {
    key <- results_key(t$key, x)
    help <- results_key(t$help, x)
    paste0(if (!isFALSE(t$heading)) h3(key),
           if (!is.null(help) && !isFALSE(t$heading)) p_html(L(help)),
           html_table(t$fun(x, lang, st)))
  }))
  figs <- if (is.function(sec$figure)) {
    unlist(lapply(x$responses, function(nm) {
      lab <- column_axis_label(st, nm, lang)
      uri <- tryCatch(plot_data_uri(sec$figure(st, x, nm, lab, lang)),
                      error = function(e) NULL)
      if (is.null(uri)) return(NULL)
      paste0("<h3>", html_escape(lab), "</h3><img alt='", html_escape(lab),
             "' src='", uri, "'/>")
    }))
  }
  lead <- results_key(sec$lead, x)
  html_section(
    L(results_key(sec$title, x)),
    if (!is.null(note) && nzchar(note$text %||% "")) p_html(note$text, "caveat"),
    if (is.function(sec$cards)) sec$cards(x, lang, source = st, pretty_units = pretty),
    paste(tabs, collapse = ""),
    paste(figs, collapse = ""),
    lead = if (!is.null(lead)) L(lead))
}

#' The tables of the sections of one slot for the CSV and Excel files, named
#' by their titles.
results_tables <- function(state, lang, slot) {
  out <- list()
  for (sec in results_present(state, slot)) {
    if (is.function(sec$all_tables)) {
      out <- c(out, sec$all_tables(state, lang))
      next
    }
    x <- state[[sec$component]]
    for (t in results_section_tables(sec, x)) {
      out[[tr(results_key(t$key, x), lang)]] <- t$fun(x, lang, state)
    }
  }
  out
}

## ---------------------------------------------------------------------------
## The results page (mod_results.R)
## ---------------------------------------------------------------------------

#' The outputs of every design section on the results page: its tables, the
#' selector of its figure and the figure. Returns, by section, its figure (a
#' reactive) and the input that names its response: list(plot, var), for the
#' export module.
#'
#' `res` is the reactive result, `dt` and `plain` the table writers of the page
#' (with the units) and `add_units` the one of the plain tables.
results_screen_server <- function(input, output, session, res, rv, dt, plain, add_units) {
  ns <- session$ns
  plots <- list()
  for (sec in results_sections(c("design", "complement"))) {
    if (!is.null(sec$screen_from)) next
    if (is.function(sec$screen_server)) {
      plots[[sec$id]] <- list(plot = sec$screen_server(input, output, session, res, rv, dt),
                              var = paste0(sec$prefix, "_plot_var"))
      next
    }
    local({
      s <- sec
      for (t in s$tables) {
        if (is.null(t$out)) next
        local({
          tb <- t
          get_tab <- function() {
            x <- res()[[s$component]]
            shiny::req(x)
            tb$fun(x, rv$lang, res())
          }
          output[[tb$out]] <- if (isTRUE(tb$plain)) {
            plain(add_units(get_tab()))
          } else {
            DT::renderDT(dt(get_tab()))
          }
        })
      }
      if (is.function(s$figure) && !is.null(s$prefix)) {
        var <- paste0(s$prefix, "_plot_var")
        ctl <- paste0(s$prefix, "_plot_controls")
        output[[ctl]] <- shiny::renderUI({
          x <- res()[[s$component]]
          shiny::req(x)
          sel <- shiny::isolate(input[[var]])
          if (is.null(sel) || !sel %in% x$responses) sel <- x$responses[1]
          shiny::div(class = "plot-controls",
                     shiny::selectInput(ns(var), label = i18n("res_plot_var"),
                                        choices = stats::setNames(
                                          x$responses,
                                          column_axis_label(res(), x$responses, rv$lang)),
                                        selected = sel, width = "260px"))
        })
        # Drawn even while its tab is closed: the export step names the
        # figure it saves by this selector.
        shiny::outputOptions(output, ctl, suspendWhenHidden = FALSE)
        p <- shiny::reactive({
          x <- res()[[s$component]]
          shiny::req(x, input[[var]])
          s$figure(res(), x, input[[var]],
                   column_axis_label(res(), input[[var]], rv$lang), rv$lang)
        })
        output[[paste0(s$prefix, "_plot")]] <- shiny::renderPlot(p(), res = 96)
        plots[[s$id]] <<- list(plot = p, var = var)
      }
    })
  }
  plots
}

#' The page of the first design section present in a result, or NULL when the
#' result is one of the one-way flow. `extra` are the panels every page ends
#' with (correlations, provenance), after the warnings.
results_screen_body <- function(r, ns, lang, extra = list()) {
  for (sec in results_present(r, "design")) {
    if (!is.null(sec$screen_from)) sec <- .results_env$sections[[sec$screen_from]]
    if (is.function(sec$screen_body)) return(sec$screen_body(r, ns, lang, extra))
    if (is.null(sec$prefix)) next
    return(results_design_body(sec, r, ns, lang, extra))
  }
  NULL
}

# One design drawn from its entry: the summary, its caveat, its cards, one tab
# per table, the figure, the warnings and the extra panels.
results_design_body <- function(sec, r, ns, lang, extra) {
  x <- r[[sec$component]]
  scroll <- function(z) shiny::div(class = "table-scroll", z)
  panels <- lapply(Filter(function(t) !is.null(t$out), results_section_tables(sec, x)),
                   function(t) {
    bslib::nav_panel(
      title = i18n(results_key(t$key, x)),
      if (!is.null(t$help)) i18n_p(results_key(t$help, x)),
      scroll(if (isTRUE(t$plain)) shiny::tableOutput(ns(t$out)) else DT::DTOutput(ns(t$out))))
  })
  if (is.function(sec$figure)) {
    panels <- c(panels, list(bslib::nav_panel(
      title = i18n("res_plots"),
      shiny::uiOutput(ns(paste0(sec$prefix, "_plot_controls"))),
      shiny::div(class = "plot-frame",
                 shiny::plotOutput(ns(paste0(sec$prefix, "_plot")), height = "420px")))))
  }
  panels <- c(panels, list(bslib::nav_panel(title = i18n("res_notes"),
                                            shiny::uiOutput(ns("notes_ui")))), extra)
  note <- if (is.function(sec$note)) sec$note(r, x, lang)
  shiny::tagList(
    shiny::h6(class = "section-title", i18n("res_summary")),
    if (!is.null(note) && nzchar(note$text %||% "")) note_box(note$text, note$level %||% "info"),
    if (is.function(sec$cards)) shiny::HTML(sec$cards(x, lang, source = r, pretty_units = TRUE)),
    do.call(bslib::navset_card_tab, panels),
    step_nav(ns("go"), back_target = "analysis"))
}

## ---------------------------------------------------------------------------
## The sections
## ---------------------------------------------------------------------------

# The caveat of the validation controls set aside (N10), as a note.
results_validation_note <- function(st, x, lang) {
  txt <- validation_note_text(st, lang)
  if (nzchar(txt)) list(text = txt, level = "info")
}

# A table of the registry, briefly.
results_tab <- function(key, fun, out = NULL, help = paste0(key, "_help"), plain = FALSE,
                        when = NULL, heading = TRUE) {
  list(key = key, help = help, fun = fun, out = out, plain = plain, when = when,
       heading = heading)
}

## --- one reactor through its stages (Numora 2.7.0) ---------------------------
results_register(
  "reactor", order = 10, title = "rx_rep_title", lead = "rx_rep_lead",
  note = function(st, x, lang) list(text = tr("val_reactor_confounded", lang), level = "warning"),
  cards = function(x, lang, source, pretty_units) {
    reactor_cards_html(x, lang, source = source, pretty_units = pretty_units)
  },
  tables = list(
    results_tab("rx_tab_stages", function(x, lang, st) table_reactor_stages(x, lang), "rx_stages_tab"),
    results_tab("rx_tab_contrasts", function(x, lang, st) table_reactor_contrasts(x, lang), "rx_contr_tab"),
    results_tab("rx_tab_model", function(x, lang, st) table_reactor_model(x, lang), "rx_model_tab",
                plain = TRUE)),
  figure = function(st, x, nm, ylab, lang) plot_reactor(st$data, x, nm, x$t, ylab = ylab, lang = lang),
  prefix = "rx",
  record = function(st, x) record_strip(x))

## --- the same units under every condition (Numora 3.0.0) ----------------------
results_register(
  "paired", order = 20, title = "pa_rep_title", lead = "pa_rep_lead",
  cards = function(x, lang, source, pretty_units) {
    paired_cards_html(x, lang, source = source, pretty_units = pretty_units)
  },
  tables = list(
    results_tab("pa_tab_contrasts", function(x, lang, st) table_paired_contrasts(x, lang), "pa_contr_tab"),
    results_tab("pa_tab_desc", function(x, lang, st) table_paired_desc(x, lang), "pa_desc_tab"),
    results_tab("pa_tab_diffs", function(x, lang, st) table_paired_diffs(x, lang), "pa_diffs_tab")),
  figure = function(st, x, nm, ylab, lang) plot_paired(st$data, x, nm, ylab = ylab, lang = lang),
  prefix = "pa",
  record = function(st, x) record_strip(x))

## --- several units per condition followed over time (Numora 1.0.1) --------------
results_register(
  "curves", order = 30, title = "cu_rep_title", lead = "cu_rep_lead",
  cards = function(x, lang, source, pretty_units) {
    curves_cards_html(x, lang, source = source, pretty_units = pretty_units)
  },
  tables = list(
    results_tab("cu_tab_contrasts", function(x, lang, st) table_curves_contrasts(x, lang), "cu_contr_tab"),
    results_tab("cu_tab_desc", function(x, lang, st) table_curves_desc(x, lang), "cu_desc_tab"),
    results_tab("cu_tab_units", function(x, lang, st) table_curves_units(x, lang), "cu_units_tab"),
    results_tab("cu_tab_model", function(x, lang, st) table_curves_model(x, lang), "cu_model_tab")),
  figure = function(st, x, nm, ylab, lang) plot_curves(x, nm, ylab = ylab, lang = lang),
  prefix = "cu",
  # the points and lines of the figure are the analysed data again
  record = function(st, x) record_strip(x, drop = c("points", "lines")))

## --- tanda 2a: categorical and count responses (N18) ---------------------------
results_register(
  "categorical", order = 40, title = "t2_cat_rep_title", lead = "t2_cat_rep_lead",
  cards = function(x, lang, source, pretty_units) {
    categorical_cards_html(x, lang, source = source, pretty_units = pretty_units)
  },
  tables = list(
    results_tab("t2_tab_global", function(x, lang, st) table_cat_global(x, lang), "t2_global_tab"),
    results_tab("t2_tab_pairs", function(x, lang, st) table_cat_pairs(x, lang), "t2_pairs_tab"),
    results_tab("t2_tab_desc", function(x, lang, st) table_cat_desc(x, lang), "t2_desc_tab")),
  figure = function(st, x, nm, ylab, lang) {
    plot_categorical(x, nm, data = st$data, ylab = ylab, lang = lang)
  },
  # its page is shared with the non-linear curves (ui_tanda2a.R)
  screen_server = function(input, output, session, res, rv, dt) {
    t2a_results_outputs(input, output, session, res, rv, dt)
  },
  screen_body = function(r, ns, lang, extra) t2a_results_body(r, ns, lang),
  prefix = "t2",
  record = function(st, x) record_strip(x))

## --- tanda 2a: non-linear curves, Gompertz or 4PL/Monod (N18) ----------------------
results_nl_gz <- function(x) identical(x$kind, "gompertz")
results_register(
  "nonlinear", order = 45,
  title = function(x) if (results_nl_gz(x)) "t2_gz_rep_title" else "t2_nl_rep_title",
  lead = function(x) if (results_nl_gz(x)) "t2_gz_rep_lead" else "t2_nl_rep_lead",
  note = function(st, x, lang) if (!results_nl_gz(x)) results_validation_note(st, x, lang),
  cards = function(x, lang, source, pretty_units) {
    nonlinear_cards_html(x, lang, source = source, pretty_units = pretty_units)
  },
  tables = list(
    results_tab("t2_tab_contr", function(x, lang, st) table_nl_contrasts(x, lang), "t2_contr_tab",
                when = function(x) !is.null(x$contrasts)),
    results_tab(function(x) if (results_nl_gz(x)) "t2_tab_gz_params" else "t2_tab_params",
                function(x, lang, st) table_nl_params(x, lang), "t2_params_tab",
                help = function(x) if (results_nl_gz(x)) "t2_tab_gz_params_help" else "t2_tab_params_help"),
    results_tab(function(x) if (results_nl_gz(x)) "t2_tab_gz_units" else "t2_tab_fits",
                function(x, lang, st) table_nl_fits(x, lang), "t2_fits_tab",
                help = function(x) if (results_nl_gz(x)) "t2_tab_gz_units_help" else "t2_tab_fits_help")),
  figure = function(st, x, nm, ylab, lang) {
    plot_nonlinear(x, nm, data = st$data, ylab = ylab,
                   xlab = column_label(st, x$group, lang), lang = lang)
  },
  screen_from = "categorical",
  record = function(st, x) record_strip(x, drop = c("points", "lines")))

## --- dose–response (Numora 2.9.0) ---------------------------------------------
results_register(
  "dose", order = 50, title = "ds_rep_title", lead = "ds_rep_lead",
  note = results_validation_note,
  cards = function(x, lang, source, pretty_units) {
    dose_cards_html(x, lang, source = source, pretty_units = pretty_units)
  },
  tables = list(
    results_tab("ds_tab_slopes", function(x, lang, st) table_dose_slopes(x, lang), "ds_slopes_tab"),
    results_tab("ds_tab_means", function(x, lang, st) table_dose_means(x, lang), "ds_means_tab")),
  figure = function(st, x, nm, ylab, lang) {
    plot_dose(st$data, x, nm, ylab = ylab, xlab = column_label(st, x$group, lang), lang = lang)
  },
  prefix = "ds",
  record = function(st, x) record_strip(x))

## --- correlation between the responses (Numora 2.9.0) -----------------------------
# Beside a design: its panel goes on every results page (mod_results.R).
# With two treatments or more, the table within them goes first (decision 8,
# 26-10-2026; correlation_report_html() in ui_dose.R); its record goes apart.
results_register(
  "correlation", order = 60, title = "cr_tab", lead = "cr_tab_help",
  report = function(st, lang, html_table, pretty, p_html) correlation_report_html(st, lang, html_table, pretty, p_html),
  tables = list(results_tab("cr_within_tab", function(x, lang, st) table_correlations_within(st$correlation_within, lang, source = st),
                            "cr_within_tab", help = NULL),
                results_tab("cr_tab", function(x, lang, st) table_correlations(x, lang, source = st),
                            "cr_tab", help = NULL, heading = FALSE)),
  record = function(st, x) record_strip(x))
results_register(
  "correlation_within", slot = "core", order = 61,
  record = function(st, x) record_strip(x))

## --- treatments in blocks (Numora 2.8.0) ---------------------------------------
results_register(
  "block", order = 70, title = "bk_rep_title", lead = "bk_rep_lead",
  note = results_validation_note,
  cards = function(x, lang, source, pretty_units) {
    block_cards_html(x, lang, source = source, pretty_units = pretty_units)
  },
  tables = list(
    results_tab("bk_tab_contrasts", function(x, lang, st) table_block_contrasts(x, lang), "bk_contr_tab"),
    results_tab("bk_tab_desc", function(x, lang, st) table_block_desc(x, lang), "bk_desc_tab"),
    results_tab("bk_tab_model", function(x, lang, st) table_block_model(x, lang), "bk_model_tab",
                plain = TRUE)),
  figure = function(st, x, nm, ylab, lang) {
    plot_block(st$data, x, nm, ylab = ylab, lang = lang,
               block_lab = column_label(st, x$block, lang))
  },
  prefix = "bk",
  record = function(st, x) record_strip(x))

## --- tanda 2b (N19): ANCOVA, regression, three factors (ui_tanda2b.R) ------------
results_register(
  "linear_model", component = "t2b", order = 80,
  report = function(st, lang, html_table, pretty, p_html) t2b_report_html(st, lang, html_table, pretty),
  all_tables = function(state, lang) t2b_all_tables(state, lang),
  screen_server = function(input, output, session, res, rv, dt) {
    t2b_results_server(input, output, session, res, rv, dt)
  },
  screen_body = function(r, ns, lang, extra) t2b_body(r, ns, lang, extra),
  prefix = "t2b",
  record = function(st, x) record_strip(x, drop = "results"))

## --- the one-way flow: its records (its page and report draw themselves) -------
# The keys of the record of version 2, kept as they were: always written.
results_notes_df <- function(notes) {
  if (!length(notes)) return(NULL)
  data.frame(
    parameter = vapply(notes, function(n) n$parameter %||% "", character(1)),
    key = vapply(notes, function(n) n$key, character(1)),
    args = vapply(notes, function(n) {
      as.character(jsonlite::toJSON(n$args, auto_unbox = TRUE))
    }, character(1)),
    stringsAsFactors = FALSE)
}
results_df <- function(df) if (!is.null(df)) as.data.frame(df, stringsAsFactors = FALSE)

results_register(
  "one_way", component = "oneway", slot = "core", order = 200, record_always = TRUE,
  record = function(st, ow) list(
    estimand = ow$estimand,
    global = results_df(ow$global),
    descriptives = results_df(ow$desc),
    pairwise = results_df(ow$posthoc_all),
    control = results_df(ow$control),
    planning = results_df(ow$planning),
    rationale = lapply(ow$results, function(r) {
      vapply(r$rationale, function(n) n$key, character(1))
    }),
    notes = results_notes_df(ow$notes)))
results_register(
  "sensitivity", slot = "core", order = 210, record_always = TRUE,
  record = function(st, x) list(
    scenarios = x$scenarios,
    contrasts = results_df(x$long),
    summary = results_df(x$summary)))
results_register(
  "independence", slot = "core", order = 220, record_always = TRUE,
  record = function(st, x) results_df(x))
results_register(
  "validation_controls", component = "validation", slot = "core", order = 230,
  record_always = TRUE,
  applies = function(state) !is.null(state$validation$table),
  record = function(st, x) results_df(x$table))
results_register(
  "two_way", component = "twoway", slot = "core", order = 240, record_always = TRUE,
  record = function(st, tw) list(
    terms = results_df(tw$table),
    cell_means = results_df(tw$cell_means),
    contrasts = results_df(tw$contrasts),
    diagnostics = results_df(tw$assumptions),
    notes = results_notes_df(tw$notes)))

## --- tanda 3 (N20): censored responses with survival methods (ui_tanda3.R) -------
# Its page and report open the results (t3_results_top_ui, t3_report_main_html).
results_register(
  "censored_survival", component = "censored_surv", slot = "core", order = 250,
  record = function(st, cs) list(
    responses = cs$responses, comparisons = cs$comparisons, reference = cs$reference,
    global = cs$global, groups = cs$desc, pairs = cs$pairs))

## --- tanda 5: the complementary analyses (ui_tanda5.R) ---------------------------
# Beside any design, after the one-way results; one entry for the page, the
# report and the tables, one record per analysis.
results_register(
  "complementary", component = "tanda5", slot = "complement", order = 300,
  report = function(st, lang, html_table, pretty, p_html) t5_report_html(st, lang, html_table, p_html),
  all_tables = function(state, lang) t5_tables(state, lang))
results_t5 <- function(part, key, drop = character(0), order) {
  results_register(
    key, component = "tanda5", slot = "core", order = order,
    applies = function(state) !is.null(state$tanda5[[part]]),
    record = function(st, x) record_strip(x[[part]], drop = drop))
}
# the per-unit points of Bland-Altman are the analysed data again
results_t5("agreement", "agreement", drop = "points", order = 310)
results_t5("partial", "partial_correlation", order = 320)
results_t5("partial_full", "partial_correlation_raw", order = 321)
results_t5("friedman", "friedman", order = 330)
results_t5("rank2", "rank_two_way", order = 340)
results_t5("bayes", "bayes_factors", order = 350)

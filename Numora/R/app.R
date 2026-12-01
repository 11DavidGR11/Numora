## ---------------------------------------------------------------------------
## Numora -- R/app.R, entry point. (UTF-8)
##
## Copyright (C) 2026 David Garrido Rodríguez
##
## This program is free software: you can redistribute it and/or modify it under
## the terms of the GNU General Public License as published by the Free Software
## Foundation, either version 3 of the License, or (at your option) any later
## version. It is distributed WITHOUT ANY WARRANTY; without even the implied
## warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU
## General Public License (the LICENSE file) for more details.
## ---------------------------------------------------------------------------
##
## A Shiny application for comparing independent groups: it identifies the
## experimental unit, estimates the chosen effect (mean, trimmed mean or
## rank-based) with its confidence interval, adjusts within hypothesis
## families, decomposes two-factor designs into simple effects and interaction
## contrasts, and checks every estimate against robust and data-handling
## sensitivity analyses.
##
## Run it with "Abrir Numora.bat" or R/run.R (Rscript R/run.R from the Numora
## folder), which check the packages and start the application object this
## file returns. It expects the working directory to be the Numora folder, the
## one above R/, so RStudio's "Run App" button on this file does not start it.
##
## PRIVACY
##   * The data is read from the local disk and processed in memory.
##   * Nothing is uploaded, cached, logged or sent anywhere.
##   * No external service, no telemetry, no analytics, no CDN: Bootstrap comes
##     from the bslib package on disk, and the HTML report is self-contained.
##   * The application installs nothing: missing packages are reported. R/run.R
##     and the launcher offer to download them from CRAN, only on a yes.
##
## This file contains no analysis logic. It wires the six steps together and
## keeps the shared state; everything else lives in the other files of R/.
## ---------------------------------------------------------------------------

source(file.path("R", "deps.R"), encoding = "UTF-8")
check_dependencies()
load_app_sources("R")

library(shiny)

# The files of www/ (the emblem and the folder icon), under www/. The
# application object this file returns, unlike shiny::runApp() on a folder,
# serves no www/ of its own. The page itself needs none of them: the emblem
# and the favicon are drawn inline (R/ui_helpers.R).
shiny::addResourcePath("www", normalizePath("www", winslash = "/"))

# Shiny accepts files of 5 MB by default, with a message in English: an
# analysis record of some 33 000 rows or more could not be reopened (NC-8).
# The files never leave this computer, so the limit only guards the memory.
options(shiny.maxRequestSize = NUMORA_MAX_UPLOAD_MB * 1024^2)

# ggplot2 and the modelling packages are attached because their generics are
# used directly; everything else is called with the package:: prefix.
suppressPackageStartupMessages({
  library(ggplot2)
  library(car)
  library(multcompView)
})

## ---------------------------------------------------------------------------
## Interface
## ---------------------------------------------------------------------------

# BioTracker's theme in Numora's own hue: the two applications are one family
# (same fonts, radii, status colours and structure), BioTracker in teal and
# Numora in blue. The fonts are the system's own, named as a plain stack: the previous font_face() with local()
# sources fell back to a serif face wherever Segoe UI was missing (Linux, some
# Macs). The body text stays a little larger than BioTracker's, which is dense
# on purpose; Numora is read more than it is typed into.
app_theme_bs <- bslib::bs_theme(
  version = 5,
  base_font = "system-ui, -apple-system, 'Segoe UI', Roboto, Arial, sans-serif",
  heading_font = "'Segoe UI Semibold', 'Segoe UI', system-ui, Arial, sans-serif",
  primary = "#1d4ed8",
  secondary = "#475569",
  success = "#15803d",
  # BioTracker's status colours (FA-5, decision 5a of 13-11): grey for
  # information, its amber and its red (they were #0369a1, #b45309 and #be123c).
  info = "#475569",
  warning = "#92400e",
  danger = "#b91c1c",
  "border-radius" = "8px",
  "font-size-base" = "0.95rem"
)

# The steps live in a hidden navset rather than in a navbar. A navbar would draw
# a second row of step names above the progress strip, and the strip is the one
# that also says which steps are done and which cannot be reached yet; two
# navigations for the same six panels only make the reader choose between them.
# Everything the navbar used to carry -- the identity, the theme switch and the
# language -- moves into the bar above.
ui_page <- bslib::page(
  title = APP_NAME,
  theme = app_theme_bs,
  lang = DEFAULT_LANG,

  i18n_head(),
  app_favicon(),
  app_css(),
  busy_bar(),
  shiny::tags$noscript(
    shiny::tags$div(class = "alert alert-warning",
                    "This application needs JavaScript enabled.")
  ),

  app_topbar(DEFAULT_LANG),
  shiny::uiOutput("stepper"),

  shiny::div(
    class = "app-main",
    # Unapplied cleaning changes and discarded results (step_state.R).
    shiny::uiOutput("step_notes"),
    bslib::navset_hidden(
      id = "nav",
      selected = "intro",
      bslib::nav_panel_hidden("intro",    mod_intro_ui("intro")),
      bslib::nav_panel_hidden("data",     mod_data_ui("data")),
      bslib::nav_panel_hidden("vars",     mod_variables_ui("vars")),
      bslib::nav_panel_hidden("filter",   mod_filter_ui("filter")),
      bslib::nav_panel_hidden("analysis", mod_analysis_ui("analysis")),
      bslib::nav_panel_hidden("results",  mod_results_ui("results")),
      bslib::nav_panel_hidden("export",   mod_export_ui("export")),
      # Tanda 3 (N22): power and sample size before the experiment
      bslib::nav_panel_hidden("power",    mod_power_ui("power"))
    )
  ),
  app_credit_css(),
  app_credit(DEFAULT_LANG)
)

# The page, for this computer only (E-1, local_requests.R); to anyone else, 403.
ui <- function(req) if (is_local_request(req)) ui_page else foreign_response()

## ---------------------------------------------------------------------------
## Server
## ---------------------------------------------------------------------------

server <- function(input, output, session) {

  # A WebSocket that does not come from this computer is closed before it is
  # given anything (E-1, local_requests.R).
  if (close_if_foreign(session)) return(invisible(NULL))

  # The single shared state. Every module reads from it and writes to it; no
  # module reaches into another one.
  rv <- shiny::reactiveValues(
    lang           = DEFAULT_LANG,
    raw            = NULL,   # the file as loaded
    data           = NULL,   # what will be analysed (filtered, if a filter is on)
    source_name    = NULL,
    source_hash    = NULL,   # checksum of the loaded file, for the provenance
    manifest       = NULL,   # origin of an Excel for Numora (bx_manifest()), if any
    vars           = NULL,   # the roles the user assigned to the columns
    exclusions     = NULL,   # rows removed manually and by rule
    filter         = NULL,   # the intra-group stability criterion
    filter_summary = NULL,
    results        = NULL,   # the finished analysis state
    current_plots  = NULL,
    run_error      = NULL,
    goto           = NULL,   # step requested by a "continue" button
    clean_pending  = NULL,   # cleaning changes not applied yet (mod_filter.R)
    results_stale  = NULL    # why the last results were discarded (step_state.R)
  )

  ## --- language -------------------------------------------------------------
  shiny::observeEvent(input$lang, {
    rv$lang <- input$lang
    # Static labels are swapped in the browser so that no control loses the
    # value the user has already entered.
    session$sendCustomMessage("setLang", input$lang)
  }, ignoreInit = FALSE)

  shiny::observeEvent(input$app_cite, shiny::showModal(app_cite_modal(rv$lang)), ignoreInit = TRUE)

  ## --- steps ----------------------------------------------------------------
  mod_data_server("data", rv)
  mod_variables_server("vars", rv)
  mod_filter_server("filter", rv)
  mod_analysis_server("analysis", rv)
  mod_results_server("results", rv)
  mod_export_server("export", rv)
  mod_power_server("power", rv)  # Tanda 3 (N22)

  # Results computed for another selection are discarded (step_state.R).
  watch_stale_results(input, rv)
  output$step_notes <- shiny::renderUI({
    step_state_notes(rv$clean_pending, rv$results_stale, input$nav, rv$lang)
  })

  # A module never navigates directly; it asks, and the shell moves.
  shiny::observeEvent(rv$goto, {
    shiny::req(rv$goto)
    bslib::nav_select("nav", rv$goto, session = session)
    rv$goto <- NULL
  })

  # The progress strip and the back buttons report the step they want through
  # one input, so they go through exactly the same door as the modules.
  shiny::observeEvent(input$nav_goto, {
    shiny::req(input$nav_goto)
    rv$goto <- input$nav_goto
  })

  ## --- progress strip --------------------------------------------------------
  #
  # "Done" means the step has produced what the next one needs, not that it has
  # been visited: a visited step that left nothing behind is not progress. The
  # cleaning step is optional, and marked as such, so that an untouched one does
  # not read as an outstanding task.
  output$stepper <- shiny::renderUI({
    has_data <- !is.null(rv$raw)
    vars_ok  <- has_data &&
      length(rv$vars$responses %||% character(0)) > 0 &&
      !is.null(rv$vars$group)
    # Committing "remove nothing" is a decision like any other, so pressing
    # Apply is what marks the cleaning step as settled -- as long as nothing
    # was changed there afterwards without applying it.
    cleaned  <- (!is.null(rv$exclusions) || isTRUE(rv$filter$enabled)) &&
      is.null(rv$clean_pending)
    has_res  <- !is.null(rv$results)
    # On the introduction page no step is the current one; the strip still shows
    # the path ahead, and which of it is already open.
    current  <- input$nav %||% "intro"

    steps <- list(
      list(value = "data",     key = "wiz_data",     done = has_data, enabled = TRUE),
      list(value = "vars",     key = "wiz_vars",     done = vars_ok,  enabled = has_data),
      list(value = "filter",   key = "wiz_filter",   done = cleaned,  enabled = vars_ok,
           optional = TRUE),
      list(value = "analysis", key = "wiz_analysis", done = has_res,  enabled = vars_ok),
      list(value = "results",  key = "wiz_results",  done = has_res,  enabled = has_res),
      list(value = "export",   key = "wiz_export",   done = FALSE,    enabled = has_res)
    )
    steps <- lapply(steps, function(s) {
      s$state <- if (identical(s$value, current)) {
        "current"
      } else if (isTRUE(s$done)) "done" else "todo"
      s
    })
    app_stepper(steps, rv$lang)
  })
}

shiny::shinyApp(ui, server)

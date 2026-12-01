## ---------------------------------------------------------------------------
## mod_results.R -- step 5: read the results. (UTF-8)
##
## The page opens on one card per response variable: the estimate with its
## interval, the adjusted p-value with its family, the effect size with its
## interval, the sample size, a neutral sentence of interpretation, the
## diagnostic confidence and -- one click away -- why this analysis was
## selected. The factorial model has a card of its own per response: the
## interaction first, then the effect of the first factor at each level of the
## second. The tabs underneath hold every table in full.
##
## One tab per block, and every tab carries a collapsible explanation of what it
## shows. Warnings travel WITH the results, not in a console nobody reads: the
## dedicated tab is always present, and it says so explicitly when there is
## nothing to warn about.
##
## Every other design (one reactor, paired units, curves, categorical and
## non-linear responses, dose, blocks, linear models) is drawn from its entry
## in the registry of results (results_registry.R), the same entry the report,
## the exported tables and the analysis record read (NC-16).
## ---------------------------------------------------------------------------

mod_results_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::uiOutput(ns("body")),
    ## --- Tanda 5: the complementary analyses (ui_tanda5.R) ---
    t5_results_ui(ns))
}

mod_results_server <- function(id, rv) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    ## --- Tanda 5: the complementary analyses (ui_tanda5.R) ---
    t5_results_server(input, output, session, rv)

    res <- shiny::reactive(rv$results)
    mods <- shiny::reactive(res()$options$modules %||% character(0))
    show_mag <- shiny::reactive(isTRUE(res()$options$show_magnitude))

    ## --- tables ---------------------------------------------------------------
    # Every response is named by its label and unit when the data come from an
    # Excel for Numora (with_response_units, tables.R). On the screen the unit
    # is written for reading ("NmL CH₄ g VS⁻¹", pretty_unit()); the downloaded
    # files keep it plain.
    add_units <- function(tab) {
      with_response_units(tab, res(), rv$lang, pretty = TRUE)
    }
    dt <- function(tab) {
      shiny::req(tab)
      dt_table(add_units(tab))
    }
    plain <- function(expr) {
      shiny::renderTable(expr, striped = TRUE, bordered = TRUE, width = "auto")
    }

    output$desc_tab    <- DT::renderDT(
      dt(table_desc(res()$oneway, rv$lang, source = res())))
    output$valid_tab   <- DT::renderDT(dt(table_validation(res(), rv$lang)))
    output$global_tab  <- DT::renderDT(
      dt(table_global(res()$oneway, rv$lang, show_mag())))
    output$diag_tab    <- DT::renderDT(
      dt(table_diagnostics(res()$oneway, rv$lang)))
    output$robust_tab  <- DT::renderDT(dt(table_robust(res()$oneway, rv$lang)))
    output$posthoc_tab <- DT::renderDT(
      dt(table_posthoc(res()$oneway, rv$lang, show_mag())))
    output$indep_tab   <- DT::renderDT(
      dt(table_independence(res()$independence, rv$lang, source = res())))
    output$twoway_tab  <- DT::renderDT(
      dt(table_twoway(res()$twoway, rv$lang, source = res())))
    output$tw_cells    <- DT::renderDT(
      dt(table_twoway_cells(res()$twoway, rv$lang, source = res())))
    output$tw_contr    <- DT::renderDT(
      dt(table_twoway_contrasts(res()$twoway, rv$lang, source = res())))
    output$sens_tab    <- DT::renderDT(
      dt(table_sensitivity(res()$sensitivity, rv$lang)))
    output$control_tab <- DT::renderDT(dt(table_control(res()$oneway, rv$lang)))
    output$planning_tab <- DT::renderDT(
      dt(table_planning(res()$oneway, rv$lang)))

    output$conf_tab   <- plain(add_units(table_confidence(res()$oneway, rv$lang)))
    output$twoway_asm <- plain(add_units(table_twoway_assumptions(res()$twoway, rv$lang)))
    output$sens_sum   <- plain(add_units(table_sens_summary(res()$sensitivity, rv$lang)))
    output$prov_tab   <- plain(provenance_table(res()$provenance, rv$lang))

    ## --- the other designs, from the registry of results (results_registry.R):
    ## their tables, the selector of their figure and the figure ----------------
    design_plots <- results_screen_server(input, output, session, res, rv, dt,
                                          plain, add_units)

    ## --- correlation between responses (Numora 2.9.0): its table comes from the
    ## registry; the figure shows one pair at a time --------------------------------
    output$cr_plot_controls <- shiny::renderUI({
      cx <- res()$correlation
      shiny::req(cx)
      keys <- paste(cx$Var1, cx$Var2, sep = "\u001f")
      labs <- paste(column_label(res(), cx$Var1, rv$lang), "↔",
                    column_label(res(), cx$Var2, rv$lang))
      sel <- shiny::isolate(input$cr_pair)
      shiny::div(class = "plot-controls",
                 shiny::selectInput(ns("cr_pair"), label = i18n("cr_plot_pair"),
                                    choices = stats::setNames(keys, labs),
                                    selected = if (isTRUE(sel %in% keys)) sel else keys[1],
                                    width = "360px"))
    })
    output$cr_plot <- shiny::renderPlot({
      shiny::req(res()$correlation, input$cr_pair)
      ab <- strsplit(input$cr_pair, "\u001f", fixed = TRUE)[[1]]
      plot_correlation(res()$data, ab[1], ab[2],
                       xlab = column_axis_label(res(), ab[1], rv$lang),
                       ylab = column_axis_label(res(), ab[2], rv$lang))
    }, res = 96)

    ## --- plots ----------------------------------------------------------------
    output$plot_controls <- shiny::renderUI({
      shiny::req(res()$oneway)
      resp <- res()$oneway$responses
      # The labels follow the language: a change of language redraws the
      # selector, and it keeps the response that was chosen.
      sel <- shiny::isolate(input$plot_var)
      if (is.null(sel) || !sel %in% resp) sel <- resp[1]
      # One row instead of three stacked blocks: the controls belong to the
      # figure below them and should not push it off the screen.
      shiny::div(
        class = "plot-controls",
        shiny::selectInput(ns("plot_var"), label = i18n("res_plot_var"),
                           choices = stats::setNames(
                             resp, column_axis_label(res(), resp, rv$lang)),
                           selected = sel,
                           width = "260px"),
        shiny::div(
          class = "plot-toggles",
          shiny::checkboxInput(ns("show_points"),
                               label = i18n("res_plot_points"), value = TRUE),
          # Letters summarise every pair: with only treatment-versus-control
          # comparisons (or pairwise "never") there are none, and the box would
          # do nothing, so the reason is shown instead.
          if (has_letters(res()$oneway)) {
            shiny::checkboxInput(ns("show_letters"),
                                 label = i18n("res_plot_letters"), value = FALSE)
          } else {
            i18n_p(letters_unavailable_key(res()$oneway))
          }
        )
      )
    })
    # Drawn even while the "Plots" tab is closed: its selector names the
    # response of every figure, and without it the export step had no figure
    # to save until that tab had been opened.
    shiny::outputOptions(output, "plot_controls", suspendWhenHidden = FALSE)

    current_result <- shiny::reactive({
      shiny::req(res()$oneway, input$plot_var)
      res()$oneway$results[[input$plot_var]]
    })

    main_plot <- shiny::reactive({
      shiny::req(current_result())
      plot_groups(current_result(),
                  xlab = column_label(res(), current_result()$group, rv$lang),
                  ylab = column_axis_label(res(), input$plot_var, rv$lang),
                  show_points = isTRUE(input$show_points),
                  show_letters = isTRUE(input$show_letters) &&
                    has_letters(res()$oneway),
                  conf = 1 - (res()$oneway$alpha %||% 0.05),
                  lang = rv$lang)
    })

    # The analysed data (after aggregation to experimental units) travels with
    # the results: the interaction plot must show what the model saw.
    inter_plot <- shiny::reactive({
      shiny::req(res()$twoway, input$plot_var)
      v <- res()$vars
      plot_interaction(res()$data, input$plot_var, v$group, v$factor2,
                       xlab = column_label(res(), v$factor2, rv$lang),
                       ylab = column_axis_label(res(), input$plot_var, rv$lang),
                       reference = res()$oneway$reference,
                       colour_lab = column_label(res(), v$group, rv$lang))
    })

    # Each treatment against the control, as a percentage of the control mean.
    control_plot <- shiny::reactive({
      shiny::req(res()$oneway$control, input$plot_var)
      plot_control(res()$oneway, input$plot_var, rv$lang,
                   title = column_axis_label(res(), input$plot_var, rv$lang))
    })

    # The diagnostic figures are reactives rather than expressions inside their
    # outputs, so the copy handed to the export module is the one already drawn
    # on the screen instead of a second, identical build of each figure.
    qq_plot    <- shiny::reactive(plot_qq(current_result(), lang = rv$lang))
    resid_plot <- shiny::reactive(plot_residuals(current_result(), lang = rv$lang))

    output$main_plot  <- shiny::renderPlot(main_plot(), res = 96)
    output$qq_plot    <- shiny::renderPlot(qq_plot(), res = 96)
    output$resid_plot <- shiny::renderPlot(resid_plot(), res = 96)
    output$inter_plot <- shiny::renderPlot(inter_plot(), res = 96)
    output$control_plot <- shiny::renderPlot(control_plot(), res = 96)

    # Published so the export module can download exactly what is on screen:
    # the figure of the design drawn from the registry, or those of the one-way
    # flow.
    shiny::observe({
      drawn <- function(p) tryCatch(p(), error = function(e) NULL)
      for (sec in results_present(res(), "design")) {
        if (!is.null(sec$screen_from)) sec <- .results_env$sections[[sec$screen_from]]
        p <- design_plots[[sec$id]]
        if (is.null(p)) next
        rv$current_plots <- list(groups = drawn(p$plot), label = input[[p$var]])
        return()
      }
      rv$current_plots <- list(
        groups      = drawn(main_plot),
        interaction = drawn(inter_plot),
        control     = drawn(control_plot),
        qq          = drawn(qq_plot),
        residuals   = drawn(resid_plot),
        label       = input$plot_var
      )
    })

    ## --- warnings -------------------------------------------------------------
    all_notes <- shiny::reactive({
      r <- res()
      c(notes_as_text(r$oneway$notes, rv$lang, source = r),
        notes_as_text(r$twoway$notes, rv$lang, source = r),
        notes_as_text(r$sensitivity$notes, rv$lang, source = r))
    })

    output$notes_ui <- shiny::renderUI({
      n <- all_notes()
      shiny::tagList(
        if (!length(n)) {
          note_box(tr("res_no_notes", rv$lang), "ok")
        } else {
          shiny::tags$ul(class = "warning-list",
                         lapply(n, function(x) shiny::tags$li(x)))
        },
        alert_box(res()$issues, rv$lang, source = res())
      )
    })

    ## --- layout ---------------------------------------------------------------
    body_core <- shiny::reactive({  # Tanda 3: shown by output$body, below
      if (is.null(res())) return(note_box(tr("res_empty", rv$lang)))
      r <- res()
      # Every page ends with the correlations (when they ran) and the
      # provenance, after the warnings.
      extra <- c(
        if (!is.null(r$correlation)) list(results_cor_panel(ns, r$correlation_within)),
        if (!is.null(r$provenance)) list(bslib::nav_panel(
          title = i18n("res_provenance"), i18n_p("res_provenance_help"),
          shiny::div(class = "table-scroll", shiny::tableOutput(ns("prov_tab"))))))
      # a design of the registry draws its own page; otherwise the one-way flow
      results_screen_body(r, ns, rv$lang, extra) %||%
        oneway_results_body(r, ns, rv$lang, mods(), show_mag(), extra)
    })

    ## Tanda 3 (N20, N21): the responses with censored values analysed with
    ## survival methods and the pre-tests that chose the method go above the
    ## results of every kind of analysis; the history of the runs, below.
    output$body <- shiny::renderUI({
      r <- res()
      if (is.null(r)) return(body_core())
      shiny::tagList(t3_results_top_ui(r, rv$lang, ns), body_core(),
                     t3_results_bottom_ui(r, rv$lang, ns))
    })
    t3_results_server(output, res, rv)
    ## end of Tanda 3

    shiny::observeEvent(input$go, {
      rv$goto <- "export"
    })
  })
}

#' The panel of the correlations between the responses: the table (from the
#' registry of results) and the figure of one pair.
#' With two treatments or more (`cw`, the correlation within them), that table
#' first and the one of every unit after it, as in the report (decision 8).
results_cor_panel <- function(ns, cw = NULL) {
  tab <- function(id) shiny::div(class = "table-scroll", DT::DTOutput(ns(id)))
  tables <- if (is.null(cw)) list(i18n_p("cr_tab_help"), tab("cr_tab")) else list(
    shiny::h6(class = "section-title", i18n("cr_within_tab")),
    if (all(is.na(cw$Pearson))) i18n_p("cr_within_few") else list(i18n_p(correlation_within_help(cw)), tab("cr_within_tab")),
    shiny::h6(class = "section-title", i18n("cr_all_tab")),
    note_box(i18n("cr_all_caveat"), "warning"), i18n_p("cr_tab_help"), tab("cr_tab"))
  bslib::nav_panel(title = i18n("cr_tab"), tables,
                   shiny::uiOutput(ns("cr_plot_controls")),
                   shiny::div(class = "plot-frame",
                              shiny::plotOutput(ns("cr_plot"), height = "360px")))
}

#' The page of the one-way flow: the comparison of groups, the factorial model
#' and the sensitivity analysis, with their cards above the tabs. `m` are the
#' modules that ran; `extra` the panels after the warnings (correlations,
#' provenance).
oneway_results_body <- function(r, ns, lang, m, show_mag, extra = list()) {
  has_oneway <- !is.null(r$oneway)
  has_primary <- has_oneway && "oneway" %in% m
  has_posthoc <- !is.null(r$oneway$posthoc)
  has_twoway <- !is.null(r$twoway) && !is.null(r$twoway$table)
  section <- function(key) shiny::h6(class = "section-title", i18n(key))
  scroll <- function(x) shiny::div(class = "table-scroll", x)

  panels <- list()

  if (has_primary) {
    panels <- c(panels, list(bslib::nav_panel(
      title = i18n("res_global"),
      explain_group(c("estimand", "global_test", "multiplicity",
                      "effect_size", "permutation", "confidence"), lang),
      scroll(DT::DTOutput(ns("global_tab"))),
      section("res_confidence"),
      scroll(shiny::tableOutput(ns("conf_tab")))
    )))

    panels <- c(panels, list(bslib::nav_panel(
      title = i18n("res_posthoc"),
      explain_group(c("posthoc", "letters"), lang),
      if (has_posthoc) {
        scroll(DT::DTOutput(ns("posthoc_tab")))
      } else {
        note_box(tr("res_no_posthoc", lang))
      })))

    # Each treatment against the control, and what the next trial would
    # need: shown whenever the analysis compared means.
    ct <- r$oneway$control
    if (!is.null(ct) || !is.null(r$oneway$planning)) {
      panels <- c(panels, list(bslib::nav_panel(
        title = i18n("res_control"),
        explain_group(c("control", "pct_change", "equivalence", "planning",
                        "small_n"), lang),
        if (!is.null(ct)) {
          shiny::tagList(
            shiny::p(class = "text-muted small",
                     tr("res_control_help", lang, level = ct$Control[1])),
            scroll(DT::DTOutput(ns("control_tab"))))
        } else {
          note_box(tr("res_control_none", lang))
        },
        if (!is.null(r$oneway$planning)) shiny::tagList(
          section("res_planning"),
          shiny::p(class = "text-muted small",
                   tr("res_planning_help", lang, power = round(100 * MDE_POWER))),
          scroll(DT::DTOutput(ns("planning_tab"))))
      )))
    }
  }

  if (has_oneway && "desc" %in% m) {
    panels <- c(panels, list(bslib::nav_panel(
      title = i18n("res_desc"),
      explain_group(c("descriptives", "letters"), lang),
      scroll(DT::DTOutput(ns("desc_tab"))))))
  }

  # The validation controls set aside from the comparisons (N10): what
  # they look like, with no test, to be read against the protocol.
  has_validation <- !is.null(r$validation$table) &&
    nrow(r$validation$table) > 0
  if (has_validation) {
    panels <- c(panels, list(bslib::nav_panel(
      title = i18n("res_validation"),
      i18n_p("res_validation_intro"),
      scroll(DT::DTOutput(ns("valid_tab"))))))
  }

  if (has_oneway && ("diag" %in% m || has_primary)) {
    panels <- c(panels, list(bslib::nav_panel(
      title = i18n("res_diag"),
      explain_group(c("unit", "assumptions", "independence",
                      "diagnostics_plot"), lang),
      section("res_diag_dist"),
      scroll(DT::DTOutput(ns("diag_tab"))),
      if (has_primary) shiny::tagList(
        section("res_robust"),
        scroll(DT::DTOutput(ns("robust_tab")))
      ),
      if (!is.null(r$independence)) shiny::tagList(
        section("res_indep"),
        scroll(DT::DTOutput(ns("indep_tab")))
      ),
      section("res_diagplot"),
      shiny::fluidRow(
        shiny::column(6, shiny::div(class = "plot-frame",
                                    shiny::plotOutput(ns("qq_plot"),
                                                      height = "260px"))),
        shiny::column(6, shiny::div(class = "plot-frame",
                                    shiny::plotOutput(ns("resid_plot"),
                                                      height = "260px")))
      ))))
  }

  if (has_oneway) {
    panels <- c(panels, list(bslib::nav_panel(
      title = i18n("res_plots"),
      explain_group(c("plot_groups",
                      if (!is.null(r$twoway)) "plot_interaction"), lang),
      shiny::uiOutput(ns("plot_controls")),
      shiny::div(class = "plot-frame",
                 shiny::plotOutput(ns("main_plot"), height = "420px")),
      if (!is.null(r$oneway$control)) shiny::tagList(
        section("res_control"),
        shiny::div(class = "plot-frame",
                   shiny::plotOutput(ns("control_plot"), height = "280px"))
      ),
      if (!is.null(r$twoway)) shiny::tagList(
        section("res_interaction"),
        shiny::div(class = "plot-frame",
                   shiny::plotOutput(ns("inter_plot"), height = "360px"))
      ))))
  }

  if (has_twoway) {
    panels <- c(panels, list(bslib::nav_panel(
      title = i18n("res_twoway"),
      explain_group("twoway", lang),
      scroll(DT::DTOutput(ns("twoway_tab"))),
      section("res_tw_cells"),
      scroll(DT::DTOutput(ns("tw_cells"))),
      section("res_tw_contrasts"),
      i18n_p("res_tw_contrasts_help"),
      scroll(DT::DTOutput(ns("tw_contr"))),
      section("res_diag"),
      scroll(shiny::tableOutput(ns("twoway_asm"))))))
  }

  if (!is.null(r$sensitivity) && !is.null(r$sensitivity$long)) {
    panels <- c(panels, list(bslib::nav_panel(
      title = i18n("res_sens"),
      explain_group(c("sensitivity", "exclusions", "permutation"), lang),
      scroll(shiny::tableOutput(ns("sens_sum"))),
      section("res_sens_detail"),
      scroll(DT::DTOutput(ns("sens_tab"))))))
  }

  # The warnings, then the correlations and the provenance.
  panels <- c(panels, list(bslib::nav_panel(
    title = i18n("res_notes"),
    shiny::uiOutput(ns("notes_ui")))), extra)

  # The headline goes above the tabs, not inside one of them: the first
  # question a results page has to answer is what was estimated, and
  # answering it should not require choosing a tab first.
  # With four units or fewer in a group (or in a cell of the factorial
  # model), the reader is told before the first p-value how to weigh it
  # (Wasserstein et al., 2019).
  # The factorial model has its own cards, shown whenever it ran. When the
  # one-way comparison ran too, its cards follow: the factorial model is
  # the analysis of the design, the one-way comparison pools the levels of
  # the second factor (val_oneway_pools_factor2 says so).
  headline <- if (has_primary || has_twoway) {
    shiny::tagList(
      shiny::h6(class = "section-title", i18n("res_summary")),
      if ((has_primary && small_n_results(r$oneway)) ||
          (has_twoway && small_n_twoway(r$twoway))) {
        note_box(tr("note_small_n_ci_first", lang), "info")
      },
      # what was done with the validation controls, before any result
      if (length(r$validation$levels) &&
          (r$validation$status %||% "none") %in% c("out", "in_family")) {
        note_box(tr(paste0("val_validation_", r$validation$status), lang,
                    levels = paste(r$validation$levels, collapse = ", ")),
                 "info")
      },
      if (has_twoway) shiny::tagList(
        shiny::HTML(twoway_cards_html(r$twoway, lang, source = r,
                                      pretty_units = TRUE)),
        i18n_p("res_summary_tw_help")
      ),
      if (has_primary) shiny::tagList(
        shiny::HTML(result_cards_html(r$oneway, lang, show_mag,
                                      source = r, pretty_units = TRUE)),
        i18n_p("res_summary_help")
      )
    )
  }

  shiny::tagList(
    headline,
    do.call(bslib::navset_card_tab, panels),
    step_nav(ns("go"), back_target = "analysis")
  )
}

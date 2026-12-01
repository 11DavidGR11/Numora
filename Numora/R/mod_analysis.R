## ---------------------------------------------------------------------------
## mod_analysis.R -- step 4: the question, the options, and the run. (UTF-8)
##
## Nothing is computed until the user presses the button: moving a slider must
## never silently start five thousand permutations. The validation is re-run on
## the data that will actually be analysed -- after the QC exclusions, and after
## technical replicates have been averaged into experimental units -- and a
## blocking error prevents the run instead of producing a broken table.
##
## The choices asked for here are the ones only the analyst can make: the
## TARGET ESTIMAND (what "different" means for this question) and the ROLE of
## each response in the hypothesis families. Everything else -- which test, how
## many diagnostics, which sensitivity analyses -- follows from those and from
## the data, and is explained in the results.
## ---------------------------------------------------------------------------

ANALYSIS_MODULES <- c("desc", "diag", "oneway", "twoway", "cor")

mod_analysis_ui <- function(id) {
  ns <- shiny::NS(id)

  # The panel reads in the order of the decisions: the question first, then
  # what to compute and the fine settings, folded because their defaults
  # rarely need changing, and the button within reach. What will run is
  # always stated above the button, folded or not.
  bslib::layout_sidebar(
    fillable = FALSE,
    sidebar = bslib::sidebar(
      width = 380,
      title = i18n("an_title"),

      i18n("an_question", tag = "h6"),

      shiny::radioButtons(
        ns("estimand"), label = labelled("an_estimand", "an_estimand_help"),
        choiceNames = list(
          shiny::tagList(i18n("estimand_mean", tag = "strong"),
                         i18n_p("estimand_mean_sub")),
          shiny::tagList(i18n("estimand_trimmed", tag = "strong"),
                         i18n_p("estimand_trimmed_sub")),
          shiny::tagList(i18n("estimand_rank", tag = "strong"),
                         i18n_p("estimand_rank_sub"))),
        choiceValues = ESTIMANDS,
        selected = "mean"),

      # the same units before and after: the change as a ratio (3.1.0)
      shiny::uiOutput(ns("paired_log_ui")),

      ## --- Tanda 2b (N19): options of ANCOVA / regression (ui_tanda2b.R) --
      shiny::uiOutput(ns("t2b_ui")),
      ## --- end of tanda 2b -------------------------------------------------
      # tanda 2a: the curves over time with the modified Gompertz (ui_tanda2a.R)
      shiny::uiOutput(ns("t2a_an_ui")),

      shiny::uiOutput(ns("roles_ui")),

      # The reference level and the family of comparisons: every contrast reads
      # treatment - control, and the control family asks the usual question of
      # a trial with a control (k - 1 comparisons instead of every pair).
      shiny::uiOutput(ns("reference_ui")),
      shiny::radioButtons(
        ns("comparisons"),
        label = labelled("an_comparisons", "an_comparisons_help"),
        choiceNames = list(i18n("an_comp_all"), i18n("an_comp_control")),
        choiceValues = COMPARISON_MODES,
        selected = "all"),
      shiny::conditionalPanel(
        condition = paste0("input['", ns("comparisons"), "'] == 'control'"),
        shiny::checkboxInput(ns("tost"),
                             label = labelled("an_tost", "an_tost_help"),
                             value = FALSE),
        shiny::conditionalPanel(
          condition = paste0("input['", ns("tost"), "']"),
          shiny::numericInput(ns("tost_margin"), label = i18n("an_tost_margin"),
                              value = TOST_MARGIN_DEFAULT, min = 1, max = 50,
                              step = 1)
        )
      ),

      bslib::accordion(
        id = ns("more"),
        open = FALSE,
        multiple = TRUE,

        bslib::accordion_panel(
          title = i18n("an_modules"),
          value = "modules",
          shiny::checkboxGroupInput(
            ns("modules"), label = NULL,
            choiceNames = list(
              shiny::tagList(i18n("an_desc", tag = "strong"),
                             i18n_p("an_desc_sub")),
              shiny::tagList(i18n("an_diag", tag = "strong"),
                             i18n_p("an_diag_sub")),
              shiny::tagList(i18n("an_oneway", tag = "strong"),
                             i18n_p("an_oneway_sub")),
              shiny::tagList(i18n("an_twoway", tag = "strong"),
                             i18n_p("an_twoway_sub")),
              shiny::tagList(i18n("an_cor", tag = "strong"),
                             i18n_p("an_cor_sub"))
            ),
            choiceValues = ANALYSIS_MODULES,
            selected = c("desc", "diag", "oneway"))
        ),

        bslib::accordion_panel(
          title = i18n("an_advanced"),
          value = "advanced",

          shiny::sliderInput(ns("alpha"),
                             label = labelled("an_alpha", "an_alpha_help"),
                             min = 0.01, max = 0.10, value = 0.05, step = 0.01),

          shiny::selectInput(
            ns("adjust_conf"),
            label = labelled("an_adjust_conf", "an_padjust_help"),
            choices = NULL),
          shiny::selectInput(
            ns("adjust_expl"),
            label = labelled("an_adjust_expl", "an_padjust_help"),
            choices = NULL),

          shiny::radioButtons(
            ns("pairwise"), label = labelled("an_pairwise", "an_pairwise_help"),
            choiceNames = list(i18n("an_pairwise_always"),
                               i18n("an_pairwise_omnibus"),
                               i18n("an_pairwise_never")),
            choiceValues = PAIRWISE_MODES,
            selected = "always"),

          shiny::checkboxInput(ns("magnitude"),
                               label = labelled("an_magnitude",
                                                "an_magnitude_help"),
                               value = FALSE),

          shiny::checkboxInput(ns("perm_on"),
                               label = labelled("an_perm", "an_nperm_help"),
                               value = TRUE),
          shiny::conditionalPanel(
            condition = paste0("input['", ns("perm_on"), "']"),
            # No thousands separator: "4999", not "4,999" in either language.
            shiny::sliderInput(ns("n_perm"), label = i18n("an_nperm"),
                               min = 999, max = 9999, value = 4999, step = 1000,
                               sep = "")
          ),
          shiny::numericInput(ns("seed"),
                              label = labelled("an_seed", "an_seed_help"),
                              value = 1234, min = 1, step = 1)
        ),

        ## --- Tanda 5: the complementary analyses (ui_tanda5.R) ---
        t5_analysis_ui(ns)
      ),

      shiny::uiOutput(ns("modules_line")),
      shiny::actionButton(ns("run"), label = i18n("an_run"),
                          class = "btn btn-primary btn-lg w-100")
    ),

    shiny::uiOutput(ns("body"))
  )
}

#' The adjustment methods offered, with translated labels.
adjust_choices <- function(lang) {
  methods <- c("holm", "BH", "bonferroni", "none")
  stats::setNames(methods, c(tr("an_padj_holm", lang), tr("an_padj_bh", lang),
                             tr("an_padj_bonf", lang), tr("an_padj_none", lang)))
}

mod_analysis_server <- function(id, rv) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    ## --- Numora tanda 4: an analysis reopened from its record (reopen.R) -----
    # The options on screen take the values of the reopened run. It runs after
    # the proposals below (lower priority), which would otherwise win.
    taker <- reopen_taker()
    restored <- function(name) {
      reopen_take(taker, shiny::isolate(rv$restore), "inputs", name)
    }
    shiny::observeEvent(rv$restore, {
      inp <- rv$restore$inputs
      shiny::req(inp)
      shiny::updateRadioButtons(session, "estimand", selected = inp$estimand)
      shiny::updateRadioButtons(session, "comparisons", selected = inp$comparisons)
      shiny::updateCheckboxInput(session, "tost", value = inp$tost)
      shiny::updateNumericInput(session, "tost_margin", value = inp$tost_margin)
      shiny::updateCheckboxGroupInput(session, "modules", selected = inp$modules)
      shiny::updateSliderInput(session, "alpha", value = inp$alpha)
      shiny::updateSelectInput(session, "adjust_conf", selected = inp$adjust_conf)
      shiny::updateSelectInput(session, "adjust_expl", selected = inp$adjust_expl)
      shiny::updateRadioButtons(session, "pairwise", selected = inp$pairwise)
      shiny::updateCheckboxInput(session, "magnitude", value = inp$magnitude)
      shiny::updateCheckboxInput(session, "perm_on", value = inp$perm_on)
      if (!is.null(inp$n_perm)) shiny::updateSliderInput(session, "n_perm", value = inp$n_perm)
      shiny::updateNumericInput(session, "seed", value = inp$seed)
    }, priority = -10)
    ## --- end of the reopened analysis ------------------------------------------

    # Labels that are translated server-side are refreshed with the language.
    shiny::observe({
      ch <- adjust_choices(rv$lang)
      shiny::updateSelectInput(
        session, "adjust_conf", choices = ch,
        selected = keep_or_default(shiny::isolate(input$adjust_conf), ch, "holm"))
      shiny::updateSelectInput(
        session, "adjust_expl", choices = ch,
        selected = keep_or_default(shiny::isolate(input$adjust_expl), ch, "BH"))
    })

    ## --- Tanda 5: the complementary analyses (ui_tanda5.R) ---
    t5_analysis_server(input, output, session, rv)

    ## --- hypothesis families ---------------------------------------------------
    #
    # One role per response. Every response starts as primary: guessing which
    # one the analyst cares most about would be inventing the design.
    output$roles_ui <- shiny::renderUI({
      resp <- rv$vars$responses %||% character(0)
      shiny::req(length(resp) > 0)
      choices <- stats::setNames(FAMILY_ROLES,
                                 tr_vec(paste0("role_", FAMILY_ROLES), rv$lang))
      shiny::tagList(
        shiny::tags$label(class = "control-label",
                          labelled("an_roles", "an_roles_help")),
        lapply(seq_along(resp), function(i) {
          id <- paste0("role_", i)
          shiny::selectInput(
            ns(id), label = column_axis_label(rv$manifest, resp[i], rv$lang),
            choices = choices,
            selected = keep_or_default(restored(id) %||% shiny::isolate(input[[id]]),
                                       FAMILY_ROLES, "primary"))
        }),
        # What each role means, in full: the help marker is too short for it.
        shiny::tags$details(
          class = "small mb-3",
          shiny::tags$summary(tr("role_def_title", rv$lang)),
          shiny::tags$dl(
            class = "mt-2 mb-0",
            lapply(FAMILY_ROLES, function(r) shiny::tagList(
              shiny::tags$dt(tr(paste0("role_", r), rv$lang)),
              shiny::tags$dd(class = "mb-2", tr(paste0("role_def_", r), rv$lang)))),
            shiny::tags$dt(tr("role_def_rule_title", rv$lang)),
            shiny::tags$dd(class = "mb-0", tr("role_def_rule", rv$lang))))
      )
    })

    roles <- shiny::reactive({
      resp <- rv$vars$responses %||% character(0)
      stats::setNames(vapply(seq_along(resp), function(i) {
        input[[paste0("role_", i)]] %||% "primary"
      }, character(1)), resp)
    })

    ## --- reference level ------------------------------------------------------
    #
    # The level every contrast is measured from. The default is the one declared
    # in the trial manifest, when there is one; otherwise a level whose name
    # looks like a control; otherwise the first level -- and the hint under the
    # selector says which of the three it was.
    group_levels <- shiny::reactive({
      shiny::req(rv$data, rv$vars$group)
      levels(droplevels(as_ordered_factor(analysis_data()[[rv$vars$group]])))
    })

    # With the same units under every condition (3.0.0) a level named like a
    # baseline ("antes", "pre", "t0") comes first: each change reads
    # "after - before".
    reference_default <- shiny::reactive({
      if (is_paired()) return(paired_reference_default(group_levels(), rv$manifest))
      default_reference(group_levels(), rv$manifest)
    })

    ## --- Tanda 2b (N19): the options of ANCOVA and regression --------------
    output$t2b_ui <- shiny::renderUI({
      shiny::req(rv$vars)
      t2b_analysis_controls(session$ns, rv$vars, input, rv$lang)
    })
    ## --- end of tanda 2b ---------------------------------------------------

    output$paired_log_ui <- shiny::renderUI({
      shiny::req(is_paired())
      shiny::checkboxInput(ns("paired_log"),
                           label = labelled("pa_an_log", "pa_an_log_help"),
                           value = isTRUE(restored("paired_log") %||%
                                            shiny::isolate(input$paired_log)))
    })

    ## --- tanda 2a: the form of the curves over time ---------------------------
    output$t2a_an_ui <- shiny::renderUI({
      shiny::req(is_curves())
      t2a_curve_model_ui(ns, restored("curve_model") %||% shiny::isolate(input$curve_model),
                         restored("gz_zero_pct") %||% shiny::isolate(input$gz_zero_pct) %||%
                           GZ_ZERO_PCT_DEFAULT)
    })
    ## --- end tanda 2a ----------------------------------------------------------

    output$reference_ui <- shiny::renderUI({
      lv <- group_levels()
      shiny::req(length(lv) > 1)
      def <- reference_default()
      shiny::tagList(
        shiny::selectInput(
          ns("reference"), label = labelled("an_reference", "an_reference_help"),
          choices = lv,
          selected = keep_or_default(restored("reference") %||%
                                       shiny::isolate(input$reference), lv,
                                     def$level)),
        shiny::p(class = "small text-muted",
                 tr(paste0("an_reference_", def$source), rv$lang)),
        if (length(def$positive)) {
          shiny::p(class = "small text-muted",
                   tr("an_reference_positive", rv$lang,
                      levels = paste(def$positive, collapse = ", ")))
        },
        if (length(def$no_inoculum) && !is_paired()) {
          shiny::p(class = "small text-muted",
                   tr("an_reference_no_inoculum", rv$lang,
                      levels = paste(def$no_inoculum, collapse = ", ")))
        },
        validation_controls_ui(lv, def)
      )
    })

    # The validation controls (N10): with three groups or more, the levels to
    # set aside from the comparisons, the positive controls of the data ticked
    # by default. Whether the selector is shown is asked of a reactive, because
    # an empty selection (nothing set aside) and a selector never drawn (the
    # engine takes the positive controls) both read NULL. The drawing and the
    # run read the same reactive: a render no longer writes state the run
    # depends on (NC-15).
    validation_shown <- shiny::reactive({
      if (is.null(rv$data) || is.null(rv$vars$group)) return(FALSE)
      length(group_levels()) >= 3 && !is_paired() && !is_curves()
    })
    validation_controls_ui <- function(lv, def) {
      if (!isTRUE(validation_shown())) return(NULL)
      prev <- restored("validation") %||% shiny::isolate(validation_sel())
      sel <- if (is.null(prev)) def$validation else intersect(prev, lv)
      shiny::tagList(
        shiny::checkboxGroupInput(
          ns("validation"),
          label = labelled("an_validation", "an_validation_help"),
          choices = lv, selected = sel, inline = TRUE),
        shiny::conditionalPanel(
          condition = paste0("input['", ns("validation"), "'] && input['",
                             ns("validation"), "'].length > 0"),
          shiny::checkboxInput(ns("validation_in_family"),
                               label = i18n("an_validation_include"),
                               value = isTRUE(restored("validation_in_family") %||%
                                                shiny::isolate(input$validation_in_family))))
      )
    }
    # The selection is kept when the selector is redrawn (a new language,
    # another reference), also when nothing is ticked.
    validation_sel <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$validation, {
      validation_sel(input$validation %||% character(0))
    }, ignoreInit = TRUE, ignoreNULL = FALSE)

    # A control that is known (declared, by its role, or by its name) makes the
    # comparisons against it the natural default. The proposal is made once
    # per default, so a choice the user made afterwards is not overwritten.
    proposed <- NULL
    shiny::observe({
      def <- reference_default()
      key <- paste(def$source, def$level)
      if (identical(key, proposed)) return(NULL)
      proposed <<- key
      shiny::updateRadioButtons(
        session, "comparisons",
        selected = if (def$source %in% c("name", "culture")) "control"
                   else "all")
    })

    ## --- the experimental unit and the data that will be analysed ------------
    # The rows kept in cleaning, with the identifier filled down when the user
    # asked for it in step 2 (following the order of the loaded file).
    unit_rows <- shiny::reactive({
      shiny::req(rv$data)
      with_id_fill(rv$data, rv$vars, rv$raw)
    })

    unit <- shiny::reactive({
      shiny::req(rv$data, rv$vars)
      v <- rv$vars
      structure <- detect_unit_structure(unit_rows(), v$id_col,
                                         c(v$group, v$factor2), v$order_col,
                                         taken_columns(v))
      decision <- unit_decision(structure, v$unit_class)
      list(structure = structure, class = v$unit_class, decision = decision)
    })

    to_units <- function(df) {
      if (is.null(df)) return(NULL)
      prepare_analysis_data(df, rv$vars, unit()$decision)
    }

    is_reactor <- shiny::reactive(identical(unit()$decision$action, "single_unit"))
    is_paired <- shiny::reactive(identical(unit()$decision$action, "paired"))
    is_curves <- shiny::reactive(identical(unit()$decision$action, "curves"))
    curves_axis <- shiny::reactive({
      shiny::req(is_curves())
      curves_time(analysis_data(), rv$vars$group, rv$vars$id_col,
                  unit()$structure$time_cols, rv$vars$order_col)
    })
    reactor_axis <- shiny::reactive({
      shiny::req(is_reactor())
      reactor_time(analysis_data(), rv$vars$group,
                   unit()$structure$time_cols, rv$vars$order_col)
    })

    analysis_data <- shiny::reactive({
      shiny::req(rv$data)
      u <- unit()
      if (identical(u$decision$action, "block")) return(rv$data)
      to_units(unit_rows())
    })

    ## --- the analyses run by default ------------------------------------------
    #
    # With a second factor the default is the two-way model, not the one-way
    # comparison that would pool its levels; the one-way comparison stays the
    # default when the data do not allow the two-way model, and the analysis
    # says that the levels are pooled (default_modules(),
    # factor2_pooling_issues()). As with the comparisons, the proposal is made
    # once per situation, so a choice the user made afterwards is kept.
    twoway_ok <- shiny::reactive({
      shiny::req(rv$data, rv$vars)
      twoway_feasible(analysis_data(), rv$vars)
    })
    modules_proposed <- NULL
    shiny::observe({
      ok <- twoway_ok()
      key <- paste(rv$vars$factor2 %||% "", ok)
      if (identical(key, modules_proposed)) return(NULL)
      modules_proposed <<- key
      shiny::updateCheckboxGroupInput(
        session, "modules",
        selected = default_modules(shiny::isolate(analysis_data()),
                                   shiny::isolate(rv$vars)))
    })

    # What will run, stated above the button: the list of analyses is folded.
    output$modules_line <- shiny::renderUI({
      mods <- intersect(ANALYSIS_MODULES, input$modules %||% character(0))
      shiny::p(class = "small text-muted mt-3 mb-2",
               tr("an_modules_line", rv$lang,
                  mods = if (length(mods)) {
                    paste(tr_vec(paste0("an_", mods), rv$lang), collapse = " · ")
                  } else "-"))
    })

    ## --- validation of what is about to be run -------------------------------
    # analysis_prerun_issues() (pipeline.R): the same checks run in BioTracker
    issues <- shiny::reactive({
      shiny::req(rv$data, rv$vars)
      analysis_prerun_issues(rv$data, rv$vars, unit(), analysis_data(),
                             modules = input$modules %||% character(0),
                             estimand = input$estimand %||% "mean",
                             paired_log = isTRUE(input$paired_log))
    })

    ## --- run -----------------------------------------------------------------
    attempts <- shiny::reactiveVal(NULL)  # Tanda 3 (N21): history of the runs
    shiny::observeEvent(input$run, {
      shiny::req(rv$data, rv$vars)
      if (has_errors(issues())) return(NULL)

      v <- rv$vars
      mods <- input$modules %||% character(0)
      alpha <- input$alpha %||% 0.05
      n_perm <- if ("oneway" %in% mods && isTRUE(input$perm_on)) {
        input$n_perm %||% 4999
      } else 0
      seed <- input$seed %||% 1234
      estimand <- input$estimand %||% "mean"
      adjust <- c(confirmatory = input$adjust_conf %||% "holm",
                  exploratory = input$adjust_expl %||% "BH")
      pairwise <- input$pairwise %||% "always"
      role_of <- roles()
      comparisons <- input$comparisons %||% "all"
      reference <- input$reference
      if (!length(reference) || !nzchar(reference)) {
        reference <- reference_default()$level
      }

      options <- analysis_options(
        alpha = alpha, estimand = estimand, n_perm = n_perm, seed = seed,
        adjust = as.list(adjust), roles = as.list(role_of),
        pairwise = pairwise, show_magnitude = isTRUE(input$magnitude),
        modules = mods, reference_level = reference, comparisons = comparisons,
        tost = identical(comparisons, "control") && isTRUE(input$tost),
        tost_margin = tost_margin_value(input$tost_margin),
        # NULL (selector not shown) lets the engine take the positive controls
        validation = if (isTRUE(validation_shown())) {
          input$validation %||% character(0)
        } else if (isTRUE(is_curves()) && length(reference_default()$no_inoculum)) {
          # the curves have no selector: what the hint under the reference says
          default_validation(group_levels(), rv$manifest, input$reference)
        },
        validation_in_family = length(input$validation) > 0 &&
          isTRUE(input$validation_in_family),
        paired_scale = if (is_paired() && isTRUE(input$paired_log)) "log" else "diff",
        ## Tanda 2b (N19): NULL (left out) unless one of its analyses runs
        t2b = if (t2b_active(v)) t2b_options(input),
        # tanda 2a: only when asked for, so the options stay as they were
        curve_model = if (is_curves() && identical(input$curve_model, "gompertz")) "gompertz",
        # with the Gompertz, the threshold of «does not produce» (NB-6)
        gz_zero_pct = if (is_curves() && identical(input$curve_model, "gompertz")) {
          gz_zero_pct_of(input$gz_zero_pct)
        })
      ## --- Tanda 5: the complementary analyses (ui_tanda5.R) ---
      options$t5 <- t5_options_from_input(input)

      # The computation itself lives in run_analysis(), outside the module, so
      # the automated tests exercise exactly what this button runs.
      args <- list(data = rv$data, vars = v, options = options, raw = rv$raw,
                   filter = rv$filter, exclusions = rv$exclusions,
                   filter_summary = rv$filter_summary,
                   source_name = rv$source_name,
                   source_hash = rv$source_hash, issues = issues())
      # Numora tanda 4: what the record needs to reopen this run (reopen.R)
      reopen <- reopen_inputs(rv, options, issues())

      # Large data, or the bootstrap of many pairs (NB-6), run in another R
      # process, and the page keeps answering (analysis_background.R, NC-7);
      # the button waits until it is back, and «Cancelar» ends it (NB-7).
      if (use_background(rv$data, vars = v, options = options)) {
        background_job(list(data = rv$data, reopen = reopen))
        rv$run_error <- NULL
        shiny::updateActionButton(session, "run", disabled = TRUE)
        analysis_task$invoke(args)
        return(invisible(NULL))
      }

      shiny::withProgress(message = tr("an_running", rv$lang), value = 0, {
        result <- tryCatch(
          do.call(run_analysis, c(args, list(progress = function(frac, label) {
            shiny::setProgress(frac, detail = tr(label, rv$lang))
          }))),
          error = function(e) e)
        analysis_done(result, reopen)
      })
    })

    # The end of a run, here or in the other process: an error is kept as the
    # condition (an issue of Numora is said in the language of the page,
    # error_text(), NC-11); a result enters the history and opens Results.
    analysis_done <- function(result, reopen) {
      if (inherits(result, "error")) {
        rv$run_error <- result
        return(invisible(NULL))
      }
      ## Tanda 3 (N21): every run enters the history of the session
      rec <- record_attempt(result, attempts())
      attempts(rec$history)
      result <- rec$state
      ## end of Tanda 3
      rv$run_error <- NULL
      result$reopen <- reopen
      rv$results <- result
      rv$goto <- "results"
    }

    # The run in another R process (NC-7). The job remembers the data it was
    # started on: if they changed meanwhile, its result is no longer theirs and
    # is dropped.
    background_job <- shiny::reactiveVal(NULL)
    # where the run leaves cancel(), which ends the other process (NB-7)
    background_handle <- new.env()
    analysis_task <- shiny::ExtendedTask$new(function(args) {
      run_analysis_background(args, handle = background_handle)
    })
    shiny::observeEvent(input$cancel_background, {
      if (is.function(background_handle$cancel)) background_handle$cancel()
    })
    # a page closed while it runs does not leave the process running
    session$onSessionEnded(function() {
      if (is.function(background_handle$cancel)) background_handle$cancel()
    })
    shiny::observeEvent(analysis_task$status(), {
      if (!analysis_task$status() %in% c("success", "error")) return(NULL)
      job <- background_job()
      background_job(NULL)
      background_handle$cancel <- NULL
      shiny::updateActionButton(session, "run", disabled = FALSE)
      result <- tryCatch(analysis_task$result(), error = function(e) e)
      if (inherits(result, "numora_cancelled")) {
        shiny::showNotification(tr("an_background_cancelled", rv$lang), type = "message")
        return(NULL)
      }
      if (is.null(job) || !identical(job$data, rv$data)) return(NULL)
      analysis_done(result, job$reopen)
    })

    ## --- body -----------------------------------------------------------------
    #
    # The figures the analysis is about to run on. Pressing Run without them is
    # pressing a button blind: how many experimental units survived the cleaning
    # step, and how small the smallest group has become, decide how much
    # information the results will carry.
    output$shape <- shiny::renderUI({
      shiny::req(rv$data, rv$vars$group)
      v <- rv$vars
      d <- analysis_data()
      # tanda 2a: categorical and count responses, a dose fitted with a curve
      if (is_categorical_mode(v) || is_nonlinear_dose_mode(v)) return(t2a_shape_ui(d, v, rv$lang))
      if (isTRUE(v$dose)) {
        counts <- as.integer(table(d[[v$group]]))
        return(shiny::tagList(
          stat_row(
            stat_tile("ov_responses", length(v$responses), tone = "accent"),
            stat_tile("ds_tbl_dose", length(counts)),
            stat_tile("tbl_units", nrow(d)),
            stat_tile("tbl_nmin", min(counts), tone = if (min(counts) < 2) "warn" else "ok")),
          note_box(tr("ds_an_note", rv$lang), "info")))
      }
      if (!is.null(v$block)) {
        nb <- length(unique(stats::na.omit(as.character(d[[v$block]]))))
        cells <- table(d[[v$group]], d[[v$block]])
        return(shiny::tagList(
          stat_row(
            stat_tile("ov_responses", length(v$responses), tone = "accent"),
            stat_tile("tbl_groups", nrow(cells)),
            stat_tile("bk_tbl_blocks", nb),
            stat_tile("bk_tbl_min_cell", min(cells),
                      tone = if (min(cells) < 2) "warn" else "ok")),
          note_box(tr("bk_an_note", rv$lang), "info")))
      }
      if (is_paired()) {
        idc <- v$id_col
        k <- length(unique(stats::na.omit(as.character(d[[v$group]]))))
        ids <- unique(stats::na.omit(as.character(d[[idc]])))
        per_id <- tapply(as.character(d[[v$group]]), as.character(d[[idc]]),
                         function(x) length(unique(stats::na.omit(x))))
        complete <- sum(per_id == k, na.rm = TRUE)
        return(shiny::tagList(
          stat_row(
            stat_tile("ov_responses", length(v$responses), tone = "accent"),
            stat_tile("pa_tile_conditions", k),
            stat_tile("pa_tile_units", length(ids)),
            stat_tile("pa_tile_complete", complete,
                      tone = if (complete < PAIRED_MIN_N) "warn" else "ok",
                      hint = tr("pa_tile_complete_hint", rv$lang, n = PAIRED_MIN_N))),
          note_box(tr("pa_an_note", rv$lang), "info")))
      }
      if (is_curves()) {
        per <- curves_units_per_group(d, v$group, v$id_col)
        k <- if (length(per)) min(per) else 0L
        return(shiny::tagList(
          stat_row(
            stat_tile("ov_responses", length(v$responses), tone = "accent"),
            stat_tile("pa_tile_conditions", length(per)),
            stat_tile("cu_tile_units", k,
                      tone = if (k < CURVES_MIN_UNITS) "warn" else "ok",
                      hint = tr("cu_tile_units_hint", rv$lang, n = CURVES_MIN_UNITS)),
            stat_tile("cu_tile_points", nrow(d))),
          note_box(tr("cu_an_note", rv$lang), "info")))
      }
      if (is_reactor()) {
        counts <- as.integer(table(d[[v$group]]))
        n_min <- if (length(counts)) min(counts) else 0L
        return(shiny::tagList(
          stat_row(
            stat_tile("ov_responses", length(v$responses), tone = "accent"),
            stat_tile("rx_tile_stages", length(counts)),
            stat_tile("rx_tile_samplings", nrow(d)),
            stat_tile("rx_tile_min", n_min,
                      tone = if (n_min < REACTOR_MIN_N) "warn" else "ok",
                      hint = tr("rx_tile_min_hint", rv$lang, n = REACTOR_MIN_N))),
          note_box(tr("rx_an_note", rv$lang), "info")))
      }
      g <- as_ordered_factor(d[[v$group]])
      counts <- as.integer(table(g))
      counts <- counts[counts > 0]
      n_min <- if (length(counts)) min(counts) else 0L
      n_max <- if (length(counts)) max(counts) else 0L
      tier <- size_tier(n_min)

      shiny::tagList(
        stat_row(
          stat_tile("ov_responses", length(v$responses), tone = "accent"),
          stat_tile("tbl_groups", nlevels(droplevels(g))),
          stat_tile("tbl_units", nrow(d)),
          stat_tile("tbl_nmin", n_min,
                    tone = if (n_min < 5) "warn" else if (n_min < 15) "neutral"
                           else "ok",
                    hint = tr(paste0("tier_", tier), rv$lang))
        ),
        if (n_min > 0 && n_max / n_min >= 4) {
          note_box(tr("note_imbalance_high", rv$lang), "warning")
        },
        if (tier %in% c("insufficient", "very_small")) {
          note_box(tr("note_small_sample", rv$lang), "warning")
        },
        if (n_min > 0 && n_min <= SMALL_N_MAX) {
          note_box(tr("note_small_n_ci_first", rv$lang), "info")
        }
      )
    })

    output$unit_card <- shiny::renderUI({
      u <- unit()
      st <- u$structure
      body <- unit_status_text(st, rv$lang)
      tone <- switch(u$decision$action, block = "error", warn = ,
                     declared = "warning", aggregate = , single_unit = ,
                     paired = , curves = "info",
                     "ok")
      shiny::tagList(
        note_box(body, tone),
        if (!is.null(u$class) && nzchar(u$class)) {
          shiny::p(class = "small text-muted mb-0",
                   tr("unit_classified_as", rv$lang,
                      cls = tr(paste0("unit_class_", u$class), rv$lang)))
        }
      )
    })

    output$body <- shiny::renderUI({
      if (is.null(rv$data)) return(note_box(tr("data_empty", rv$lang)))
      blocked <- has_errors(issues())
      shiny::tagList(
        if (!is.null(background_job())) {
          shiny::tagList(
            note_box(tr("an_running_background", rv$lang), "info"),
            shiny::actionButton(ns("cancel_background"), tr("an_cancel_background", rv$lang),
                                icon = shiny::icon("xmark"), class = "btn-outline-secondary btn-sm"))
        },
        if (!is.null(rv$run_error)) {
          note_box(tr("err_analysis", rv$lang, msg = error_text(rv$run_error, rv$lang)), "error")
        },
        if (isTRUE(rv$filter$enabled)) {
          note_box(tr(switch(rv$filter$role %||% "", qc = "filt_result_qc",
                             endpoint = "filt_result_endpoint", "filt_result_sens"),
                      rv$lang,
                      kept = rv$filter$kept, total = rv$filter$total), "info")
        },
        alert_box(c(issues(), exclusion_issues(rv$exclusions)), rv$lang,
                  source = rv$manifest),
        if (blocked) note_box(tr("an_blocked", rv$lang), "error"),
        if (!is.null(rv$vars$factor2) && isTRUE(twoway_ok()) &&
            "twoway" %in% (input$modules %||% character(0)) &&
            !t2b_active(rv$vars)) {  # tanda 2b: its own note instead
          note_box(tr("an_twoway_default", rv$lang, g = rv$vars$group,
                      f2 = rv$vars$factor2), "info")
        },
        t2b_analysis_note(rv$vars, rv$lang),  # tanda 2b (N19)
        step_card(
          "unit_title", icon = "⚇",
          shiny::uiOutput(ns("unit_card"))
        ),
        step_card(
          "an_summary", icon = "◈",
          shiny::uiOutput(ns("shape")),
          i18n_p("an_summary_help"),
          if (!blocked) note_box(tr("an_ready", rv$lang), "ok")
        ),
        step_card(
          "an_modules", icon = "∑",
          explain_group(c("estimand", "global_test", "multiplicity",
                          "sensitivity", "permutation", "effect_size",
                          "posthoc", "control", "pct_change", "equivalence",
                          "planning", "small_n"), rv$lang)
        ),
        step_nav(NULL, back_target = "filter")
      )
    })
  })
}

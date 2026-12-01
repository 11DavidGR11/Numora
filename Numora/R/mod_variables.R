## ---------------------------------------------------------------------------
## mod_variables.R -- step 2: say what each column is. (UTF-8)
##
## Only columns compatible with each role are offered, and the consequences of
## the choice are shown immediately: the levels of the factor, the number of
## observations per cell and every problem the selection would cause.
##
## The identifier column is where the experimental unit is decided. When an
## identifier repeats, the application shows the pattern and asks the analyst
## to classify it (technical replicate, repeated measurement, biological
## replicate, or an independent unit that reuses a label). Until that is done
## the analysis cannot start: an independent-groups test on repeated rows gives
## a p-value that is too small without looking wrong. The same holds without a
## repeated identifier when a column places the rows in time: the analyst has
## to declare that every row is an independent unit, or, when another column
## follows the same units through that time, choose it as identifier.
##
## A response column holding censored values ("<0,5", "n.d.") is offered,
## marked, and blocked until its values are resolved at the source or
## explicitly declared missing here.
## ---------------------------------------------------------------------------

mod_variables_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    fillable = FALSE,
    sidebar = bslib::sidebar(
      width = 340,
      title = i18n("vars_title"),

      shiny::selectizeInput(
        ns("responses"),
        label = labelled("vars_response", "vars_response_help"),
        choices = NULL, multiple = TRUE,
        options = list(plugins = list("remove_button"))),

      shiny::selectInput(ns("group"),
                         label = labelled("vars_group", "vars_group_help"),
                         choices = NULL),

      # A factor whose levels are numbers can be a dose (Numora 2.9.0).
      shiny::uiOutput(ns("dose_ui")),

      # tanda 2a: the type of the responses (categorical, proportion of
      # trials, counts) and the form of a numeric dose (ui_tanda2a.R).
      shiny::uiOutput(ns("t2a_ui")),

      shiny::selectInput(ns("factor2"),
                         label = labelled("vars_factor2", "vars_factor2_help"),
                         choices = NULL),

      # A block (inoculum, batch, run day) is not a factor of interest: it is
      # taken out of the error (Numora 2.8.0, stats_block.R).
      shiny::selectInput(ns("block"),
                         label = labelled("vars_block", "vars_block_help"),
                         choices = NULL),

      ## --- Tanda 2b (N19): covariates and a third factor (ui_tanda2b.R) ---
      shiny::uiOutput(ns("t2b_ui")),
      shiny::uiOutput(ns("t2b_kind_ui")),
      ## --- end of tanda 2b -------------------------------------------------

      shiny::selectInput(ns("order_col"),
                         label = labelled("vars_order", "vars_order_help"),
                         choices = NULL),

      shiny::selectInput(ns("id_col"),
                         label = labelled("vars_id", "vars_id_help"),
                         choices = NULL),

      shiny::hr(),
      i18n_p("vars_help")
    ),

    shiny::uiOutput(ns("body"))
  )
}

#' The response choices, each column labelled with the problems of its cells.
#'
#' A column with censored values, decimal commas or stray text is still
#' offered -- a column that silently vanished from this list was the problem --
#' but its label says what is wrong with it before it is picked.
#'
#' @return named character vector: the labels as names, the columns as values.
response_choices <- function(df, cols, lang = DEFAULT_LANG) {
  prob <- cell_problems(df[intersect(cols, names(df))])
  # A decimal comma without quotes may have cut these (NB-2, step 1).
  split <- comma_split_columns(df)
  labels <- vapply(cols, function(col) {
    p <- prob[prob$column == col, , drop = FALSE]
    flags <- c(
      if (col %in% split) tr("vars_flag_comma_split", lang),
      if (nrow(p) && p$n_censored > 0) tr("vars_flag_censored", lang, n = p$n_censored),
      if (nrow(p) && p$n_comma > 0) tr("vars_flag_comma", lang, n = p$n_comma),
      if (nrow(p) && p$n_text > 0) tr("vars_flag_text", lang, n = p$n_text))
    if (!length(flags)) return(col)
    paste0(col, " ⚠ ", paste(flags, collapse = "; "))
  }, character(1))
  stats::setNames(cols, labels)
}

#' The sentence that describes a detected unit structure.
unit_status_text <- function(st, lang = DEFAULT_LANG) {
  # One identifier through every condition, with a time that changes: one
  # reactor through its stages (Numora 2.7.0).
  key <- if (identical(st$status, "crossed") &&
             identical(as.integer(st$n_ids %||% 0L), 1L) &&
             length(st$time_cols %||% character(0))) {
    "unit_status_single"
  } else paste0("unit_status_", st$status %||% "no_id")
  tr(key, lang,
     n = st$n_repeated %||% 0, max = st$max_per_id %||% 0,
     cross = st$n_crossing %||% 0,
     ids = paste(st$examples %||% character(0), collapse = ", "),
     cols = paste(st$time_cols %||% character(0), collapse = ", "),
     units = paste(st$unit_cols %||% character(0), collapse = ", "))
}

mod_variables_server <- function(id, rv) {
  shiny::moduleServer(id, function(input, output, session) {

    ## --- populate the selectors from the loaded file -------------------------
    shiny::observeEvent(rv$raw, {
      shiny::req(rv$raw)
      ## --- Tanda 5: a cell corrected in step 1 (mod_editor.R) is not a new
      ## file: the selection is kept ---
      if (editor_is_edited(rv$raw)) return(NULL)
      df <- rv$raw
      none <- stats::setNames("", tr("lbl_none", rv$lang))

      # The QC-state columns of an Excel for Numora are never a response, a
      # factor, an order or an identifier.
      src <- bx_source(df)
      hidden <- bx_hidden_columns(src)
      resp  <- setdiff(response_candidates(df), hidden)
      grp   <- setdiff(group_candidates(df), hidden)
      ord   <- setdiff(order_candidates(df), hidden)

      # An Excel for Numora proposes its unit, its factor and its time
      # (bx_defaults()). Otherwise, times, dates and identifiers are never
      # pre-selected (default_responses(), default_group()).
      prop <- if (!is.null(src)) bx_defaults(df, src)
      # The factor first: the response proposed is never the same column, nor
      # a variable of the design that goes with it (NB-9).
      g0 <- prop$group %||% default_group(df)
      shiny::updateSelectizeInput(
        session, "responses", choices = response_choices(df, resp, rv$lang),
        selected = prop$responses %||% default_responses(df, group = g0),
        server = FALSE)
      shiny::updateSelectInput(session, "group", choices = c(none, grp),
                               selected = g0)
      shiny::updateSelectInput(session, "factor2",
                               choices = c(none, setdiff(grp, prop$group)), selected = "")
      shiny::updateSelectInput(session, "block",
                               choices = c(none, setdiff(grp, prop$group)), selected = "")
      shiny::updateSelectInput(session, "order_col",
                               choices = c(none, ord), selected = prop$order_col %||% "")
      shiny::updateSelectInput(session, "id_col",
                               choices = c(none, setdiff(names(df), hidden)),
                               selected = prop$id_col %||% "")

    })

    ## --- Numora tanda 4: an analysis reopened from its record (reopen.R) -----
    # The selectors show the restored variables (after the defaults above, by
    # priority); the controls drawn later take them once (restored()), and the
    # selection is not published until the selectors show it (hold).
    taker <- reopen_taker()
    hold <- reopen_taker()
    restored <- function(name) {
      reopen_take(taker, shiny::isolate(rv$restore), "vars", name)
    }
    shiny::observeEvent(rv$restore, {
      v <- rv$restore$vars
      shiny::req(v, rv$raw)
      df <- rv$raw
      hidden <- bx_hidden_columns(bx_source(df))
      grp <- setdiff(group_candidates(df), hidden)
      none <- stats::setNames("", tr("lbl_none", rv$lang))
      others <- c(none, setdiff(grp, c(v$group, v$responses)))
      shiny::updateSelectizeInput(session, "responses", selected = v$responses,
                                  server = FALSE)
      shiny::updateSelectInput(session, "group", selected = v$group %||% "")
      shiny::updateSelectInput(session, "factor2", choices = others,
                               selected = v$factor2 %||% "")
      shiny::updateSelectInput(session, "block", choices = others,
                               selected = v$block %||% "")
      shiny::updateSelectInput(session, "order_col", selected = v$order_col %||% "")
      shiny::updateSelectInput(session, "id_col", selected = v$id_col %||% "")
    }, priority = -10)
    ## --- end of the reopened analysis ------------------------------------------

    # The problem labels of the response choices follow the language, and so
    # does the "(none)" entry of the other selectors, which kept the language
    # the file was loaded in. What the user picked is kept.
    shiny::observeEvent(rv$lang, {
      shiny::req(rv$raw)
      df <- rv$raw
      hidden <- bx_hidden_columns(bx_source(df))
      grp <- setdiff(group_candidates(df), hidden)
      shiny::updateSelectizeInput(
        session, "responses",
        choices = response_choices(df, setdiff(response_candidates(df), hidden), rv$lang),
        selected = input$responses %||% character(0), server = FALSE)
      none <- stats::setNames("", tr("lbl_none", rv$lang))
      shiny::updateSelectInput(session, "group", choices = c(none, grp),
                               selected = input$group %||% "")
      shiny::updateSelectInput(session, "factor2",
                               choices = c(none, setdiff(grp, c(input$group, input$responses))),
                               selected = input$factor2 %||% "")
      shiny::updateSelectInput(session, "block",
                               choices = c(none, setdiff(grp, c(input$group, input$responses))),
                               selected = input$block %||% "")
      shiny::updateSelectInput(session, "order_col",
                               choices = c(none, setdiff(order_candidates(df), hidden)),
                               selected = input$order_col %||% "")
      shiny::updateSelectInput(session, "id_col",
                               choices = c(none, setdiff(names(df), hidden)),
                               selected = input$id_col %||% "")
    }, ignoreInit = TRUE)

    # The second factor cannot be the main factor, and neither can be a
    # response: the offered choices are narrowed as soon as one is picked.
    shiny::observeEvent(list(input$group, input$responses), {
      shiny::req(rv$raw)
      none <- stats::setNames("", tr("lbl_none", rv$lang))
      choices <- setdiff(group_candidates(rv$raw),
                         c(input$group, input$responses,
                           bx_hidden_columns(bx_source(rv$raw))))
      keep <- if (isTRUE(input$factor2 %in% choices)) input$factor2 else ""
      shiny::updateSelectInput(session, "factor2",
                               choices = c(none, choices), selected = keep)
      keep_b <- if (isTRUE(input$block %in% choices)) input$block else ""
      shiny::updateSelectInput(session, "block",
                               choices = c(none, choices), selected = keep_b)
    }, ignoreInit = TRUE)

    ## --- a numeric factor can be a dose (Numora 2.9.0) ----------------------------
    dose_ok <- shiny::reactive({
      g <- input$group
      if (is.null(rv$raw) || !nzchar(g %||% "") || !g %in% names(rv$raw)) return(FALSE)
      v <- dose_values(rv$raw[[g]])
      !is.null(v) && length(unique(v)) >= DOSE_MIN_LEVELS
    })
    output$dose_ui <- shiny::renderUI({
      if (!isTRUE(dose_ok())) return(NULL)
      shiny::checkboxInput(session$ns("dose"),
                           label = labelled("vars_dose", "vars_dose_help"),
                           value = isTRUE(restored("dose") %||% shiny::isolate(input$dose)))
    })

    ## --- Tanda 2b (N19): the selectors of covariates and third factor -----
    t2b_vars_server(input, output, session, rv)
    ## --- end of tanda 2b ---------------------------------------------------
    ## --- tanda 2a: the type of the responses and the form of the dose -------
    output$t2a_ui <- shiny::renderUI({
      t2a_vars_ui(session$ns, rv$raw, function(id) shiny::isolate(input[[id]]), rv$lang)
    })
    ## --- end tanda 2a ----------------------------------------------------------

    ## --- publish the selection ----------------------------------------------
    #
    # Writing to the shared state invalidates every step that reads it, so the
    # write only happens when the selection has actually changed. Repopulating
    # the selectors fires their change events several times in a row, and each
    # of those used to re-run the validation, the design table and the whole
    # cleaning page for an identical selection.
    shiny::observe({
      shiny::req(rv$raw)
      pick <- function(x) if (nzchar(x %||% "")) x else NULL
      responses <- input$responses %||% character(0)
      new <- list(
        responses = responses,
        group     = pick(input$group),
        factor2   = pick(input$factor2),
        block     = pick(input$block),
        dose      = isTRUE(input$dose) && isTRUE(dose_ok()),
        order_col = pick(input$order_col),
        id_col    = pick(input$id_col),
        unit_class = pick(input$unit_class),
        # the identifier filled down into the rows without one (merged cells)
        id_fill = isTRUE(input$id_fill) && !is.null(pick(input$id_col)),
        # responses whose censored values the user declared missing
        censored_na = intersect(input$censored_na %||% character(0), responses),
        # responses whose censored values are ranked as a tie below a common
        # limit (stats_censored.R); declaring them missing takes precedence
        censored_rank = setdiff(
          intersect(input$censored_rank %||% character(0), responses),
          c(input$censored_na %||% character(0),
            input$censored_surv %||% character(0)))  # Tanda 3: survival first
      )
      ## Tanda 3 (N20): responses whose censored values go to the survival
      ## methods; declaring them missing takes precedence. The entry exists
      ## only when used, so that the selections of before stay identical.
      cs_sel <- setdiff(intersect(input$censored_surv %||% character(0), responses),
                        input$censored_na %||% character(0))
      if (length(cs_sel)) new$censored_surv <- cs_sel
      ## end of Tanda 3
      ## --- Tanda 2b (N19): covariates, third factor (only when chosen) -----
      new <- t2b_vars_publish(new, input)
      ## --- end of tanda 2b -------------------------------------------------
      new <- t2a_publish(new, input)   # tanda 2a: nothing added by default
      # Numora tanda 4: a reopened analysis keeps its variables until the
      # selectors show them (reopen.R)
      if (reopen_hold_vars(new, shiny::isolate(rv$restore), hold)) return(NULL)
      if (!identical(new, shiny::isolate(rv$vars))) rv$vars <- new
    })

    ## --- the experimental unit ------------------------------------------------
    # Only the columns that define the pattern are watched: clicking a
    # classification must not redraw the radio buttons being clicked. The
    # sampling-order column counts, because it is a time column whatever its
    # name.
    unit_keys <- shiny::reactiveVal(NULL)
    shiny::observe({
      k <- list(id = rv$vars$id_col, group = rv$vars$group,
                factor2 = rv$vars$factor2, order = rv$vars$order_col,
                fill = isTRUE(rv$vars$id_fill), taken = taken_columns(rv$vars))
      if (!identical(k, shiny::isolate(unit_keys()))) unit_keys(k)
    })
    unit_structure <- shiny::reactive({
      shiny::req(rv$raw, unit_keys())
      k <- unit_keys()
      df <- with_id_fill(rv$raw, list(id_fill = k$fill, id_col = k$id,
                                      group = k$group, factor2 = k$factor2))
      detect_unit_structure(df, k$id, c(k$group, k$factor2), k$order, k$taken)
    })

    issues <- shiny::reactive({
      shiny::req(rv$raw, rv$vars)
      v <- rv$vars
      # tanda 2a: categorical, binomial and count responses have checks of
      # their own (stats_categorical.R)
      if (is_categorical_mode(v)) {
        dec <- unit_decision(unit_structure(), v$unit_class)
        return(in_this_step(c(dec$issues, t2a_step2_issues(rv$raw, v, dec$action))))
      }
      ## Tanda 3 (N20): the responses sent to the survival methods are checked
      ## by their own rules, not as numbers (t3_selection_issues())
      if (length(censored_surv_cols(v))) {
        sel <- t3_selection_issues(rv$raw, v, censored_surv_kind(
          v, unit_decision(unit_structure(), v$unit_class)$action, character(0), rv$raw))
        v <- sel$vars
        out <- sel$issues
      } else
      out <- validate_selection(rv$raw, v$responses, v$group, v$order_col,
                                censored_na = v$censored_na,
                                censored_rank = v$censored_rank)
      ## end of Tanda 3
      if (!is.null(v$factor2) && !has_errors(out)) {
        out <- c(out, validate_twoway(rv$raw, v$responses, v$group, v$factor2))
      }
      paired <- identical(unit_decision(unit_structure(), v$unit_class)$action,
                          "paired")
      curves <- identical(unit_decision(unit_structure(), v$unit_class)$action,
                          "curves")
      if (curves && !is.null(v$group) && !has_errors(out)) {
        out <- c(out, validate_curves(rv$raw, v$group, v$id_col, v$factor2,
                                      v$block, time = list(t = 0)))
      } else if (paired && !is.null(v$group) && !has_errors(out)) {
        out <- c(out, validate_paired(rv$raw, v$group, v$factor2, v$block))
      } else if (!is.null(v$block) && !is.null(v$group) && !has_errors(out)) {
        out <- c(out, validate_block(rv$raw, v$group, v$block, v$factor2, v$id_col))
      }
      ## --- Tanda 2b (N19): ANCOVA, regression, three factors ---------------
      if (t2b_active(v) && !is.null(v$group) && !has_errors(out)) {
        out <- c(out, validate_t2b(rv$raw, v,
                                   unit_decision(unit_structure(), v$unit_class)$action))
      }
      ## --- end of tanda 2b -------------------------------------------------
      # Worded for this page: "in step 2" becomes the card or the control.
      # An Excel for Numora whose units are followed over time: how to get
      # one value per unit.
      # tanda 2a: a dose fitted with a curve (stats_nonlinear.R)
      if (!has_errors(out)) out <- c(out, t2a_step2_issues(rv$raw, v, NULL))
      in_this_step(c(unit_decision(unit_structure(), v$unit_class)$issues,
                     bx_unit_hint(bx_source(rv$raw), unit_structure()), out))
    })

    # The classification is asked for only when an identifier repeats, and is
    # forgotten when the identifier column changes: a classification made for
    # one column says nothing about another.
    classified_for <- NULL
    output$unit <- shiny::renderUI({
      st <- unit_structure()
      lang <- rv$lang
      id <- unit_keys()$id %||% ""
      same_id <- identical(classified_for, id)
      keep <- restored("unit_class") %||%   # Numora tanda 4 (reopen.R)
        if (same_id) shiny::isolate(input$unit_class)
      classified_for <<- id
      # Rows without an identifier: the fill-down box, offered while there
      # are such rows or some were filled (unticking it has to stay possible).
      fill_box <- if (isTRUE((st$n_missing_id %||% 0) + (st$n_filled %||% 0) > 0)) {
        shiny::checkboxInput(
          session$ns("id_fill"),
          label = shiny::tagList(
            shiny::tags$strong(tr("unit_fill_down", lang)),
            shiny::tags$div(class = "text-muted small",
                            tr("unit_fill_down_sub", lang))),
          value = isTRUE(restored("id_fill")) ||   # Numora tanda 4 (reopen.R)
            (same_id && isTRUE(shiny::isolate(input$id_fill))),
          width = "100%")
      }
      body <- unit_status_text(st, lang)
      choices <- unit_classes_for(st$status, st)
      tone <- switch(st$status, nested = , nested_time = , crossed = ,
                     no_id_time = , unique_time = ,
                     units_over_time = "warning",
                     unique = if (isTRUE((st$n_missing_id %||% 0) > 0)) {
                       "warning"
                     } else "ok",
                     "info")
      shiny::tagList(
        note_box(body, tone),
        fill_box,
        if (length(choices)) {
          shiny::radioButtons(
            session$ns("unit_class"),
            label = tr(if (st$status %in% c("no_id_time", "unique_time")) {
              "unit_declare"
            } else "unit_classify", lang),
            choiceNames = lapply(choices, function(cl) {
              shiny::tagList(
                shiny::tags$strong(tr(paste0("unit_class_", cl), lang)),
                shiny::tags$div(class = "text-muted small",
                                tr(paste0("unit_class_", cl, "_sub"), lang)))
            }),
            choiceValues = choices,
            selected = keep_or_default(keep, choices, character(0)),
            width = "100%")
        },
        if (st$status %in% c("no_id", "no_id_time")) i18n_p("unit_no_id_help"),
        # Rows that share an identifier within one condition are never counted
        # as separate units: if they really are, this column is not the unit.
        if (st$status == "nested") i18n_p("unit_nested_not_id")
      )
    })

    ## --- censored values in the chosen responses ----------------------------
    # The card is redrawn only when the set of affected columns changes, so
    # that ticking a box does not redraw the boxes being ticked.
    censored_cols <- shiny::reactiveVal(character(0))
    shiny::observe({
      shiny::req(rv$raw)
      resp <- intersect(rv$vars$responses %||% character(0), names(rv$raw))
      prob <- cell_problems(rv$raw[resp])
      cols <- prob$column[prob$n_censored > 0]
      if (!identical(cols, shiny::isolate(censored_cols()))) censored_cols(cols)
    })

    output$censored <- shiny::renderUI({
      cols <- censored_cols()
      # req(length(cols)) let a length of 0 through (0 is "truthy" to req()),
      # and an empty card was drawn for every file without censored values.
      shiny::req(length(cols) > 0)
      lang <- rv$lang
      prob <- cell_problems(shiny::isolate(rv$raw)[cols])
      step_card(
        "cens_title", icon = "<",
        note_box(tr("cens_explain", lang), "warning"),
        # Tanda 3 (N20): survival methods, the recommended option, first
        t3_censored_surv_choice(session$ns, cols, prob, lang,
                                shiny::isolate(input$censored_surv)),
        shiny::checkboxGroupInput(
          session$ns("censored_na"), label = tr("cens_declare", lang),
          choiceNames = lapply(cols, function(col) {
            tr("cens_declare_col", lang, col = col,
               n = prob$n_censored[prob$column == col])
          }),
          choiceValues = cols,
          selected = intersect(restored("censored_na") %||%   # tanda 4 (reopen.R)
                                 shiny::isolate(input$censored_na), cols),
          width = "100%"),
        # A tie below a common detection limit, for the analysis of ranks
        # (Numora 2.4.0, to-do N8; stats_censored.R).
        note_box(tr("cens_rank_explain", lang), "info"),
        shiny::checkboxGroupInput(
          session$ns("censored_rank"), label = tr("cens_rank_declare", lang),
          choiceNames = lapply(cols, function(col) {
            tr("cens_declare_col", lang, col = col,
               n = prob$n_censored[prob$column == col])
          }),
          choiceValues = cols,
          selected = intersect(restored("censored_rank") %||%   # tanda 4 (reopen.R)
                                 shiny::isolate(input$censored_rank), cols),
          width = "100%")
      )
    })

    ## --- the design that results from the selection --------------------------
    design_table <- shiny::reactive({
      shiny::req(rv$raw, rv$vars$group)
      v <- rv$vars
      df <- rv$raw
      g <- as_ordered_factor(df[[v$group]])
      # The factor by its label.
      g_lab <- column_label(rv$manifest, v$group, rv$lang)
      # With an identifier, the units of each cell (RF-53); the rows, beside.
      id <- if (!is.null(design_units(df, v))) {
        x <- trimws(as.character(with_id_fill(df, v)[[v$id_col]]))
        replace(x, !is.na(x) & !nzchar(x), NA)
      }
      if (is.null(v$factor2)) {
        tab <- as.data.frame(table(g), stringsAsFactors = FALSE)
        names(tab) <- c(g_lab, tr("tbl_n", rv$lang))
        if (!is.null(id)) {
          nu <- vapply(split(id, g), function(x) length(unique(x[!is.na(x)])), 1L)
          tab <- stats::setNames(data.frame(tab[[1]], unname(nu), tab[[2]],
                                            stringsAsFactors = FALSE),
                                 c(g_lab, tr("tbl_units", rv$lang), tr("vars_rows", rv$lang)))
        }
        tab
      } else {
        b <- as_ordered_factor(df[[v$factor2]])
        tab <- as.data.frame.matrix(if (is.null(id)) table(g, b) else {
          one <- !is.na(id) & !duplicated(data.frame(g, b, id))
          table(g[one], b[one])
        })
        cbind(stats::setNames(data.frame(rownames(tab),
                                         stringsAsFactors = FALSE), g_lab),
              tab)
      }
    })

    # The shape of the design the current selection produces, as four figures.
    # They are what a reviewer asks for first, and reading them off a cross
    # tabulation takes longer than it should.
    output$shape <- shiny::renderUI({
      shiny::req(rv$raw, rv$vars$group)
      v <- rv$vars
      g <- as_ordered_factor(rv$raw[[v$group]])
      cells <- if (is.null(v$factor2)) {
        as.integer(table(g))
      } else {
        as.integer(table(g, as_ordered_factor(rv$raw[[v$factor2]])))
      }
      cells <- cells[cells > 0]
      n_min <- if (length(cells)) min(cells) else 0L
      # With an identifier the size of the design is its units, not its rows
      # (RF-53 of the review of 13-11-2026); the rows go below, in small print.
      un <- design_units(rv$raw, v)
      if (!is.null(un)) {
        return(stat_row(
          stat_tile("ov_responses", length(v$responses), tone = "accent"),
          stat_tile("ov_levels", nlevels(g)),
          stat_tile("tbl_units", un$n,
                    hint = if (un$rows > un$n) {
                      tr(if (un$each > 0) "vars_rows_each" else "vars_rows_of_units",
                         rv$lang, rows = un$rows, each = un$each)
                    }),
          stat_tile("vars_units_min", un$min, tone = if (un$min < 5) "warn" else "ok")
        ))
      }

      stat_row(
        stat_tile("ov_responses", length(v$responses), tone = "accent"),
        stat_tile("ov_levels", nlevels(g)),
        stat_tile("tbl_n", sum(cells)),
        # Below five observations per cell no assumption test is worth reading,
        # so the smallest cell is the figure that decides how the results of
        # this design will have to be reported.
        stat_tile("tbl_nmin", n_min,
                  tone = if (n_min < 5) "warn" else "ok")
      )
    })

    # The page is drawn once per file (and per language); the parts that follow
    # the selection -- the alerts and the "continue" button -- are outputs of
    # their own. When the whole body depended on issues(), ticking a unit
    # classification changed the issues, the body was drawn again, the radio
    # buttons came back from the cache unticked, the classification was lost
    # and nothing could get past this step (the demo data included). The same
    # happened to the censored-value boxes.
    has_data <- shiny::reactiveVal(FALSE)
    shiny::observe({
      h <- !is.null(rv$raw)
      if (!identical(h, shiny::isolate(has_data()))) has_data(h)
    })
    output$body <- shiny::renderUI({
      if (!has_data()) return(note_box(tr("data_empty", rv$lang)))
      shiny::tagList(
        shiny::uiOutput(session$ns("alerts")),
        shiny::uiOutput(session$ns("fill_down")),
        step_card(
          "unit_title", icon = "⚇",
          shiny::uiOutput(session$ns("unit"))
        ),
        shiny::uiOutput(session$ns("censored")),
        step_card(
          "vars_design", icon = "⊞",
          shiny::uiOutput(session$ns("shape")),
          shiny::div(class = "table-scroll mt-3",
                     shiny::tableOutput(session$ns("design"))),
          shiny::uiOutput(session$ns("design_note"))
        ),
        shiny::uiOutput(session$ns("nav"))
      )
    })
    output$alerts <- shiny::renderUI({
      shiny::req(rv$raw)
      alert_box(issues(), rv$lang, source = rv$manifest)
    })

    ## Rows with values and no condition, from merged cells of Excel (NB-13):
    ## under the warning, a button that fills the condition down, saying how
    ## many rows it will fill. Never done by itself.
    fill_down_col <- shiny::reactive({
      hit <- Filter(function(i) identical(i$key, "val_group_missing_rows"), issues())
      if (length(hit)) hit[[1]]$args$col else NULL
    })
    output$fill_down <- shiny::renderUI({
      shiny::req(rv$raw)
      col <- fill_down_col()
      if (is.null(col)) return(NULL)
      n <- length(editor_fill_down_rows(rv$raw, col))
      if (!n) return(NULL)
      shiny::div(class = "alert app-alert alert-warning d-flex flex-wrap gap-2 align-items-center",
                 shiny::actionButton(session$ns("fill_down_go"),
                                     tr("vars_fill_down", rv$lang, n = n),
                                     class = "btn-outline-secondary btn-sm"),
                 shiny::span(class = "small", tr("vars_fill_down_help", rv$lang, n = n, col = col)))
    })
    shiny::observeEvent(input$fill_down_go, {
      shiny::req(rv$raw)
      col <- fill_down_col()
      shiny::req(col)
      res <- editor_fill_down(rv$raw, col, reason = tr("ed_fill_reason", rv$lang))
      if (!res$n) return(NULL)
      rv$raw <- res$df
      d <- rv$data
      for (cl in res$cells) d <- editor_sync_data(d, res$df, cl$row, cl$column)
      rv$data <- d
      rv$results <- NULL
      rv$editor_reload <- (shiny::isolate(rv$editor_reload) %||% 0) + 1
      shiny::showNotification(tr("ed_fill_done", rv$lang, n = res$n, col = col),
                              type = "message", duration = 6, session = session)
    })
    output$nav <- shiny::renderUI({
      shiny::req(rv$raw)
      step_nav(if (!has_errors(issues())) session$ns("go") else NULL,
               back_target = "data")
    })

    output$design_note <- shiny::renderUI({
      shiny::req(rv$raw, rv$vars$group)
      i18n_p(if (is.null(design_units(rv$raw, rv$vars))) "vars_design_cells"
             else "vars_design_units")
    })
    output$design <- shiny::renderTable({
      design_table()
    }, striped = TRUE, bordered = TRUE, width = "auto", digits = 0)

    shiny::observeEvent(input$go, {
      rv$goto <- "filter"
    })
  })
}

## ---------------------------------------------------------------------------
## mod_filter.R -- step 3: decide which rows enter the analysis. (UTF-8)
##
## Three independent, composable mechanisms:
##
##   1. manual   rows picked one by one in the table
##   2. rules    "remove every row where <column> <operator> <value>"
##   3. filter   the intra-group stability criterion
##
## All of them are off by default. Manual and rule-based exclusions need a
## documented QC reason (instrument failure, contamination, ...): the primary
## analysis keeps every observation unless there is one. The stability filter
## is, by default, a SENSITIVITY analysis -- the primary analysis keeps all the
## data and the filtered comparison is reported next to it -- and it can only
## become a QC exclusion with a reason, and never with the outcome-based MAD
## criterion, which removes values for being extreme.
##
## The consequences are shown BEFORE anything is committed: how many observations survive in every condition, and
## every warning the resulting sample sizes would raise. Nobody should discover
## that a condition was reduced to a single observation only after reading the
## p-value.
##
## Nothing here touches the file on disk. The raw table stays in memory and the
## exclusions travel with the results, so the report can declare them.
## ---------------------------------------------------------------------------

mod_filter_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    fillable = FALSE,
    sidebar = bslib::sidebar(
      width = 380,
      title = i18n("clean_title"),

      bslib::accordion(
        id = ns("sections"),
        open = FALSE,
        multiple = TRUE,

        ## --- exclusion rules -------------------------------------------------
        bslib::accordion_panel(
          title = i18n("clean_rules"),
          value = "rules",
          i18n_p("clean_rules_help"),
          shiny::strong(i18n("clean_rule_lead")),
          shiny::selectInput(ns("rule_col"), label = i18n("clean_rule_column"),
                             choices = NULL),
          shiny::selectInput(ns("rule_op"), label = i18n("clean_rule_op"),
                             choices = NULL),
          shiny::uiOutput(ns("rule_value_ui")),
          shiny::selectInput(ns("rule_reason"),
                             label = labelled("clean_rule_reason",
                                              "clean_reason_help"),
                             choices = NULL),
          shiny::actionButton(ns("rule_add"), label = i18n("clean_rule_add"),
                              class = "btn btn-outline-primary w-100"),
          shiny::div(class = "mt-2",
                     shiny::actionButton(ns("rule_clear"),
                                         label = i18n("clean_rule_clear"),
                                         class = "btn btn-link btn-sm p-0"))
        ),

        ## --- stability filter -------------------------------------------------
        bslib::accordion_panel(
          title = i18n("filt_title"),
          value = "stability",
          i18n_p("filt_intro"),

          shiny::checkboxInput(ns("enabled"), label = i18n("filt_enable"),
                               value = FALSE),

          shiny::conditionalPanel(
            condition = paste0("input['", ns("enabled"), "']"),

            shiny::radioButtons(
              ns("role"), label = labelled("filt_role", "filt_role_help"),
              choiceNames = list(
                shiny::tagList(i18n("filt_role_endpoint", tag = "strong"),
                               i18n_p("filt_role_endpoint_sub")),
                shiny::tagList(i18n("filt_role_sensitivity", tag = "strong"),
                               i18n_p("filt_role_sensitivity_sub")),
                shiny::tagList(i18n("filt_role_qc", tag = "strong"),
                               i18n_p("filt_role_qc_sub"))),
              choiceValues = c("endpoint", "sensitivity", "qc"),
              selected = "endpoint"),

            shiny::conditionalPanel(
              condition = paste0("input['", ns("role"), "'] === 'qc'"),
              shiny::selectInput(ns("filter_reason"),
                                 label = i18n("filt_reason"), choices = NULL)),

            shiny::radioButtons(
              ns("method"), label = i18n("filt_method"),
              choiceNames = list(
                shiny::tagList(i18n("filt_periods", tag = "strong"),
                               i18n_p("filt_periods_sub")),
                shiny::tagList(i18n("filt_bt", tag = "strong"),
                               i18n_p("filt_bt_sub")),
                shiny::tagList(i18n("filt_tail", tag = "strong"),
                               i18n_p("dat_filt_tail_sub")),
                shiny::tagList(i18n("filt_diff", tag = "strong"),
                               i18n_p("dat_filt_diff_sub")),
                shiny::tagList(i18n("filt_mad", tag = "strong"),
                               i18n_p("filt_mad_sub")),
                shiny::tagList(i18n("filt_top", tag = "strong"),
                               i18n_p("filt_top_sub"))),
              choiceValues = c("periods", "bt", "tail", "diff", "mad", "top"),
              selected = "periods"),

            shiny::selectInput(ns("ref"),
                               label = labelled("filt_ref", "filt_ref_help"),
                               choices = NULL),

            shiny::checkboxGroupInput(
              ns("by"), label = labelled("filt_by", "filt_by_help"),
              choices = NULL),

            shiny::conditionalPanel(
              condition = paste0("input['", ns("method"), "'] === 'mad'"),
              shiny::sliderInput(ns("k"), label = i18n("filt_k"),
                                 min = 1, max = 5, value = 2.5, step = 0.1)),

            shiny::conditionalPanel(
              condition = paste0("input['", ns("method"), "'] === 'diff'"),
              shiny::numericInput(ns("threshold"),
                                  label = labelled("filt_threshold",
                                                   "filt_threshold_help"),
                                  value = NA, min = 0)),

            shiny::conditionalPanel(
              condition = paste0("input['", ns("method"), "'] === 'tail'"),
              shiny::numericInput(ns("n_tail"), label = i18n("filt_tail_n"),
                                  value = 5, min = 1, step = 1)),

            # The n largest (or smallest) of each unit (and stage).
            shiny::conditionalPanel(
              condition = paste0("input['", ns("method"), "'] === 'top'"),
              shiny::div(
                class = "d-flex gap-2",
                shiny::numericInput(ns("n_top"), label = i18n("filt_top_n"),
                                    value = 3, min = 1, step = 1),
                shiny::selectInput(ns("top_dir"), label = i18n("filt_top_dir"),
                                   choices = c("max", "min"), selected = "max"))),

            # The criterion of BioTracker (SC-123): X over the whole period,
            # n_min consecutive samplings and a maximum trend.
            shiny::conditionalPanel(
              condition = paste0("input['", ns("method"), "'] === 'periods'"),
              shiny::div(
                class = "d-flex gap-2",
                shiny::numericInput(ns("ss_x"),
                                    label = labelled("filt_ss_x", "filt_ss_x_help"),
                                    value = 2, min = 0, step = 0.5),
                shiny::selectInput(ns("ss_unit"), label = i18n("filt_ss_unit"),
                                   choices = c("%" = "pct"), selected = "pct")),
              shiny::div(
                class = "d-flex gap-2",
                shiny::numericInput(ns("ss_nmin"),
                                    label = labelled("filt_ss_nmin", "filt_ss_nmin_help"),
                                    value = 3, min = 2, step = 1),
                shiny::numericInput(ns("ss_trend"),
                                    label = labelled("filt_ss_trend", "filt_ss_trend_help"),
                                    value = 2, min = 0, step = 0.5))),

            # Which period of each unit: both period criteria.
            shiny::conditionalPanel(
              condition = paste0("['periods', 'bt'].indexOf(input['", ns("method"), "']) >= 0"),
              shiny::selectInput(ns("which"),
                                 label = labelled("filt_which", "filt_which_help"),
                                 choices = c("last", "all", "n"), selected = "last"),
              shiny::conditionalPanel(
                condition = paste0("input['", ns("which"), "'] === 'n'"),
                shiny::numericInput(ns("which_n"), label = i18n("filt_which_n"),
                                    value = 1, min = 1, step = 1))),
            # One value per unit: the period criteria and the n largest.
            shiny::conditionalPanel(
              condition = paste0("['periods', 'bt', 'top'].indexOf(input['", ns("method"), "']) >= 0"),
              shiny::checkboxInput(ns("ss_reduce"),
                                   label = labelled("filt_reduce", "filt_reduce_help"),
                                   value = TRUE))
          )
        )
      ),

      shiny::hr(),
      shiny::actionButton(ns("apply"), label = i18n("clean_apply"),
                          class = "btn btn-primary w-100"),
      shiny::div(class = "mt-2 text-center",
                 shiny::actionButton(ns("reset"), label = i18n("clean_reset"),
                                     class = "btn btn-link btn-sm"))
    ),

    shiny::uiOutput(ns("body"))
  )
}

mod_filter_server <- function(id, rv) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Pending decisions, committed to the shared state only when the user
    # presses Apply. Keeping them local means a half-built rule never silently
    # changes what the analysis would run on.
    local <- shiny::reactiveValues(manual = integer(0), rules = list())

    # The documented QC reasons, offered with an empty first choice so that no
    # reason is ever recorded without the analyst picking it.
    reason_choices <- function(lang) {
      c(stats::setNames("", tr("qc_placeholder", lang)),
        stats::setNames(QC_REASONS, tr_vec(paste0("qc_", QC_REASONS), lang)))
    }
    shiny::observeEvent(rv$lang, {
      for (id in c("rule_reason", "filter_reason", "manual_reason")) {
        shiny::updateSelectInput(session, id, choices = reason_choices(rv$lang),
                                 selected = shiny::isolate(input[[id]]) %||% "")
      }
      shiny::updateSelectInput(
        session, "ss_unit",
        choices = stats::setNames(c("pct", "abs"),
                                  tr_vec(c("filt_ss_unit_pct", "filt_ss_unit_abs"), rv$lang)),
        selected = shiny::isolate(input$ss_unit) %||% "pct")
      shiny::updateSelectInput(
        session, "which",
        choices = stats::setNames(c("last", "all", "n"),
                                  tr_vec(c("filt_which_last", "filt_which_all", "filt_which_nth"), rv$lang)),
        selected = shiny::isolate(input$which) %||% "last")
      shiny::updateSelectInput(
        session, "top_dir",
        choices = stats::setNames(c("max", "min"), tr_vec(c("filt_top_max", "filt_top_min"), rv$lang)),
        selected = shiny::isolate(input$top_dir) %||% "max")
    })

    # The columns of an Excel for Numora the period criteria use: the marks
    # of BioTracker (steady state and its period) and the stage, in either
    # language. NULL for a column the table does not have.
    bt_cols <- shiny::reactive({
      nm <- names(rv$raw %||% list())
      pick <- function(key) {
        hit <- intersect(vapply(BX_COLUMNS, function(l) l[[key]], ""), nm)
        if (length(hit)) hit[1]
      }
      list(steady = pick("steady"), period = pick("period"), stage = pick("stage"))
    })

    # The settings of the criterion in use, as filter_stable() takes them.
    filter_args <- function() {
      m <- input$method %||% "periods"
      bc <- bt_cols()
      trend <- input$ss_trend
      list(method = m,
           threshold = if (identical(m, "periods")) input$ss_x else input$threshold,
           k = input$k %||% 2.5, n_tail = input$n_tail %||% 5,
           thr_unit = input$ss_unit %||% "pct",
           n_min = max(2, round(input$ss_nmin %||% 3)),
           max_trend = if (is.numeric(trend) && isTRUE(trend >= 0)) trend else NA_real_,
           which = input$which %||% "last",
           which_n = max(1, round(input$which_n %||% 1)),
           steady_col = bc$steady, period_col = bc$period,
           stage_col = if (m %in% c("periods", "bt", "top")) bc$stage,
           reduce = m %in% c("periods", "bt", "top") && !isFALSE(input$ss_reduce),
           reduce_cols = rv$vars$responses,
           n_top = max(1, round(input$n_top %||% 3)),
           top_dir = if (identical(input$top_dir, "min")) "min" else "max")
    }

    ## --- react to a new file or a new variable selection ---------------------
    shiny::observeEvent(rv$raw, {
      ## --- Tanda 5: a corrected cell (mod_editor.R) keeps the cleaning ---
      if (editor_is_edited(rv$raw)) return(NULL)
      local$manual <- integer(0)
      local$rules <- list()
      # Numora tanda 4: a reopened analysis keeps its exclusions (reopen.R)
      ex <- shiny::isolate(rv$restore)$exclusions
      if (!is.null(ex)) {
        local$manual <- as.integer(ex$manual %||% integer(0))
        local$rules <- ex$rules %||% list()
        shiny::updateSelectInput(session, "manual_reason",
                                 selected = ex$manual_reason %||% "")
      }
    })

    ## --- Numora 1.2.0: a reopened analysis shows the stability filter it
    ## applied in the controls of this step (reopen.R) -------------------------
    # Up to 1.1.0 the filter was restored and used, but its controls showed
    # their defaults: pressing Apply again would have replaced it. After the
    # observers that propose the defaults (lower priority).
    shiny::observeEvent(list(rv$restore, rv$vars), {
      f <- shiny::isolate(rv$filter)
      shiny::req(shiny::isolate(rv$restore), isTRUE(f$enabled))
      restore_filter_controls(session, f, rv$vars)
    }, priority = -10)

    shiny::observeEvent(list(rv$raw, rv$vars), {
      shiny::req(rv$raw, rv$vars)
      v <- rv$vars
      resp <- v$responses
      if (!length(resp)) return()
      by_choices <- unique(c(v$group, v$factor2))

      shiny::updateSelectInput(
        session, "rule_col", choices = names(rv$raw),
        selected = keep_or_default(shiny::isolate(input$rule_col),
                                   names(rv$raw), resp[1]))
      shiny::updateSelectInput(
        session, "ref", choices = resp,
        selected = keep_or_default(shiny::isolate(input$ref), resp))
      shiny::updateCheckboxGroupInput(session, "by", choices = by_choices,
                                      selected = by_choices)
    })

    # The operators offered depend on what the column holds.
    shiny::observeEvent(input$rule_col, {
      shiny::req(rv$raw, input$rule_col %in% names(rv$raw))
      ops <- rule_ops_for(rv$raw[[input$rule_col]])
      shiny::updateSelectInput(
        session, "rule_op",
        choices = stats::setNames(ops, tr_vec(paste0("op_", ops), rv$lang)),
        selected = keep_or_default(shiny::isolate(input$rule_op), ops))
    })

    # The value control depends on the operator: none, one number, two numbers,
    # or a multiple selection of levels.
    output$rule_value_ui <- shiny::renderUI({
      shiny::req(rv$raw, input$rule_col %in% names(rv$raw), input$rule_op)
      x <- rv$raw[[input$rule_col]]
      arity <- rule_arity(input$rule_op)

      if (arity == 0L) return(NULL)

      if (input$rule_op %in% RULE_OPS_CATEGORICAL) {
        levels_x <- levels(as_ordered_factor(x))
        return(shiny::selectizeInput(
          ns("rule_value"), label = i18n("clean_rule_value"),
          choices = levels_x, multiple = TRUE,
          options = list(plugins = list("remove_button"))))
      }

      num <- as_numeric_response(x)
      mid <- suppressWarnings(stats::median(num, na.rm = TRUE))
      if (!is.finite(mid)) mid <- 0
      step <- signif(max(abs(mid), 1) / 100, 2)

      shiny::tagList(
        shiny::numericInput(ns("rule_value"), label = i18n("clean_rule_value"),
                            value = signif(mid, 4), step = step),
        if (arity == 2L) {
          shiny::numericInput(ns("rule_value2"),
                              label = i18n("clean_rule_value2"),
                              value = signif(mid, 4), step = step)
        }
      )
    })

    # This output lives inside a collapsible accordion panel. Shiny suspends
    # outputs it believes are hidden, and it does not notice when a Bootstrap
    # collapse opens, so the control would stay empty until something else
    # forced a redraw.
    shiny::outputOptions(output, "rule_value_ui", suspendWhenHidden = FALSE)

    # There is deliberately no suggested "diff" threshold. A threshold chosen
    # because it keeps some share of the data is invented, not justified: it
    # has to come from the instrument, the assay validation or known process
    # behaviour, so the field starts empty and the filter cannot run until the
    # analyst fills it in.

    ## --- building the pending exclusion set ---------------------------------
    shiny::observeEvent(input$rule_add, {
      shiny::req(rv$raw, input$rule_col, input$rule_op)
      arity <- rule_arity(input$rule_op)

      value <- if (arity == 0L) {
        NULL
      } else if (arity == 2L) {
        c(input$rule_value, input$rule_value2)
      } else {
        input$rule_value
      }
      if (arity > 0L && (!length(value) || anyNA(value))) return(NULL)
      if (!valid_reason(input$rule_reason)) {
        shiny::showNotification(tr("clean_reason_required", rv$lang),
                                type = "warning")
        return(NULL)
      }

      rule <- list(column = input$rule_col, op = input$rule_op, value = value,
                   reason = input$rule_reason)
      described <- rule_text(rule, rv$lang)
      already <- vapply(local$rules, function(r) rule_text(r, rv$lang),
                        character(1))
      if (described %in% already) {
        shiny::showNotification(tr("clean_rule_dup", rv$lang), type = "warning")
        return(NULL)
      }
      local$rules <- c(local$rules, list(rule))
    })

    shiny::observeEvent(input$rule_clear, local$rules <- list())

    shiny::observeEvent(input$rule_drop, {
      sel <- input$rules_tab_rows_selected
      shiny::req(length(sel) > 0)
      local$rules <- local$rules[-sel]
    })

    shiny::observeEvent(input$manual_exclude, {
      sel <- input$rows_tab_rows_selected
      shiny::req(length(sel) > 0)
      local$manual <- sort(union(local$manual, sel))
    })

    shiny::observeEvent(input$manual_include, {
      sel <- input$rows_tab_rows_selected
      shiny::req(length(sel) > 0)
      local$manual <- sort(setdiff(local$manual, sel))
    })

    shiny::observeEvent(input$manual_restore, local$manual <- integer(0))

    shiny::observeEvent(input$reset, {
      local$manual <- integer(0)
      local$rules <- list()
      shiny::updateCheckboxInput(session, "enabled", value = FALSE)
      if (!is.null(rv$raw)) {
        rv$data <- rv$raw
        rv$filter <- list(enabled = FALSE)
        rv$exclusions <- NULL
        rv$filter_summary <- NULL
        rv$results <- NULL
      }
    })

    ## --- what the pending decisions would produce ---------------------------
    rule_counts <- shiny::reactive({
      shiny::req(rv$raw)
      apply_rules(rv$raw, local$rules)$per_rule
    })

    # Everything except the stability filter.
    pre_filtered <- shiny::reactive({
      shiny::req(rv$raw)
      rv$raw[surviving_rows(rv$raw, local$manual, local$rules), , drop = FALSE]
    })

    threshold_ok <- shiny::reactive({
      thr <- if (identical(input$method, "periods")) input$ss_x else input$threshold
      !isTRUE(input$method %in% c("diff", "periods")) ||
        (is.numeric(thr) && isTRUE(thr > 0))
    })

    # The marks of BioTracker need the columns of an Excel for Numora.
    bt_ok <- shiny::reactive({
      !identical(input$method, "bt") || !is.null(bt_cols()$steady)
    })

    filter_ready <- shiny::reactive({
      isTRUE(input$enabled) && nzchar(input$ref %||% "") &&
        length(input$by) > 0 && threshold_ok() && bt_ok()
    })

    # The filter removes rows from the PRIMARY analysis only when it is a QC
    # exclusion; as a sensitivity analysis it leaves the primary data intact.
    filter_is_qc <- shiny::reactive({
      filter_ready() && isTRUE(input$role %in% c("qc", "endpoint"))
    })

    # The experimental unit "tail" and "diff" follow: the identifier of step 2,
    # when some unit has several rows in its condition. With one row per unit
    # the rows are the units, and the criterion runs over each condition.
    # The identifiers are those of the analysis: filled down when step 2 asks
    # for it (merged cells), and the rows without one belong to no unit.
    filter_unit <- shiny::reactive({
      id <- rv$vars$id_col
      if (is.null(id) || !id %in% names(rv$raw)) return(NULL)
      ur <- with_id_fill(rv$raw, rv$vars, rv$raw)
      cols <- c(intersect(input$by, names(ur)), id)
      key <- do.call(paste, c(lapply(cols, function(b) as.character(ur[[b]])),
                              list(sep = "\r")))
      if (anyDuplicated(key[!missing_id(ur, id)])) id else NULL
    })

    # The unit only matters to the criteria that follow a unit through time.
    unit_used <- function() {
      if (isTRUE(input$method %in% c("tail", "diff", "periods", "bt", "top"))) filter_unit() else NULL
    }

    # The rows the criterion runs on, with an identifier column: the
    # identifier filled down when step 2 asks for it (in the order of the
    # loaded file), and the rows without one left out, as
    # prepare_analysis_data() leaves them out of the analysis: they belong to
    # no unit, and the last rows of a condition must not be rows that will
    # not be analysed. Without an identifier column, the rows as they are.
    unit_rows <- function(d) {
      id <- rv$vars$id_col
      if (is.null(d) || is.null(id) || !id %in% names(d)) return(d)
      d <- with_id_fill(d, rv$vars, rv$raw)
      d[!missing_id(d, id), , drop = FALSE]
    }

    # The rows kept are returned as they were loaded (the identifier is filled
    # again by the analysis, from the loaded file).
    apply_filter <- function(d) {
      ud <- unit_rows(d)
      if (!nrow(ud)) return(ud)
      kept <- do.call(filter_stable,
                      c(list(ud, input$ref, input$by,
                             order_col = rv$vars$order_col, unit = unit_used()),
                        filter_args()))$data
      if (anyDuplicated(rownames(d))) return(kept)
      out <- d[match(rownames(kept), rownames(d)), , drop = FALSE]
      # The means of the steady state, when each unit is reduced to them.
      if (isTRUE(filter_args()$reduce)) {
        for (cc in intersect(rv$vars$responses, names(kept))) out[[cc]] <- kept[[cc]]
      }
      out
    }

    # The final candidate, after all three mechanisms.
    candidate <- shiny::reactive({
      d <- pre_filtered()
      if (!filter_is_qc() || !nrow(d)) return(d)
      apply_filter(d)
    })

    # What the sensitivity-only filter would keep, for the preview.
    sensitivity_candidate <- shiny::reactive({
      d <- pre_filtered()
      if (!filter_ready() || filter_is_qc() || !nrow(d)) return(NULL)
      apply_filter(d)
    })

    grouping <- shiny::reactive({
      unique(c(rv$vars$group, rv$vars$factor2))
    })

    summary_tab <- shiny::reactive({
      shiny::req(rv$raw)
      exclusion_summary(rv$raw, candidate(), grouping())
    })

    ## --- what is on screen against what was applied ---------------------------
    # The filter as Apply would store it (rv$filter, without the counts). With
    # a unit, `by` ends with it (as saved records have always had it) and
    # `unit` names it; the sensitivity run of pipeline.R reads both
    # (filter_as_applied(): the condition is `by` without the unit), so it
    # runs the filter exactly as apply_filter() below does.
    pending_filter <- function() {
      if (!filter_ready()) return(list(enabled = FALSE))
      u <- unit_used()
      a <- filter_args()
      list(enabled = TRUE, role = input$role,
           reason = if (identical(input$role, "qc")) input$filter_reason,
           method = input$method, ref = input$ref,
           by = unique(c(input$by, u)), unit = u,
           threshold = a$threshold, k = input$k, n_tail = input$n_tail,
           thr_unit = a$thr_unit, n_min = a$n_min, max_trend = a$max_trend,
           which = a$which, which_n = a$which_n, steady_col = a$steady_col,
           period_col = a$period_col, stage_col = a$stage_col,
           reduce = a$reduce, reduce_cols = if (a$reduce) a$reduce_cols,
           n_top = if (identical(input$method, "top")) a$n_top,
           top_dir = if (identical(input$method, "top")) a$top_dir)
    }

    # Leaving the step through the progress strip or the back button applies
    # nothing, and used to lose a pending exclusion without a word. The
    # decisions on screen and the applied ones are compared in the same form;
    # when they differ the step is not "done", and the analysis says so.
    unapplied <- shiny::reactive({
      if (is.null(rv$raw)) return(FALSE)
      ex <- rv$exclusions
      !identical(
        list(exclusion_signature(local$manual, input$manual_reason, local$rules),
             filter_signature(pending_filter())),
        list(exclusion_signature(ex$manual, ex$manual_reason, ex$rules),
             filter_signature(rv$filter)))
    })

    # Shared with the shell: NULL, or the rows the analysis uses now and would
    # use with the pending changes.
    shiny::observe({
      pending <- if (isTRUE(tryCatch(unapplied(), error = function(e) FALSE))) {
        list(now = nrow(rv$data %||% rv$raw),
             after = tryCatch(nrow(candidate()), error = function(e) NA_integer_),
             total = nrow(rv$raw))
      }
      if (!identical(pending, shiny::isolate(rv$clean_pending))) {
        rv$clean_pending <- pending
      }
    })

    issues <- shiny::reactive({
      out <- list()
      if (isTRUE(unapplied())) {
        out <- c(out, list(issue("info", "dat_clean_unapplied",
                                 now = nrow(rv$data %||% rv$raw),
                                 total = nrow(rv$raw))))
      }
      if (isTRUE(input$enabled) && isTRUE(input$method %in% c("tail", "diff", "periods", "bt", "top"))) {
        id <- rv$vars$id_col
        out <- c(out, list(
          if (!is.null(filter_unit())) {
            issue("info", "dat_filter_unit_on", unit = id)
          } else if (!is.null(id) && id %in% names(rv$raw)) {
            issue("info", "dat_filter_unit_single", unit = id)
          } else {
            issue("warning", "dat_filter_unit_none")
          }))
      }
      if (length(local$manual) && !valid_reason(input$manual_reason)) {
        out <- c(out, list(issue("error", "val_manual_reason_missing",
                                 n = length(local$manual))))
      }
      if (isTRUE(input$enabled)) {
        if (!threshold_ok()) {
          out <- c(out, list(issue("error", "val_filter_threshold_missing")))
        }
        if (!bt_ok()) {
          out <- c(out, list(issue("error", "val_filter_bt_missing")))
        }
        if (isTRUE(input$method %in% c("periods", "bt", "top"))) {
          st <- bt_cols()$stage
          out <- c(out, Filter(Negate(is.null), list(
            issue(if (isFALSE(input$ss_reduce)) "warning" else "info",
                  if (isFALSE(input$ss_reduce)) "dat_filter_reduce_off" else "dat_filter_reduce_on"),
            if (!is.null(st)) issue("info", "dat_filter_period_stage", stage = st),
            if (is.null(rv$vars$order_col) && identical(input$method, "periods"))
              issue("warning", "dat_filter_period_no_time"))))
        }
        # The value of each unit is its steady state, its last samplings or a
        # declared sustained maximum (the n largest): a criterion that keeps
        # rows for their closeness to their neighbours (diff) or to the median
        # (MAD) is not an endpoint.
        if (identical(input$role, "endpoint") &&
            !isTRUE(input$method %in% c("periods", "bt", "tail", "top"))) {
          out <- c(out, list(issue("error", "val_filter_endpoint_method")))
        }
        # The n largest choose values by their size: the value of each unit
        # goes up and compares maxima. Declared, and decided before the p.
        if (identical(input$role, "endpoint") && identical(input$method, "top")) {
          out <- c(out, list(issue("warning", "val_filter_top_endpoint")))
        }
        if (identical(input$role, "qc")) {
          if (isTRUE(input$method %in% c("mad", "top"))) {
            out <- c(out, list(issue("error", if (identical(input$method, "top")) "val_filter_top_qc" else "val_filter_mad_qc")))
          }
          if (!valid_reason(input$filter_reason)) {
            out <- c(out, list(issue("error", "val_filter_reason_missing")))
          }
        }
      }
      s <- summary_tab()
      if (!is.null(s) && sum(s$n_removed) > 0) {
        vf <- validate_filter(s)
        # Keeping one value per unit removes most rows by design: it is not a
        # filter that went too far.
        if (identical(input$role, "endpoint") && filter_ready()) {
          vf <- Filter(function(i) !identical(i$key, "val_filter_aggressive"), vf)
        }
        out <- c(out, vf)
      }
      out
    })

    ## --- commit ---------------------------------------------------------------
    shiny::observeEvent(input$apply, {
      shiny::req(rv$raw)
      if (has_errors(issues())) return(NULL)

      kept <- candidate()
      rv$data <- kept
      rv$filter_summary <- summary_tab()
      rv$exclusions <- list(
        manual = local$manual,
        manual_reason = if (length(local$manual)) input$manual_reason else NULL,
        rules = local$rules,
        kept = nrow(kept),
        total = nrow(rv$raw)
      )
      rv$filter <- if (filter_ready()) {
        sens <- sensitivity_candidate()
        c(pending_filter(),
          list(kept = if (is.null(sens)) nrow(kept) else nrow(sens),
               total = nrow(pre_filtered())))
      } else {
        list(enabled = FALSE)
      }
      rv$results <- NULL      # results computed before the change are void
      rv$goto <- "analysis"
    })

    ## --- body -----------------------------------------------------------------
    output$body <- shiny::renderUI({
      if (is.null(rv$raw)) return(note_box(tr("data_empty", rv$lang)))
      removed <- sum(summary_tab()$n_removed)

      shiny::tagList(
        note_box(tr("clean_intro", rv$lang)),
        note_box(tr("clean_warning", rv$lang), "warning"),
        alert_box(issues(), rv$lang),

        step_card(
          "clean_summary", icon = "⚖",
          stat_row(
            stat_tile("tbl_nbefore", nrow(rv$raw)),
            stat_tile("tbl_nafter", nrow(candidate()),
                      tone = if (removed > 0) "warn" else "ok"),
            stat_tile("tbl_nremoved", removed,
                      tone = if (removed > 0) "warn" else "neutral")
          ),
          note_box(tr("clean_status", rv$lang, kept = nrow(candidate()),
                      total = nrow(rv$raw)),
                   if (removed > 0) "warning" else "ok"),
          if (removed == 0) i18n_p("clean_nothing"),
          shiny::div(class = "table-scroll",
                     shiny::tableOutput(ns("summary_tab")))
        ),

        step_card(
          "clean_rules", icon = "⌦",
          if (!length(local$rules)) {
            note_box(tr("clean_rule_none", rv$lang))
          } else {
            shiny::tagList(
              shiny::div(class = "table-scroll", DT::DTOutput(ns("rules_tab"))),
              shiny::actionButton(ns("rule_drop"),
                                  label = i18n("clean_rule_clear"),
                                  class = "btn btn-outline-secondary btn-sm mt-2")
            )
          }
        ),

        step_card(
          "clean_manual", icon = "☑",
          i18n_p("clean_manual_help"),
          note_box(
            if (length(local$manual)) {
              tr("clean_manual_count", rv$lang, n = length(local$manual))
            } else {
              tr("clean_manual_none", rv$lang)
            },
            if (length(local$manual)) "warning" else "info"),
          shiny::selectInput(ns("manual_reason"),
                             label = labelled("clean_manual_reason",
                                              "clean_reason_help"),
                             choices = reason_choices(rv$lang),
                             selected = shiny::isolate(input$manual_reason) %||% ""),
          shiny::div(
            class = "mb-2",
            shiny::actionButton(ns("manual_exclude"),
                                label = i18n("clean_manual_exclude"),
                                class = "btn btn-outline-danger btn-sm"),
            shiny::actionButton(ns("manual_include"),
                                label = i18n("clean_manual_include"),
                                class = "btn btn-outline-secondary btn-sm ms-2"),
            shiny::actionButton(ns("manual_restore"),
                                label = i18n("clean_manual_restore"),
                                class = "btn btn-link btn-sm ms-2")
          ),
          shiny::div(class = "table-scroll", DT::DTOutput(ns("rows_tab")))
        ),

        if (filter_ready()) step_card(
          "filt_preview", icon = "⧗",
          if (identical(input$role, "endpoint")) {
            note_box(tr("filt_role_endpoint_note", rv$lang), "info")
          } else if (filter_is_qc()) {
            note_box(tr("filt_role_qc_note", rv$lang), "warning")
          } else {
            note_box(tr("filt_role_sens_note", rv$lang,
                        kept = nrow(sensitivity_candidate() %||% pre_filtered()),
                        total = nrow(pre_filtered())), "info")
          },
          shiny::div(class = "table-scroll",
                     shiny::tableOutput(ns("preview_tab"))),
          i18n_p("filt_caveat")
        ),

        explain_group(c("exclusions", "sensitivity"), rv$lang),

        # No "continue" here on purpose: the only way out of this step is the
        # Apply button, which commits the decisions. A second way forward would
        # silently discard a rule the user had just built.
        step_nav(NULL, back_target = "vars")
      )
    })

    output$summary_tab <- shiny::renderTable({
      table_filter_summary(summary_tab(), rv$lang)
    }, striped = TRUE, bordered = TRUE, width = "auto", digits = 0)

    output$rules_tab <- DT::renderDT({
      shiny::req(length(local$rules) > 0)
      dt_table(table_rules(local$rules, rule_counts(), rv$lang),
               selection = "single", dom = "t")
    })

    # The raw table with a state column, so an excluded row stays visible and
    # can be put back. Hiding it would make the exclusion impossible to audit.
    output$rows_tab <- DT::renderDT({
      shiny::req(rv$raw)
      df <- rv$raw
      state <- ifelse(seq_len(nrow(df)) %in% local$manual,
                      tr("state_excluded", rv$lang),
                      tr("state_included", rv$lang))
      shown <- data.frame(
        stats::setNames(list(seq_len(nrow(df))), tr("tbl_row", rv$lang)),
        stats::setNames(list(state), tr("tbl_state", rv$lang)),
        df, check.names = FALSE, stringsAsFactors = FALSE)

      DT::datatable(
        shown, rownames = FALSE, selection = "multiple",
        options = list(pageLength = 10, scrollX = TRUE,
                       lengthMenu = c(10, 25, 50, 100),
                       language = dt_language(rv$lang))) |>
        DT::formatStyle(
          tr("tbl_state", rv$lang),
          target = "row",
          color = DT::styleEqual(tr("state_excluded", rv$lang), "#9aa3ad"),
          textDecoration = DT::styleEqual(tr("state_excluded", rv$lang),
                                          "line-through"))
    })

    output$preview_tab <- shiny::renderTable({
      shiny::req(filter_ready())
      table_filter_preview(
        compare_filters(unit_rows(pre_filtered()), input$ref, input$by,
                        threshold = if (is.numeric(input$threshold) && isTRUE(input$threshold > 0)) input$threshold else NA_real_,
                        k = input$k %||% 2.5,
                        n_tail = input$n_tail %||% 5,
                        order_col = rv$vars$order_col,
                        unit = filter_unit(),
                        periods = if (isTRUE(input$method %in% c("periods", "bt"))) filter_args(),
                        n_top = max(1, round(input$n_top %||% 3)),
                        top_dir = if (identical(input$top_dir, "min")) "min" else "max"),
        input$by, rv$lang)
    }, striped = TRUE, bordered = TRUE, width = "auto", digits = 0)
  })
}

#' The exclusions in a form that can be compared: what is on screen against
#' what was applied (rv$exclusions).
exclusion_signature <- function(manual, reason, rules) {
  manual <- sort(as.integer(manual %||% integer(0)))
  list(manual = manual,
       reason = if (length(manual)) as.character(reason %||% ""),
       rules = rules %||% list())
}

#' The stability filter in a form that can be compared: its settings, with the
#' parameter of the criterion in use only (the k of MAD does not matter to
#' "tail") and without the counts.
filter_signature <- function(f) {
  if (!isTRUE(f$enabled)) return(list(enabled = FALSE))
  value <- switch(f$method %||% "", diff = f$threshold, tail = f$n_tail,
                  mad = f$k,
                  periods = c(f$threshold, f$n_min, f$max_trend,
                              match(f$thr_unit %||% "pct", c("pct", "abs"))),
                  top = c(f$n_top %||% 3, match(f$top_dir %||% "max", c("max", "min")), isTRUE(f$reduce)),
                  NULL)
  if (isTRUE(f$method %in% c("periods", "bt"))) {
    value <- c(value, match(f$which %||% "last", c("last", "all", "n")),
               isTRUE(f$reduce), if (identical(f$which, "n")) f$which_n)
  }
  list(enabled = TRUE, role = f$role,
       reason = if (identical(f$role, "qc")) as.character(f$reason %||% ""),
       method = f$method, ref = f$ref, by = f$by, unit = f$unit,
       value = if (!is.null(value)) as.numeric(value))
}

#' The values the controls of the stability filter take for a stored filter
#' (rv$filter, pending_filter()), by input id: what a reopened analysis shows
#' in step 3 (Numora 1.2.0). The unit, added at the end of `by` when the
#' criterion follows units, is not a control and is left out of it.
#'
#' @param f the stored filter; @param vars the variables of step 2.
#' @return a named list, or NULL when the filter was not enabled.
filter_control_values <- function(f, vars = NULL) {
  if (!isTRUE(f$enabled)) return(NULL)
  by <- setdiff(f$by %||% character(0), f$unit %||% character(0))
  by <- intersect(by, unique(c(vars$group, vars$factor2, by)))
  periods <- identical(f$method, "periods")
  list(enabled = TRUE, role = f$role %||% "endpoint",
       filter_reason = f$reason %||% "", method = f$method %||% "periods",
       ref = f$ref, by = by,
       threshold = if (identical(f$method, "diff")) f$threshold,
       ss_x = if (periods) f$threshold,
       k = f$k, n_tail = f$n_tail, ss_unit = f$thr_unit, ss_nmin = f$n_min,
       ss_trend = f$max_trend, which = f$which, which_n = f$which_n,
       ss_reduce = if (!is.null(f$reduce)) isTRUE(f$reduce),
       n_top = f$n_top, top_dir = f$top_dir)
}

#' Put the values of filter_control_values() on the controls of step 3.
restore_filter_controls <- function(session, f, vars = NULL) {
  v <- filter_control_values(f, vars)
  if (is.null(v)) return(invisible(NULL))
  up <- function(id, fun, ...) if (!is.null(v[[id]]) && !all(is.na(v[[id]]))) fun(session, id, ...)
  up("enabled", shiny::updateCheckboxInput, value = TRUE)
  up("role", shiny::updateRadioButtons, selected = v$role)
  up("filter_reason", shiny::updateSelectInput, selected = v$filter_reason)
  up("method", shiny::updateRadioButtons, selected = v$method)
  up("ref", shiny::updateSelectInput, selected = v$ref)
  up("by", shiny::updateCheckboxGroupInput, selected = v$by)
  up("threshold", shiny::updateNumericInput, value = v$threshold)
  up("ss_x", shiny::updateNumericInput, value = v$ss_x)
  up("k", shiny::updateSliderInput, value = v$k)
  up("n_tail", shiny::updateNumericInput, value = v$n_tail)
  up("ss_unit", shiny::updateSelectInput, selected = v$ss_unit)
  up("ss_nmin", shiny::updateNumericInput, value = v$ss_nmin)
  up("ss_trend", shiny::updateNumericInput, value = v$ss_trend)
  up("which", shiny::updateSelectInput, selected = v$which)
  up("which_n", shiny::updateNumericInput, value = v$which_n)
  up("ss_reduce", shiny::updateCheckboxInput, value = v$ss_reduce)
  up("n_top", shiny::updateNumericInput, value = v$n_top)
  up("top_dir", shiny::updateSelectInput, selected = v$top_dir)
  invisible(v)
}

#' The note of the analysis, results and export steps when the cleaning step
#' holds changes that were not applied.
#'
#' @param p rv$clean_pending: list(now, after, total).
pending_clean_note <- function(p, lang = DEFAULT_LANG) {
  if (is.null(p)) return(NULL)
  text <- if (is.na(p$after %||% NA) || isTRUE(p$after == p$now)) {
    tr("dat_clean_pending_same", lang, now = p$now, total = p$total)
  } else {
    tr("dat_clean_pending", lang, now = p$now, after = p$after, total = p$total)
  }
  htmltools::tags$div(
    class = "alert app-alert alert-warning", role = "status",
    htmltools::tags$span(text), " ",
    htmltools::tags$button(
      type = "button", class = "btn btn-sm btn-outline-secondary ms-2",
      onclick = "Shiny.setInputValue('nav_goto', 'filter', {priority: 'event'})",
      tr("dat_go_filter", lang)))
}

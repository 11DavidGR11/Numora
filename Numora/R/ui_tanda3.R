## ---------------------------------------------------------------------------
## ui_tanda3.R -- tables, results, report, methods, provenance and the
## planning tool of tanda 3 (to-do N20, N21, N22). (UTF-8)
##
## Everything new lives here; the shared files (pipeline.R, mod_analysis.R,
## mod_variables.R, mod_results.R, report_html.R, provenance.R, explain.R,
## tables.R, references.R, app.R) only call these functions, each call in a
## block marked "Tanda 3".
##
##   N20  censored values with survival methods: tables, cards, report and
##        methods sentence (stats_censored_surv.R);
##   N21  the pre-tests that choose the method, declared as a two-stage
##        procedure, and the history of attempts (stats_pretests.R);
##   N22  power and sample size before the experiment (stats_power.R): its
##        own page, reached from the top bar.
## ---------------------------------------------------------------------------

## ---------------------------------------------------------------------------
## Tables (what the screen, the report and the downloads show)
## ---------------------------------------------------------------------------

#' The distribution of each group of the censored responses.
table_censored_surv_desc <- function(cs, lang = DEFAULT_LANG) {
  d <- cs$desc
  if (is.null(d) || !nrow(d)) return(NULL)
  out <- do.call(rbind, lapply(seq_len(nrow(d)), function(i) {
    x <- d[i, ]
    dg <- auto_digits(c(x$Mean, x$Median, x$Min_detected))
    below <- function(v) {
      if (!is.na(v)) num_fmt(v, dg, lang)
      else if (!is.na(x$Min_detected)) paste0("< ", num_fmt(x$Min_detected, dg, lang))
      else "-"
    }
    data.frame(
      Parameter = x$Parameter, Group = x$Group, n = x$n,
      Cens = paste0(x$n_cens, " (", num_fmt(x$Pct_cens, 0, lang), " %)"),
      LD = if (nzchar(x$LD)) {
        paste(localise_decimal(strsplit(x$LD, ", ", fixed = TRUE)[[1]], lang),
              collapse = list_sep(lang))
      } else "-",
      Method = tr(paste0("cs_method_", x$Method), lang),
      Mean = if (is.na(x$Mean)) "-" else paste0(
        if (isTRUE(x$Mean_upper_bound)) "≤ " else "",
        num_fmt(x$Mean, dg, lang), " ± ", num_fmt(x$SE, dg, lang)),
      Q1 = below(x$Q1), Median = below(x$Median), Q3 = below(x$Q3),
      stringsAsFactors = FALSE)
  }))
  names(out) <- tr_vec(c("tbl_parameter", "tbl_group", "tbl_n", "cs_tbl_cens",
                         "cs_tbl_ld", "cs_tbl_method", "cs_tbl_mean", "cs_tbl_q1",
                         "cs_tbl_median", "cs_tbl_q3"), lang)
  out
}

#' The Peto-Peto test of every censored response.
table_censored_surv_global <- function(cs, lang = DEFAULT_LANG) {
  g <- cs$global
  if (is.null(g) || !nrow(g)) return(NULL)
  out <- data.frame(
    Parameter = g$Parameter, Method = tr_vec(paste0("cs_method_", g$Method), lang),
    k = g$k, n = g$n, Cens = g$n_cens,
    Chisq = num_fmt(g$Chisq, 2, lang), df = g$df,
    p = p_fmt(g$P_value, lang = lang), p_adj = p_fmt(g$P_adj, lang = lang),
    Adj = vapply(g$P_adjust_method, function(m) adjust_label(m, lang), character(1)),
    stringsAsFactors = FALSE)
  rownames(out) <- NULL
  names(out) <- tr_vec(c("tbl_parameter", "cs_tbl_method", "cs_tbl_k", "tbl_n",
                         "cs_tbl_ncens", "cs_tbl_chisq", "tbl_df", "tbl_p",
                         "tbl_padj", "cs_tbl_adjust"), lang)
  cs_with_pmethod(out, g$P_method, lang)
}

#' How each Peto-Peto p was obtained (Numora 2.0.0): a column after the p,
#' when the results say it (those saved before do not).
cs_with_pmethod <- function(out, pm, lang = DEFAULT_LANG) {
  if (is.null(pm)) return(out)
  txt <- ifelse(is.na(pm), "-", tr_vec(paste0("cs_pmeth_", ifelse(is.na(pm), "asymptotic", pm)), lang))
  at <- match(tr("tbl_p", lang), names(out))
  col <- stats::setNames(data.frame(txt, stringsAsFactors = FALSE),
                         tr("cs_tbl_pmethod", lang))
  cbind(out[, seq_len(at), drop = FALSE], col,
        out[, -seq_len(at), drop = FALSE])
}

#' The pairs of groups of every censored response.
table_censored_surv_pairs <- function(cs, lang = DEFAULT_LANG) {
  ph <- cs$pairs
  if (is.null(ph) || !nrow(ph)) return(NULL)
  dg <- auto_digits(c(ph$Median_1, ph$Median_2))
  out <- data.frame(
    Parameter = ph$Parameter, Pair = paste(ph$Group_2, "−", ph$Group_1),
    M1 = num_fmt(ph$Median_1, dg, lang), M2 = num_fmt(ph$Median_2, dg, lang),
    Diff = num_fmt(ph$Median_diff, dg, lang),
    Chisq = num_fmt(ph$Chisq, 2, lang), p = p_fmt(ph$P_value, lang = lang),
    p_adj = p_fmt(ph$P_adj, lang = lang), stringsAsFactors = FALSE)
  names(out) <- tr_vec(c("tbl_parameter", "cs_tbl_pair", "cs_tbl_median1",
                         "cs_tbl_median2", "cs_tbl_mdiff", "cs_tbl_chisq",
                         "tbl_p", "cs_tbl_padj_holm"), lang)
  cs_with_pmethod(out, ph$P_method, lang)
}

#' The pre-tests and what they chose (N21).
table_pretests <- function(pt, lang = DEFAULT_LANG) {
  if (is.null(pt) || !nrow(pt)) return(NULL)
  tried <- vapply(strsplit(pt$Tried, ">", fixed = TRUE), function(s) {
    paste(tr_vec(paste0("pt_m_", s), lang), collapse = " → ")
  }, character(1))
  out <- data.frame(
    Parameter = pt$Parameter,
    Stage1 = tr_vec(paste0("pt_test_", pt$Pretest), lang),
    p = p_fmt(pt$P_value, lang = lang),
    Thr = num_fmt(pt$Threshold, 2, lang),
    Outcome = tr_vec(paste0("pt_out_", pt$Outcome), lang),
    Tried = tried,
    Stage2 = tr_vec(paste0("pt_m_", pt$Chosen), lang),
    Why = tr_vec(paste0("pt_why_", pt$Reason), lang),
    stringsAsFactors = FALSE)
  names(out) <- tr_vec(c("tbl_parameter", "pt_tbl_stage1", "tbl_p", "pt_tbl_threshold",
                         "pt_tbl_outcome", "pt_tbl_tried", "pt_tbl_stage2",
                         "pt_tbl_why"), lang)
  out
}

#' The history of attempts of the session (N21).
table_attempts <- function(h, lang = DEFAULT_LANG) {
  if (is.null(h) || !nrow(h)) return(NULL)
  last <- max(h$Run)
  out <- data.frame(
    Run = paste0(h$Run, ifelse(h$Run == last, paste0(" (", tr("hist_reported", lang), ")"), "")),
    Time = substr(h$Time, 12, 19),
    Kind = vapply(h$Kind, function(k) {
      paste(tr_vec(paste0("hist_kind_", strsplit(k, "+", fixed = TRUE)[[1]]), lang),
            collapse = " + ")
    }, character(1)),
    Options = vapply(seq_len(nrow(h)), function(i) {
      x <- h[i, ]
      paste(c(
        paste0("α = ", localise_decimal(format(x$Alpha), lang)),
        if (!is.na(x$Estimand)) tr(paste0("estimand_", x$Estimand), lang),
        if (!is.na(x$Comparisons)) tr(paste0("hist_cmp_", x$Comparisons), lang),
        if (!is.na(x$Reference) && nzchar(x$Reference)) paste0(tr("hist_ref", lang), ": ", x$Reference),
        if (!is.na(x$Adjust)) paste0(tr("hist_adjust", lang), ": ", x$Adjust),
        if (isTRUE(x$N_perm > 0)) paste0(tr("hist_perm", lang), ": ", x$N_perm),
        if (nzchar(x$Censored)) paste0(tr("hist_censored", lang), ": ", x$Censored)),
        collapse = "; ")
    }, character(1)),
    Responses = h$Responses,
    Methods = ifelse(nzchar(h$Methods), h$Methods, "-"),
    Pretests = ifelse(nzchar(h$Pretests), h$Pretests, "-"),
    Changed = vapply(h$Changed %||% rep("", nrow(h)), function(ch) {
      if (!nzchar(ch)) return("-")
      paste(tr_vec(paste0("hist_col_", strsplit(ch, ", ", fixed = TRUE)[[1]]), lang),
            collapse = ", ")
    }, character(1)),
    stringsAsFactors = FALSE)
  names(out) <- tr_vec(c("hist_tbl_run", "hist_tbl_time", "hist_tbl_kind",
                         "hist_tbl_options", "hist_tbl_responses", "hist_tbl_methods",
                         "hist_tbl_pretests", "hist_tbl_changed"), lang)
  out
}

#' The tables of tanda 3 for the downloads (all_tables()).
t3_tables <- function(state, lang = DEFAULT_LANG) {
  out <- list()
  cs <- state$censored_surv
  if (!is.null(cs)) {
    out[[tr("cs_tab_desc", lang)]] <- table_censored_surv_desc(cs, lang)
    out[[tr("cs_tab_global", lang)]] <- table_censored_surv_global(cs, lang)
    if (!is.null(cs$pairs)) out[[tr("cs_tab_pairs", lang)]] <- table_censored_surv_pairs(cs, lang)
  }
  pt <- analysis_pretests(state)
  if (!is.null(pt)) out[[tr("pt_tab", lang)]] <- table_pretests(pt, lang)
  if (!is.null(state$attempts)) out[[tr("hist_tab", lang)]] <- table_attempts(state$attempts, lang)
  Filter(Negate(is.null), out)
}

## ---------------------------------------------------------------------------
## Methods sentences (methods_paragraph(), explain.R)
## ---------------------------------------------------------------------------

#' The sentences of tanda 3 for the methods paragraph: the censored values
#' (N20), the two-stage procedures (N21) and the attempts (N21).
t3_methods_sentences <- function(state, lang = DEFAULT_LANG) {
  L <- function(key, ...) tr(key, lang, ...)
  out <- character(0)
  cs <- state$censored_surv
  if (!is.null(cs) && !is.null(cs$global)) {
    meths <- unique(cs$global$Method)
    out <- c(out, L("cs_meth",
      vars = and_list(column_label(state, cs$responses, lang), lang),
      est = paste(tr_vec(paste0("cs_meth_est_", meths), lang), collapse = "; ")),
      if (!is.null(cs$pairs)) L(if (identical(cs$comparisons, "control")) "cs_meth_control" else "cs_meth_pairs",
                                ref = cs$reference),
      # in the family with the other responses (F-3, 18-10-2026)
      if (any(!is.na(cs$pairs$Family_pairs))) {
        if (identical(state$options$estimand %||% "mean", "mean")) L("cs_meth_pairs_fam_mean")
        else L("cs_meth_pairs_fam_pool",
               n = paste(unique(cs$pairs$Family_pairs[!is.na(cs$pairs$Family_pairs)]), collapse = ", "))
      },
      # small groups: the permutation p (Numora 2.0.0)
      if (any(c(cs$global$P_method, cs$pairs$P_method) %in% c("exact", "monte_carlo"))) {
        L("cs_meth_perm", n = CENS_PERM_N_MAX, max = as.integer(CENS_PERM_EXACT_MAX),
          B = CENS_PERM_B)
      })
  }
  # the censored values declared missing: left out, and said here as well as
  # in the warnings (BioTracker, decision 2 of 27-10-2026)
  na_i <- Filter(function(i) identical(i$key, "val_response_censored_na"), state$issues %||% list())
  if (length(na_i)) {
    col <- vapply(na_i, function(i) as.character(i$args$col %||% ""), "")
    n <- vapply(na_i, function(i) suppressWarnings(as.numeric(i$args$n %||% NA)), 0)
    keep <- nzchar(col) & !duplicated(col)
    if (any(keep)) {
      out <- c(out, L("cna_meth", vars = and_list(column_label(state, col[keep], lang), lang),
                      n = sum(n[keep], na.rm = TRUE)))
    }
  }
  pt <- analysis_pretests(state)
  if (!is.null(pt)) {
    for (a in unique(pt$Analysis)) {
      x <- pt[pt$Analysis == a, , drop = FALSE]
      each <- vapply(seq_len(nrow(x)), function(i) {
        L("pt_meth_item", var = column_label(state, x$Parameter[i], lang),
          p = if (is.na(x$P_value[i])) "-" else p_eq(x$P_value[i], lang),
          method = tr(paste0("pt_m_", x$Chosen[i]), lang))
      }, character(1))
      out <- c(out, L(paste0("pt_meth_", a),
                      thr = localise_decimal(format(x$Threshold[1]), lang),
                      items = paste(each, collapse = "; ")))
    }
  }
  h <- state$attempts
  if (!is.null(h) && nrow(h) > 1) {
    out <- c(out, L("hist_meth", n = nrow(h), run = max(h$Run)))
  }
  paste(out[nzchar(out)], collapse = " ")
}

## ---------------------------------------------------------------------------
## Results (mod_results.R)
## ---------------------------------------------------------------------------

#' The censored responses and the pre-tests, above the other results; the
#' history of attempts below them.
t3_results_top_ui <- function(r, lang, ns) {
  cs <- r$censored_surv
  pt <- analysis_pretests(r)
  shiny::tagList(
    if (!is.null(cs)) {
      step_card("cs_title",
        note_box(tr("cs_lead", lang), "info"),
        shiny::h6(class = "section-title", tr("cs_tab_global", lang)),
        shiny::div(class = "table-scroll", shiny::tableOutput(ns("t3_cs_global"))),
        shiny::h6(class = "section-title", tr("cs_tab_desc", lang)),
        shiny::p(class = "text-muted small", tr("cs_tab_desc_help", lang)),
        shiny::div(class = "table-scroll", shiny::tableOutput(ns("t3_cs_desc"))),
        if (!is.null(cs$pairs)) shiny::tagList(
          shiny::h6(class = "section-title", tr("cs_tab_pairs", lang)),
          shiny::div(class = "table-scroll", shiny::tableOutput(ns("t3_cs_pairs")))))
    },
    if (!is.null(pt)) {
      step_card("pt_title",
        note_box(tr("pt_lead", lang), "info"),
        shiny::div(class = "table-scroll", shiny::tableOutput(ns("t3_pretests"))))
    })
}

t3_results_bottom_ui <- function(r, lang, ns) {
  h <- r$attempts
  if (is.null(h)) return(NULL)
  step_card("hist_title",
    shiny::p(class = "text-muted small",
             tr(if (nrow(h) > 1) "hist_lead" else "hist_lead_one", lang, n = nrow(h))),
    shiny::div(class = "table-scroll", shiny::tableOutput(ns("t3_attempts"))))
}

#' The outputs those cards read.
t3_results_server <- function(output, res, rv) {
  tab <- function(f) shiny::renderTable(f(), striped = TRUE, bordered = TRUE,
                                        width = "auto", na = "-")
  units <- function(t) if (is.null(t)) NULL else with_response_units(t, res(), rv$lang, pretty = TRUE)
  output$t3_cs_global <- tab(function() units(table_censored_surv_global(res()$censored_surv, rv$lang)))
  output$t3_cs_desc <- tab(function() units(table_censored_surv_desc(res()$censored_surv, rv$lang)))
  output$t3_cs_pairs <- tab(function() units(table_censored_surv_pairs(res()$censored_surv, rv$lang)))
  output$t3_pretests <- tab(function() units(table_pretests(analysis_pretests(res()), rv$lang)))
  output$t3_attempts <- tab(function() table_attempts(res()$attempts, rv$lang))
  invisible(NULL)
}

## ---------------------------------------------------------------------------
## Report (report_html.R)
## ---------------------------------------------------------------------------

#' The censored responses and the two-stage procedures, after the methods.
t3_report_main_html <- function(st, lang, html_table) {
  L <- function(key, ...) tr(key, lang, ...)
  p <- function(x, cls = NULL) {
    if (!nzchar(x %||% "")) return("")
    paste0("<p", if (!is.null(cls)) paste0(" class='", cls, "'"), ">", html_escape(x), "</p>")
  }
  h3 <- function(key) paste0("<h3>", html_escape(L(key)), "</h3>")
  out <- character(0)
  cs <- st$censored_surv
  if (!is.null(cs)) {
    out <- c(out, html_section(
      L("cs_title"),
      h3("cs_tab_global"), html_table(table_censored_surv_global(cs, lang)),
      h3("cs_tab_desc"), p(L("cs_tab_desc_help")), html_table(table_censored_surv_desc(cs, lang)),
      if (!is.null(cs$pairs)) paste0(h3("cs_tab_pairs"), html_table(table_censored_surv_pairs(cs, lang))),
      lead = L("cs_lead")))
  }
  pt <- analysis_pretests(st)
  if (!is.null(pt)) {
    out <- c(out, html_section(L("pt_title"), html_table(table_pretests(pt, lang)),
                               lead = L("pt_lead")))
  }
  paste(out, collapse = "")
}

#' The history of attempts, before the provenance.
t3_report_history_html <- function(st, lang, html_table) {
  h <- st$attempts
  if (is.null(h)) return("")
  html_section(tr("hist_title", lang), html_table(table_attempts(h, lang)),
               lead = tr(if (nrow(h) > 1) "hist_lead" else "hist_lead_one", lang, n = nrow(h)))
}

## ---------------------------------------------------------------------------
## Provenance and the analysis record (provenance.R)
## ---------------------------------------------------------------------------

#' Rows of the provenance table: the runs of the session and the pre-tests.
t3_provenance_rows <- function(prov, lang = DEFAULT_LANG) {
  h <- prov$attempts
  pt <- prov$pretests
  c(if (!is.null(h) && nrow(h)) {
      stats::setNames(tr("hist_prov_value", lang, n = nrow(h), run = max(h$Run)),
                      tr("hist_prov", lang))
    },
    if (!is.null(pt) && nrow(pt)) {
      stats::setNames(paste(sprintf("%s: %s %s → %s", pt$Parameter,
                                    tr_vec(paste0("pt_test_", pt$Pretest), lang),
                                    p_eq(pt$P_value, lang),
                                    tr_vec(paste0("pt_m_", pt$Chosen), lang)),
                            collapse = "; "),
                      tr("pt_prov", lang))
    })
}

## The part of the analysis record (JSON) that tanda 3 adds: the censored
## responses come from their entry in the registry of results
## (results_registry.R), the pre-tests from analysis_record_json() (provenance.R);
## the history travels in the provenance.

## ---------------------------------------------------------------------------
## The censored card of step 2 (mod_variables.R)
## ---------------------------------------------------------------------------

#' The choice of the survival methods, first in the card of censored values:
#' the recommended one for a new analysis.
t3_censored_surv_choice <- function(ns, cols, prob, lang, selected) {
  shiny::tagList(
    note_box(tr("cs_explain", lang), "info"),
    shiny::checkboxGroupInput(
      ns("censored_surv"), label = tr("cs_declare", lang),
      choiceNames = lapply(cols, function(col) {
        tr("cens_declare_col", lang, col = col, n = prob$n_censored[prob$column == col])
      }),
      choiceValues = cols, selected = intersect(selected, cols), width = "100%"))
}

#' The issues of the selection with censored columns analysed with the
#' survival methods: those columns leave the checks of the other responses
#' (their values are not numbers) and get their own.
#'
#' @return list(vars (without those columns among the responses), issues).
t3_censored_split <- function(df, vars, kind = "oneway") {
  cs <- censored_surv_cols(vars)
  if (!length(cs) || is.null(df)) return(list(vars = vars, issues = list(), cols = character(0)))
  iss <- c(censored_surv_issues(df, cs, vars$group), censored_surv_context_issues(cs, kind))
  vars$responses <- setdiff(vars$responses, cs)
  list(vars = vars, issues = iss, cols = cs)
}

#' validate_selection() for a selection with columns sent to the survival
#' methods: the other responses as always, those columns by their own rules
#' (with no other response left, only the checks of the group).
#'
#' @return list(vars (without those columns among the responses), issues).
t3_selection_issues <- function(df, vars, kind = "oneway") {
  sp <- t3_censored_split(df, vars, kind)
  vv <- sp$vars
  base <- if (length(vv$responses)) {
    validate_selection(df, vv$responses, vv$group, vv$order_col,
                       censored_na = vv$censored_na, censored_rank = vv$censored_rank)
  } else {
    only <- validate_selection(df, sp$cols, vv$group, vv$order_col, censored_na = sp$cols)
    only[vapply(only, function(i) grepl("^val_(no_|missing|group)", i$key), logical(1))]
  }
  list(vars = vv, issues = c(base, sp$issues))
}

## ---------------------------------------------------------------------------
## Planning: power and sample size (N22)
## ---------------------------------------------------------------------------

#' A translatable numeric input.
pw_num <- function(id, key, value, min = NA, max = NA, step = NA) {
  shiny::numericInput(id, label = i18n(key), value = value, min = min, max = max,
                      step = step, width = "100%")
}

mod_power_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    step_card("pw_title", subtitle_key = "pw_subtitle",
      i18n_p("pw_lead"),
      bslib::layout_columns(
        col_widths = c(5, 7),
        shiny::div(
          shiny::radioButtons(ns("design"), label = i18n("pw_design"),
                              choiceNames = lapply(paste0("pw_design_", POWER_DESIGNS), i18n),
                              choiceValues = POWER_DESIGNS, selected = "t2", width = "100%"),
          shiny::uiOutput(ns("design_help")),
          shiny::radioButtons(ns("effect_mode"), label = i18n("pw_effect_mode"),
                              choiceNames = list(i18n("pw_mode_std"), i18n("pw_mode_raw")),
                              choiceValues = c("std", "raw"), inline = TRUE),
          shiny::uiOutput(ns("effect_inputs")),
          shiny::actionButton(ns("from_results"), label = i18n("pw_from_results"),
                              class = "btn btn-outline-secondary btn-sm mb-2"),
          shiny::uiOutput(ns("from_results_note")),
          bslib::layout_columns(
            col_widths = c(6, 6),
            pw_num(ns("alpha"), "pw_alpha", 0.05, 0.001, 0.5, 0.01),
            pw_num(ns("power"), "pw_power", 0.8, 0.5, 0.99, 0.05)),
          shiny::conditionalPanel(
            sprintf("['welch','yuen','twoway'].indexOf(input['%s']) >= 0", ns("design")),
            bslib::layout_columns(
              col_widths = c(6, 6),
              pw_num(ns("nsim"), "pw_nsim", 2000, 500, 20000, 500),
              pw_num(ns("seed"), "pw_seed", 1234, 1, NA, 1))),
          shiny::actionButton(ns("go"), label = i18n("pw_go"), class = "btn btn-primary")),
        shiny::div(
          shiny::uiOutput(ns("answer")),
          shiny::div(class = "plot-frame", shiny::plotOutput(ns("curve"), height = "340px")),
          shiny::div(class = "table-scroll", shiny::tableOutput(ns("curve_tab")))))),
    step_card("pw_help_title",
      i18n_p("pw_help_1", class = "small"), i18n_p("pw_help_2", class = "small"),
      i18n_p("pw_help_3", class = "small"),
      htmltools::tags$ul(class = "refs small",
                         lapply(ref_apa(POWER_REFS)[ref_order(POWER_REFS)], htmltools::tags$li))),
    step_nav(NULL, back_target = "intro"))
}

#' Parameters of a design from the inputs (std: standardised effect; raw:
#' difference and SD, or means and SD).
power_params <- function(design, input) {
  num <- function(x, d = NA_real_) { x <- suppressWarnings(as.numeric(x)); if (length(x) && is.finite(x)) x else d }
  raw <- identical(input$effect_mode, "raw")
  sd <- num(input$sd, 1)
  switch(design,
    t2 = , paired = , yuen = list(
      d = if (raw) num(input$delta) / sd else num(input$d),
      dist = input$dist %||% "normal"),
    anova = {
      if (raw) {
        m <- suppressWarnings(as.numeric(strsplit(gsub(";", " ", input$means %||% ""), "[[:space:]]+")[[1]]))
        m <- m[is.finite(m)]
        list(k = length(m), f = if (length(m) >= 2) sqrt(mean((m - mean(m))^2)) / sd else NA_real_)
      } else list(k = num(input$k, 3), f = num(input$f))
    },
    prop = list(p1 = num(input$p1), p2 = num(input$p2)),
    welch = list(delta = num(input$delta), sd1 = num(input$sd1, 1), sd2 = num(input$sd2, 1),
                 ratio = num(input$ratio, 1)),
    twoway = list(a = num(input$a, 2), b = num(input$b, 2), f = num(input$f),
                  effect = input$tw_effect %||% "A"))
}

mod_power_server <- function(id, rv) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    L <- function(key, ...) tr(key, rv$lang, ...)

    output$design_help <- shiny::renderUI({
      shiny::p(class = "text-muted small", L(paste0("pw_design_", input$design %||% "t2", "_help")))
    })

    output$effect_inputs <- shiny::renderUI({
      d <- input$design %||% "t2"
      raw <- identical(input$effect_mode, "raw")
      iso <- function(x, def) shiny::isolate(input[[x]]) %||% def
      num <- function(id, key, def, ...) {
        shiny::numericInput(ns(id), label = L(key), value = iso(id, def), width = "100%", ...)
      }
      two <- function(a, b) bslib::layout_columns(col_widths = c(6, 6), a, b)
      switch(d,
        t2 = , paired = , yuen = shiny::tagList(
          if (raw) two(num("delta", if (d == "paired") "pw_delta_paired" else "pw_delta", 1),
                       num("sd", if (d == "paired") "pw_sd_paired" else "pw_sd", 1, min = 0))
          else num("d", if (d == "paired") "pw_dz" else "pw_d", 0.8),
          if (d == "yuen") shiny::radioButtons(
            ns("dist"), L("pw_dist"), inline = TRUE,
            choiceNames = list(L("pw_dist_normal"), L("pw_dist_t3")),
            choiceValues = c("normal", "t3"), selected = iso("dist", "normal"))),
        anova = if (raw) two(shiny::textInput(ns("means"), L("pw_means"), iso("means", "10 12 14"), width = "100%"),
                             num("sd", "pw_sd", 3, min = 0))
                else two(num("k", "pw_k", 3, min = 2, step = 1), num("f", "pw_f", 0.25, min = 0)),
        prop = two(num("p1", "pw_p1", 0.5, min = 0, max = 1, step = 0.05),
                   num("p2", "pw_p2", 0.75, min = 0, max = 1, step = 0.05)),
        welch = shiny::tagList(
          two(num("delta", "pw_delta", 1), num("ratio", "pw_ratio", 1, min = 0.1, step = 0.5)),
          two(num("sd1", "pw_sd1", 1, min = 0), num("sd2", "pw_sd2", 2, min = 0))),
        twoway = shiny::tagList(
          two(num("a", "pw_a", 2, min = 2, step = 1), num("b", "pw_b", 3, min = 2, step = 1)),
          two(shiny::selectInput(ns("tw_effect"), L("pw_tw_effect"),
                                 stats::setNames(c("A", "B", "AB"), c(L("pw_tw_A"), L("pw_tw_B"), L("pw_tw_AB"))),
                                 selected = iso("tw_effect", "A"), width = "100%"),
              num("f", "pw_f", 0.25, min = 0))))
    })

    ## effect sizes from the current results (a response of the one-way analysis)
    from_note <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$from_results, {
      r <- rv$results
      resp <- r$vars$responses %||% character(0)
      e <- NULL
      for (x in resp) { e <- power_from_results(r, x); if (!is.null(e)) { resp <- x; break } }
      if (is.null(e)) { from_note(note_box(L("pw_from_none"), "warning")); return() }
      d <- input$design %||% "t2"
      shiny::updateRadioButtons(session, "effect_mode", selected = "raw")
      sdp <- abs(e$delta / e$d)
      upd <- function(id, v) shiny::updateNumericInput(session, id, value = signif(v, 4))
      if (d %in% c("t2", "yuen", "paired")) { upd("delta", e$delta); upd("sd", sdp) }
      if (d == "welch") { upd("delta", e$delta); upd("sd1", e$sd1); upd("sd2", e$sd2); upd("ratio", e$ratio) }
      if (d == "anova") {
        shiny::updateTextInput(session, "means", value = paste(signif(e$means, 4), collapse = " "))
        upd("sd", sdp)
      }
      if (d == "twoway") upd("f", e$f)
      from_note(note_box(L("pw_from_done", var = resp, ref = e$ref, other = e$other,
                           d = num_fmt(e$d, 2, rv$lang), f = num_fmt(e$f, 2, rv$lang)), "warning"))
    })
    output$from_results_note <- shiny::renderUI(from_note())

    plan <- shiny::eventReactive(input$go, {
      d <- input$design %||% "t2"
      p <- power_params(d, input)
      shiny::withProgress(message = L("pw_running"), value = 0.3, {
        tryCatch(power_plan(d, p, alpha = input$alpha %||% 0.05, power = input$power %||% 0.8,
                            nsim = as.integer(input$nsim %||% 2000),
                            seed = as.integer(input$seed %||% 1234)),
                 error = function(e) list(error = "pw_err_effect"))
      })
    })

    output$answer <- shiny::renderUI({
      x <- plan()
      if (!is.null(x$error)) return(note_box(L(x$error), "error"))
      lang <- rv$lang
      per <- if (x$design == "welch") L("pw_n_welch", n1 = x$n_groups[1], n2 = x$n_groups[2])
             else if (x$design == "paired") L("pw_n_paired", n = x$n)
             else if (x$design == "twoway") L("pw_n_cells", n = x$n)
             else L("pw_n_group", n = x$n)
      shiny::tagList(
        stat_row(
          stat_tile("pw_tile_n", x$n, tone = "accent", hint = per),
          stat_tile("pw_tile_total", x$n_total),
          stat_tile("pw_tile_power", num_fmt(x$power, 3, lang),
                    hint = if (!x$exact) L("pw_mcse", se = num_fmt(x$mcse, 3, lang)))),
        shiny::p(class = "small", L(if (x$exact) "pw_how_exact" else "pw_how_sim",
                                    nsim = x$nsim, seed = x$seed,
                                    fun = L(paste0("pw_fun_", x$design)))))
    })

    output$curve <- shiny::renderPlot({
      x <- plan()
      shiny::req(is.null(x$error))
      plot_power_curve(x, rv$lang)
    }, res = 96)

    output$curve_tab <- shiny::renderTable({
      x <- plan()
      shiny::req(is.null(x$error))
      table_power_curve(x, rv$lang)
    }, striped = TRUE, bordered = TRUE, width = "auto")
  })
}

#' The power curve: power against units per group, the target and the n.
plot_power_curve <- function(x, lang = DEFAULT_LANG) {
  cv <- x$curve
  ggplot2::ggplot(cv, ggplot2::aes(x = n, y = power)) +
    ggplot2::geom_hline(yintercept = x$target, linetype = 2, colour = "grey45") +
    ggplot2::geom_vline(xintercept = x$n, linetype = 3, colour = "#1d4ed8") +
    ggplot2::geom_line(colour = "#1d4ed8", linewidth = 0.8) +
    ggplot2::geom_point(colour = "#1d4ed8", size = 1.8) +
    ggplot2::scale_y_continuous(limits = c(0, 1),
                                labels = function(v) localise_decimal(format(v), lang)) +
    ggplot2::labs(x = tr(if (x$design == "twoway") "pw_axis_n_cell" else "pw_axis_n", lang),
                  y = tr("pw_axis_power", lang)) +
    ggplot2::theme_minimal(base_size = 12)
}

table_power_curve <- function(x, lang = DEFAULT_LANG) {
  cv <- x$curve
  out <- data.frame(n = cv$n, power = num_fmt(cv$power, 3, lang),
                    mcse = if (x$exact) "-" else num_fmt(cv$mcse, 3, lang),
                    stringsAsFactors = FALSE)
  names(out) <- tr_vec(c("pw_axis_n", "pw_axis_power", "pw_tbl_mcse"), lang)
  out
}

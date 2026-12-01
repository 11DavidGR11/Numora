## ---------------------------------------------------------------------------
## ui_tanda2a.R -- the interface of the categorical and count responses (N17)
## and of the non-linear curves (N18). (UTF-8)
##
## Everything the shared modules call lives here, so that each of them only
## gains a few clearly marked lines ("tanda 2a"):
##   step 2   t2a_vars_ui(), t2a_publish(), t2a_step2_issues()
##   step 4   t2a_curve_model_ui(), t2a_step4_issues(), t2a_shape_ui()
##   run      t2a_run() (pipeline.R)
##   step 5   t2a_results_outputs(), t2a_results_body()
##   report   t2a_methods_paragraph(), t2a_procedures(); the sections of the
##            report and the exported tables: results_registry.R
## Nothing is computed here: every number is a field of categorical_analysis(),
## nonlinear_dose_analysis() or gompertz_analysis().
## ---------------------------------------------------------------------------

## ---------------------------------------------------------------------------
## Step 2: the type of the responses and the form of the dose
## ---------------------------------------------------------------------------

#' The controls of step 2 added by the tanda 2a: the type of the responses
#' (with its columns of trials, exposure or categorical outcomes) and the
#' form of a numeric dose. `keep` is a function returning the current value
#' of an input (isolated), so redrawing keeps what was chosen.
t2a_vars_ui <- function(ns, df, keep, lang = DEFAULT_LANG) {
  if (is.null(df)) return(NULL)
  hidden <- bx_hidden_columns(bx_source(df))
  num <- setdiff(response_candidates(df), hidden)
  txt <- setdiff(group_candidates(df), hidden)
  none <- stats::setNames("", tr("lbl_none", lang))
  pick <- function(id, choices, default = "") {
    v <- keep(id)
    if (length(v) && all(v %in% choices)) v else default
  }
  cond <- function(value, ...) {
    shiny::conditionalPanel(condition = sprintf("input.t2_type == '%s'", value),
                            ns = ns, ...)
  }
  shiny::tagList(
    shiny::radioButtons(
      ns("t2_type"), label = labelled("t2_type", "t2_type_help"),
      choiceNames = lapply(RESPONSE_TYPES, function(t) shiny::tagList(
        i18n(paste0("t2_type_", t), tag = "strong"), i18n_p(paste0("t2_type_", t, "_sub")))),
      choiceValues = RESPONSE_TYPES,
      selected = pick("t2_type", RESPONSE_TYPES, "continuous")),
    cond("categorical",
         shiny::selectizeInput(ns("t2_cat_responses"),
                               label = labelled("t2_cat_responses", "t2_cat_responses_help"),
                               choices = txt, multiple = TRUE,
                               selected = pick("t2_cat_responses", txt, character(0)),
                               options = list(plugins = list("remove_button"))),
         shiny::textInput(ns("t2_event"), label = labelled("t2_event", "t2_event_help"),
                          value = keep("t2_event") %||% "")),
    cond("binomial",
         shiny::selectInput(ns("t2_trials"), label = labelled("t2_trials", "t2_trials_help"),
                            choices = c(none, num), selected = pick("t2_trials", num))),
    cond("count",
         shiny::selectInput(ns("t2_exposure"), label = labelled("t2_exposure", "t2_exposure_help"),
                            choices = c(none, num), selected = pick("t2_exposure", num))),
    shiny::conditionalPanel(
      condition = "input.dose && input.t2_type == 'continuous'", ns = ns,
      shiny::radioButtons(
        ns("t2_dose_model"), label = labelled("t2_dose_model", "t2_dose_model_help"),
        choiceNames = lapply(DOSE_MODELS, function(m) shiny::tagList(
          i18n(paste0("t2_dm_", m), tag = "strong"), i18n_p(paste0("t2_dm_", m, "_sub")))),
        choiceValues = DOSE_MODELS,
        selected = pick("t2_dose_model", DOSE_MODELS, "line")))
  )
}

#' The selection of step 2 with what the tanda 2a adds. Nothing is added
#' while the defaults hold (continuous responses, a straight line), so the
#' variables of every existing analysis stay exactly as they were.
t2a_publish <- function(new, input) {
  type <- input$t2_type %||% "continuous"
  pick <- function(x) if (length(x) == 1 && !is.na(x) && nzchar(x)) x else NULL
  if (type %in% setdiff(RESPONSE_TYPES, "continuous")) {
    new$response_type <- type
    if (identical(type, "categorical")) {
      new$responses <- input$t2_cat_responses %||% character(0)
      new$censored_na <- character(0)
      new$censored_rank <- character(0)
      new$event <- pick(trimws(input$t2_event %||% ""))
    }
    if (identical(type, "binomial")) new$trials_col <- pick(input$t2_trials)
    if (identical(type, "count")) new$exposure_col <- pick(input$t2_exposure)
    return(new)
  }
  dm <- input$t2_dose_model %||% "line"
  if (isTRUE(new$dose) && dm %in% setdiff(DOSE_MODELS, "line")) new$dose_model <- dm
  new
}

#' Checks of a non-linear dose before the run: no block, enough doses for
#' the curve (in each condition), and a second factor read as the condition.
validate_nonlinear <- function(df, v) {
  if (!is_nonlinear_dose_mode(v)) return(list())
  out <- list()
  if (!is.null(v$block) && nzchar(v$block %||% "")) {
    return(list(issue("error", "val_nl_block", block = v$block)))
  }
  m <- dose_model_of(v)
  vals <- dose_values(df[[v$group]])
  if (is.null(vals) || length(unique(vals)) < NL_MIN_DOSES[[m]]) {
    return(list(issue("error", "val_nl_too_few_doses", var = v$group, n = NL_MIN_DOSES[[m]])))
  }
  if (!is.null(v$factor2) && nzchar(v$factor2 %||% "")) {
    out <- c(out, list(issue("info", "val_nl_condition", f2 = v$factor2)))
  }
  out
}

#' The issues of step 2 for the tanda 2a (list() otherwise): categorical
#' responses replace the checks of numeric responses.
t2a_step2_issues <- function(df, v, action) {
  if (is_categorical_mode(v)) return(validate_categorical(df, v, action))
  validate_nonlinear(df, v)
}

## ---------------------------------------------------------------------------
## Step 4
## ---------------------------------------------------------------------------

#' The form of the curves over time: the mixed model of level and trend
#' (curves_analysis(), by default) or the modified Gompertz of each unit and,
#' with the Gompertz, the threshold below which a unit «does not produce»
#' (Numora 1.2.1, NB-6; gz_no_production()).
#'
#' @param zero_pct the percentage shown in the threshold (the default, a
#'   restored one or the one on screen).
t2a_curve_model_ui <- function(ns, selected = NULL, zero_pct = GZ_ZERO_PCT_DEFAULT) {
  shiny::tagList(
    shiny::radioButtons(
      ns("curve_model"), label = labelled("t2_curve_model", "t2_curve_model_help"),
      choiceNames = list(
        shiny::tagList(i18n("t2_cm_mixed", tag = "strong"), i18n_p("t2_cm_mixed_sub")),
        shiny::tagList(i18n("t2_cm_gompertz", tag = "strong"), i18n_p("t2_cm_gompertz_sub"))),
      choiceValues = c("mixed", "gompertz"),
      selected = if (identical(selected, "gompertz")) "gompertz" else "mixed"),
    shiny::conditionalPanel(
      "input.curve_model == 'gompertz'", ns = ns,
      shiny::numericInput(ns("gz_zero_pct"),
                          label = labelled("t2_gz_zero_pct", "t2_gz_zero_pct_help"),
                          value = gz_zero_pct_of(zero_pct), min = 0, max = 99, step = 1,
                          width = "260px")))
}

#' The issues of step 4 for the tanda 2a, or NULL when the analysis is not
#' one of its kinds (the shared checks then run as before).
t2a_step4_issues <- function(d, v, action, validate_selection_fun) {
  if (is_categorical_mode(v)) return(validate_categorical(d, v, action))
  if (is_nonlinear_dose_mode(v)) {
    return(c(validate_selection_fun(), validate_nonlinear(d, v)))
  }
  NULL
}

#' The figures of step 4 for categorical responses and non-linear doses.
t2a_shape_ui <- function(d, v, lang = DEFAULT_LANG) {
  counts <- as.integer(table(d[[v$group]]))
  counts <- counts[counts > 0]
  n_min <- if (length(counts)) min(counts) else 0L
  if (is_categorical_mode(v)) {
    return(shiny::tagList(
      stat_row(
        stat_tile("ov_responses", length(v$responses), tone = "accent"),
        stat_tile("tbl_groups", length(counts)),
        stat_tile("tbl_units", sum(counts)),
        stat_tile("tbl_nmin", n_min, tone = if (n_min < 3) "warn" else "ok")),
      note_box(tr(paste0("t2_an_note_", response_type_of(v)), lang), "info")))
  }
  shiny::tagList(
    stat_row(
      stat_tile("ov_responses", length(v$responses), tone = "accent"),
      stat_tile("ds_tbl_dose", length(counts)),
      stat_tile("tbl_units", sum(counts)),
      stat_tile("tbl_nmin", n_min, tone = if (n_min < 2) "warn" else "ok")),
    note_box(tr(paste0("t2_an_note_", dose_model_of(v)), lang), "info"))
}

## ---------------------------------------------------------------------------
## The run (pipeline.R)
## ---------------------------------------------------------------------------

#' The state of an analysis of the tanda 2a, or NULL when `v` and `options`
#' ask for none of them. `ctx` carries what run_analysis() already has.
#'
#' @param where "units" (before the curves: Gompertz and categorical) or
#'   "doses" (after the validation controls: the non-linear dose).
t2a_run <- function(where, ctx) {
  v <- ctx$v; options <- ctx$options; u <- ctx$u
  state_of <- function(kind, value, issues, validation = NULL) {
    st <- list(oneway = NULL, independence = NULL, twoway = NULL, sensitivity = NULL,
               filter_summary = ctx$filter_summary, filter = ctx$filter,
               exclusions = ctx$exclusions, unit = u, vars = v,
               source_name = ctx$source_name, validation = validation,
               data = ctx$adata, options = options, issues = issues)
    st[[kind]] <- value
    st$provenance <- build_provenance(ctx$source_name, ctx$source_hash, ctx$raw, ctx$adata,
                                      options, v, u, ctx$exclusions, ctx$filter,
                                      validation = validation)
    st
  }
  fail <- function(iss) stop_issue(issues_of(iss, "error")[[1]])
  if (identical(where, "categorical")) {
    if (!is_categorical_mode(v)) return(NULL)
    ci <- validate_categorical(ctx$adata, v, u$decision$action)
    if (has_errors(ci)) fail(ci)
    cx <- categorical_analysis(
      ctx$adata, v$responses, v$group, type = response_type_of(v),
      trials = v$trials_col, exposure = v$exposure_col, block = v$block,
      alpha = options$alpha, roles = ctx$role_of, adjust = ctx$adjust,
      comparisons = options$comparisons %||% "all", reference = options$reference_level,
      seed = options$seed %||% 1234, event = v$event)
    return(state_of("categorical", cx, add_issues(ctx$issues, c(ci, categorical_issues(cx)))))
  }
  if (identical(where, "gompertz")) {
    if (!identical(u$decision$action, "curves") || !is_gompertz_mode(options)) return(NULL)
    tm <- curves_time(ctx$adata, v$group, v$id_col, u$structure$time_cols, v$order_col)
    cv <- validate_curves(ctx$adata, v$group, v$id_col, v$factor2, v$block, tm)
    if (has_errors(cv)) fail(cv)
    gx <- gompertz_analysis(ctx$adata, v$responses, v$group, v$id_col, tm,
                            alpha = options$alpha, roles = ctx$role_of, adjust = ctx$adjust,
                            comparisons = options$comparisons %||% "all",
                            reference = options$reference_level,
                            zero_pct = gz_zero_pct_of(options$gz_zero_pct))
    return(state_of("nonlinear", gx, add_issues(ctx$issues, c(cv, nonlinear_issues(gx)))))
  }
  if (identical(where, "doses")) {
    if (!is_nonlinear_dose_mode(v)) return(NULL)
    ni <- validate_nonlinear(ctx$adata, v)
    if (has_errors(ni)) fail(ni)
    nx <- nonlinear_dose_analysis(ctx$adata, v$responses, v$group, condition = v$factor2,
                                  model = dose_model_of(v), alpha = options$alpha,
                                  roles = ctx$role_of, adjust = ctx$adjust,
                                  reference = options$reference_level)
    return(state_of("nonlinear", nx, add_issues(ctx$issues, c(ni, nonlinear_issues(nx))),
                    validation = ctx$validation))
  }
  NULL
}

## ---------------------------------------------------------------------------
## Shared pieces of the cards
## ---------------------------------------------------------------------------

t2_fact <- function(label, value) {
  if (is.null(value) || !length(value) || is.na(value) || !nzchar(value)) return("")
  paste0("<dt>", html_escape(label), "</dt><dd>", html_escape(value), "</dd>")
}

t2_sig_badge <- function(p_adj, family, alpha, lang) {
  if (is.na(p_adj)) return("")
  yes <- p_adj < alpha
  expl <- identical(family, "exploratory")
  key <- if (expl) paste0("sig_hint_", if (yes) "yes" else "no") else
    paste0("t2_sig_", if (yes) "yes" else "no")
  paste0("<span class='rc-badge rc-sig rc-sig-", if (yes) "yes" else "no",
         if (expl) " rc-sig-hint", "'>", html_escape(tr(key, lang)), "</span>")
}

t2_role_badge <- function(family, lang) {
  paste0("<span class='rc-badge' tabindex='0' title='",
         html_escape(tr(paste0("role_tip_", family), lang)), "'>",
         html_escape(tr(paste0("role_", family), lang)), "</span>")
}

t2_card <- function(name, badges, sub, lead, facts, interp, extra = "", why = character(0), lang) {
  paste0("<div class='rc-card'><div class='rc-head'><span class='rc-name'>",
         html_escape(name), "</span>", badges, "</div><div class='rc-sub'>",
         html_escape(sub), "</div>", lead,
         if (nzchar(facts)) paste0("<dl class='rc-facts'>", facts, "</dl>"),
         "<p class='rc-interp'>", html_escape(interp), "</p>", extra,
         if (length(why)) paste0("<details class='rc-why'><summary>", html_escape(tr("res_why", lang)),
                                 "</summary><ol>", paste0("<li>", html_escape(why), "</li>", collapse = ""),
                                 "</ol></details>"),
         "</div>")
}

t2_lead <- function(label, value, ci_text = "") {
  paste0("<div class='rc-est'><span class='rc-label'>", html_escape(label),
         "</span><span class='rc-value'>", html_escape(value), "</span>",
         if (nzchar(ci_text)) paste0("<span class='rc-ci'>", html_escape(ci_text), "</span>"),
         "</div>")
}

#' "IC 95 %" or "IC 97,5 % (Bonferroni)".
t2_ci_level_text <- function(conf, type, lang) {
  paste0(tr("ci_level", lang, conf = localise_decimal(format(round(100 * conf, 1)), lang)),
         if (!is.na(type)) paste0(" (", tr(paste0("ci_", type), lang), ")"))
}

## ---------------------------------------------------------------------------
## Categorical, binomial and count responses
## ---------------------------------------------------------------------------

#' A ratio (risk ratio, odds ratio) with its interval, as the cards and the
#' tables print it: «∞ [1,78; ∞)» when there is no event in the reference
#' condition and «0 [0; 0,56]» when there is none in the other (NB-11); «-»
#' when it does not exist.
ratio_ci_text <- function(est, lo, hi, digits, lang = DEFAULT_LANG) {
  # an exact 0 (no event) is written as 0, not 0,000
  lim <- function(x) if (x == 0) "0" else ci_lim_fmt(x, digits, lang)
  vapply(seq_along(est), function(i) {
    if (is.na(est[i])) return("-")
    e <- if (is.infinite(est[i])) "∞" else lim(est[i])
    if (is.na(lo[i]) || is.na(hi[i])) return(e)
    paste0(e, " [", lim(lo[i]), list_sep(lang),
           if (is.infinite(hi[i])) "∞)" else paste0(lim(hi[i]), "]"))
  }, character(1))
}

#' The result cards of categorical responses, one per response: the global
#' test first, then each pair of conditions with its measure.
categorical_cards_html <- function(cx, lang = DEFAULT_LANG, source = NULL, pretty_units = FALSE) {
  if (is.null(cx) || is.null(cx$global)) return("")
  L <- function(key, ...) tr(key, lang, ...)
  alpha <- cx$alpha %||% 0.05
  glab <- column_label(source, cx$group, lang)
  one <- function(i) {
    g <- cx$global[i, ]
    r <- g$Parameter
    has_p <- !is.na(g$P_value)
    sub <- L(paste0("t2_cat_sub_", cx$type), group = glab)
    lead <- if (has_p) t2_lead(L(paste0("t2_test_", g$Test)),
                               paste0(num_fmt(g$Statistic, 2, lang), " (", L("tbl_df"), " ",
                                      num_fmt(g$df1, 0, lang),
                                      if (!is.na(g$df2)) paste0("; ", num_fmt(g$df2, 0, lang)), ")"),
                               p_eq(g$P_value, lang)) else ""
    facts <- paste0(
      if (has_p) t2_fact(L("tbl_padj"), padj_fmt(g$P_adj, g$P_adjust_method, g$m, lang)),
      t2_fact(L("tbl_units"), as.character(g$N)),
      if (!is.na(g$Effect)) t2_fact(L("t2_cramer_v"), num_fmt(g$Effect, 2, lang)),
      if (!is.na(g$Min_expected)) t2_fact(L("t2_min_expected"), num_fmt(g$Min_expected, 2, lang)),
      if (!is.na(g$Dispersion)) t2_fact(L("t2_dispersion"),
                                        paste0(num_fmt(g$Dispersion, 2, lang), " (", p_eq(g$Dispersion_p, lang), ")")),
      if (!is.na(g$Event)) t2_fact(L("t2_event_counted"), g$Event))
    ct <- cx$contrasts[cx$contrasts$Parameter == r, , drop = FALSE]
    pairs <- if (nrow(ct)) {
      rows <- vapply(seq_len(nrow(ct)), function(k) {
        x <- ct[k, ]
        dg <- if (x$Measure == "diff") 2 else auto_digits(c(x$Estimate, x$CI_low, x$CI_high))
        est <- if (is.na(x$Estimate)) L(paste0("t2_status_", x$Status)) else paste0(
          num_fmt(x$Estimate, dg, lang),
          if (!is.na(x$CI_low)) paste0(" ", ci_fmt(x$CI_low, x$CI_high, dg, lang)),
          # with two categories, the risk ratio next to the difference (NB-11)
          if (identical(x$Measure, "diff") && !is.na(x$RR)) {
            paste0(" · ", L("t2_rr_short"), " ",
                   ratio_ci_text(x$RR, x$RR_low, x$RR_high,
                                 auto_digits(c(x$RR, x$RR_low, x$RR_high)), lang))
          })
        paste0("<dt>", html_escape(x$Contrast), "</dt><dd>", html_escape(est), " · ",
               html_escape(padj_fmt(x$P_adj, x$P_adjust_method, x$m, lang)), "</dd>")
      }, character(1))
      x1 <- ct[1, ]
      paste0("<details class='rc-why rc-details' open><summary>",
             html_escape(L(paste0("t2_measure_", x1$Measure, if (x1$Measure %in% c("rr") && cx$type == "count") "_rate"))),
             if (!is.na(x1$Conf_level) && x1$Measure != "cramer_v") {
               html_escape(paste0(" · ", t2_ci_level_text(x1$Conf_level, x1$CI_type, lang)))
             },
             "</summary><dl class='rc-facts'>", paste(rows, collapse = ""), "</dl></details>")
    } else ""
    sig_yes <- has_p && isTRUE(g$P_adj < alpha)
    interp <- if (!has_p) L("t2_interp_none") else
      L(if (sig_yes) "t2_cat_interp_yes" else "t2_cat_interp_no", group = glab)
    why <- c(L(paste0("t2_cat_why_", cx$type)),
             if (identical(cx$type, "categorical")) L("t2_cat_why_fisher", min = CAT_MIN_EXPECTED)
             else L("t2_cat_why_dispersion"),
             L("t2_why_unit"))
    t2_card(column_axis_label(source, r, lang, pretty = pretty_units),
            paste0(t2_sig_badge(g$P_adj, g$Family, alpha, lang), t2_role_badge(g$Family, lang)),
            sub, lead, facts, interp, pairs, why, lang)
  }
  paste0("<div class='rcards'>",
         paste(vapply(seq_len(nrow(cx$global)), one, character(1)), collapse = ""), "</div>")
}

#' The global test of every response.
table_cat_global <- function(cx, lang = DEFAULT_LANG) {
  g <- cx$global
  if (is.null(g) || !nrow(g)) return(NULL)
  out <- data.frame(
    Parameter = g$Parameter,
    Test = tr_vec(paste0("t2_test_", ifelse(is.na(g$Test), "none", g$Test)), lang),
    Stat = num_fmt(g$Statistic, 2, lang),
    df = ifelse(is.na(g$df2), num_fmt(g$df1, 0, lang),
                paste0(num_fmt(g$df1, 0, lang), "; ", num_fmt(g$df2, 0, lang))),
    p = p_fmt(g$P_value, lang = lang), p_adj = p_fmt(g$P_adj, lang = lang),
    N = g$N, Effect = num_fmt(g$Effect, 2, lang),
    MinE = num_fmt(g$Min_expected, 2, lang), Disp = num_fmt(g$Dispersion, 2, lang),
    Family = tr_vec(paste0("role_", g$Family), lang), stringsAsFactors = FALSE)
  names(out) <- tr_vec(c("tbl_parameter", "tbl_test", "tbl_stat", "tbl_df", "tbl_p", "tbl_padj",
                         "tbl_units", "t2_cramer_v", "t2_min_expected", "t2_dispersion",
                         "tbl_family"), lang)
  out
}

#' Every pair of conditions of every response.
table_cat_pairs <- function(cx, lang = DEFAULT_LANG) {
  ct <- cx$contrasts
  if (is.null(ct) || !nrow(ct)) return(NULL)
  fmt_ci <- function(e, lo, hi, dg) ifelse(is.na(e), "-", paste(num_fmt(e, dg, lang), ci_fmt(lo, hi, dg, lang)))
  out <- do.call(rbind, lapply(seq_len(nrow(ct)), function(k) {
    x <- ct[k, ]
    dg <- if (x$Measure == "diff") 3 else auto_digits(c(x$Estimate, x$CI_low, x$CI_high))
    data.frame(
      Parameter = x$Parameter, Contrast = x$Contrast, n = paste0(x$n_b, " / ", x$n_a),
      Measure = tr(paste0("t2_measure_", x$Measure, if (x$Measure == "rr" && cx$type == "count") "_rate"), lang),
      Estimate = if (is.na(x$Estimate)) tr(paste0("t2_status_", x$Status), lang) else
        fmt_ci(x$Estimate, x$CI_low, x$CI_high, dg),
      # ∞ or 0 with the bound that closes (NB-11)
      OR = ratio_ci_text(x$OR, x$OR_low, x$OR_high, auto_digits(c(x$OR, x$OR_high)), lang),
      RR = ratio_ci_text(x$RR, x$RR_low, x$RR_high, auto_digits(c(x$RR, x$RR_high)), lang),
      Test = tr(paste0("t2_test_", ifelse(is.na(x$Test), "none", x$Test)), lang),
      p = p_fmt(x$P_value, lang = lang), p_adj = p_fmt(x$P_adj, lang = lang),
      CI = paste0(round(100 * x$Conf_level, 1), " %",
                  if (!is.na(x$CI_type)) paste0(" (", tr(paste0("ci_", x$CI_type), lang), ")") else ""),
      stringsAsFactors = FALSE)
  }))
  names(out) <- tr_vec(c("tbl_parameter", "tbl_comparison", "t2_tbl_n_ba", "t2_tbl_measure",
                         "tbl_estimate_ci", "t2_tbl_or", "t2_tbl_rr", "tbl_test", "tbl_p",
                         "tbl_padj", "t2_tbl_ci_level"), lang)
  if (identical(cx$type, "categorical")) return(out)
  out[, -c(6, 7)]
}

#' What each condition holds: proportions (with Wilson's interval), the
#' categories, or the pooled rate of the binomial or Poisson model.
table_cat_desc <- function(cx, lang = DEFAULT_LANG) {
  d <- cx$desc
  if (is.null(d) || !nrow(d)) return(NULL)
  if (identical(cx$type, "categorical")) {
    out <- data.frame(Parameter = d$Parameter, Group = d$Group, Category = d$Category,
                      n = d$n, Count = d$Count, Prop = num_fmt(100 * d$Prop, 1, lang),
                      CI = ci_fmt(100 * d$Low, 100 * d$High, 1, lang), stringsAsFactors = FALSE)
    names(out) <- tr_vec(c("tbl_parameter", "tbl_group", "t2_tbl_category", "tbl_n",
                           "t2_tbl_count", "t2_tbl_pct", "t2_tbl_ci95"), lang)
    return(out)
  }
  rate <- identical(cx$type, "count")
  dg <- if (rate) auto_digits(d$Rate) else 1
  sc <- if (rate) 1 else 100
  out <- data.frame(Parameter = d$Parameter, Group = d$Group, Units = d$Units, Events = d$Events,
                    Total = num_fmt(d$Total, auto_digits(d$Total, default = 0), lang),
                    Rate = num_fmt(sc * d$Rate, dg, lang),
                    CI = ci_fmt(sc * d$Low, sc * d$High, dg, lang), stringsAsFactors = FALSE)
  names(out) <- tr_vec(c("tbl_parameter", "tbl_group", "tbl_units", "t2_tbl_events",
                         if (rate) "t2_tbl_exposure" else "t2_tbl_trials",
                         if (rate) "t2_tbl_rate" else "t2_tbl_pct", "t2_tbl_ci95_disp"), lang)
  out
}

#' The proportion (or rate) of each condition with its interval; with more
#' than two categories, the share of each category.
plot_categorical <- function(cx, response, data = NULL, ylab = NULL, lang = DEFAULT_LANG,
                             base_size = 12) {
  d <- cx$desc[cx$desc$Parameter == response, , drop = FALSE]
  if (is.null(d) || !nrow(d)) return(NULL)
  d$Group <- factor(d$Group, levels = cx$levels)
  if (identical(cx$type, "categorical") && length(unique(d$Category)) > 1) {
    d$Category <- factor(d$Category, levels = unique(d$Category))
    return(ggplot2::ggplot(d, ggplot2::aes(x = Group, y = 100 * Prop, fill = Category)) +
             ggplot2::geom_col(width = 0.7, colour = "white") +
             ggplot2::scale_fill_manual(values = group_colours(nlevels(d$Category)), name = NULL) +
             ggplot2::labs(x = NULL, y = tr("t2_plot_y_pct", lang), title = ylab,
                           caption = tr("t2_plot_caption_cat", lang)) + app_theme(base_size))
  }
  rate <- identical(cx$type, "count")
  sc <- if (rate) 1 else 100
  if (identical(cx$type, "categorical")) d$Rate <- d$Prop
  p <- ggplot2::ggplot(d, ggplot2::aes(x = Group, y = sc * Rate))
  if (!identical(cx$type, "categorical") && !is.null(data) && response %in% names(data)) {
    y <- as_numeric_response(data[[response]])
    den <- if (rate) {
      if (length(cx$exposure) && nzchar(cx$exposure %||% "")) as_numeric_response(data[[cx$exposure]]) else 1
    } else if (length(cx$trials) && nzchar(cx$trials %||% "")) as_numeric_response(data[[cx$trials]]) else 1
    pts <- data.frame(Group = factor(as.character(data[[cx$group]]), levels = cx$levels),
                      v = sc * y / den)
    pts <- pts[!is.na(pts$Group) & is.finite(pts$v), , drop = FALSE]
    p <- p + ggplot2::geom_point(data = pts, ggplot2::aes(x = Group, y = v), colour = "grey55",
                                 alpha = 0.7, size = 1.8,
                                 position = ggplot2::position_jitter(width = 0.08, height = 0, seed = 1))
  }
  p + ggplot2::geom_errorbar(ggplot2::aes(ymin = sc * Low, ymax = sc * High), width = 0.15,
                             colour = OKABE_ITO[1], linewidth = 0.8) +
    ggplot2::geom_point(colour = OKABE_ITO[1], size = 3.2, shape = 18) +
    ggplot2::labs(x = NULL, y = tr(if (rate) "t2_plot_y_rate" else "t2_plot_y_pct", lang), title = ylab,
                  caption = tr(if (identical(cx$type, "categorical")) "t2_plot_caption_prop" else
                    "t2_plot_caption_glm", lang)) + app_theme(base_size)
}

## ---------------------------------------------------------------------------
## Non-linear curves
## ---------------------------------------------------------------------------

#' Term names on the page.
t2_term <- function(x, lang) tr_vec(paste0("t2_term_", x), lang)

#' An interval whose profile may leave one bound open (NA): the open side is
#' written as 0 (a positive parameter or a ratio) or ±∞, with a parenthesis,
#' so the bound that did close is still shown.
t2_ci_fmt <- function(lo, hi, digits, lang, positive = FALSE) {
  positive <- rep_len(positive %in% TRUE, length(lo))
  vapply(seq_along(lo), function(i) {
    if (is.na(lo[i]) && is.na(hi[i])) return("-")
    if (!is.na(lo[i]) && !is.na(hi[i])) return(ci_fmt(lo[i], hi[i], digits, lang))
    a <- if (is.na(lo[i])) paste0("(", if (positive[i]) "0" else "−∞") else
      paste0("[", ci_lim_fmt(lo[i], digits, lang))
    b <- if (is.na(hi[i])) "∞)" else paste0(ci_lim_fmt(hi[i], digits, lang), "]")
    paste0(a, list_sep(lang), b)
  }, character(1))
}

#' Parameters that are positive by construction (fitted on the log scale).
T2_POSITIVE_TERMS <- c("ec50", "ks", "hill")

#' What a Gompertz comparison did with the units that do not produce (NB-6):
#' «· con 1 unidad sin producción como P = 0» for P, «· sin 1 unidad que no
#' produce» for Rm and lambda; "" when there is none (or not a Gompertz row).
gz_zero_suffix <- function(x, lang = DEFAULT_LANG) {
  nz <- (x$n_zero_a %||% 0) + (x$n_zero_b %||% 0)
  if (!isTRUE(nz > 0) || identical(x$Status, "units_lost")) return("")
  paste0(" · ", tr(if (identical(x$Question, "P")) "t2_gz_zero_in_p" else "t2_gz_zero_out",
                   lang, n = nz))
}

#' The result cards of a non-linear dose–response or of the Gompertz curves.
nonlinear_cards_html <- function(nx, lang = DEFAULT_LANG, source = NULL, pretty_units = FALSE) {
  if (is.null(nx)) return("")
  L <- function(key, ...) tr(key, lang, ...)
  alpha <- nx$alpha %||% 0.05
  gz <- identical(nx$kind, "gompertz")
  glab <- column_label(source, nx$group, lang)
  one <- function(r) {
    fam <- nx$roles[[r]] %||% "primary"
    ct <- nx$contrasts
    ct <- if (!is.null(ct)) ct[ct$Parameter == r, , drop = FALSE]
    has_ct <- !is.null(ct) && nrow(ct) > 0 && any(!is.na(ct$P_value))
    sig <- if (has_ct) t2_sig_badge(min(ct$P_adj, na.rm = TRUE), fam, alpha, lang) else ""
    sub <- if (gz) L("t2_gz_sub", group = glab) else L(paste0("t2_nl_sub_", nx$model), dose = glab)
    lead <- ""; facts <- ""; interp <- ""
    if (gz) {
      d <- nx$desc[nx$desc$Parameter == r, , drop = FALSE]
      u <- nx$units[nx$units$Parameter == r, , drop = FALSE]
      facts <- paste(vapply(nx$levels, function(l) {
        x <- d[d$Group == l, , drop = FALSE]
        if (!nrow(x) || all(x$n == 0)) return(t2_fact(l, L("t2_status_no_fit")))
        val <- paste(vapply(GOMPERTZ_TERMS, function(tm) {
          m <- x$Mean[x$Term == tm]
          paste0(t2_term(tm, lang), " ", num_fmt(m, auto_digits(m), lang))
        }, character(1)), collapse = " · ")
        # units with a curve / units, and those that do not produce (NB-6)
        nz <- x$n_zero[1] %||% 0
        t2_fact(paste0(l, " (", x$n[x$Term == "Rm"], "/", x$n_units[1],
                       if (isTRUE(nz > 0)) paste0(" · ", L("t2_gz_n_zero", n = nz)), ")"), val)
      }, character(1)), collapse = "")
      n_lost <- sum(u$Status %in% c("no_fit", "too_few"))
      n_zero <- sum(u$Status %in% "no_production")
      interp <- paste(c(
        if (n_zero) L("t2_gz_interp_zero", n = n_zero),
        if (n_lost) L("t2_gz_interp_missing", n = n_lost),
        if (!n_zero && !n_lost) L("t2_gz_interp")), collapse = " ")
    } else {
      p <- nx$params[nx$params$Parameter == r, , drop = FALSE]
      f <- nx$fits[nx$fits$Parameter == r, , drop = FALSE]
      key <- if (nx$model == "4pl") "ec50" else "mumax"
      lead_rows <- p[p$Term == key, , drop = FALSE]
      if (nrow(lead_rows) == 1) {
        x <- lead_rows[1, ]
        dg <- auto_digits(c(x$Estimate, x$CI_low, x$CI_high))
        lead <- t2_lead(t2_term(key, lang), num_fmt(x$Estimate, dg, lang),
                        paste0(tr("ci_level", lang, conf = round(100 * x$Conf_level, 1)), " (",
                               L(paste0("t2_ci_", x$CI_method)), ") ",
                               t2_ci_fmt(x$CI_low, x$CI_high, dg, lang, key %in% T2_POSITIVE_TERMS)))
      }
      facts <- paste(vapply(seq_len(nrow(f)), function(k) {
        fk <- f[k, ]
        pk <- p[p$Condition == fk$Condition, , drop = FALSE]
        lab <- if (nzchar(fk$Condition)) fk$Condition else L("t2_nl_fit")
        if (fk$Status != "ok") return(t2_fact(lab, L(paste0("t2_status_", fk$Status))))
        val <- paste(vapply(seq_len(nrow(pk)), function(j) {
          dg <- auto_digits(c(pk$Estimate[j], pk$CI_low[j], pk$CI_high[j]))
          paste0(t2_term(pk$Term[j], lang), " ", num_fmt(pk$Estimate[j], dg, lang), " ",
                 t2_ci_fmt(pk$CI_low[j], pk$CI_high[j], dg, lang, pk$Term[j] %in% T2_POSITIVE_TERMS))
        }, character(1)), collapse = " · ")
        t2_fact(lab, paste0(val, " · R² ", num_fmt(fk$R2, 2, lang),
                            if (!is.na(fk$LOF_p)) paste0(" · ", L("ds_lof"), " ", p_eq(fk$LOF_p, lang))))
      }, character(1)), collapse = "")
      bad <- f$Status != "ok"
      interp <- if (all(bad)) L("t2_nl_interp_none") else
        if (any(f$LOF_p < 0.05, na.rm = TRUE)) L("t2_nl_interp_lof") else L(paste0("t2_nl_interp_", nx$model))
    }
    # also the comparisons not tested, with the reason (NB-6)
    pairs <- if (has_ct || (!is.null(ct) && any(ct$Status %in% "units_lost"))) {
      rows <- vapply(seq_len(nrow(ct)), function(k) {
        x <- ct[k, ]
        dg <- auto_digits(c(x$Estimate, x$CI_low, x$CI_high))
        est <- if (identical(x$Status, "units_lost")) L("t2_status_units_lost") else
          if (is.na(x$Estimate)) L("t2_status_no_fit") else
          paste(num_fmt(x$Estimate, dg, lang), t2_ci_fmt(x$CI_low, x$CI_high, dg, lang, isTRUE(x$Ratio)))
        paste0("<dt>", html_escape(paste0(L(paste0("t2_q_", x$Question)), ": ", x$Contrast)),
               "</dt><dd>", html_escape(est), " · ",
               html_escape(padj_fmt(x$P_adj, x$P_adjust_method, x$m, lang)),
               html_escape(gz_zero_suffix(x, lang)), "</dd>")
      }, character(1))
      paste0("<details class='rc-why rc-details' open><summary>",
             html_escape(L(if (gz) "t2_gz_compare" else "t2_nl_compare")),
             "</summary><dl class='rc-facts'>", paste(rows, collapse = ""), "</dl></details>")
    } else ""
    why <- if (gz) c(L("t2_gz_why_model"), L("t2_gz_why_units"), L("t2_why_starts")) else
      c(L(paste0("t2_nl_why_", nx$model)), L("t2_nl_why_ci"),
        if (!is.null(nx$contrasts)) L("t2_nl_why_compare"), L("t2_why_starts"))
    t2_card(column_axis_label(source, r, lang, pretty = pretty_units),
            paste0(sig, t2_role_badge(fam, lang)), sub, lead, facts, interp, pairs, why, lang)
  }
  paste0("<div class='rcards'>", paste(vapply(nx$responses, one, character(1)), collapse = ""), "</div>")
}

#' The parameters of every curve (dose–response) or of every condition
#' (Gompertz: mean and SD of the units).
table_nl_params <- function(nx, lang = DEFAULT_LANG) {
  if (identical(nx$kind, "gompertz")) {
    d <- nx$desc
    if (is.null(d) || !nrow(d)) return(NULL)
    out <- do.call(rbind, lapply(split_ordered(d, paste(d$Parameter, d$Term)), function(x) {
      dg <- auto_digits(c(x$Mean, x$SD))
      # the units that do not produce (NB-6): in P as 0, out of Rm and lambda
      nz <- x$n_zero %||% rep(0L, nrow(x))
      data.frame(Parameter = x$Parameter, Term = t2_term(x$Term, lang), Group = x$Group,
                 n = paste0(x$n, " / ", x$n_units),
                 Zero = ifelse(nz == 0, "-", vapply(seq_along(nz), function(i) {
                   tr(if (identical(x$Term[i], "P")) "t2_gz_zero_as0" else "t2_gz_zero_left",
                      lang, n = nz[i])
                 }, character(1))),
                 Mean = num_fmt(x$Mean, dg, lang),
                 SD = num_fmt(x$SD, dg, lang), stringsAsFactors = FALSE)
    }))
    rownames(out) <- NULL
    names(out) <- tr_vec(c("tbl_parameter", "tbl_term", "tbl_group", "t2_tbl_fitted",
                           "t2_tbl_zero", "rx_tbl_mean", "tbl_sd"), lang)
    return(out)
  }
  p <- nx$params
  if (is.null(p) || !nrow(p)) return(NULL)
  out <- do.call(rbind, lapply(seq_len(nrow(p)), function(k) {
    x <- p[k, ]; dg <- auto_digits(c(x$Estimate, x$CI_low, x$CI_high))
    data.frame(Parameter = x$Parameter, Condition = if (nzchar(x$Condition)) x$Condition else "-",
               Term = t2_term(x$Term, lang), Estimate = num_fmt(x$Estimate, dg, lang),
               SE = num_fmt(x$SE, dg, lang),
               CI = t2_ci_fmt(x$CI_low, x$CI_high, dg, lang, x$Term %in% T2_POSITIVE_TERMS),
               Method = tr(paste0("t2_ci_", x$CI_method), lang), stringsAsFactors = FALSE)
  }))
  names(out) <- tr_vec(c("tbl_parameter", "t2_tbl_condition", "tbl_term", "t2_tbl_estimate",
                         "rx_tbl_se", "t2_tbl_ci95", "t2_tbl_ci_method"), lang)
  out
}

#' How each curve fitted (dose–response) or each unit (Gompertz).
table_nl_fits <- function(nx, lang = DEFAULT_LANG) {
  if (identical(nx$kind, "gompertz")) {
    u <- nx$units
    if (is.null(u) || !nrow(u)) return(NULL)
    out <- do.call(rbind, lapply(split_ordered(u, u$Parameter), function(x) {
      fin <- x$Final %||% rep(NA_real_, nrow(x))
      data.frame(Parameter = x$Parameter, Group = x$Group, Unit = x$Unit, Points = x$n_points,
                 # the final value decides whether the unit produces (NB-6)
                 Final = num_fmt(fin, auto_digits(fin), lang),
                 Status = tr_vec(paste0("t2_status_", x$Status), lang),
                 P = num_fmt(x$P, auto_digits(x$P), lang), Rm = num_fmt(x$Rm, auto_digits(x$Rm), lang),
                 lambda = num_fmt(x$lambda, auto_digits(x$lambda), lang), stringsAsFactors = FALSE)
    }))
    rownames(out) <- NULL
    names(out) <- c(tr_vec(c("tbl_parameter", "tbl_group", "pa_tbl_unit", "cu_tbl_points",
                             "t2_tbl_final", "tbl_status"), lang), t2_term(GOMPERTZ_TERMS, lang))
    return(out)
  }
  f <- nx$fits
  if (is.null(f) || !nrow(f)) return(NULL)
  out <- data.frame(Parameter = f$Parameter,
                    Condition = ifelse(nzchar(f$Condition), f$Condition, "-"),
                    Status = tr_vec(paste0("t2_status_", f$Status), lang), n = f$n,
                    Doses = f$n_doses, df = num_fmt(f$df, 0, lang),
                    Sigma = num_fmt(f$Sigma, auto_digits(f$Sigma), lang),
                    R2 = num_fmt(f$R2, 3, lang), LOF = p_fmt(f$LOF_p, lang = lang),
                    stringsAsFactors = FALSE)
  names(out) <- tr_vec(c("tbl_parameter", "t2_tbl_condition", "tbl_status", "tbl_n",
                         "ds_tbl_dose", "tbl_df", "t2_tbl_sigma", "ds_r2", "ds_lof"), lang)
  out
}

#' The comparisons between conditions.
table_nl_contrasts <- function(nx, lang = DEFAULT_LANG) {
  ct <- nx$contrasts
  if (is.null(ct) || !nrow(ct)) return(NULL)
  out <- do.call(rbind, lapply(seq_len(nrow(ct)), function(k) {
    x <- ct[k, ]; dg <- auto_digits(c(x$Estimate, x$CI_low, x$CI_high))
    data.frame(Parameter = x$Parameter, Question = tr(paste0("t2_q_", x$Question), lang),
               Contrast = x$Contrast,
               Estimate = if (identical(x$Status, "units_lost")) tr("t2_status_units_lost", lang) else
                 if (is.na(x$Estimate)) tr("t2_status_no_fit", lang) else
                 paste(num_fmt(x$Estimate, dg, lang),
                       t2_ci_fmt(x$CI_low, x$CI_high, dg, lang, isTRUE(x$Ratio))),
               Test = if (identical(nx$kind, "gompertz")) {
                 paste0("Welch (", x$n_b, " / ", x$n_a, ")", gz_zero_suffix(x, lang))
               } else
                 paste0("F(1; ", num_fmt(x$df, 0, lang), ") = ", num_fmt(x$F, 2, lang)),
               p = p_fmt(x$P_value, lang = lang), p_adj = p_fmt(x$P_adj, lang = lang),
               CI = paste0(round(100 * x$Conf_level, 1), " %",
                           if (!is.na(x$CI_type)) paste0(" (", tr(paste0("ci_", x$CI_type), lang), ")") else ""),
               stringsAsFactors = FALSE)
  }))
  names(out) <- tr_vec(c("tbl_parameter", "cu_tbl_question", "tbl_comparison", "tbl_estimate_ci",
                         "tbl_test", "tbl_p", "tbl_padj", "t2_tbl_ci_level"), lang)
  out
}

#' The units and the fitted curves. For the 4PL the dose axis is
#' logarithmic and the dose 0 is drawn at half the lowest dose (the caption
#' says so).
plot_nonlinear <- function(nx, response, data = NULL, ylab = NULL, xlab = NULL,
                           lang = DEFAULT_LANG, base_size = 12) {
  if (identical(nx$kind, "gompertz")) {
    d <- nx$points[nx$points$Parameter == response, , drop = FALSE]
    if (is.null(d) || !nrow(d)) return(NULL)
    d$Group <- factor(d$Group, levels = nx$levels)
    ln <- nx$lines[nx$lines$Parameter == response, , drop = FALSE]
    p <- ggplot2::ggplot(d, ggplot2::aes(x = t, y = y, colour = Group)) +
      ggplot2::geom_point(alpha = 0.55, size = 1.5) +
      ggplot2::geom_line(ggplot2::aes(group = Unit), alpha = 0.3, linewidth = 0.4)
    if (!is.null(ln) && nrow(ln)) {
      ln$Group <- factor(ln$Group, levels = nx$levels)
      p <- p + ggplot2::geom_line(data = ln, linewidth = 1.4)
    }
    # with units that do not produce, the mean P counts them as 0 (NB-6)
    zero <- any(nx$units$Parameter == response & nx$units$Status %in% "no_production")
    return(p + ggplot2::scale_colour_manual(values = group_colours(nlevels(d$Group)), name = NULL) +
             ggplot2::labs(x = tr(if (identical(nx$time_kind, "order")) "cu_plot_x_order" else "cu_plot_x_days",
                                  lang, col = nx$time_col %||% ""),
                           y = ylab %||% response,
                           caption = tr(if (zero) "t2_gz_plot_caption_zero" else "t2_gz_plot_caption",
                                        lang)) +
             app_theme(base_size))
  }
  if (is.null(data)) return(NULL)
  y <- as_numeric_response(data[[response]])
  cond <- if (!is.null(nx$condition)) as.character(data[[nx$condition]]) else rep("", nrow(data))
  d <- data.frame(x = nx$x, y = y, Condition = cond)
  d <- d[is.finite(d$x) & is.finite(d$y), , drop = FALSE]
  if (!nrow(d)) return(NULL)
  ln <- nx$lines[nx$lines$Parameter == response, , drop = FALSE]
  log_x <- identical(nx$model, "4pl") && any(d$x > 0)
  x0 <- if (log_x) min(d$x[d$x > 0]) / 2 else 0
  if (log_x) {
    d$x[d$x <= 0] <- x0
    if (!is.null(ln) && nrow(ln)) ln$x[ln$x <= 0] <- x0
  }
  several <- length(nx$conditions) > 1
  d$Condition <- factor(d$Condition, levels = nx$conditions)
  p <- ggplot2::ggplot(d, ggplot2::aes(x = x, y = y, colour = Condition)) +
    ggplot2::geom_point(size = 2, alpha = 0.75)
  if (!is.null(ln) && nrow(ln)) {
    ln$Condition <- factor(ln$Condition, levels = nx$conditions)
    p <- p + ggplot2::geom_line(data = ln, linewidth = 1.1)
  }
  if (log_x) p <- p + ggplot2::scale_x_log10()
  p + ggplot2::scale_colour_manual(values = if (several) group_colours(length(nx$conditions)) else OKABE_ITO[1],
                                   name = NULL, guide = if (several) "legend" else "none") +
    ggplot2::labs(x = xlab %||% nx$group, y = ylab %||% response,
                  caption = tr(if (log_x) "t2_nl_plot_caption_log" else "t2_nl_plot_caption", lang)) +
    app_theme(base_size)
}

## ---------------------------------------------------------------------------
## Methods
## ---------------------------------------------------------------------------

#' The methods paragraph of the analyses of the tanda 2a ("" otherwise).
t2a_methods_paragraph <- function(state, lang = DEFAULT_LANG) {
  L <- function(key, ...) tr(key, lang, ...)
  o <- state$options %||% list()
  dec <- if (lang == "es") "," else "."
  adj_of <- function(ct) {
    a <- unique(ct$P_adjust_method[!is.na(ct$P_value)])
    a[!a %in% c("none", NA)]
  }
  cx <- state$categorical; nx <- state$nonlinear
  if (is.null(cx) && is.null(nx)) return("")
  x <- cx %||% nx
  adj <- unique(c(adj_of(x$global %||% data.frame(P_adjust_method = character(0), P_value = numeric(0))),
                  if (!is.null(x$contrasts)) adj_of(x$contrasts)))
  body <- if (!is.null(cx)) {
    c(L(paste0("t2_meth_", cx$type)),
      if (!identical(cx$type, "categorical")) L("t2_meth_dispersion"),
      if (!identical(cx$type, "categorical") && !is.null(cx$block) && nzchar(cx$block %||% "")) L("t2_meth_block"),
      L(if (identical(cx$comparisons, "control")) "pa_meth_control" else "pa_meth_pairs",
        ref = cx$reference %||% cx$levels[1]),
      L("t2_meth_cat_sim"))
  } else if (identical(nx$kind, "gompertz")) {
    # the threshold of «does not produce» (NB-6), always said: it is part of
    # the method even when no unit fell below it
    pct <- nx$zero_pct %||% 0
    nz <- sum(nx$units$Status %in% "no_production")
    c(L("t2_meth_gompertz"), L("t2_meth_gz_compare"),
      # P, Rm and lambda corrected together (Numora 2.0.0)
      L("t2_meth_gz_joint"),
      if (pct > 0) L("t2_meth_gz_zero", pct = pct, n = nz) else L("t2_meth_gz_zero_off"),
      L(if (identical(nx$comparisons, "control")) "pa_meth_control" else "pa_meth_pairs",
        ref = nx$reference %||% nx$levels[1]),
      L("t2_meth_nl_sim"))
  } else {
    c(L(paste0("t2_meth_", nx$model)), L("t2_meth_nl_ci"),
      if (!is.null(nx$contrasts)) L("t2_meth_nl_compare", ref = nx$reference),
      L("t2_meth_nl_sim"))
  }
  parts <- c(
    L("meth_software", r = R_version_string(), app = APP_NAME, version = APP_VERSION),
    body,
    if (length(adj)) L("t2_meth_adjust", method = paste(adjust_label(adj, lang), collapse = ", ")),
    unit_sentence(state, lang),
    if (!is.null(nx) && !identical(nx$kind, "gompertz")) validation_sentence(state, lang),
    data_handling_sentence(state, lang),
    L("meth_alpha", alpha = format(o$alpha %||% x$alpha, decimal.mark = dec)))
  paste(parts[nzchar(parts)], collapse = " ")
}

#' The procedures cited by the report (report_procedures() hands over).
#' The labels and keys are written in references.R, where test-refs.R
#' looks for them; this function only says which apply.
t2a_procedure_flags <- function(state) {
  cx <- state$categorical; nx <- state$nonlinear
  list(
    categorical = !is.null(cx) && identical(cx$type, "categorical"),
    fisher = !is.null(cx) && any(cx$global$Test %in% c("fisher", "fisher_mc")) ||
      (!is.null(cx$contrasts) && any(cx$contrasts$Test %in% c("fisher", "fisher_mc"))),
    binary = !is.null(cx) && any(cx$contrasts$Measure == "diff"),
    glm = !is.null(cx) && !identical(cx$type, "categorical"),
    quasi = !is.null(cx) && any(cx$global$Quasi %in% TRUE),
    dose4 = !is.null(nx) && identical(nx$model, "4pl"),
    monod = !is.null(nx) && identical(nx$model, "monod"),
    nl_compare = !is.null(nx) && !identical(nx$kind, "gompertz") && !is.null(nx$contrasts),
    gompertz = !is.null(nx) && identical(nx$kind, "gompertz"),
    adjust = unique(c((cx %||% nx)$global$P_adjust_method, (cx %||% nx)$contrasts$P_adjust_method)))
}

## ---------------------------------------------------------------------------
## Step 5: outputs and page
## ---------------------------------------------------------------------------

#' The outputs of the results page for the tanda 2a. Returns the reactive
#' figure, for the export module.
t2a_results_outputs <- function(input, output, session, res, rv, dt) {
  ns <- session$ns
  kind <- function() if (!is.null(res()$categorical)) "categorical" else "nonlinear"
  obj <- function() res()$categorical %||% res()$nonlinear
  output$t2_global_tab <- DT::renderDT(dt(table_cat_global(res()$categorical, rv$lang)))
  output$t2_pairs_tab <- DT::renderDT(dt(table_cat_pairs(res()$categorical, rv$lang)))
  output$t2_desc_tab <- DT::renderDT(dt(table_cat_desc(res()$categorical, rv$lang)))
  output$t2_params_tab <- DT::renderDT(dt(if (!is.null(res()$nonlinear)) table_nl_params(res()$nonlinear, rv$lang)))
  output$t2_fits_tab <- DT::renderDT(dt(if (!is.null(res()$nonlinear)) table_nl_fits(res()$nonlinear, rv$lang)))
  output$t2_contr_tab <- DT::renderDT(dt(if (!is.null(res()$nonlinear)) table_nl_contrasts(res()$nonlinear, rv$lang)))
  output$t2_plot_controls <- shiny::renderUI({
    x <- obj()
    shiny::req(x)
    sel <- shiny::isolate(input$t2_plot_var)
    if (is.null(sel) || !sel %in% x$responses) sel <- x$responses[1]
    shiny::div(class = "plot-controls",
               shiny::selectInput(ns("t2_plot_var"), label = i18n("res_plot_var"),
                                  choices = stats::setNames(
                                    x$responses, column_axis_label(res(), x$responses, rv$lang)),
                                  selected = sel, width = "260px"))
  })
  shiny::outputOptions(output, "t2_plot_controls", suspendWhenHidden = FALSE)
  plot <- shiny::reactive({
    x <- obj()
    shiny::req(x, input$t2_plot_var)
    lab <- column_axis_label(res(), input$t2_plot_var, rv$lang)
    if (identical(kind(), "categorical")) {
      plot_categorical(x, input$t2_plot_var, data = res()$data, ylab = lab, lang = rv$lang)
    } else {
      plot_nonlinear(x, input$t2_plot_var, data = res()$data, ylab = lab,
                     xlab = column_label(res(), x$group, rv$lang), lang = rv$lang)
    }
  })
  output$t2_plot <- shiny::renderPlot(plot(), res = 96)
  plot
}

#' The results page of the tanda 2a: cards, tables, figure, warnings and
#' provenance.
t2a_results_body <- function(r, ns, lang = DEFAULT_LANG) {
  scroll <- function(x) shiny::div(class = "table-scroll", x)
  tab <- function(title, help, id) {
    bslib::nav_panel(title = i18n(title), i18n_p(help), scroll(DT::DTOutput(ns(id))))
  }
  cat_mode <- !is.null(r$categorical)
  nx <- r$nonlinear
  panels <- if (cat_mode) list(
    tab("t2_tab_global", "t2_tab_global_help", "t2_global_tab"),
    tab("t2_tab_pairs", "t2_tab_pairs_help", "t2_pairs_tab"),
    tab("t2_tab_desc", "t2_tab_desc_help", "t2_desc_tab")
  ) else c(
    if (!is.null(nx$contrasts)) list(tab("t2_tab_contr", "t2_tab_contr_help", "t2_contr_tab")),
    list(tab(if (identical(nx$kind, "gompertz")) "t2_tab_gz_params" else "t2_tab_params",
             if (identical(nx$kind, "gompertz")) "t2_tab_gz_params_help" else "t2_tab_params_help",
             "t2_params_tab"),
         tab(if (identical(nx$kind, "gompertz")) "t2_tab_gz_units" else "t2_tab_fits",
             if (identical(nx$kind, "gompertz")) "t2_tab_gz_units_help" else "t2_tab_fits_help",
             "t2_fits_tab")))
  panels <- c(panels, list(
    bslib::nav_panel(title = i18n("res_plots"), shiny::uiOutput(ns("t2_plot_controls")),
                     shiny::div(class = "plot-frame", shiny::plotOutput(ns("t2_plot"), height = "420px"))),
    bslib::nav_panel(title = i18n("res_notes"), shiny::uiOutput(ns("notes_ui")))))
  if (!is.null(r$provenance)) {
    panels <- c(panels, list(bslib::nav_panel(
      title = i18n("res_provenance"), i18n_p("res_provenance_help"),
      scroll(shiny::tableOutput(ns("prov_tab"))))))
  }
  shiny::tagList(
    shiny::h6(class = "section-title", i18n("res_summary")),
    shiny::HTML(if (cat_mode) categorical_cards_html(r$categorical, lang, source = r, pretty_units = TRUE)
                else nonlinear_cards_html(nx, lang, source = r, pretty_units = TRUE)),
    do.call(bslib::navset_card_tab, panels),
    step_nav(ns("go"), back_target = "analysis"))
}

## The report and the exported tables of the tanda 2a come from its entries in
## the registry of results (results_registry.R): "categorical" and "nonlinear".

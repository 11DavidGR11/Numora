## ---------------------------------------------------------------------------
## ui_tanda2b.R -- the interface of the tanda 2b (to-do N19): ANCOVA,
## multiple regression and three factors. (UTF-8)
##
## Everything the steps 2, 4, 5 and 6 show of these analyses lives here, so
## that the shared modules only call it in a few marked lines:
##
##   step 2 (mod_variables.R)  t2b_vars_controls(), t2b_kind_controls()
##   step 4 (mod_analysis.R)   t2b_analysis_controls(), t2b_options(),
##                             t2b_analysis_note()
##   step 5 (mod_results.R)    t2b_results_server(), t2b_body()
##   step 6 (report_html.R, tables.R, explain.R)
##                             t2b_report_html(), t2b_all_tables(),
##                             t2b_methods_paragraph()
##
## Nothing is computed here: every number is a field of ancova_analysis(),
## regression_analysis() or threeway_anova().
## ---------------------------------------------------------------------------

## ---------------------------------------------------------------------------
## Step 2: the covariates, the kind of model and the third factor
## ---------------------------------------------------------------------------

#' The selectors of the covariates and of the third factor.
#'
#' @param sel the current selection: responses, group, factor2, block,
#'   covariates, factor3.
t2b_vars_controls <- function(ns, df, sel, lang = DEFAULT_LANG) {
  if (is.null(df)) return(NULL)
  hidden <- bx_hidden_columns(bx_source(df))
  taken <- c(sel$responses, sel$group, sel$factor2, sel$block)
  cov_choices <- setdiff(response_candidates(df), c(taken, hidden))
  none <- stats::setNames("", tr("lbl_none", lang))
  f3_choices <- setdiff(group_candidates(df), c(taken, sel$covariates, hidden))
  shiny::tagList(
    shiny::selectizeInput(
      ns("t2b_covariates"),
      label = shiny::tagList(tr("t2b_vars_cov", lang), help_tip("t2b_vars_cov_help")),
      choices = cov_choices,
      selected = intersect(sel$covariates %||% character(0), cov_choices),
      multiple = TRUE, options = list(plugins = list("remove_button"))),
    if (!is.null(sel$factor2) && nzchar(sel$factor2)) {
      shiny::selectInput(
        ns("t2b_factor3"),
        label = shiny::tagList(tr("t2b_vars_f3", lang), help_tip("t2b_vars_f3_help")),
        choices = c(none, f3_choices),
        selected = keep_or_default(sel$factor3, f3_choices, ""))
    })
}

#' With covariates: ANCOVA or regression, and whether the factors enter the
#' regression.
t2b_kind_controls <- function(ns, covariates, kind, reg_factors, lang = DEFAULT_LANG) {
  if (!length(covariates)) return(NULL)
  shiny::tagList(
    shiny::radioButtons(
      ns("t2b_kind"),
      label = shiny::tagList(tr("t2b_vars_kind", lang), help_tip("t2b_vars_kind_help")),
      choiceNames = list(
        shiny::tagList(shiny::tags$strong(tr("t2b_kind_ancova", lang)),
                       shiny::tags$div(class = "text-muted small", tr("t2b_kind_ancova_sub", lang))),
        shiny::tagList(shiny::tags$strong(tr("t2b_kind_regression", lang)),
                       shiny::tags$div(class = "text-muted small", tr("t2b_kind_regression_sub", lang)))),
      choiceValues = c("ancova", "regression"),
      selected = keep_or_default(kind, c("ancova", "regression"), "ancova")),
    shiny::conditionalPanel(
      condition = paste0("input['", ns("t2b_kind"), "'] == 'regression'"),
      shiny::checkboxInput(ns("t2b_reg_factors"), label = tr("t2b_vars_reg_factors", lang),
                           value = !isFALSE(reg_factors))))
}

#' The outputs of step 2 (called once by mod_variables_server()): the
#' selectors are redrawn when the columns they exclude change, keeping what
#' was picked.
t2b_vars_server <- function(input, output, session, rv) {
  ns <- session$ns
  output$t2b_ui <- shiny::renderUI({
    shiny::req(rv$raw)
    sel <- list(responses = input$responses, group = input$group,
                factor2 = input$factor2, block = input$block,
                covariates = shiny::isolate(input$t2b_covariates),
                factor3 = shiny::isolate(input$t2b_factor3))
    t2b_vars_controls(ns, rv$raw, sel, rv$lang)
  })
  output$t2b_kind_ui <- shiny::renderUI({
    t2b_kind_controls(ns, input$t2b_covariates %||% character(0),
                      shiny::isolate(input$t2b_kind),
                      shiny::isolate(input$t2b_reg_factors), rv$lang)
  })
}

#' The fields of the selection that step 2 publishes for the tanda: added to
#' `new` only when chosen, so that a selection without them is exactly the
#' one of before.
t2b_vars_publish <- function(new, input) {
  cov <- setdiff(input$t2b_covariates %||% character(0),
                 c(new$responses, new$group, new$factor2, new$block))
  if (length(cov)) {
    new$covariates <- cov
    new$lm_kind <- keep_or_default(input$t2b_kind, c("ancova", "regression"), "ancova")
    new$reg_factors <- !isFALSE(input$t2b_reg_factors)
  }
  f3 <- input$t2b_factor3 %||% ""
  if (nzchar(f3) && !is.null(new$factor2) &&
      !f3 %in% c(new$responses, new$group, new$factor2, new$block)) {
    new$factor3 <- f3
  }
  new
}

## ---------------------------------------------------------------------------
## Step 4: the options of the analysis
## ---------------------------------------------------------------------------

#' The options of the analysis of the tanda (NULL when none runs).
t2b_analysis_controls <- function(ns, v, input, lang = DEFAULT_LANG) {
  kind <- t2b_kind(v)
  if (is.null(kind)) return(NULL)
  switch(kind,
    ancova = if (length(v$covariates) == 1) {
      shiny::textInput(ns("t2b_at"),
                       label = shiny::tagList(tr("t2b_an_at", lang, cov = v$covariates),
                                              help_tip("t2b_an_at_help")),
                       value = shiny::isolate(input$t2b_at) %||% "",
                       placeholder = tr("t2b_an_at_placeholder", lang))
    },
    regression = shiny::checkboxInput(
      ns("t2b_std"), label = shiny::tagList(tr("t2b_an_std", lang), help_tip("t2b_an_std_help")),
      value = isTRUE(shiny::isolate(input$t2b_std))),
    NULL)
}

#' What the controls of step 4 hand to analysis_options(t2b = ...).
t2b_options <- function(input) {
  list(at = t2b_parse_at(input$t2b_at), standardize = isTRUE(input$t2b_std))
}

#' The note of step 4 that says which analysis will run and what of the
#' panel applies to it.
t2b_analysis_note <- function(v, lang = DEFAULT_LANG) {
  kind <- t2b_kind(v)
  if (is.null(kind)) return(NULL)
  note_box(tr(paste0("t2b_an_note_", kind), lang,
              cov = paste(v$covariates, collapse = ", "), f3 = v$factor3 %||% ""), "info")
}

## ---------------------------------------------------------------------------
## Tables
## ---------------------------------------------------------------------------

#' "est [lo; hi] (Bonferroni)" with the digits of the column.
t2b_ci_text <- function(lo, hi, dg, lang, type = NA) {
  ci <- ifelse(is.na(lo), "-", ci_fmt(lo, hi, dg, lang))
  extra <- ifelse(is.na(type) | is.na(lo), "", paste0(" (", tr_vec(paste0("ci_", type), lang), ")"))
  trimws(paste0(ci, extra))
}

#' The tests of the model terms (every kind).
table_t2b_terms <- function(x, lang = DEFAULT_LANG) {
  t <- if (identical(x$kind, "threeway")) x$table else x$terms
  if (is.null(t) || !nrow(t)) return(NULL)
  out <- data.frame(
    Parameter = t$Parameter, Term = t$Term,
    Df = num_fmt(t$Df, 0, lang),
    Df_res = num_fmt(t$Df_res, if (x$kind %in% c("threeway", "ancova")) 1 else 0, lang),
    F = num_fmt(t$F_value, 2, lang), p = p_fmt(t$P_value, lang = lang),
    p_adj = p_fmt(t$P_adj, lang = lang),
    Method = adjust_label(t$P_adjust_method, lang),
    Eta = if (!is.null(t$PE2_low)) paste(num_fmt(t$Partial_eta2, 2, lang),
                                         ci_fmt(t$PE2_low, t$PE2_high, 2, lang))
          else num_fmt(t$Partial_eta2, 2, lang),
    stringsAsFactors = FALSE)
  heads <- c("tbl_parameter", "t2b_tbl_term", "tbl_df", "t2b_tbl_df_res", "t2b_tbl_f",
             "tbl_p", "tbl_padj", "tbl_method", "t2b_tbl_eta")
  if (identical(x$kind, "regression")) {
    out$VIF <- ifelse(is.finite(t$VIF), num_fmt(t$VIF, 2, lang), "-")
    heads <- c(heads, "t2b_tbl_vif")
  }
  if (x$kind %in% c("threeway", "ancova") && !is.null(t$Test_type)) {
    out$Test <- tr_vec(paste0("t2b_test_", t$Test_type), lang)
    heads <- c(heads, "t2b_tbl_test")
  }
  names(out) <- tr_vec(heads, lang)
  out
}

#' Contrasts with their adjusted p and interval (ANCOVA pairs, three-factor
#' marginal pairs).
table_t2b_contrasts <- function(x, lang = DEFAULT_LANG) {
  ct <- x$contrasts
  if (is.null(ct) || !nrow(ct)) return(NULL)
  three <- identical(x$kind, "threeway")
  out <- do.call(rbind, lapply(split_ordered(ct, ct$Parameter), function(z) {
    dg <- auto_digits(c(z$Estimate, z$CI_low, z$CI_high))
    data.frame(
      Parameter = z$Parameter,
      Factor = if (three) z$Factor else rep("", nrow(z)),
      Comparison = z$Contrast, Estimate = num_fmt(z$Estimate, dg, lang),
      CI = t2b_ci_text(z$CI_low, z$CI_high, dg, lang,
                       if (three) rep("bonferroni", nrow(z)) else z$CI_type),
      SE = num_fmt(z$SE, dg, lang), df = num_fmt(z$df, 1, lang),
      p = p_fmt(z$P_value, lang = lang), p_adj = p_fmt(z$P_adj, lang = lang),
      Method = if (three) adjust_label(ifelse(z$Family_size > 1, "holm", "none"), lang)
               else adjust_label(z$P_adjust_method, lang),
      stringsAsFactors = FALSE)
  }))
  rownames(out) <- NULL
  heads <- c("tbl_parameter", "t2b_tbl_factor", "tbl_comparison", "tbl_estimate",
             "tbl_ci", "rx_tbl_se", "tbl_df", "tbl_p", "tbl_padj", "tbl_method")
  if (!three) { out$Factor <- NULL; heads <- heads[-2] }
  names(out) <- tr_vec(heads, lang)
  out
}

#' ANCOVA: raw and adjusted means of each group, with the mean of each
#' covariate in the group.
table_t2b_means <- function(x, lang = DEFAULT_LANG) {
  m <- x$means
  if (is.null(m) || !nrow(m)) return(NULL)
  covc <- grep("^Cov_mean:", names(m), value = TRUE)
  out <- do.call(rbind, lapply(split_ordered(m, m$Parameter), function(z) {
    dg <- auto_digits(c(z$Mean, z$Adj_mean, z$CI_low, z$CI_high))
    o <- data.frame(Parameter = z$Parameter, Group = z$Group, n = z$n,
                    Mean = num_fmt(z$Mean, dg, lang), SD = num_fmt(z$SD, dg, lang),
                    Adj = num_fmt(z$Adj_mean, dg, lang),
                    CI = ci_fmt(z$CI_low, z$CI_high, dg, lang), stringsAsFactors = FALSE)
    for (cc in covc) o[[cc]] <- num_fmt(z[[cc]], auto_digits(z[[cc]]), lang)
    o
  }))
  rownames(out) <- NULL
  names(out) <- c(tr_vec(c("tbl_parameter", "tbl_group", "tbl_n", "t2b_tbl_raw_mean",
                           "tbl_sd", "t2b_tbl_adj_mean", "t2b_tbl_ci95"), lang),
                  vapply(sub("^Cov_mean:", "", covc), function(cv) {
                    tr("t2b_tbl_cov_mean", lang, cov = cv)
                  }, ""))
  out
}

#' ANCOVA: the common slope of each covariate, the parallel-slopes test and
#' the slope of each group.
table_t2b_slopes <- function(x, lang = DEFAULT_LANG) {
  s <- x$slopes
  if (is.null(s) || !nrow(s)) return(NULL)
  pa <- x$parallel
  gs <- x$group_slopes
  out <- do.call(rbind, lapply(seq_len(nrow(s)), function(i) {
    z <- s[i, ]
    dg <- auto_digits(c(z$Slope, z$CI_low, z$CI_high))
    p <- pa[pa$Parameter == z$Parameter, , drop = FALSE]
    g <- if (!is.null(gs)) gs[gs$Parameter == z$Parameter & gs$Covariate == z$Covariate, , drop = FALSE]
    data.frame(
      Parameter = z$Parameter, Covariate = z$Covariate,
      Slope = num_fmt(z$Slope, dg, lang), CI = ci_fmt(z$CI_low, z$CI_high, dg, lang),
      p = p_fmt(z$P_value, lang = lang),
      Parallel = if (nrow(p) && is.finite(p$F_value) && identical(p$Test_type, "wild_bootstrap")) {
        tr("t2b_par_wb", lang, q = num_fmt(p$Df, 0, lang), stat = num_fmt(p$F_value, 2, lang),
           p = p_eq(p$P_value, lang), B = p$B)
      } else if (nrow(p) && is.finite(p$F_value)) {
        paste0("F(", num_fmt(p$Df, 0, lang), ", ", num_fmt(p$Df_res, 0, lang), ") = ",
               num_fmt(p$F_value, 2, lang), "; p ", sub("^([0-9])", "= \\1", p_fmt(p$P_value, lang = lang)))
      } else "-",
      Groups = if (!is.null(g) && nrow(g)) {
        paste(paste0(g$Group, ": ", num_fmt(g$Slope, dg, lang)), collapse = "; ")
      } else "-",
      stringsAsFactors = FALSE)
  }))
  names(out) <- tr_vec(c("tbl_parameter", "t2b_tbl_covariate", "t2b_tbl_slope", "t2b_tbl_ci95",
                         "tbl_p", "t2b_tbl_parallel", "t2b_tbl_group_slopes"), lang)
  out
}

#' ANCOVA with non-parallel slopes: the comparisons at chosen values of the
#' covariate.
table_t2b_at <- function(x, lang = DEFAULT_LANG) {
  a <- x$at
  if (is.null(a) || !nrow(a)) return(NULL)
  out <- do.call(rbind, lapply(split_ordered(a, a$Parameter), function(z) {
    dg <- auto_digits(c(z$Estimate, z$CI_low, z$CI_high))
    data.frame(Parameter = z$Parameter,
               At = paste0(num_fmt(z$At, auto_digits(z$At), lang),
                           ifelse(z$Outside, paste0(" (", tr("t2b_outside", lang), ")"), "")),
               Comparison = z$Contrast, Estimate = num_fmt(z$Estimate, dg, lang),
               CI = t2b_ci_text(z$CI_low, z$CI_high, dg, lang, rep("bonferroni", nrow(z))),
               p = p_fmt(z$P_value, lang = lang), p_adj = p_fmt(z$P_adj, lang = lang),
               stringsAsFactors = FALSE)
  }))
  rownames(out) <- NULL
  names(out) <- c(tr("tbl_parameter", lang), tr("t2b_tbl_at", lang, cov = x$at_covariate %||% ""),
                  tr_vec(c("tbl_comparison", "tbl_estimate", "tbl_ci", "tbl_p", "t2b_tbl_padj_holm"), lang))
  out
}

#' The Johnson-Neyman region of each pair, as text.
t2b_jn_text <- function(region, lang = DEFAULT_LANG) {
  if (!nzchar(region)) return(tr("t2b_jn_none", lang))
  parts <- strsplit(strsplit(region, ";", fixed = TRUE)[[1]], "|", fixed = TRUE)
  paste(vapply(parts, function(p) {
    v <- as.numeric(p)
    paste0(num_fmt(v[1], auto_digits(v), lang), " – ", num_fmt(v[2], auto_digits(v), lang))
  }, ""), collapse = "; ")
}

#' ANCOVA with non-parallel slopes: where each difference is significant.
table_t2b_jn <- function(x, lang = DEFAULT_LANG) {
  j <- x$jn
  if (is.null(j) || !nrow(j)) return(NULL)
  out <- data.frame(
    Parameter = j$Parameter, Comparison = j$Contrast,
    Range = paste0(num_fmt(j$X_min, auto_digits(j$X_min), lang), " – ",
                   num_fmt(j$X_max, auto_digits(j$X_max), lang)),
    Region = vapply(j$Region, t2b_jn_text, "", lang = lang),
    Conf = paste0(num_fmt(100 * j$Conf_level, 1, lang), " %"), stringsAsFactors = FALSE)
  names(out) <- c(tr("tbl_parameter", lang), tr("tbl_comparison", lang),
                  tr("t2b_tbl_range", lang, cov = x$at_covariate %||% ""),
                  tr("t2b_tbl_jn", lang), tr("t2b_tbl_jn_level", lang))
  out
}

#' Regression: every coefficient.
table_t2b_coefs <- function(x, lang = DEFAULT_LANG) {
  cf <- x$coefs
  if (is.null(cf) || !nrow(cf)) return(NULL)
  out <- do.call(rbind, lapply(split_ordered(cf, cf$Parameter), function(z) {
    dg <- auto_digits(c(z$Estimate, z$CI_low, z$CI_high))
    o <- data.frame(
      Parameter = z$Parameter,
      Term = ifelse(z$Term == "(Intercept)", tr("t2b_intercept", lang),
                    ifelse(nzchar(z$Level), paste0(z$Term, ": ", z$Level), z$Term)),
      Estimate = num_fmt(z$Estimate, dg, lang),
      CI = t2b_ci_text(z$CI_low, z$CI_high, dg, lang, z$CI_type),
      Std = ifelse(is.finite(z$Std_estimate),
                   paste(num_fmt(z$Std_estimate, 2, lang), ci_fmt(z$Std_low, z$Std_high, 2, lang)),
                   "-"),
      SE = num_fmt(z$SE, dg, lang), t = num_fmt(z$t, 2, lang),
      p = p_fmt(z$P_value, lang = lang),
      p_adj = ifelse(is.na(z$P_adj), "-", p_fmt(z$P_adj, lang = lang)),
      stringsAsFactors = FALSE)
    if (isTRUE(x$standardize)) o <- o[, c("Parameter", "Term", "Std", "Estimate", "CI", "SE", "t", "p", "p_adj")]
    o
  }))
  rownames(out) <- NULL
  heads <- c(Parameter = "tbl_parameter", Term = "t2b_tbl_term", Estimate = "t2b_tbl_coef",
             CI = "tbl_ci", Std = "t2b_tbl_std", SE = "rx_tbl_se", t = "t2b_tbl_t",
             p = "tbl_p", p_adj = "tbl_padj")
  names(out) <- tr_vec(unname(heads[names(out)]), lang)
  out
}

#' Regression: the fit of every response.
table_t2b_model <- function(x, lang = DEFAULT_LANG) {
  m <- x$model
  if (is.null(m) || !nrow(m)) return(NULL)
  if (identical(x$kind, "regression")) {
    out <- data.frame(
      Parameter = m$Parameter, N = m$N, Params = num_fmt(m$Params, 0, lang),
      Df = num_fmt(m$Df_res, 0, lang), R2 = num_fmt(m$R2, 3, lang),
      R2a = num_fmt(m$R2_adj, 3, lang),
      F = ifelse(is.finite(m$F_value), paste0("F(", num_fmt(m$Df1, 0, lang), ", ",
                                             num_fmt(m$Df2, 0, lang), ") = ",
                                             num_fmt(m$F_value, 2, lang)), "-"),
      p = p_fmt(m$P_value, lang = lang), Sigma = num_fmt(m$Sigma, 3, lang),
      stringsAsFactors = FALSE)
    names(out) <- tr_vec(c("tbl_parameter", "tbl_n", "t2b_tbl_params", "t2b_tbl_df_res",
                           "t2b_tbl_r2", "t2b_tbl_r2adj", "t2b_tbl_f", "tbl_p", "t2b_tbl_sigma"), lang)
    return(out)
  }
  out <- data.frame(Parameter = m$Parameter,
                    Status = tr_vec(paste0("t2b_status_", m$Status), lang),
                    N = m$N, Df = num_fmt(m$Df_res, 0, lang),
                    R2 = if (!is.null(m$R2)) num_fmt(m$R2, 3, lang) else "-",
                    Role = tr_vec(paste0("role_", m$Family), lang), stringsAsFactors = FALSE)
  names(out) <- tr_vec(c("tbl_parameter", "rx_tbl_status", "tbl_n", "t2b_tbl_df_res",
                         "t2b_tbl_r2", "rx_tbl_role"), lang)
  out
}

#' Residuals, influence and (ANCOVA) the covariate against the groups.
table_t2b_diag <- function(x, lang = DEFAULT_LANG) {
  if (identical(x$kind, "threeway")) {
    a <- x$assumptions
    if (is.null(a) || !nrow(a)) return(NULL)
    out <- data.frame(Parameter = a$Parameter, Sw = p_fmt(a$Shapiro_p, lang = lang),
                      Lev = p_fmt(a$Levene_p, lang = lang),
                      Vr = num_fmt(a$Var_ratio, 1, lang),
                      Test = tr_vec(paste0("t2b_test_", a$Test_type), lang),
                      Red = ifelse(a$Reduced, tr("t2b_yes", lang), tr("t2b_no", lang)),
                      stringsAsFactors = FALSE)
    names(out) <- tr_vec(c("tbl_parameter", "t2b_tbl_shapiro", "t2b_tbl_levene",
                           "t2b_tbl_var_ratio", "t2b_tbl_test", "t2b_tbl_reduced"), lang)
    return(out)
  }
  dg <- x$diag
  if (is.null(dg) || !nrow(dg)) return(NULL)
  out <- data.frame(
    Parameter = dg$Parameter, Sw = p_fmt(dg$Shapiro_p, lang = lang),
    Var = if (identical(x$kind, "regression")) p_fmt(dg$NCV_p, lang = lang)
          else paste0(p_fmt(dg$Levene_p, lang = lang), " (", num_fmt(dg$Var_ratio, 1, lang), ")"),
    Cook = ifelse(is.finite(dg$Cook_max),
                  paste0(num_fmt(dg$Cook_max, 2, lang), " (", tr("t2b_row", lang), " ",
                         dg$Cook_row, ")"), "-"),
    N_infl = dg$N_influential,
    Lev = paste0(num_fmt(dg$Leverage_max, 2, lang), " (", dg$N_high_leverage, ")"),
    stringsAsFactors = FALSE)
  heads <- c("tbl_parameter", "t2b_tbl_shapiro",
             if (identical(x$kind, "regression")) "t2b_tbl_ncv" else "t2b_tbl_levene_ratio",
             "t2b_tbl_cook", "t2b_tbl_n_infl", "t2b_tbl_leverage")
  if (identical(x$kind, "ancova") && !is.null(x$balance)) {
    b <- x$balance
    txt <- vapply(out$Parameter, function(r) {
      z <- b[b$Parameter == r, , drop = FALSE]
      paste(paste0(z$Covariate, ": p ", sub("^([0-9])", "= \\1", p_fmt(z$P_value, lang = lang)),
                   ifelse(nzchar(z$Outside), paste0(" (", tr("t2b_outside_groups", lang,
                                                             levels = z$Outside), ")"), "")),
            collapse = "; ")
    }, "")
    out$Balance <- txt
    heads <- c(heads, "t2b_tbl_balance")
  }
  names(out) <- tr_vec(heads, lang)
  out
}

#' Three factors: the mean of each cell.
table_t2b_cells <- function(x, lang = DEFAULT_LANG) {
  cm <- x$cell_means
  if (is.null(cm) || !nrow(cm)) return(NULL)
  out <- do.call(rbind, lapply(split_ordered(cm, cm$Parameter), function(z) {
    dg <- auto_digits(c(z$Mean, z$CI_low, z$CI_high))
    data.frame(Parameter = z$Parameter, A = z$A, B = z$B, C = z$C, n = z$n,
               Mean = num_fmt(z$Mean, dg, lang), SD = num_fmt(z$SD, dg, lang),
               CI = ci_fmt(z$CI_low, z$CI_high, dg, lang), stringsAsFactors = FALSE)
  }))
  rownames(out) <- NULL
  names(out) <- c(tr("tbl_parameter", lang), x$factors,
                  tr_vec(c("tbl_n", "rx_tbl_mean", "tbl_sd", "t2b_tbl_ci95"), lang))
  out
}

#' Three factors: the marginal mean of every level.
table_t2b_marginal <- function(x, lang = DEFAULT_LANG) {
  m <- x$marginal
  if (is.null(m) || !nrow(m)) return(NULL)
  out <- do.call(rbind, lapply(split_ordered(m, m$Parameter), function(z) {
    dg <- auto_digits(c(z$Mean, z$CI_low, z$CI_high))
    data.frame(Parameter = z$Parameter, Factor = z$Factor, Level = z$Level,
               Mean = num_fmt(z$Mean, dg, lang),
               CI = ci_fmt(z$CI_low, z$CI_high, dg, lang), stringsAsFactors = FALSE)
  }))
  rownames(out) <- NULL
  names(out) <- tr_vec(c("tbl_parameter", "t2b_tbl_factor", "t2b_tbl_level",
                         "t2b_tbl_marg_mean", "t2b_tbl_ci95"), lang)
  out
}

#' Whether the slopes of an ANCOVA are not parallel for some response.
t2b_nonparallel <- function(x) {
  identical(x$kind, "ancova") && !is.null(x$parallel) &&
    any(x$parallel$P_value < (x$alpha %||% 0.05), na.rm = TRUE)
}

#' The tables of an analysis of the tanda, in the order they are shown:
#' list of list(key = title key, help = help key, tab = data frame).
t2b_tables <- function(x, lang = DEFAULT_LANG) {
  if (is.null(x)) return(list())
  item <- function(key, tab) list(key = key, help = paste0(key, "_help"), tab = tab)
  # the comparisons at values of the covariate answer non-parallel slopes only
  np <- t2b_nonparallel(x)
  out <- switch(x$kind,
    ancova = list(item("t2b_tab_contrasts", table_t2b_contrasts(x, lang)),
                  item("t2b_tab_means", table_t2b_means(x, lang)),
                  item("t2b_tab_terms", table_t2b_terms(x, lang)),
                  item("t2b_tab_slopes", table_t2b_slopes(x, lang)),
                  item("t2b_tab_at", if (np) table_t2b_at(x, lang)),
                  item("t2b_tab_jn", if (np) table_t2b_jn(x, lang)),
                  item("t2b_tab_model", table_t2b_model(x, lang)),
                  item("t2b_tab_diag", table_t2b_diag(x, lang))),
    regression = list(item("t2b_tab_coefs", table_t2b_coefs(x, lang)),
                      item("t2b_tab_terms_reg", table_t2b_terms(x, lang)),
                      item("t2b_tab_fit", table_t2b_model(x, lang)),
                      item("t2b_tab_diag_reg", table_t2b_diag(x, lang))),
    threeway = list(item("t2b_tab_terms3", table_t2b_terms(x, lang)),
                    item("t2b_tab_marg_contrasts", table_t2b_contrasts(x, lang)),
                    item("t2b_tab_marginal", table_t2b_marginal(x, lang)),
                    item("t2b_tab_cells", table_t2b_cells(x, lang)),
                    item("t2b_tab_model", table_t2b_model(x, lang)),
                    item("t2b_tab_diag3", table_t2b_diag(x, lang))))
  Filter(function(i) !is.null(i$tab) && nrow(i$tab) > 0, out)
}

#' The tables for the export (all_tables(), tables.R): named by their title.
t2b_all_tables <- function(state, lang = DEFAULT_LANG) {
  tb <- t2b_tables(state$t2b, lang)
  stats::setNames(lapply(tb, `[[`, "tab"), vapply(tb, function(i) tr(i$key, lang), ""))
}

## ---------------------------------------------------------------------------
## Cards
## ---------------------------------------------------------------------------

#' One card per response, as block_cards_html() draws them.
t2b_cards_html <- function(x, lang = DEFAULT_LANG, source = NULL, pretty_units = FALSE) {
  if (is.null(x) || !length(x$responses)) return("")
  L <- function(key, ...) tr(key, lang, ...)
  esc <- html_escape
  alpha <- x$alpha %||% 0.05
  fact <- function(label, value) {
    if (is.null(value) || !length(value) || is.na(value) || !nzchar(value)) return("")
    paste0("<dt>", esc(label), "</dt><dd>", esc(value), "</dd>")
  }
  table_html <- function(head, rows) {
    paste0("<div class='rc-scroll'><table class='rc-pairs'><thead><tr>",
           paste0("<th>", esc(head), "</th>", collapse = ""), "</tr></thead><tbody>",
           paste(vapply(rows, function(r) paste0("<tr>", paste0("<td>", esc(r), "</td>", collapse = ""),
                                                 "</tr>"), ""), collapse = ""),
           "</tbody></table></div>")
  }
  one <- function(r) {
    st <- x$results[[r]]$status
    role <- x$roles[[r]] %||% "primary"
    expl <- identical(role, "exploratory")
    lead <- facts <- ""
    sig <- NA
    if (!identical(st, "ok")) {
      interp <- L("t2b_card_no_fit")
    } else if (identical(x$kind, "ancova")) {
      ct <- x$contrasts[x$contrasts$Parameter == r, , drop = FALSE]
      sig <- any(ct$P_adj < alpha, na.rm = TRUE)
      dg <- auto_digits(c(ct$Estimate, ct$CI_low, ct$CI_high))
      conf <- ct$Conf_level[1]
      lead <- paste0(
        "<div class='rc-est'><span class='rc-label'>",
        esc(if (identical(x$comparisons, "control")) L("rc_lead_control", level = x$reference)
            else L("rc_lead_pairs")), " · ", esc(L("t2b_card_adjusted")), "</span>",
        table_html(c(L("tbl_comparison"), L("t2b_card_adj_diff"),
                     paste0(L("ci_level", conf = round(100 * conf, 1))), L("tbl_padj")),
                   lapply(seq_len(nrow(ct)), function(j) c(
                     ct$Contrast[j], num_fmt(ct$Estimate[j], dg, lang),
                     ci_fmt(ct$CI_low[j], ct$CI_high[j], dg, lang),
                     p_fmt(ct$P_adj[j], lang = lang)))), "</div>")
      tm <- x$terms[x$terms$Parameter == r, , drop = FALSE]
      g <- tm[tm$Term_key == "main1", , drop = FALSE]
      sl <- x$slopes[x$slopes$Parameter == r, , drop = FALSE]
      pa <- x$parallel[x$parallel$Parameter == r, , drop = FALSE]
      sdg <- auto_digits(c(sl$Slope, sl$CI_low, sl$CI_high))
      facts <- paste0(
        fact(L("t2b_card_factor_f", f = x$group),
             paste0("F = ", num_fmt(g$F_value, 2, lang), ", ", p_eq(g$P_adj, lang))),
        paste(vapply(seq_len(nrow(sl)), function(j) fact(
          L("t2b_card_slope", cov = sl$Covariate[j]),
          paste(num_fmt(sl$Slope[j], sdg, lang), ci_fmt(sl$CI_low[j], sl$CI_high[j], sdg, lang))), ""),
          collapse = ""),
        if (nrow(pa) && is.finite(pa$P_value)) fact(L("t2b_card_parallel"),
          paste0(L(if (pa$P_value < alpha) "t2b_card_parallel_no" else "t2b_card_parallel_yes"),
                 " (", p_eq(pa$P_value, lang), ")")))
      nonpar <- nrow(pa) && isTRUE(pa$P_value < alpha)
      interp <- paste(L(if (sig) "t2b_card_anc_yes" else "t2b_card_anc_no"),
                      if (nonpar) L("t2b_card_anc_nonparallel") else "")
    } else if (identical(x$kind, "regression")) {
      cf <- x$coefs[x$coefs$Parameter == r & x$coefs$Term != "(Intercept)", , drop = FALSE]
      tm <- x$terms[x$terms$Parameter == r, , drop = FALSE]
      sig <- any(tm$P_adj < alpha, na.rm = TRUE)
      dg <- auto_digits(c(cf$Estimate, cf$CI_low, cf$CI_high))
      std <- isTRUE(x$standardize)
      lead <- paste0(
        "<div class='rc-est'><span class='rc-label'>", esc(L("t2b_card_coefs")), "</span>",
        table_html(c(L("t2b_tbl_term"), L(if (std) "t2b_tbl_std" else "t2b_tbl_coef"),
                     L("ci_level", conf = round(100 * cf$Conf_level[1], 1)), L("tbl_padj")),
                   lapply(seq_len(nrow(cf)), function(j) c(
                     if (nzchar(cf$Level[j])) paste0(cf$Term[j], ": ", cf$Level[j]) else cf$Term[j],
                     if (std) num_fmt(cf$Std_estimate[j], 2, lang) else num_fmt(cf$Estimate[j], dg, lang),
                     if (std) ci_fmt(cf$Std_low[j], cf$Std_high[j], 2, lang)
                     else ci_fmt(cf$CI_low[j], cf$CI_high[j], dg, lang),
                     if (is.na(cf$P_adj[j])) "-" else p_fmt(cf$P_adj[j], lang = lang)))), "</div>")
      m <- x$model[x$model$Parameter == r, , drop = FALSE]
      vmax <- suppressWarnings(max(tm$VIF, na.rm = TRUE))
      facts <- paste0(
        fact(L("t2b_card_r2"), paste0(num_fmt(m$R2, 3, lang), " / ", num_fmt(m$R2_adj, 3, lang))),
        fact(L("t2b_card_n"), L("t2b_card_n_value", n = m$N, npar = m$Params)),
        if (is.finite(vmax)) fact(L("t2b_card_vif"), num_fmt(vmax, 2, lang)))
      interp <- L(if (sig) "t2b_card_reg_yes" else "t2b_card_reg_no")
    } else {
      tm <- x$table[x$table$Parameter == r, , drop = FALSE]
      sig <- any(tm$P_adj < alpha, na.rm = TRUE)
      lead <- paste0(
        "<div class='rc-est'><span class='rc-label'>", esc(L("t2b_card_terms")), "</span>",
        table_html(c(L("t2b_tbl_term"), L("t2b_tbl_f"), L("tbl_padj")),
                   lapply(seq_len(nrow(tm)), function(j) c(
                     tm$Term[j], num_fmt(tm$F_value[j], 2, lang), p_fmt(tm$P_adj[j], lang = lang)))),
        "</div>")
      facts <- paste0(
        fact(L("t2b_card_test"), L(paste0("t2b_test_", tm$Test_type[1]))),
        if (isTRUE(x$results[[r]]$reduced)) fact(L("t2b_tbl_reduced"), L("t2b_card_reduced")))
      inter <- tm$Term[grepl(":", tm$Term_key) & tm$P_adj < alpha]
      interp <- if (length(inter)) L("t2b_card_t3_inter", terms = paste(inter, collapse = "; "))
                else L(if (sig) "t2b_card_t3_yes" else "t2b_card_t3_no")
    }
    badge <- if (!is.na(sig)) {
      kind <- paste0(if (expl) "hint" else "sig", if (sig) "_yes" else "_no")
      paste0("<span class='rc-badge rc-sig rc-sig-", if (sig) "yes" else "no",
             if (expl) " rc-sig-hint", "'>", esc(L(paste0("sig_", kind))), "</span>")
    } else ""
    badges <- paste0(badge, "<span class='rc-badge' tabindex='0' title='",
                     esc(L(paste0("t2b_badge_", x$kind, "_tip"))), "'>",
                     esc(L(paste0("t2b_badge_", x$kind),
                           cov = paste(x$covariates %||% x$predictors %||% "", collapse = ", "))),
                     "</span><span class='rc-badge'>", esc(L(paste0("role_", role))), "</span>")
    why <- paste0("<details class='rc-why'><summary>", esc(L("res_why")), "</summary><ol>",
                  paste0("<li>", esc(tr_vec(paste0("t2b_why_", x$kind, "_", 1:3), lang)), "</li>",
                         collapse = ""), "</ol></details>")
    paste0("<div class='rc-card'><div class='rc-head'><span class='rc-name'>",
           esc(column_axis_label(source, r, lang, pretty = pretty_units)), "</span>", badges,
           "</div><div class='rc-sub'>", esc(L(paste0("t2b_method_", x$kind))), "</div>", lead,
           if (nzchar(facts)) paste0("<dl class='rc-facts'>", facts, "</dl>"),
           "<p class='rc-interp'>", esc(interp), "</p>", why, "</div>")
  }
  paste0("<div class='rcards'>", paste(vapply(x$responses, one, character(1)), collapse = ""),
         "</div>")
}

## ---------------------------------------------------------------------------
## Figures
## ---------------------------------------------------------------------------

#' The figure of one response.
#'
#' ANCOVA: the response against the (first) covariate, one colour per group,
#' with the lines of the model with a common slope through the adjusted means
#' (dashed, the line of each group, when the slopes are not parallel).
#' Regression: "coef", the standardized coefficients with their intervals, or
#' "resid", the residuals against the fitted values with the size of each
#' point by its Cook's distance. Three factors: the cell means with their
#' intervals, the first factor on the axis, the second in colour and the
#' third in panels.
plot_t2b <- function(x, response, type = NULL, ylab = NULL, lang = DEFAULT_LANG,
                     base_size = 12, labels = NULL) {
  o <- x$results[[response]]
  if (is.null(o) || !identical(o$status, "ok")) return(NULL)
  lab <- function(col) if (!is.null(labels) && !is.null(labels[[col]])) labels[[col]] else col
  if (identical(x$kind, "ancova")) {
    d <- o$data
    cv <- "x1"
    b <- stats::coef(o$fit)[[cv]]
    xm <- mean(d[[cv]])
    m <- x$means[x$means$Parameter == response, , drop = FALSE]
    rng <- range(d[[cv]])
    lines <- do.call(rbind, lapply(seq_len(nrow(m)), function(i) {
      data.frame(A = m$Group[i], x = rng, y = m$Adj_mean[i] + b * (rng - xm))
    }))
    lines$A <- factor(lines$A, levels = levels(d$A))
    pal <- group_colours(nlevels(d$A))
    nonpar <- isTRUE(o$parallel$P_value < (x$alpha %||% 0.05))
    p <- ggplot2::ggplot(d, ggplot2::aes(x = .data[[cv]], y = .data$y, colour = .data$A)) +
      ggplot2::geom_point(size = 2.2, alpha = 0.85) +
      ggplot2::geom_line(data = lines, ggplot2::aes(x = .data$x, y = .data$y, colour = .data$A),
                         linewidth = 0.8)
    if (nonpar) {
      p <- p + ggplot2::geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
                                    linetype = "dashed", linewidth = 0.6)
    }
    return(p + ggplot2::scale_colour_manual(values = pal, name = lab(x$group)) +
             ggplot2::labs(x = lab(x$covariates[1]), y = ylab %||% response,
                           caption = tr(if (nonpar) "t2b_plot_anc_caption_np" else "t2b_plot_anc_caption",
                                        lang)) +
             app_theme(base_size))
  }
  if (identical(x$kind, "regression")) {
    if (identical(type, "resid")) {
      d <- data.frame(f = stats::fitted(o$fit), r = stats::rstandard(o$fit),
                      cook = stats::cooks.distance(o$fit))
      return(ggplot2::ggplot(d, ggplot2::aes(x = .data$f, y = .data$r, size = .data$cook)) +
               ggplot2::geom_hline(yintercept = 0, colour = "grey60") +
               ggplot2::geom_point(colour = group_colours(1), alpha = 0.75) +
               ggplot2::scale_size_continuous(range = c(1.5, 5), name = tr("t2b_plot_cook", lang)) +
               ggplot2::labs(x = tr("t2b_plot_fitted", lang), y = tr("t2b_plot_std_resid", lang),
                             caption = tr("t2b_plot_resid_caption", lang)) +
               app_theme(base_size))
    }
    cf <- x$coefs[x$coefs$Parameter == response & is.finite(x$coefs$Std_estimate), , drop = FALSE]
    if (!nrow(cf)) return(NULL)
    cf$lab <- ifelse(nzchar(cf$Level), paste0(cf$Term, ": ", cf$Level), cf$Term)
    cf$lab <- factor(cf$lab, levels = rev(cf$lab))
    return(ggplot2::ggplot(cf, ggplot2::aes(x = .data$Std_estimate, y = .data$lab)) +
             ggplot2::geom_vline(xintercept = 0, colour = "grey60") +
             ggplot2::geom_errorbar(ggplot2::aes(xmin = .data$Std_low, xmax = .data$Std_high),
                                    width = 0.2, orientation = "y",
                                    colour = group_colours(1)) +
             ggplot2::geom_point(size = 2.6, colour = group_colours(1)) +
             ggplot2::labs(x = tr("t2b_plot_std_coef", lang), y = NULL,
                           title = ylab %||% response,
                           caption = tr("t2b_plot_coef_caption", lang)) +
             app_theme(base_size))
  }
  cm <- x$cell_means[x$cell_means$Parameter == response, , drop = FALSE]
  cm$A <- factor(cm$A, levels = unique(cm$A)); cm$B <- factor(cm$B, levels = unique(cm$B))
  cm$C <- factor(cm$C, levels = unique(cm$C))
  pd <- ggplot2::position_dodge(width = 0.25)
  ggplot2::ggplot(cm, ggplot2::aes(x = .data$A, y = .data$Mean, colour = .data$B,
                                   group = .data$B)) +
    ggplot2::geom_line(position = pd, linewidth = 0.7) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = .data$CI_low, ymax = .data$CI_high),
                           width = 0.12, position = pd) +
    ggplot2::geom_point(size = 2.4, position = pd) +
    ggplot2::facet_wrap(~ C, labeller = ggplot2::labeller(C = function(v) paste(lab(x$factors[3]), "=", v))) +
    ggplot2::scale_colour_manual(values = group_colours(nlevels(cm$B)), name = lab(x$factors[2])) +
    ggplot2::labs(x = lab(x$factors[1]), y = ylab %||% response,
                  caption = tr("t2b_plot_t3_caption", lang)) +
    app_theme(base_size)
}

#' The kinds of figure an analysis offers (the second one, when any, is for
#' the regression).
t2b_plot_types <- function(x) {
  if (identical(x$kind, "regression")) c("coef", "resid") else "main"
}

## ---------------------------------------------------------------------------
## Methods paragraph
## ---------------------------------------------------------------------------

#' The methods paragraph (methods_paragraph() hands over to it).
t2b_methods_paragraph <- function(state, lang = DEFAULT_LANG) {
  x <- state$t2b
  if (is.null(x)) return("")
  L <- function(key, ...) tr(key, lang, ...)
  o <- state$options %||% list()
  dec <- if (lang == "es") "," else "."
  lab <- function(col) column_label(state, col, lang)
  adj <- switch(x$kind, ancova = x$contrasts$P_adjust_method,
                regression = x$terms$P_adjust_method, threeway = x$table$P_adjust_method)
  adj <- unique(adj[!adj %in% c("none", NA)])
  body <- switch(x$kind,
    ancova = c(
      L("t2b_meth_ancova", group = lab(x$group),
        cov = paste(vapply(x$covariates, lab, ""), collapse = ", "),
        f2 = if (!is.null(x$factor2)) L("t2b_meth_ancova_f2", f2 = lab(x$factor2)) else ""),
      L(if (identical(x$comparisons, "control")) "t2b_meth_ancova_control" else "t2b_meth_ancova_pairs",
        ref = x$reference %||% x$levels[1]),
      if (any(x$model$Robust %in% TRUE)) L("t2b_meth_ancova_robust", B = ANCOVA_WB_B),
      if (any(x$model$Status == "ok" & !(x$model$Robust %in% TRUE)))
        L("t2b_meth_ancova_classical",
          vars = paste(x$model$Parameter[x$model$Status == "ok" & !(x$model$Robust %in% TRUE)],
                       collapse = ", ")),
      L("t2b_meth_ancova_checks"),
      if (t2b_nonparallel(x) && !is.null(x$jn) && nrow(x$jn)) L("t2b_meth_ancova_jn")),
    regression = c(
      L("t2b_meth_reg", preds = paste(vapply(x$predictors, lab, ""), collapse = ", "),
        factors = if (length(x$factors)) L("t2b_meth_reg_factors",
                                           f = paste(vapply(x$factors, lab, ""), collapse = ", ")) else ""),
      L("t2b_meth_reg_diag"),
      if (isTRUE(x$standardize)) L("t2b_meth_reg_std")),
    threeway = c(
      L("t2b_meth_t3", f = paste(vapply(x$factors, lab, ""), collapse = ", ")),
      if (any(x$table$Test_type %in% "welch_james")) L("t2b_meth_t3_wj"),
      if (any(x$table$Test_type %in% "classical")) L("t2b_meth_t3_classical"),
      if (any(x$model$Reduced)) L("t2b_meth_t3_reduced"),
      L("t2b_meth_t3_contrasts")))
  parts <- c(
    L("meth_software", r = R_version_string(), app = APP_NAME, version = APP_VERSION),
    body,
    if (length(adj)) L("rx_meth_adjust", method = paste(adjust_label(adj, lang), collapse = ", ")),
    correlation_sentence(state, lang),
    unit_sentence(state, lang),
    validation_sentence(state, lang),
    data_handling_sentence(state, lang),
    L("meth_alpha", alpha = format(o$alpha %||% x$alpha, decimal.mark = dec)))
  paste(parts[nzchar(parts)], collapse = " ")
}

## ---------------------------------------------------------------------------
## Report
## ---------------------------------------------------------------------------

#' The section of the HTML report (render_report_html() hands over to it).
#'
#' @param html_table the report's table writer (it names the responses by
#'   their labels and units).
t2b_report_html <- function(st, lang = DEFAULT_LANG, html_table, pretty = TRUE) {
  x <- st$t2b
  if (is.null(x)) return("")
  L <- function(key, ...) tr(key, lang, ...)
  p_html <- function(txt, cls = NULL) {
    if (is.null(txt) || !nzchar(txt)) return("")
    paste0("<p", if (!is.null(cls)) paste0(" class='", cls, "'"), ">", html_escape(txt), "</p>")
  }
  labels <- t2b_plot_labels(st, x, lang)
  figs <- unlist(lapply(x$responses, function(nm) {
    lab <- column_axis_label(st, nm, lang)
    uris <- lapply(t2b_plot_types(x), function(tp) {
      plot_data_uri(plot_t2b(x, nm, tp, ylab = lab, lang = lang, labels = labels))
    })
    uris <- Filter(Negate(is.null), uris)
    if (!length(uris)) return(NULL)
    paste0("<h3>", html_escape(lab), "</h3>",
           paste0("<img alt='", html_escape(lab), "' src='", uris, "'/>", collapse = ""))
  }))
  tabs <- vapply(t2b_tables(x, lang), function(i) {
    paste0("<h3>", html_escape(L(i$key)), "</h3>", p_html(L(i$help)), html_table(i$tab))
  }, "")
  html_section(
    L(paste0("t2b_rep_title_", x$kind)),
    validation_note_html(st, lang),
    t2b_cards_html(x, lang, source = st, pretty_units = pretty),
    paste(tabs, collapse = ""),
    paste(figs, collapse = ""),
    lead = L(paste0("t2b_rep_lead_", x$kind)))
}

#' Readable names of the columns of the figures.
t2b_plot_labels <- function(st, x, lang = DEFAULT_LANG) {
  cols <- unique(c(x$group, x$factor2, x$covariates, x$predictors, x$factors))
  cols <- cols[!is.na(cols) & nzchar(cols)]
  stats::setNames(lapply(cols, function(cl) column_label(st, cl, lang)), cols)
}

## ---------------------------------------------------------------------------
## Step 5: outputs and layout
## ---------------------------------------------------------------------------

#' The outputs of the results of the tanda (called once by
#' mod_results_server()). Returns the reactive figure, for the export.
t2b_results_server <- function(input, output, session, res, rv, dt) {
  ns <- session$ns
  for (i in 1:8) local({
    k <- i
    output[[paste0("t2b_tab_", k)]] <- DT::renderDT({
      tb <- t2b_tables(res()$t2b, rv$lang)
      shiny::req(length(tb) >= k)
      dt(tb[[k]]$tab)
    })
  })
  output$t2b_plot_controls <- shiny::renderUI({
    x <- res()$t2b
    shiny::req(x)
    sel <- shiny::isolate(input$t2b_plot_var)
    if (is.null(sel) || !sel %in% x$responses) sel <- x$responses[1]
    types <- t2b_plot_types(x)
    shiny::div(class = "plot-controls",
               shiny::selectInput(ns("t2b_plot_var"), label = i18n("res_plot_var"),
                                  choices = stats::setNames(x$responses,
                                                            column_axis_label(res(), x$responses, rv$lang)),
                                  selected = sel, width = "260px"),
               if (length(types) > 1) {
                 shiny::radioButtons(ns("t2b_plot_type"), label = NULL, inline = TRUE,
                                     choiceNames = tr_vec(paste0("t2b_plot_type_", types), rv$lang),
                                     choiceValues = types,
                                     selected = keep_or_default(shiny::isolate(input$t2b_plot_type),
                                                                types, types[1]))
               })
  })
  shiny::outputOptions(output, "t2b_plot_controls", suspendWhenHidden = FALSE)
  plot_r <- shiny::reactive({
    x <- res()$t2b
    shiny::req(x, input$t2b_plot_var)
    plot_t2b(x, input$t2b_plot_var, input$t2b_plot_type %||% t2b_plot_types(x)[1],
             ylab = column_axis_label(res(), input$t2b_plot_var, rv$lang), lang = rv$lang,
             labels = t2b_plot_labels(res(), x, rv$lang))
  })
  output$t2b_plot <- shiny::renderPlot(plot_r(), res = 96)
  plot_r
}

#' The results page of the tanda: the cards, one tab per table, the figure,
#' the warnings and the provenance (`extra` panels: correlation, provenance).
t2b_body <- function(r, ns, lang = DEFAULT_LANG, extra = list()) {
  x <- r$t2b
  scroll <- function(z) shiny::div(class = "table-scroll", z)
  tb <- t2b_tables(x, lang)
  panels <- lapply(seq_along(tb), function(k) {
    bslib::nav_panel(title = i18n(tb[[k]]$key), i18n_p(tb[[k]]$help),
                     scroll(DT::DTOutput(ns(paste0("t2b_tab_", k)))))
  })
  panels <- c(panels, list(
    bslib::nav_panel(title = i18n("res_plots"),
                     shiny::uiOutput(ns("t2b_plot_controls")),
                     shiny::div(class = "plot-frame",
                                shiny::plotOutput(ns("t2b_plot"), height = "440px"))),
    bslib::nav_panel(title = i18n("res_notes"), shiny::uiOutput(ns("notes_ui")))), extra)
  shiny::tagList(
    shiny::h6(class = "section-title", i18n("res_summary")),
    if (length(r$validation$levels) &&
        (r$validation$status %||% "none") %in% c("out", "in_family")) {
      note_box(tr(paste0("val_validation_", r$validation$status), lang,
                  levels = paste(r$validation$levels, collapse = ", ")), "info")
    },
    shiny::HTML(t2b_cards_html(x, lang, source = r, pretty_units = TRUE)),
    do.call(bslib::navset_card_tab, panels),
    step_nav(ns("go"), back_target = "analysis"))
}

## ---------------------------------------------------------------------------
## ui_dose.R -- the results of a dose–response and of the correlations
## between responses (Numora 2.9.0). (UTF-8)
##
## Same design as result_cards_html() (ui_helpers.R). A dose card leads with
## the slope -- how much the response changes per unit of dose -- with its
## interval and its p-value corrected within the family, then whether a line
## is enough and how much of the variation it explains. Nothing is computed
## here: every number is a field of dose_analysis() or
## correlation_analysis().
## ---------------------------------------------------------------------------

#' The result cards of a dose–response, as one HTML string.
dose_cards_html <- function(dx, lang = DEFAULT_LANG, source = NULL,
                            pretty_units = FALSE) {
  if (is.null(dx) || is.null(dx$slopes)) return("")
  L <- function(key, ...) tr(key, lang, ...)
  esc <- html_escape
  alpha <- dx$alpha %||% 0.05
  dose_lab <- column_label(source, dx$group, lang)
  fact <- function(label, value) {
    if (is.null(value) || !length(value) || is.na(value) || !nzchar(value)) return("")
    paste0("<dt>", esc(label), "</dt><dd>", esc(value), "</dd>")
  }
  one <- function(i) {
    s <- dx$slopes[i, ]
    r <- s$Parameter
    has_p <- !is.na(s$P_adj)
    sig_yes <- has_p && s$P_adj < alpha
    expl <- identical(s$Family, "exploratory")
    sig <- if (has_p) {
      kind <- paste0(if (expl) "hint" else "sig", if (sig_yes) "_yes" else "_no")
      paste0("<span class='rc-badge rc-sig rc-sig-", if (sig_yes) "yes" else "no",
             if (expl) " rc-sig-hint", "' tabindex='0' title='",
             esc(L(paste0("ds_sig_tip_", if (sig_yes) "yes" else "no"),
                   alpha = num_fmt(alpha, 2, lang))), "'>",
             esc(L(if (expl) paste0("sig_", kind) else
               paste0("ds_sig_", if (sig_yes) "yes" else "no"))), "</span>")
    } else ""
    badges <- paste0(sig,
      "<span class='rc-badge' tabindex='0' title='", esc(L("ds_badge_tip")), "'>",
      esc(L("ds_badge", dose = dose_lab)), "</span>",
      "<span class='rc-badge' tabindex='0' title='", esc(L(paste0("role_tip_", s$Family))), "'>",
      esc(L(paste0("role_", s$Family))), "</span>")
    hc3 <- identical(s$Method, "hc3")   # a dose without variance (NB-7)
    sub <- esc(L(if (hc3) "ds_method_short_hc3" else "ds_method_short"))
    lead <- if (has_p) {
      dg <- auto_digits(c(s$Estimate, s$CI_low, s$CI_high))
      conf <- round(100 * s$Conf_level, 1)
      paste0("<div class='rc-est'><span class='rc-label'>", esc(L("ds_slope_label", dose = dose_lab)),
             "</span><span class='rc-value'>", num_fmt(s$Estimate, dg, lang),
             "</span><span class='rc-ci'>", esc(L("ci_level", conf = conf)),
             if (!is.na(s$CI_type)) esc(paste0(" (", L(paste0("ci_", s$CI_type)), ")")),
             " ", esc(ci_fmt(s$CI_low, s$CI_high, dg, lang)), "</span></div>")
    } else ""
    facts <- if (has_p) paste0(
      fact(L("tbl_padj"), padj_fmt(s$P_adj, s$P_adjust_method, s$m, lang)),
      fact(L("ds_lof"), if (is.na(s$LOF_p)) L(if (hc3) "ds_lof_na_hc3" else "ds_lof_na") else
        paste0(p_eq(s$LOF_p, lang), " · ", L(if (s$LOF_p < 0.05) "ds_lof_bad" else "ds_lof_ok"))),
      fact(L("ds_r2"), num_fmt(s$R2, 2, lang))) else ""
    # three cases (NA-2, 16-10): the line bends; no curvature detected, which
    # does not show a straight line; or the lack of fit was not computed
    interp <- if (!has_p) L("ds_reason_too_few", n = DOSE_MIN_LEVELS) else
      if (isTRUE(s$LOF_p < 0.05)) L("ds_interp_curve") else
      if (!sig_yes) L("ds_interp_no") else
      L(if (is.na(s$LOF_p)) "ds_interp_yes_unchecked" else "ds_interp_yes")
    details <- if (has_p) {
      paste0("<details class='rc-why rc-details'><summary>", esc(L("ds_ols_title")),
             "</summary><p class='rc-interp'>", esc(L("ds_ols_help")), "</p><dl class='rc-facts'>",
             fact(L("ds_slope_ols"), paste0(num_fmt(s$OLS_est, auto_digits(s$OLS_est), lang),
                                            ", ", p_eq(s$OLS_p, lang))),
             "</dl></details>")
    } else ""
    why <- paste0("<details class='rc-why'><summary>", esc(L("res_why")), "</summary><ol>",
                  paste0("<li>", esc(c(L("ds_why_dose", dose = dose_lab),
                                       if (hc3) L("ds_why_hc3") else L("ds_why_welch"),
                                       L("ds_why_lof"))), "</li>", collapse = ""),
                  "</ol></details>")
    paste0("<div class='rc-card'><div class='rc-head'><span class='rc-name'>",
           esc(column_axis_label(source, r, lang, pretty = pretty_units)), "</span>",
           badges, "</div><div class='rc-sub'>", sub, "</div>", lead,
           if (nzchar(facts)) paste0("<dl class='rc-facts'>", facts, "</dl>"),
           "<p class='rc-interp'>", esc(interp), "</p>", details, why, "</div>")
  }
  paste0("<div class='rcards'>",
         paste(vapply(seq_len(nrow(dx$slopes)), one, character(1)), collapse = ""), "</div>")
}

## ---------------------------------------------------------------------------
## Tables
## ---------------------------------------------------------------------------

#' The slope of every response.
table_dose_slopes <- function(dx, lang = DEFAULT_LANG) {
  s <- dx$slopes
  if (is.null(s) || !nrow(s)) return(NULL)
  out <- do.call(rbind, lapply(seq_len(nrow(s)), function(i) {
    x <- s[i, ]; dg <- auto_digits(c(x$Estimate, x$CI_low, x$CI_high))
    data.frame(Parameter = x$Parameter, Estimate = num_fmt(x$Estimate, dg, lang),
               CI = if (is.na(x$Estimate)) "-" else trimws(paste(
                 ci_fmt(x$CI_low, x$CI_high, dg, lang),
                 if (!is.na(x$CI_type)) paste0("(", tr(paste0("ci_", x$CI_type), lang), ")") else "")),
               SE = num_fmt(x$SE, dg, lang), df = num_fmt(x$df, 1, lang),
               p = p_fmt(x$P_value, lang = lang), p_adj = p_fmt(x$P_adj, lang = lang),
               LOF = p_fmt(x$LOF_p, lang = lang), R2 = num_fmt(x$R2, 2, lang),
               OLS = if (is.na(x$OLS_est)) "-" else paste0(num_fmt(x$OLS_est, dg, lang), ", ",
                                                           p_eq(x$OLS_p, lang)),
               stringsAsFactors = FALSE)
  }))
  names(out) <- tr_vec(c("tbl_parameter", "ds_tbl_slope", "tbl_ci", "rx_tbl_se", "tbl_df",
                         "tbl_p", "tbl_padj", "ds_lof", "ds_r2", "ds_slope_ols"), lang)
  out
}

#' The mean, SD and units of every dose.
table_dose_means <- function(dx, lang = DEFAULT_LANG) {
  d <- dx$doses
  if (is.null(d) || !nrow(d)) return(NULL)
  out <- do.call(rbind, lapply(split_ordered(d, d$Parameter), function(x) {
    dg <- auto_digits(c(x$Mean, x$SD))
    data.frame(Parameter = x$Parameter, Dose = num_fmt(x$Dose, auto_digits(x$Dose), lang),
               n = x$n, Mean = num_fmt(x$Mean, dg, lang), SD = num_fmt(x$SD, dg, lang),
               stringsAsFactors = FALSE)
  }))
  rownames(out) <- NULL
  names(out) <- tr_vec(c("tbl_parameter", "ds_tbl_dose", "tbl_n", "rx_tbl_mean", "tbl_sd"), lang)
  out
}

#' Every pair of responses: Spearman and Pearson with their intervals.
table_correlations <- function(cx, lang = DEFAULT_LANG, source = NULL) {
  if (is.null(cx) || !nrow(cx)) return(NULL)
  f2 <- function(v) num_fmt(v, 2, lang)
  out <- data.frame(
    Var1 = column_label(source, cx$Var1, lang), Var2 = column_label(source, cx$Var2, lang),
    n = cx$n,
    Spearman = ifelse(is.na(cx$Spearman), "-", paste(f2(cx$Spearman), ci_fmt(cx$S_low, cx$S_high, 2, lang))),
    p_adj = p_fmt(cx$S_p_adj, lang = lang),
    Pearson = ifelse(is.na(cx$Pearson), "-", paste(f2(cx$Pearson), ci_fmt(cx$P_low, cx$P_high, 2, lang))),
    stringsAsFactors = FALSE)
  names(out) <- tr_vec(c("cr_tbl_var1", "cr_tbl_var2", "tbl_n", "cr_tbl_spearman",
                         "cr_tbl_padj", "cr_tbl_pearson"), lang)
  out
}

#' Every pair of responses within the treatments (correlation_within()):
#' Pearson with its interval and Holm's p. NULL when no pair has the 3
#' degrees of freedom it needs (the report says so instead).
table_correlations_within <- function(cw, lang = DEFAULT_LANG, source = NULL) {
  if (is.null(cw) || !nrow(cw) || all(is.na(cw$Pearson))) return(NULL)
  f2 <- function(v) num_fmt(v, 2, lang)
  out <- data.frame(
    Var1 = column_label(source, cw$Var1, lang), Var2 = column_label(source, cw$Var2, lang),
    n = cw$n, Groups = cw$Groups,
    Pearson = ifelse(is.na(cw$Pearson), "-", paste(f2(cw$Pearson), ci_fmt(cw$P_low, cw$P_high, 2, lang))),
    p_adj = p_fmt(cw$P_p_adj, lang = lang),
    stringsAsFactors = FALSE)
  names(out) <- tr_vec(c("cr_tbl_var1", "cr_tbl_var2", "tbl_n", "cr_tbl_groups",
                         "cr_tbl_pearson_within", "cr_tbl_padj_holm"), lang)
  out
}

#' The help of the table within the treatments: of each treatment in its
#' experiment when the units came from several (decision 8.4).
correlation_within_help <- function(cw) {
  if (nzchar(cw$Strata[1] %||% "")) "cr_within_tab_help_exp" else "cr_within_tab_help"
}

#' The key of a text about the units in the variant of their noun, when the
#' caller names it (options$unit_noun: "bottle" from BioTracker, where every
#' unit is a bottle; 27-10-2026) and that variant exists ("<key>_bottle");
#' the general key otherwise.
unit_noun_key <- function(key, st) {
  nn <- st$options$unit_noun %||% ""
  v <- paste0(key, "_", nn)
  if (length(nn) == 1 && nzchar(nn) && !is.null(I18N[[v]])) v else key
}

#' The section of the correlations in the report. With two treatments or more
#' (decision 8, 26-10-2026), the table within the treatments first (or a grey
#' line when it cannot be given) and that of every unit after it, with an
#' amber line on what it mixes; otherwise that one alone, as before.
correlation_report_html <- function(st, lang, html_table, pretty, p_html) {
  L <- function(k) tr(unit_noun_key(k, st), lang)
  all_tab <- html_table(table_correlations(st$correlation, lang, source = st))
  cw <- st$correlation_within
  if (is.null(cw)) return(html_section(L("cr_tab"), all_tab, lead = L("cr_tab_help")))
  h3 <- function(k) paste0("<h3>", html_escape(L(k)), "</h3>")
  wt <- table_correlations_within(cw, lang, source = st)
  html_section(L("cr_tab"),
    h3("cr_within_tab"),
    if (is.null(wt)) p_html(L("cr_within_few"), "meta")
    else paste0(p_html(L(correlation_within_help(cw))), html_table(wt)),
    h3("cr_all_tab"), p_html(L("cr_all_caveat"), "caveat"), p_html(L("cr_tab_help")), all_tab)
}

## ---------------------------------------------------------------------------
## Figures
## ---------------------------------------------------------------------------

#' Every unit against the dose, the mean of each dose and the fitted line of
#' the dose means.
plot_dose <- function(data, dx, response, ylab = NULL, xlab = NULL, lang = DEFAULT_LANG,
                      base_size = 12) {
  y <- as_numeric_response(data[[response]]); x <- dx$x
  ok <- !is.na(y) & !is.na(x)
  if (!any(ok)) return(NULL)
  d <- data.frame(x = x[ok], y = y[ok])
  mm <- stats::aggregate(y ~ x, d, mean)
  s <- dx$slopes[dx$slopes$Parameter == response, ]
  p <- ggplot2::ggplot(d, ggplot2::aes(x = x, y = y)) +
    ggplot2::geom_point(colour = "grey45", size = 2, alpha = 0.8) +
    ggplot2::geom_point(data = mm, colour = OKABE_ITO[2], size = 3.2, shape = 18)
  if (!is.na(s$Estimate)) {
    # the line of the dose means, or the least-squares line of the units (NB-7)
    b <- s$Estimate
    a <- if (is.finite(s$Intercept %||% NA_real_)) s$Intercept else mean(mm$y) - b * mean(mm$x)
    p <- p + ggplot2::geom_abline(intercept = a, slope = b, colour = OKABE_ITO[2], linewidth = 0.8)
  }
  p + ggplot2::labs(x = xlab %||% dx$group, y = ylab %||% response,
                    caption = tr("ds_plot_caption", lang)) + app_theme(base_size)
}

#' Two responses against each other, one point per unit.
plot_correlation <- function(data, a, b, xlab = NULL, ylab = NULL, base_size = 12) {
  x <- as_numeric_response(data[[a]]); y <- as_numeric_response(data[[b]])
  ok <- !is.na(x) & !is.na(y)
  if (sum(ok) < 2) return(NULL)
  ggplot2::ggplot(data.frame(x = x[ok], y = y[ok]), ggplot2::aes(x = x, y = y)) +
    ggplot2::geom_point(colour = OKABE_ITO[5], size = 2.4) +
    ggplot2::labs(x = xlab %||% a, y = ylab %||% b) + app_theme(base_size)
}

## ---------------------------------------------------------------------------
## Methods sentences
## ---------------------------------------------------------------------------

dose_methods_paragraph <- function(state, lang = DEFAULT_LANG) {
  dx <- state$dose
  if (is.null(dx)) return("")
  L <- function(key, ...) tr(key, lang, ...)
  o <- state$options %||% list()
  adj <- unique(dx$slopes$P_adjust_method[!is.na(dx$slopes$P_value)])
  adj <- adj[!adj %in% c("none", NA)]
  dec <- if (lang == "es") "," else "."
  parts <- c(
    L("meth_software", r = R_version_string(), app = APP_NAME, version = APP_VERSION),
    L("ds_meth_model", dose = column_label(state, dx$group, lang)),
    if (any(dx$slopes$Method %in% "hc3")) {
      L("ds_meth_hc3", vars = paste(dx$slopes$Parameter[dx$slopes$Method %in% "hc3"],
                                    collapse = ", "))
    },
    if (length(adj)) L("ds_meth_adjust", method = paste(adjust_label(adj, lang), collapse = ", ")),
    correlation_sentence(state, lang),
    unit_sentence(state, lang), validation_sentence(state, lang),
    data_handling_sentence(state, lang),
    L("meth_alpha", alpha = format(o$alpha %||% dx$alpha, decimal.mark = dec)))
  paste(parts[nzchar(parts)], collapse = " ")
}

#' The paragraph of a correlation without the comparison of groups (only the
#' "cor" module): until 28-10-2026 it was empty.
correlation_methods_paragraph <- function(state, lang = DEFAULT_LANG) {
  cs <- correlation_sentence(state, lang)
  if (!nzchar(cs)) return("")
  o <- state$options %||% list()
  parts <- c(
    tr("meth_software", lang, r = R_version_string(), app = APP_NAME, version = APP_VERSION),
    cs, value_exclusion_sentence(state, lang), unit_sentence(state, lang),
    validation_sentence(state, lang), data_handling_sentence(state, lang),
    tr("meth_alpha", lang, alpha = format(o$alpha %||% 0.05, decimal.mark = if (lang == "es") "," else ".")))
  paste(parts[nzchar(parts)], collapse = " ")
}

correlation_sentence <- function(state, lang = DEFAULT_LANG) {
  if (is.null(state$correlation) || !nrow(state$correlation)) return("")
  cw <- state$correlation_within
  within <- if (!is.null(cw) && any(!is.na(cw$Pearson))) {
    tr(if (nzchar(cw$Strata[1] %||% "")) "cr_meth_within_exp" else "cr_meth_within", lang)
  }
  paste(c(tr("cr_meth", lang), within), collapse = " ")
}

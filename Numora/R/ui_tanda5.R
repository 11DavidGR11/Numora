## ---------------------------------------------------------------------------
## ui_tanda5.R -- the complementary analyses of Tanda 5 on screen, in the
## report and in the methods. (UTF-8)
##
## Bland-Altman, partial correlation, Friedman, ART/ATS and Bayes factors
## (stats_agreement.R, stats_friedman.R, stats_bayes.R, attached by
## t5_attach() in stats_tanda5.R), and the cells edited in step 1
## (mod_editor.R). Nothing is computed here: every number is a field of those
## results.
##
##   step 4   t5_analysis_ui() / t5_analysis_server(): the controls, folded in
##            "Complementary analyses"; t5_options_from_input() builds
##            options$t5
##   step 5   t5_results_ui() / t5_results_server(): one card of tabs under
##            the results of the design
##   report   t5_report_html()
##   methods  t5_methods_sentences()
## ---------------------------------------------------------------------------

## ---------------------------------------------------------------------------
## Tables
## ---------------------------------------------------------------------------

#' The value of a Bland-Altman quantity with its interval.
t5_val_ci <- function(x, ci, dg, lang) {
  if (is.null(x) || is.na(x)) return("-")
  paste(num_fmt(x, dg, lang), if (!is.null(ci) && all(is.finite(ci))) ci_fmt(ci[1], ci[2], dg, lang) else "")
}

#' Bland-Altman: one row per quantity (bias, SD, limits, proportional bias).
table_t5_agreement <- function(ag, lang = DEFAULT_LANG, source = NULL) {
  if (is.null(ag) || !identical(ag$status, "ok")) return(NULL)
  L <- function(k, ...) tr(k, lang, ...)
  dg <- auto_digits(c(ag$bias, ag$loa, ag$sd))
  unit <- switch(ag$scale, pct = " %", "")
  rows <- list(
    c(L("t5_ba_pairs"), if (isTRUE(ag$repeated)) L("t5_ba_pairs_units", n = ag$n, units = ag$n_units) else as.character(ag$n)),
    c(L("t5_ba_bias"), paste0(t5_val_ci(ag$bias, ag$bias_ci, dg, lang), unit)),
    c(L("t5_ba_sd"), paste0(num_fmt(ag$sd, dg, lang), unit)),
    if (isTRUE(ag$repeated)) c(L("t5_ba_sd_parts"), L("t5_ba_sd_parts_val",
                                                     between = num_fmt(ag$sd_between, dg, lang),
                                                     within = num_fmt(ag$sd_within, dg, lang))),
    c(L("t5_ba_loa_low"), paste0(t5_val_ci(ag$loa[1], ag$loa_low_ci, dg, lang), unit)),
    c(L("t5_ba_loa_high"), paste0(t5_val_ci(ag$loa[2], ag$loa_high_ci, dg, lang), unit)),
    if (!is.null(ag$back)) c(L("t5_ba_ratio_bias"), t5_val_ci(ag$back$bias, ag$back$bias_ci, 3, lang)),
    if (!is.null(ag$back)) c(L("t5_ba_ratio_loa"), paste(num_fmt(ag$back$loa[1], 3, lang), "–",
                                                        num_fmt(ag$back$loa[2], 3, lang))),
    c(L("t5_ba_prop"), if (is.na(ag$prop$slope)) "-" else paste0(
      t5_val_ci(ag$prop$slope, ag$prop$ci, auto_digits(c(ag$prop$slope, ag$prop$ci)), lang),
      ", ", p_eq(ag$prop$p, lang))),
    c(L("t5_ba_shapiro"), p_fmt(ag$shapiro_p, lang = lang)),
    c(L("t5_ba_ci_method"), L(paste0("t5_ba_ci_", ag$ci_method %||% "exact"))))
  rows <- Filter(Negate(is.null), rows)
  out <- data.frame(Item = vapply(rows, `[`, "", 1), Value = vapply(rows, `[`, "", 2),
                    stringsAsFactors = FALSE)
  names(out) <- c(L("t5_tbl_item"), L("t5_tbl_value"))
  out
}

#' Partial correlations: every pair with Spearman and Pearson.
table_t5_partial <- function(px, lang = DEFAULT_LANG, source = NULL) {
  if (is.null(px) || !nrow(px)) return(NULL)
  f2 <- function(v) num_fmt(v, 2, lang)
  out <- data.frame(
    Var1 = column_label(source, px$Var1, lang), Var2 = column_label(source, px$Var2, lang),
    Controls = vapply(strsplit(px$Controls, ", ", fixed = TRUE),
                      function(x) paste(column_label(source, x, lang), collapse = ", "), ""),
    n = px$n,
    Spearman = ifelse(is.na(px$Spearman), "-", paste(f2(px$Spearman), ci_fmt(px$S_low, px$S_high, 2, lang))),
    S_p = p_fmt(px$S_p_adj, lang = lang),
    Pearson = ifelse(is.na(px$Pearson), "-", paste(f2(px$Pearson), ci_fmt(px$P_low, px$P_high, 2, lang))),
    P_p = p_fmt(px$P_p_adj, lang = lang),
    stringsAsFactors = FALSE)
  names(out) <- tr_vec(c("cr_tbl_var1", "cr_tbl_var2", "t5_pc_controls", "tbl_n",
                         "t5_pc_spearman", "t5_pc_padj_s", "t5_pc_pearson", "t5_pc_padj_p"), lang)
  out
}

#' Friedman: one row per response.
table_t5_friedman <- function(fx, lang = DEFAULT_LANG, source = NULL) {
  if (is.null(fx)) return(NULL)
  rows <- lapply(fx$results, function(f) {
    ok <- identical(f$status, "ok")
    data.frame(Parameter = column_label(source, f$response, lang), n = f$n, k = f$k,
               Chi2 = if (ok) num_fmt(f$statistic, 2, lang) else "-",
               df = if (ok) as.character(f$df) else "-",
               p = if (ok) p_fmt(f$p, lang = lang) else "-",
               W = if (ok) num_fmt(f$W, 2, lang) else "-",
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows); rownames(out) <- NULL
  rownames(out) <- NULL
  names(out) <- tr_vec(c("tbl_parameter", "t5_fr_units", "t5_fr_k", "t5_fr_chi2",
                         "tbl_df", "tbl_p", "t5_fr_w"), lang)
  out
}

#' Friedman: the conditions of every response (median and mean rank).
table_t5_friedman_summary <- function(fx, lang = DEFAULT_LANG) {
  if (is.null(fx)) return(NULL)
  rows <- lapply(fx$results, function(f) {
    if (!identical(f$status, "ok")) return(NULL)
    s <- f$summary
    dg <- auto_digits(s$Median)
    data.frame(Parameter = f$response, Level = s$Level, n = s$n,
               Median = num_fmt(s$Median, dg, lang), Mean_rank = num_fmt(s$Mean_rank, 2, lang),
               stringsAsFactors = FALSE)
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) return(NULL)
  out <- do.call(rbind, rows); rownames(out) <- NULL
  names(out) <- tr_vec(c("tbl_parameter", "t5_tbl_level", "t5_fr_units", "t5_tbl_median",
                         "t5_fr_mean_rank"), lang)
  out
}

#' Friedman: the pairs of conditions.
table_t5_friedman_pairs <- function(fx, lang = DEFAULT_LANG) {
  if (is.null(fx)) return(NULL)
  rows <- lapply(fx$results, function(f) {
    if (!identical(f$status, "ok") || is.null(f$pairs)) return(NULL)
    p <- f$pairs
    data.frame(Parameter = f$response, Contrast = paste(p$Level2, "−", p$Level1),
               Diff = num_fmt(p$Diff_rank, auto_digits(p$Diff_rank), lang),
               Stat = num_fmt(p$Statistic, 2, lang), p = p_fmt(p$P_value, lang = lang),
               p_adj = p_fmt(p$P_adj, lang = lang), stringsAsFactors = FALSE)
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) return(NULL)
  out <- do.call(rbind, rows); rownames(out) <- NULL
  names(out) <- c(tr("tbl_parameter", lang), tr("t5_tbl_contrast", lang),
                  tr(if (identical(fx$posthoc, "wilcoxon")) "t5_fr_diff_median" else "t5_fr_diff_rank", lang),
                  tr(if (identical(fx$posthoc, "wilcoxon")) "t5_fr_stat_v" else "t5_fr_stat_t", lang),
                  tr("tbl_p", lang), tr("t5_tbl_p_holm", lang))
  out
}

#' ART and ATS: one row per response, effect and method.
table_t5_rank2 <- function(rx, lang = DEFAULT_LANG, source = NULL) {
  if (is.null(rx)) return(NULL)
  eff_lab <- c(A = column_label(source, rx$A, lang), B = column_label(source, rx$B, lang),
               AB = paste(column_label(source, rx$A, lang), "×", column_label(source, rx$B, lang)))
  rows <- lapply(rx$results, function(f) {
    if (!identical(f$status, "ok")) return(NULL)
    one <- function(t, meth) {
      if (is.null(t)) return(NULL)
      data.frame(Parameter = f$response, Effect = eff_lab[t$Effect], Method = meth,
                 F = num_fmt(t$F, 2, lang),
                 df = paste0(num_fmt(t$df1, if (meth == "ART") 0 else 2, lang), "; ",
                             num_fmt(t$df2, if (meth == "ART") 0 else 1, lang)),
                 p = p_fmt(t$P_value, lang = lang), stringsAsFactors = FALSE)
    }
    rbind(one(f$art, "ART"), one(f$ats, "ATS"))
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) return(NULL)
  out <- do.call(rbind, rows); rownames(out) <- NULL
  rownames(out) <- NULL
  names(out) <- tr_vec(c("tbl_parameter", "t5_r2_effect", "t5_r2_method", "t5_r2_f",
                         "t5_r2_df", "tbl_p"), lang)
  out
}

#' Bayes factors of every contrast.
table_t5_bayes <- function(bx, lang = DEFAULT_LANG, source = NULL) {
  if (is.null(bx) || is.null(bx$pairs) || !nrow(bx$pairs)) return(NULL)
  p <- bx$pairs
  bf_txt <- function(x) ifelse(is.na(x), "-", ifelse(x > 1000, ">1000",
                                                     ifelse(x < 0.001, "<0.001", num_fmt(x, 2, lang))))
  out <- data.frame(
    Parameter = column_label(source, p$Response, lang),
    Contrast = paste(p$Level2, "−", p$Level1),
    Estimate = vapply(seq_len(nrow(p)), function(i) num_fmt(p$Estimate[i], auto_digits(p$Estimate[i]), lang), ""),
    BF10 = localise_decimal(bf_txt(p$BF10), lang), BF01 = localise_decimal(bf_txt(p$BF01), lang),
    Category = tr_vec(paste0("t5_bf_cat_", p$Category), lang),
    Delta = paste(num_fmt(p$Delta, 2, lang), ci_fmt(p$Delta_low, p$Delta_high, 2, lang)),
    stringsAsFactors = FALSE)
  names(out) <- c(tr("tbl_parameter", lang), tr("t5_tbl_contrast", lang),
                  tr(if (identical(bx$design, "paired")) "t5_bf_est_paired" else "t5_bf_est_groups", lang),
                  "BF10", "BF01", tr("t5_bf_category", lang),
                  tr("t5_bf_delta", lang, conf = round(100 * bx$conf, 1)))
  out
}

#' Bayes factors of the one-way ANOVA.
table_t5_bayes_anova <- function(bx, lang = DEFAULT_LANG, source = NULL) {
  a <- bx$anova
  if (is.null(a) || !nrow(a)) return(NULL)
  out <- data.frame(Parameter = column_label(source, a$Response, lang), k = a$k, N = a$N,
                    BF10 = num_fmt(a$BF10, 2, lang), BF01 = num_fmt(a$BF01, 2, lang),
                    Category = tr_vec(paste0("t5_bf_cat_", a$Category), lang),
                    stringsAsFactors = FALSE)
  names(out) <- c(tr("tbl_parameter", lang), tr("t5_fr_k", lang), "N", "BF10", "BF01",
                  tr("t5_bf_category", lang))
  out
}

#' The cells edited in step 1.
table_t5_edits <- function(edits, lang = DEFAULT_LANG) {
  if (is.null(edits) || !nrow(edits)) return(NULL)
  out <- data.frame(Row = edits$Row, Column = edits$Column, Before = edits$Before,
                    After = edits$After, Reason = ifelse(is.na(edits$Reason) | !nzchar(edits$Reason), "-", edits$Reason),
                    Time = edits$Time, stringsAsFactors = FALSE)
  names(out) <- tr_vec(c("ed_tbl_row", "ed_tbl_column", "ed_tbl_before", "ed_tbl_after",
                         "ed_tbl_reason", "ed_tbl_time"), lang)
  out
}

#' Every table of the complementary analyses, named, for the downloads.
t5_tables <- function(state, lang = DEFAULT_LANG) {
  t5 <- state$tanda5
  if (is.null(t5)) return(list())
  out <- list()
  out[[tr("t5_tab_agreement", lang)]] <- table_t5_agreement(t5$agreement, lang, state)
  out[[tr("t5_tab_partial", lang)]] <- table_t5_partial(t5$partial, lang, state)
  out[[tr("t5_tab_friedman", lang)]] <- table_t5_friedman(t5$friedman, lang, state)
  out[[paste(tr("t5_tab_friedman", lang), "-", tr("t5_fr_pairs", lang))]] <- table_t5_friedman_pairs(t5$friedman, lang)
  out[[tr("t5_tab_rank2", lang)]] <- table_t5_rank2(t5$rank2, lang, state)
  out[[tr("t5_tab_bayes", lang)]] <- table_t5_bayes(t5$bayes, lang, state)
  out[[paste(tr("t5_tab_bayes", lang), "-", tr("t5_bf_anova", lang))]] <- table_t5_bayes_anova(t5$bayes, lang, state)
  out[[tr("ed_title", lang)]] <- table_t5_edits(t5$edits, lang)
  Filter(Negate(is.null), out)
}

## ---------------------------------------------------------------------------
## Figures
## ---------------------------------------------------------------------------

#' Bland-Altman plot: the difference against the mean of the two methods, the
#' bias and the limits of agreement with their intervals (bands), and the
#' regression of the difference on the mean.
plot_t5_agreement <- function(ag, lang = DEFAULT_LANG, xlab = NULL, ylab = NULL,
                              base_size = 12) {
  if (is.null(ag) || !identical(ag$status, "ok")) return(NULL)
  d <- ag$points
  rng <- range(d$mean)
  band <- data.frame(lo = c(ag$bias_ci[1], ag$loa_low_ci[1], ag$loa_high_ci[1]),
                     hi = c(ag$bias_ci[2], ag$loa_low_ci[2], ag$loa_high_ci[2]))
  band <- band[is.finite(band$lo) & is.finite(band$hi), , drop = FALSE]
  p <- ggplot2::ggplot(d, ggplot2::aes(x = mean, y = diff))
  if (nrow(band)) {
    p <- p + ggplot2::annotate("rect", xmin = -Inf, xmax = Inf, ymin = band$lo, ymax = band$hi,
                               fill = OKABE_ITO[1], alpha = 0.10)
  }
  p <- p +
    ggplot2::geom_hline(yintercept = 0, colour = "grey70", linewidth = 0.4) +
    ggplot2::geom_hline(yintercept = ag$bias, colour = OKABE_ITO[1], linewidth = 0.8) +
    ggplot2::geom_hline(yintercept = ag$loa, colour = OKABE_ITO[2], linewidth = 0.7,
                        linetype = "dashed") +
    ggplot2::geom_point(colour = "grey30", size = 2, alpha = 0.85)
  if (!is.na(ag$prop$slope)) {
    xx <- seq(rng[1], rng[2], length.out = 50)
    p <- p + ggplot2::geom_line(data = data.frame(mean = xx, diff = ag$prop$intercept + ag$prop$slope * xx),
                                colour = OKABE_ITO[3], linewidth = 0.6, linetype = "dotted")
  }
  ylab <- ylab %||% tr(paste0("t5_ba_axis_", ag$scale), lang, a = ag$a, b = ag$b)
  p + ggplot2::labs(x = xlab %||% tr("t5_ba_axis_mean", lang, a = ag$a, b = ag$b), y = ylab,
                    caption = tr("t5_ba_caption", lang)) +
    app_theme(base_size)
}

#' The matrix of correlations (Spearman) beside the partial ones.
plot_t5_cor_matrix <- function(partial, full = NULL, lang = DEFAULT_LANG, source = NULL,
                               base_size = 12) {
  lp <- correlation_matrix_long(partial, "Spearman", "S_p_adj")
  if (is.null(lp)) return(NULL)
  lp$panel <- tr("t5_pc_panel_partial", lang)
  lf <- correlation_matrix_long(full, "Spearman", "S_p_adj")
  if (!is.null(lf)) lf$panel <- tr("t5_pc_panel_full", lang)
  d <- rbind(lf, lp)
  d$panel <- factor(d$panel, levels = unique(d$panel))
  d$lab <- ifelse(is.na(d$r), "", paste0(num_fmt(d$r, 2, lang),
                                         ifelse(!is.na(d$p_adj) & d$p_adj < 0.05, "*", "")))
  lv1 <- levels(d$Var1); lv2 <- levels(d$Var2)
  ggplot2::ggplot(d, ggplot2::aes(x = Var1, y = Var2, fill = r)) +
    ggplot2::geom_tile(colour = "white") +
    ggplot2::geom_text(ggplot2::aes(label = lab), size = base_size / 3.4) +
    ggplot2::scale_fill_gradient2(low = OKABE_ITO[2], mid = "white", high = OKABE_ITO[1],
                                  limits = c(-1, 1), name = "r") +
    ggplot2::scale_x_discrete(labels = column_label(source, lv1, lang)) +
    ggplot2::scale_y_discrete(labels = column_label(source, lv2, lang)) +
    ggplot2::facet_wrap(~panel) +
    ggplot2::labs(x = NULL, y = NULL, caption = tr("t5_pc_caption", lang)) +
    app_theme(base_size) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30, hjust = 1))
}

#' Friedman: every unit across the conditions, and the median of each.
plot_t5_friedman <- function(f, lang = DEFAULT_LANG, ylab = NULL, base_size = 12) {
  if (is.null(f) || !identical(f$status, "ok")) return(NULL)
  m <- f$matrix
  d <- data.frame(unit = rep(rownames(m), ncol(m)),
                  g = factor(rep(colnames(m), each = nrow(m)), levels = colnames(m)),
                  y = as.vector(m))
  med <- data.frame(g = factor(colnames(m), levels = colnames(m)),
                    y = apply(m, 2, stats::median))
  ggplot2::ggplot(d, ggplot2::aes(x = g, y = y)) +
    ggplot2::geom_line(ggplot2::aes(group = unit), colour = "grey65", linewidth = 0.45) +
    ggplot2::geom_point(colour = "grey40", size = 1.7) +
    ggplot2::geom_point(data = med, shape = 23, size = 4, fill = OKABE_ITO[1], colour = "grey15") +
    ggplot2::labs(x = NULL, y = ylab %||% f$response, caption = tr("t5_fr_caption", lang)) +
    app_theme(base_size)
}

#' ART/ATS: the mean rank of every cell, as an interaction plot.
plot_t5_rank2 <- function(data, response, A, B, lang = DEFAULT_LANG, xlab = NULL,
                          colour_lab = NULL, base_size = 12) {
  d <- rank2_data(data, response, A, B)
  if (!nrow(d)) return(NULL)
  d$R <- rank(d$y)
  mm <- stats::aggregate(R ~ A + B, d, mean)
  ggplot2::ggplot(mm, ggplot2::aes(x = B, y = R, colour = A, group = A)) +
    ggplot2::geom_line(linewidth = 0.8) + ggplot2::geom_point(size = 2.8) +
    ggplot2::scale_colour_manual(values = rep(OKABE_ITO, length.out = nlevels(mm$A))) +
    ggplot2::labs(x = xlab %||% B, y = tr("t5_r2_axis", lang), colour = colour_lab %||% A,
                  title = response, caption = tr("t5_r2_caption", lang)) +
    app_theme(base_size)
}

#' Bayes factors: the posterior median of delta with its credible interval
#' for every contrast, labelled with BF10.
plot_t5_bayes <- function(bx, lang = DEFAULT_LANG, source = NULL, base_size = 12) {
  if (is.null(bx) || is.null(bx$pairs) || !nrow(bx$pairs)) return(NULL)
  p <- bx$pairs
  p$lab <- paste0(column_label(source, p$Response, lang), ": ", p$Level2, " − ", p$Level1)
  p$lab <- factor(p$lab, levels = rev(unique(p$lab)))
  p$bf <- paste0("BF10 = ", localise_decimal(ifelse(p$BF10 > 1000, ">1000",
                                                    ifelse(p$BF10 < 0.001, "<0.001",
                                                           formatC(p$BF10, format = "f", digits = 2))), lang))
  ggplot2::ggplot(p, ggplot2::aes(y = lab, x = Delta)) +
    ggplot2::geom_vline(xintercept = 0, colour = "grey60") +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = Delta_low, xmax = Delta_high), width = 0.2,
                           orientation = "y",
                           colour = OKABE_ITO[1]) +
    ggplot2::geom_point(size = 2.6, colour = OKABE_ITO[1]) +
    ggplot2::geom_text(ggplot2::aes(label = bf), vjust = -1, size = base_size / 3.6, colour = "grey25") +
    ggplot2::labs(y = NULL, x = tr("t5_bf_axis", lang), caption = tr("t5_bf_caption", lang)) +
    app_theme(base_size)
}

## ---------------------------------------------------------------------------
## Methods
## ---------------------------------------------------------------------------

#' The sentences of the complementary analyses and of the edited cells, for
#' the methods paragraph ("" when there are none).
t5_methods_sentences <- function(state, lang = DEFAULT_LANG) {
  t5 <- state$tanda5
  if (is.null(t5)) return("")
  L <- function(k, ...) tr(k, lang, ...)
  ag <- t5$agreement
  out <- c(
    if (!is.null(ag) && identical(ag$status, "ok")) paste(
      L(paste0("t5_meth_ba_", ag$scale), a = column_label(state, ag$a, lang),
        b = column_label(state, ag$b, lang)),
      L(if (isTRUE(ag$repeated)) "t5_meth_ba_rep" else "t5_meth_ba_ci"),
      L("t5_meth_ba_prop")),
    if (!is.null(t5$partial)) L("t5_meth_pc", controls = paste(column_label(state, t5$options$pcor_controls, lang), collapse = ", ")),
    if (!is.null(t5$friedman)) paste(L("t5_meth_fr"),
                                     L(paste0("t5_meth_fr_", t5$friedman$posthoc))),
    if (!is.null(t5$rank2)) L("t5_meth_r2"),
    if (!is.null(t5$bayes)) paste(c(
      L(if (identical(t5$bayes$design, "paired")) "t5_meth_bf_paired" else "t5_meth_bf_groups",
        r = num_fmt(t5$bayes$r, 3, lang)),
      if (!is.null(t5$bayes$anova)) L("t5_meth_bf_anova", r = num_fmt(t5$bayes$r / sqrt(2), 3, lang)),
      L("t5_meth_bf_scale")), collapse = " "),
    if (!is.null(t5$edits)) L("t5_meth_edits", n = nrow(t5$edits)))
  paste(out[nzchar(out)], collapse = " ")
}

## ---------------------------------------------------------------------------
## Report
## ---------------------------------------------------------------------------

#' The section of the complementary analyses and of the edited cells in the
#' HTML report ("" when there are none).
#'
#' @param html_table,p_html the helpers of render_report_html().
t5_report_html <- function(st, lang = DEFAULT_LANG, html_table, p_html) {
  t5 <- st$tanda5
  if (is.null(t5)) return("")
  L <- function(k, ...) tr(k, lang, ...)
  tab_html <- html_table
  html_table <- function(tab) if (is.null(tab) || !nrow(tab)) "" else tab_html(tab)
  h3 <- function(k) paste0("<h3>", html_escape(L(k)), "</h3>")
  img <- function(p, alt) {
    uri <- if (!is.null(p)) plot_data_uri(p)
    if (is.null(uri)) "" else paste0("<img alt='", html_escape(alt), "' src='", uri, "'/>")
  }
  parts <- character(0)
  ag <- t5$agreement
  if (!is.null(ag) && identical(ag$status, "ok")) {
    parts <- c(parts, h3("t5_tab_agreement"), p_html(L("t5_ba_help")),
               html_table(table_t5_agreement(ag, lang, st)),
               img(plot_t5_agreement(ag, lang), L("t5_tab_agreement")))
  }
  if (!is.null(t5$partial)) {
    parts <- c(parts, h3("t5_tab_partial"), p_html(L("t5_pc_help")),
               html_table(table_t5_partial(t5$partial, lang, st)),
               img(plot_t5_cor_matrix(t5$partial, t5$partial_full, lang, st), L("t5_tab_partial")))
  }
  if (!is.null(t5$friedman)) {
    figs <- vapply(t5$friedman$results, function(f) img(plot_t5_friedman(
      f, lang, ylab = column_axis_label(st, f$response, lang)), f$response), "")
    parts <- c(parts, h3("t5_tab_friedman"), p_html(L("t5_fr_help")),
               html_table(table_t5_friedman(t5$friedman, lang, st)),
               html_table(table_t5_friedman_summary(t5$friedman, lang)),
               html_table(table_t5_friedman_pairs(t5$friedman, lang)),
               paste(figs, collapse = ""))
  }
  if (!is.null(t5$rank2)) {
    figs <- vapply(names(t5$rank2$results), function(r) img(plot_t5_rank2(
      st$data, r, t5$rank2$A, t5$rank2$B, lang,
      xlab = column_label(st, t5$rank2$B, lang),
      colour_lab = column_label(st, t5$rank2$A, lang)), r), "")
    parts <- c(parts, h3("t5_tab_rank2"), p_html(L("t5_r2_help")),
               html_table(table_t5_rank2(t5$rank2, lang, st)), paste(figs, collapse = ""))
  }
  if (!is.null(t5$bayes)) {
    parts <- c(parts, h3("t5_tab_bayes"), p_html(L("t5_bf_help")),
               html_table(table_t5_bayes(t5$bayes, lang, st)),
               html_table(table_t5_bayes_anova(t5$bayes, lang, st)),
               img(plot_t5_bayes(t5$bayes, lang, st), L("t5_tab_bayes")),
               p_html(L("t5_bf_care"), "caveat"))
  }
  sec <- if (length(parts)) html_section(L("t5_title"), paste(parts, collapse = ""),
                                         lead = L("t5_lead")) else ""
  ed <- if (!is.null(t5$edits)) html_section(
    L("ed_title"), p_html(L("ed_report_note", n = nrow(t5$edits)), "caveat"),
    html_table(table_t5_edits(t5$edits, lang)), level = 3) else ""
  paste0(ed, sec)
}

## ---------------------------------------------------------------------------
## Step 4: the controls
## ---------------------------------------------------------------------------

#' The folded panel of the complementary analyses (inside the accordion of
#' step 4).
t5_analysis_ui <- function(ns) {
  bslib::accordion_panel(
    title = i18n("t5_title"), value = "t5",
    i18n_p("t5_an_lead"),
    shiny::uiOutput(ns("t5_controls")))
}

#' The numeric columns of a dataset (for the controls of the partial
#' correlation).
t5_numeric_columns <- function(df) {
  if (is.null(df)) return(character(0))
  names(df)[vapply(df, function(x) numeric_share(x) >= 0.9 && any(!is.na(as_numeric_response(x))),
                   logical(1))]
}

#' The server side of the controls: drawn from the responses and the columns.
t5_analysis_server <- function(input, output, session, rv) {
  ns <- session$ns
  output$t5_controls <- shiny::renderUI({
    resp <- rv$vars$responses %||% character(0)
    lab <- function(x) stats::setNames(x, column_label(rv$manifest, x, rv$lang))
    keep <- function(id, choices, def) {
      v <- shiny::isolate(input[[id]])
      if (length(v) && all(v %in% choices)) v else def
    }
    numc <- setdiff(t5_numeric_columns(rv$data), c(rv$vars$group, rv$vars$factor2, rv$vars$id_col))
    shiny::tagList(
      shiny::checkboxInput(ns("t5_agree"), labelled("t5_an_agree", "t5_an_agree_help"),
                           value = isTRUE(shiny::isolate(input$t5_agree))),
      shiny::conditionalPanel(
        condition = paste0("input['", ns("t5_agree"), "']"),
        if (length(resp) >= 2) shiny::tagList(
          shiny::selectInput(ns("t5_agree_a"), i18n("t5_an_agree_a"), choices = lab(resp),
                             selected = keep("t5_agree_a", resp, resp[1])),
          shiny::selectInput(ns("t5_agree_b"), i18n("t5_an_agree_b"), choices = lab(resp),
                             selected = keep("t5_agree_b", resp, resp[2])),
          shiny::radioButtons(ns("t5_agree_scale"), labelled("t5_an_scale", "t5_an_scale_help"),
                              choiceNames = list(i18n("t5_an_scale_diff"), i18n("t5_an_scale_log"),
                                                 i18n("t5_an_scale_pct")),
                              choiceValues = BA_SCALES,
                              selected = keep("t5_agree_scale", BA_SCALES, "diff")))
        else i18n_p("t5_an_need_two")),
      shiny::checkboxInput(ns("t5_pcor"), labelled("t5_an_pcor", "t5_an_pcor_help"),
                           value = isTRUE(shiny::isolate(input$t5_pcor))),
      shiny::conditionalPanel(
        condition = paste0("input['", ns("t5_pcor"), "']"),
        shiny::selectizeInput(ns("t5_pcor_controls"), i18n("t5_an_pcor_controls"),
                              choices = lab(numc), multiple = TRUE,
                              selected = intersect(shiny::isolate(input$t5_pcor_controls), numc))),
      shiny::checkboxInput(ns("t5_np"), labelled("t5_an_np", "t5_an_np_help"),
                           value = isTRUE(shiny::isolate(input$t5_np))),
      shiny::conditionalPanel(
        condition = paste0("input['", ns("t5_np"), "']"),
        shiny::radioButtons(ns("t5_np_posthoc"), i18n("t5_an_posthoc"),
                            choiceNames = list(i18n("t5_an_posthoc_conover"), i18n("t5_an_posthoc_wilcoxon")),
                            choiceValues = FRIEDMAN_POSTHOC,
                            selected = keep("t5_np_posthoc", FRIEDMAN_POSTHOC, "conover"))),
      shiny::checkboxInput(ns("t5_bayes"), labelled("t5_an_bayes", "t5_an_bayes_help"),
                           value = isTRUE(shiny::isolate(input$t5_bayes))),
      shiny::conditionalPanel(
        condition = paste0("input['", ns("t5_bayes"), "']"),
        shiny::radioButtons(ns("t5_bayes_r"), labelled("t5_an_prior", "t5_an_prior_help"),
                            choiceNames = list(i18n("t5_an_prior_medium"), i18n("t5_an_prior_wide"),
                                               i18n("t5_an_prior_ultrawide")),
                            choiceValues = names(BF_R_CHOICES),
                            selected = keep("t5_bayes_r", names(BF_R_CHOICES), "medium"))))
  })
}

#' options$t5 from the inputs of step 4.
t5_options_from_input <- function(input) {
  r <- BF_R_CHOICES[input$t5_bayes_r %||% "medium"]
  t5_options(list(
    agree = isTRUE(input$t5_agree), agree_a = input$t5_agree_a, agree_b = input$t5_agree_b,
    agree_scale = input$t5_agree_scale %||% "diff",
    pcor = isTRUE(input$t5_pcor), pcor_controls = input$t5_pcor_controls %||% character(0),
    np = isTRUE(input$t5_np), np_posthoc = input$t5_np_posthoc %||% "conover",
    bayes = isTRUE(input$t5_bayes),
    bayes_r = if (is.na(r)) BF_R_T else unname(r)))
}

## ---------------------------------------------------------------------------
## Step 5: the card of the complementary analyses
## ---------------------------------------------------------------------------

t5_results_ui <- function(ns) shiny::uiOutput(ns("t5_body"))

t5_results_server <- function(input, output, session, rv) {
  ns <- session$ns
  res <- shiny::reactive(rv$results)
  t5 <- shiny::reactive(res()$tanda5)
  dt <- function(tab) { shiny::req(tab); dt_table(tab) }
  scroll <- function(x) shiny::div(class = "table-scroll", x)
  var_select <- function(id, choices) {
    sel <- shiny::isolate(input[[id]])
    shiny::div(class = "plot-controls",
               shiny::selectInput(ns(id), label = i18n("res_plot_var"),
                                  choices = stats::setNames(choices, column_axis_label(res(), choices, rv$lang)),
                                  selected = if (isTRUE(sel %in% choices)) sel else choices[1],
                                  width = "260px"))
  }

  output$t5_ba_tab <- DT::renderDT(dt(table_t5_agreement(t5()$agreement, rv$lang, res())))
  output$t5_ba_plot <- shiny::renderPlot({
    ag <- t5()$agreement; shiny::req(ag)
    plot_t5_agreement(ag, rv$lang)
  }, res = 96)
  output$t5_pc_tab <- DT::renderDT(dt(table_t5_partial(t5()$partial, rv$lang, res())))
  output$t5_pc_plot <- shiny::renderPlot({
    shiny::req(t5()$partial)
    plot_t5_cor_matrix(t5()$partial, t5()$partial_full, rv$lang, res())
  }, res = 96)
  output$t5_fr_tab <- DT::renderDT(dt(table_t5_friedman(t5()$friedman, rv$lang, res())))
  output$t5_fr_sum <- DT::renderDT(dt(table_t5_friedman_summary(t5()$friedman, rv$lang)))
  output$t5_fr_pairs <- DT::renderDT(dt(table_t5_friedman_pairs(t5()$friedman, rv$lang)))
  output$t5_fr_ctl <- shiny::renderUI({ shiny::req(t5()$friedman); var_select("t5_fr_var", names(t5()$friedman$results)) })
  output$t5_fr_plot <- shiny::renderPlot({
    fx <- t5()$friedman; shiny::req(fx, input$t5_fr_var)
    plot_t5_friedman(fx$results[[input$t5_fr_var]], rv$lang,
                     ylab = column_axis_label(res(), input$t5_fr_var, rv$lang))
  }, res = 96)
  output$t5_r2_tab <- DT::renderDT(dt(table_t5_rank2(t5()$rank2, rv$lang, res())))
  output$t5_r2_ctl <- shiny::renderUI({ shiny::req(t5()$rank2); var_select("t5_r2_var", names(t5()$rank2$results)) })
  output$t5_r2_plot <- shiny::renderPlot({
    rx <- t5()$rank2; shiny::req(rx, input$t5_r2_var)
    plot_t5_rank2(res()$data, input$t5_r2_var, rx$A, rx$B, rv$lang,
                  xlab = column_label(res(), rx$B, rv$lang),
                  colour_lab = column_label(res(), rx$A, rv$lang))
  }, res = 96)
  output$t5_bf_tab <- DT::renderDT(dt(table_t5_bayes(t5()$bayes, rv$lang, res())))
  output$t5_bf_anova <- DT::renderDT(dt(table_t5_bayes_anova(t5()$bayes, rv$lang, res())))
  output$t5_bf_plot <- shiny::renderPlot({
    shiny::req(t5()$bayes$pairs)
    plot_t5_bayes(t5()$bayes, rv$lang, res())
  }, res = 96)
  output$t5_ed_tab <- DT::renderDT(dt(table_t5_edits(t5()$edits, rv$lang)))

  output$t5_body <- shiny::renderUI({
    x <- t5()
    if (is.null(x)) return(NULL)
    frame <- function(id, h = "380px") shiny::div(class = "plot-frame", shiny::plotOutput(ns(id), height = h))
    panels <- list()
    if (!is.null(x$agreement) && identical(x$agreement$status, "ok")) {
      panels <- c(panels, list(bslib::nav_panel(
        title = i18n("t5_tab_agreement"), i18n_p("t5_ba_help"),
        scroll(DT::DTOutput(ns("t5_ba_tab"))), frame("t5_ba_plot"))))
    }
    if (!is.null(x$partial)) {
      panels <- c(panels, list(bslib::nav_panel(
        title = i18n("t5_tab_partial"), i18n_p("t5_pc_help"),
        scroll(DT::DTOutput(ns("t5_pc_tab"))), frame("t5_pc_plot", "420px"))))
    }
    if (!is.null(x$friedman)) {
      panels <- c(panels, list(bslib::nav_panel(
        title = i18n("t5_tab_friedman"), i18n_p("t5_fr_help"),
        scroll(DT::DTOutput(ns("t5_fr_tab"))),
        shiny::h6(class = "section-title", i18n("t5_fr_conditions")),
        scroll(DT::DTOutput(ns("t5_fr_sum"))),
        shiny::h6(class = "section-title", i18n("t5_fr_pairs")),
        scroll(DT::DTOutput(ns("t5_fr_pairs"))),
        shiny::uiOutput(ns("t5_fr_ctl")), frame("t5_fr_plot"))))
    }
    if (!is.null(x$rank2)) {
      panels <- c(panels, list(bslib::nav_panel(
        title = i18n("t5_tab_rank2"), i18n_p("t5_r2_help"),
        scroll(DT::DTOutput(ns("t5_r2_tab"))),
        shiny::uiOutput(ns("t5_r2_ctl")), frame("t5_r2_plot"))))
    }
    if (!is.null(x$bayes)) {
      panels <- c(panels, list(bslib::nav_panel(
        title = i18n("t5_tab_bayes"), i18n_p("t5_bf_help"),
        scroll(DT::DTOutput(ns("t5_bf_tab"))),
        if (!is.null(x$bayes$anova)) shiny::tagList(
          shiny::h6(class = "section-title", i18n("t5_bf_anova")),
          scroll(DT::DTOutput(ns("t5_bf_anova")))),
        frame("t5_bf_plot"),
        note_box(tr("t5_bf_care", rv$lang), "info"))))
    }
    if (!is.null(x$edits)) {
      panels <- c(panels, list(bslib::nav_panel(
        title = i18n("ed_title"), i18n_p("ed_results_help"),
        scroll(DT::DTOutput(ns("t5_ed_tab"))))))
    }
    if (!length(panels)) return(NULL)
    shiny::tagList(
      shiny::h6(class = "section-title mt-4", i18n("t5_title")),
      i18n_p("t5_lead"),
      do.call(bslib::navset_card_tab, panels))
  })
}

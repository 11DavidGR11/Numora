## ---------------------------------------------------------------------------
## ui_curves.R -- the results of groups of units followed over time
## (Numora 1.0.1). (UTF-8)
##
## Same design as paired_cards_html() (ui_paired.R), one card per response:
## the differences in level and in trend between conditions, with their
## intervals and their p-values corrected within the family; how many units
## and samplings; and -- folded -- the same answers from the value of each
## unit. Nothing is computed here: every number is a field of
## curves_analysis().
## ---------------------------------------------------------------------------

#' The unit of the trend: per day, or per sampling when the time is an order.
curves_rate_key <- function(cx) {
  if (identical(cx$time_kind, "order")) "cu_per_sampling" else "cu_per_day"
}

#' The result cards of an analysis of curves, as one HTML string.
curves_cards_html <- function(cx, lang = DEFAULT_LANG, source = NULL,
                              pretty_units = FALSE) {
  if (is.null(cx) || !length(cx$responses)) return("")
  L <- function(key, ...) tr(key, lang, ...)
  esc <- html_escape
  alpha <- cx$alpha %||% 0.05
  fact <- function(label, value) {
    if (is.null(value) || !length(value) || is.na(value) || !nzchar(value)) return("")
    paste0("<dt>", esc(label), "</dt><dd>", esc(value), "</dd>")
  }
  id_lab <- column_label(source, cx$id_col, lang)
  rate <- L(curves_rate_key(cx))

  one <- function(r) {
    ct <- cx$contrasts[cx$contrasts$Parameter == r, , drop = FALSE]
    fi <- cx$fits[cx$fits$Parameter == r, , drop = FALSE]
    if (!nrow(ct) || !nrow(fi)) return("")
    fam <- ct$Family[1] %||% "primary"
    any_sig <- any(ct$P_adj < alpha, na.rm = TRUE)
    expl <- identical(fam, "exploratory")
    kind <- paste0(if (expl) "hint" else "sig", if (any_sig) "_yes" else "_no")
    badges <- paste0(
      "<span class='rc-badge rc-sig rc-sig-", if (any_sig) "yes" else "no",
      if (expl) " rc-sig-hint", "' tabindex='0' title='",
      esc(L(paste0("cu_sig_tip_", if (any_sig) "yes" else "no"),
            alpha = num_fmt(alpha, 2, lang))), "'>",
      esc(L(paste0("sig_", kind))), "</span>",
      "<span class='rc-badge' tabindex='0' title='", esc(L("cu_badge_tip")), "'>",
      esc(L("cu_badge", id = id_lab)), "</span>",
      "<span class='rc-badge' tabindex='0' title='",
      esc(L(paste0("role_tip_", fam))), "'>", esc(L(paste0("role_", fam))), "</span>")
    sub <- esc(L(if (isTRUE(fi$Bent)) "cu_method_units_bent" else paste0("cu_method_", fi$Method)))

    table_of <- function(q) {
      x <- ct[ct$Question == q, , drop = FALSE]
      if (!nrow(x)) return("")
      dg <- auto_digits(c(x$Estimate, x$CI_low, x$CI_high))
      conf <- x$Conf_level[!is.na(x$Conf_level)][1]
      ctype <- x$CI_type[!is.na(x$Conf_level)][1]
      ci_head <- if (is.na(conf %||% NA)) L("tbl_ci") else paste0(
        L("ci_level", conf = round(100 * conf, 1)),
        if (!is.na(ctype)) paste0(" (", L(paste0("ci_", ctype)), ")"))
      am <- x$P_adjust_method[1] %||% "none"
      p_head <- paste0(L("tbl_padj"), if (!am %in% c("none", NA)) paste0(
        " (", adjust_label(am, lang), ", m = ", x$m[1], ")"))
      rows <- vapply(seq_len(nrow(x)), function(j) {
        paste0("<tr><td>", esc(x$Contrast[j]), "</td><td>",
               num_fmt(x$Estimate[j], dg, lang), "</td><td>",
               esc(ci_fmt(x$CI_low[j], x$CI_high[j], dg, lang)), "</td><td>",
               esc(p_fmt(x$P_adj[j], lang = lang)), "</td></tr>")
      }, character(1))
      title <- if (q == "level") {
        L("cu_lead_level", t = num_fmt(fi$t_center, 2, lang),
          unit = L(if (identical(cx$time_kind, "order")) "cu_t_samplings" else "cu_t_days"))
      } else L("cu_lead_trend", rate = rate)
      paste0("<div class='rc-est'><span class='rc-label'>", esc(title), "</span>",
             "<div class='rc-scroll'><table class='rc-pairs'><thead><tr><th>",
             esc(L("tbl_comparison")), "</th><th>",
             esc(L(paste0("cu_est_", q))), "</th><th>", esc(ci_head), "</th><th>",
             esc(p_head), "</th></tr></thead><tbody>", paste(rows, collapse = ""),
             "</tbody></table></div></div>")
    }

    ds <- cx$desc[cx$desc$Parameter == r, , drop = FALSE]
    facts <- paste0(
      fact(L("cu_n"), L("cu_n_value", units = fi$n_units, groups = nrow(ds),
                       points = fi$n_points)),
      if (fi$Method != "units") fact(L("cu_sd"), L(
        if (is.na(fi$Phi)) "cu_sd_value" else "cu_sd_value_phi",
        level = num_fmt(fi$SD_level, 3, lang), slope = num_fmt(fi$SD_slope, 3, lang),
        resid = num_fmt(fi$SD_resid, 3, lang), phi = num_fmt(fi$Phi, 2, lang))))
    interp <- L(if (any_sig) "cu_interp_yes" else "cu_interp_no")

    alt <- if (fi$Method != "units") {
      ok <- !is.na(ct$Alt_est)
      dg <- auto_digits(c(ct$Alt_est[ok], ct$Alt_low[ok], ct$Alt_high[ok]))
      items <- paste0("<dt>", esc(paste0(tr_vec(paste0("cu_q_", ct$Question[ok]), lang), ": ",
                                         ct$Contrast[ok])), "</dt><dd>",
                      esc(paste0(num_fmt(ct$Alt_est[ok], dg, lang), " ",
                                 ci_fmt(ct$Alt_low[ok], ct$Alt_high[ok], dg, lang),
                                 ifelse(is.na(ct$Alt_p[ok]), "",
                                        paste0(", ", p_eq(ct$Alt_p[ok], lang))))),
                      "</dd>", collapse = "")
      paste0("<details class='rc-why rc-details'><summary>", esc(L("cu_alt_title")),
             "</summary><p class='rc-interp'>", esc(L("cu_alt_help")),
             "</p><dl class='rc-facts'>", items, "</dl></details>")
    } else ""

    why <- paste0("<details class='rc-why'><summary>", esc(L("res_why")),
                  "</summary><ol>",
                  paste0("<li>", esc(c(L("cu_why_units", id = id_lab),
                                       L("cu_why_model"), L("cu_why_df"),
                                       L("cu_why_linear"), L("pa_why_holm"))),
                         "</li>", collapse = ""), "</ol></details>")

    paste0("<div class='rc-card'><div class='rc-head'><span class='rc-name'>",
           esc(column_axis_label(source, r, lang, pretty = pretty_units)),
           "</span>", badges, "</div><div class='rc-sub'>", sub, "</div>",
           table_of("level"), table_of("trend"),
           if (nzchar(facts)) paste0("<dl class='rc-facts'>", facts, "</dl>"),
           "<p class='rc-interp'>", esc(interp), "</p>", alt, why, "</div>")
  }
  paste0("<div class='rcards'>",
         paste(vapply(cx$responses, one, character(1)), collapse = ""), "</div>")
}

## ---------------------------------------------------------------------------
## Tables
## ---------------------------------------------------------------------------

#' Every difference in level and in trend, with the value of each unit beside it.
table_curves_contrasts <- function(cx, lang = DEFAULT_LANG) {
  ct <- cx$contrasts
  if (is.null(ct) || !nrow(ct)) return(NULL)
  out <- do.call(rbind, lapply(split_ordered(ct, paste(ct$Parameter, ct$Question)),
                               function(x) {
    dg <- auto_digits(c(x$Estimate, x$CI_low, x$CI_high))
    ci <- ifelse(is.na(x$CI_low), "-", paste(
      ci_fmt(x$CI_low, x$CI_high, dg, lang),
      ifelse(is.na(x$CI_type), "", paste0("(", tr_vec(paste0("ci_", x$CI_type), lang), ")"))))
    alt <- ifelse(is.na(x$Alt_est) | x$Method == "units", "-", paste0(
      num_fmt(x$Alt_est, dg, lang), " ",
      ifelse(is.na(x$Alt_low), "", ci_fmt(x$Alt_low, x$Alt_high, dg, lang)),
      ifelse(is.na(x$Alt_p), "", paste0(", ", p_eq(x$Alt_p, lang)))))
    data.frame(
      Parameter = x$Parameter, Question = tr_vec(paste0("cu_q_", x$Question), lang),
      Comparison = x$Contrast, Units = paste0(x$n_b, " / ", x$n_a),
      Method = tr_vec(paste0("cu_method_", x$Method), lang),
      Estimate = num_fmt(x$Estimate, dg, lang), CI = trimws(ci),
      df = ifelse(is.na(x$df), "-", format(x$df)),
      p = p_fmt(x$P_value, lang = lang), p_adj = p_fmt(x$P_adj, lang = lang),
      Adjust = ifelse(is.na(x$P_value), "-", adjust_label(x$P_adjust_method, lang)),
      Alt = alt, stringsAsFactors = FALSE)
  }))
  rownames(out) <- NULL
  names(out) <- tr_vec(c("tbl_parameter", "cu_tbl_question", "tbl_comparison",
                         "cu_tbl_units", "pa_tbl_test", "tbl_estimate", "tbl_ci",
                         "cu_tbl_df", "tbl_p", "tbl_padj", "tbl_method",
                         "cu_alt_title"), lang)
  out
}

#' Each condition: units, samplings, and the mean level and slope of its units.
table_curves_desc <- function(cx, lang = DEFAULT_LANG) {
  d <- cx$desc
  if (is.null(d) || !nrow(d)) return(NULL)
  out <- do.call(rbind, lapply(split_ordered(d, d$Parameter), function(x) {
    dl <- auto_digits(c(x$Level, x$Level_SD)); ds <- auto_digits(c(x$Slope, x$Slope_SD))
    data.frame(Parameter = x$Parameter, Group = x$Group, n = x$n,
               Points = x$n_points,
               Span = paste0(num_fmt(x$t_first, 2, lang), " – ", num_fmt(x$t_last, 2, lang)),
               Level = num_fmt(x$Level, dl, lang), Level_SD = num_fmt(x$Level_SD, dl, lang),
               Slope = num_fmt(x$Slope, ds, lang), Slope_SD = num_fmt(x$Slope_SD, ds, lang),
               stringsAsFactors = FALSE)
  }))
  rownames(out) <- NULL
  names(out) <- tr_vec(c("tbl_parameter", "tbl_group", "cu_tbl_n_units",
                         "cu_tbl_points", "cu_tbl_span", "cu_tbl_level",
                         "cu_tbl_level_sd", "cu_tbl_slope", "cu_tbl_slope_sd"), lang)
  out
}

#' The value of every unit: its samplings, level and slope.
table_curves_units <- function(cx, lang = DEFAULT_LANG) {
  u <- cx$units
  if (is.null(u) || !nrow(u)) return(NULL)
  out <- do.call(rbind, lapply(split_ordered(u, u$Parameter), function(x) {
    dl <- auto_digits(x$Level); ds <- auto_digits(x$Slope)
    data.frame(Parameter = x$Parameter, Group = x$Group, Unit = x$Unit,
               Points = x$n_points,
               Span = paste0(num_fmt(x$t_first, 2, lang), " – ", num_fmt(x$t_last, 2, lang)),
               Level = num_fmt(x$Level, dl, lang), Slope = num_fmt(x$Slope, ds, lang),
               stringsAsFactors = FALSE)
  }))
  rownames(out) <- NULL
  names(out) <- tr_vec(c("tbl_parameter", "tbl_group", "pa_tbl_unit",
                         "cu_tbl_points", "cu_tbl_span", "cu_tbl_level",
                         "cu_tbl_slope"), lang)
  out
}

#' What the model of each response estimated.
table_curves_model <- function(cx, lang = DEFAULT_LANG) {
  f <- cx$fits
  if (is.null(f) || !nrow(f)) return(NULL)
  out <- data.frame(
    Parameter = f$Parameter, Method = tr_vec(paste0("cu_method_", f$Method), lang),
    Units = f$n_units, Points = f$n_points, df = f$df,
    Center = num_fmt(f$t_center, 2, lang),
    SD_level = num_fmt(f$SD_level, 3, lang), SD_slope = num_fmt(f$SD_slope, 3, lang),
    SD_resid = num_fmt(f$SD_resid, 3, lang), Phi = num_fmt(f$Phi, 2, lang),
    stringsAsFactors = FALSE)
  names(out) <- tr_vec(c("tbl_parameter", "pa_tbl_test", "cu_tbl_n_units",
                         "cu_tbl_points", "cu_tbl_df", "cu_tbl_center",
                         "cu_tbl_sd_level", "cu_tbl_sd_slope", "cu_tbl_sd_resid",
                         "cu_tbl_phi"), lang)
  out
}

## ---------------------------------------------------------------------------
## Figure
## ---------------------------------------------------------------------------

#' Every unit as a thin line through its samplings, and the line of the model
#' for each condition: curves that spread within a condition are what the
#' units' own levels and slopes take into account.
plot_curves <- function(cx, response, ylab = NULL, title = NULL,
                        lang = DEFAULT_LANG, base_size = 12) {
  d <- cx$points[cx$points$Parameter == response, , drop = FALSE]
  if (is.null(d) || !nrow(d)) return(NULL)
  d$Group <- factor(d$Group, levels = cx$levels)
  ln <- cx$lines[cx$lines$Parameter == response, , drop = FALSE]
  cols <- group_colours(nlevels(d$Group))
  p <- ggplot2::ggplot(d, ggplot2::aes(x = t, y = y, colour = Group)) +
    ggplot2::geom_line(ggplot2::aes(group = Unit), alpha = 0.45, linewidth = 0.5) +
    ggplot2::geom_point(alpha = 0.6, size = 1.5)
  if (!is.null(ln) && nrow(ln)) {
    ln$Group <- factor(ln$Group, levels = cx$levels)
    p <- p + ggplot2::geom_line(data = ln, linewidth = 1.4)
  }
  p + ggplot2::scale_colour_manual(values = cols, name = NULL) +
    ggplot2::labs(x = tr(if (identical(cx$time_kind, "order")) "cu_plot_x_order" else "cu_plot_x_days",
                         lang, col = cx$time_col %||% ""),
                  y = ylab %||% response, title = title,
                  caption = tr(if (nrow(ln)) "cu_plot_caption" else "cu_plot_caption_units", lang)) +
    app_theme(base_size)
}

## ---------------------------------------------------------------------------
## Methods paragraph
## ---------------------------------------------------------------------------

#' The methods paragraph of an analysis of curves (methods_paragraph() hands
#' over to it).
curves_methods_paragraph <- function(state, lang = DEFAULT_LANG) {
  cx <- state$curves
  if (is.null(cx)) return("")
  L <- function(key, ...) tr(key, lang, ...)
  o <- state$options %||% list()
  ct <- cx$contrasts
  adj <- unique(ct$P_adjust_method[!is.na(ct$P_value)])
  adj <- adj[!adj %in% c("none", NA)]
  dec <- if (lang == "es") "," else "."
  meths <- unique(cx$fits$Method)
  parts <- c(
    L("meth_software", r = R_version_string(), app = APP_NAME, version = APP_VERSION),
    L("cu_meth_design", id = column_label(state, cx$id_col, lang),
      group = column_label(state, cx$group, lang), time = cx$time_col %||% ""),
    if (identical(cx$time_kind, "order")) L("cu_meth_order"),
    L("cu_meth_model"),
    if ("lme" %in% meths) L("cu_meth_no_car1"),
    L("cu_meth_bend"),
    if (any(cx$fits$Method == "units" & !cx$fits$Bent)) L("cu_meth_units_only"),
    L("cu_meth_sim", min = CURVES_MIN_UNITS),
    L(if (identical(cx$comparisons, "control")) "pa_meth_control" else "pa_meth_pairs",
      ref = cx$reference %||% cx$levels[1]),
    if (length(adj)) L("cu_meth_adjust", method = paste(adjust_label(adj, lang), collapse = ", ")),
    L("cu_meth_alt"),
    unit_sentence(state, lang),
    data_handling_sentence(state, lang),
    L("meth_alpha", alpha = format(o$alpha %||% cx$alpha, decimal.mark = dec)))
  paste(parts[nzchar(parts)], collapse = " ")
}

## ---------------------------------------------------------------------------
## ui_reactor.R -- the result cards of one reactor (Numora 2.7.0). (UTF-8)
##
## Same design as result_cards_html() (ui_helpers.R), one card per response:
## the contrasts between stages with their intervals and their p-values
## corrected within the family, the badge «Describes this reactor only», the
## serial correlation and the effective number of samplings, and -- folded --
## what a t-test on the samplings would have said. Nothing is computed here:
## every number is a field of reactor_analysis().
## ---------------------------------------------------------------------------

#' The result cards of a reactor, as one HTML string ("" when there is
#' nothing to draw).
#'
#' @param rx the result of reactor_analysis().
#' @param source the analysis state, for the labels and units of the responses.
#' @param pretty_units write the unit of the title for reading.
reactor_cards_html <- function(rx, lang = DEFAULT_LANG, source = NULL,
                               pretty_units = FALSE) {
  if (is.null(rx) || !length(rx$responses)) return("")
  L <- function(key, ...) tr(key, lang, ...)
  esc <- html_escape
  alpha <- rx$alpha %||% 0.05
  fact <- function(label, value) {
    if (is.null(value) || !length(value) || is.na(value) || !nzchar(value)) return("")
    paste0("<dt>", esc(label), "</dt><dd>", esc(value), "</dd>")
  }

  one <- function(r) {
    st <- rx$stages[rx$stages$Parameter == r, , drop = FALSE]
    m <- rx$model[rx$model$Parameter == r, , drop = FALSE]
    ct <- rx$contrasts
    ct <- if (!is.null(ct)) ct[ct$Parameter == r, , drop = FALSE]
    has_p <- !is.null(ct) && any(!is.na(ct$P_adj))
    any_sig <- has_p && any(ct$P_adj < alpha, na.rm = TRUE)
    expl <- identical(m$Family, "exploratory")

    sig <- if (has_p) {
      kind <- paste0(if (expl) "hint" else "sig", if (any_sig) "_yes" else "_no")
      paste0("<span class='rc-badge rc-sig rc-sig-", if (any_sig) "yes" else "no",
             if (expl) " rc-sig-hint", "' tabindex='0' title='",
             esc(L(paste0("rx_sig_tip_", if (any_sig) "yes" else "no"),
                   alpha = num_fmt(alpha, 2, lang))), "'>",
             esc(L(paste0("sig_", kind))), "</span>")
    } else ""
    badges <- paste0(
      sig,
      "<span class='rc-badge rc-reactor' tabindex='0' title='",
      esc(L("rx_badge_tip")), "'>", esc(L("rx_badge")), "</span>",
      "<span class='rc-badge' tabindex='0' title='",
      esc(L(paste0("role_tip_", m$Family))), "'>",
      esc(L(paste0("role_", m$Family))), "</span>")
    sub <- paste0(esc(L("estimand_mean")), " · ", esc(L("rx_method_short")))

    ## --- the contrasts ---------------------------------------------------------
    lead <- ""
    if (!is.null(ct) && nrow(ct)) {
      dg <- auto_digits(c(ct$Estimate, ct$CI_low, ct$CI_high, st$Mean))
      conf <- ct$Conf_level[!is.na(ct$Conf_level)][1]
      ci_head <- if (is.na(conf %||% NA)) L("tbl_ci") else paste0(
        L("ci_level", conf = round(100 * conf, 1)),
        if (!is.na(ct$CI_type[!is.na(ct$CI_type)][1] %||% NA))
          paste0(" (", L(paste0("ci_", ct$CI_type[!is.na(ct$CI_type)][1])), ")"))
      with_p <- !is.na(ct$P_value)
      meth <- if (any(with_p)) ct$P_adjust_method[with_p][1] else "none"
      mm <- if (any(with_p)) ct$m[with_p][1] else 1
      p_head <- paste0(L("tbl_padj"), if (!meth %in% c("none", NA)) paste0(
        " (", adjust_label(meth, lang), ", m = ", mm, ")"))
      rows <- vapply(seq_len(nrow(ct)), function(j) {
        x <- ct[j, ]
        if (is.na(x$Estimate)) {
          return(paste0("<tr><td>", esc(x$Contrast), "</td><td colspan='4' style='white-space:normal;text-align:left'>",
                        esc(trimws(paste(L(paste0("rx_reason_", x$Reason %||% "too_few")),
                                         reactor_limit_text(x, rx$alpha, lang)))),
                        "</td></tr>"))
        }
        paste0("<tr><td>", esc(x$Contrast), "</td><td>",
               num_fmt(x$Estimate, dg, lang), "</td><td>",
               esc(ci_fmt(x$CI_low, x$CI_high, dg, lang)), "</td><td>",
               esc(if (is.finite(x$Pct)) paste0(num_fmt(x$Pct, 1, lang), " %") else "-"),
               "</td><td>", esc(p_fmt(x$P_adj, lang = lang, alpha = alpha)), "</td></tr>")
      }, character(1))
      lead <- paste0(
        "<div class='rc-est'><span class='rc-label'>", esc(L("rx_lead")), "</span>",
        "<div class='rc-scroll'><table class='rc-pairs'><thead><tr><th>",
        esc(L("tbl_comparison")), "</th><th>", esc(cap_first(L("est_mean_diff"))),
        "</th><th>", esc(ci_head), "</th><th>", esc(L("rx_pct")), "</th><th>",
        esc(p_head), "</th></tr></thead><tbody>", paste(rows, collapse = ""),
        "</tbody></table></div></div>")
    }

    ## --- facts ------------------------------------------------------------------
    ndg <- 1
    facts <- paste0(
      fact(L("rx_n_stage"), paste0(paste(st$n, collapse = " · "), " (",
                                   L("rx_n_total", n = sum(st$n)), ")")),
      if (!is.na(m$Rho)) fact(L("rx_rho"), L("rx_rho_both",
                                             rho = num_fmt(m$Rho, 2, lang),
                                             used = num_fmt(m$Rho_used, 2, lang),
                                             gap = num_fmt(m$Gap, 1, lang))),
      if (!is.na(m$Rho)) fact(L("rx_neff"), paste(
        vapply(seq_len(nrow(st)), function(i) {
          paste0(st$Stage[i], ": ", num_fmt(st$n_eff[i], ndg, lang))
        }, character(1)), collapse = "; ")))

    interp <- if (!has_p) L(paste0("rx_reason_", m$Status)) else
      L(if (any_sig) "rx_interp_yes" else "rx_interp_no")

    ## --- the same contrasts as if the samplings were independent ---------------
    naive <- if (!is.null(ct) && nrow(ct) && any(!is.na(ct$Estimate))) {
      x <- ct[!is.na(ct$Estimate), , drop = FALSE]
      dg <- auto_digits(c(x$Naive_est, x$Naive_low, x$Naive_high))
      items <- paste0("<dt>", esc(x$Contrast), "</dt><dd>",
                      esc(paste0(num_fmt(x$Naive_est, dg, lang), " ",
                                 ci_fmt(x$Naive_low, x$Naive_high, dg, lang),
                                 ", p = ", p_fmt(x$Naive_p, lang = lang, alpha = alpha))),
                      "</dd>", collapse = "")
      paste0("<details class='rc-why rc-details'><summary>",
             esc(L("rx_naive_title")), "</summary><p class='rc-interp'>",
             esc(L("rx_naive_help")), "</p><dl class='rc-facts'>", items,
             "</dl></details>")
    } else ""

    why <- paste0("<details class='rc-why'><summary>", esc(L("res_why")),
                  "</summary><ol>",
                  paste0("<li>", esc(c(L("rx_why_unit"), L("rx_why_model"),
                                       L("rx_why_upper"),
                                       L("rx_why_min", n = rx$min_n),
                                       L("rx_why_confounded"))), "</li>",
                         collapse = ""),
                  "</ol></details>")

    paste0("<div class='rc-card'><div class='rc-head'><span class='rc-name'>",
           esc(column_axis_label(source, r, lang, pretty = pretty_units)),
           "</span>", badges, "</div>",
           "<div class='rc-sub'>", sub, "</div>", lead,
           if (nzchar(facts)) paste0("<dl class='rc-facts'>", facts, "</dl>"),
           "<p class='rc-interp'>", esc(interp), "</p>",
           naive, why, "</div>")
  }

  paste0("<div class='rcards'>",
         paste(vapply(rx$responses, one, character(1)), collapse = ""),
         "</div>")
}

## ---------------------------------------------------------------------------
## Tables of the reactor (step 5, the report and the downloads)
## ---------------------------------------------------------------------------

#' The stages of every response: when, how many samplings, mean, SD, the
#' trend within the stage and the equivalent independent samplings.
table_reactor_stages <- function(rx, lang = DEFAULT_LANG) {
  st <- rx$stages
  if (is.null(st) || !nrow(st)) return(NULL)
  out <- do.call(rbind, lapply(split_ordered(st, st$Parameter), function(x) {
    dg <- auto_digits(c(x$Mean, x$SD))
    data.frame(Parameter = x$Parameter, Stage = x$Stage,
               From = num_fmt(x$From, 1, lang), To = num_fmt(x$To, 1, lang),
               n = x$n, Mean = num_fmt(x$Mean, dg, lang),
               SD = num_fmt(x$SD, dg, lang),
               Trend = num_fmt(x$Trend, 2, lang),
               n_eff = num_fmt(x$n_eff, 1, lang), stringsAsFactors = FALSE)
  }))
  rownames(out) <- NULL
  names(out) <- tr_vec(c("tbl_parameter", "rx_tbl_stage", "rx_tbl_from",
                         "rx_tbl_to", "tbl_n", "rx_tbl_mean", "tbl_sd",
                         "rx_tbl_trend", "rx_neff"), lang)
  out
}

#' The correlation limit of a contrast without p (stats_reactor.R,
#' reactor_rho_limit) in words: «Sería significativa ... no pase de 0,42.»; ""
#' when there is none.
reactor_limit_text <- function(x, alpha = 0.05, lang = DEFAULT_LANG) {
  st <- as.character(x$Rho_limit_state %||% NA_character_)[1]
  if (is.na(st) || !st %in% c("value", "none", "all")) return("")
  a <- format(alpha %||% 0.05, decimal.mark = if (lang == "es") "," else ".")
  rho <- num_fmt(x$Rho_limit %||% NA_real_, 2, lang)
  tr(paste0("rx_limit_", st), lang, a = a, rho = rho)
}
#' The same limit, short, for a table cell: «0,42», «ninguna», «≥ 0,99», «-».
reactor_limit_cell <- function(state, rho, lang = DEFAULT_LANG) {
  state <- as.character(state %||% NA_character_)
  out <- rep("-", length(state))
  v <- state %in% "value"; out[v] <- num_fmt(rho[v], 2, lang)
  out[state %in% "none"] <- tr("rx_limit_short_none", lang)
  a <- state %in% "all"; out[a] <- paste0("\u2265 ", num_fmt(rho[a], 2, lang))
  out
}

#' Every contrast between stages: the model and, beside it, the same contrast
#' as if the samplings were independent. A p that would print as alpha gets
#' the decimals that tell them apart (NA-13): «0.050» beside «significant»
#' was a p of 0.0496.
table_reactor_contrasts <- function(rx, lang = DEFAULT_LANG) {
  ct <- rx$contrasts
  if (is.null(ct) || !nrow(ct)) return(NULL)
  alpha <- rx$alpha %||% 0.05
  out <- do.call(rbind, lapply(split_ordered(ct, ct$Parameter), function(x) {
    dg <- auto_digits(c(x$Estimate, x$CI_low, x$CI_high, x$Naive_est))
    ci <- ifelse(is.na(x$Estimate), "-", paste(
      ci_fmt(x$CI_low, x$CI_high, dg, lang),
      ifelse(is.na(x$CI_type), "", paste0("(", tr_vec(paste0("ci_", x$CI_type), lang), ")"))))
    data.frame(
      Parameter = x$Parameter, Comparison = x$Contrast,
      Estimate = num_fmt(x$Estimate, dg, lang), CI = trimws(ci),
      Pct = ifelse(is.finite(x$Pct), paste0(num_fmt(x$Pct, 1, lang), " %"), "-"),
      SE = num_fmt(x$SE, dg, lang), df = num_fmt(x$df, 0, lang),
      p = p_fmt(x$P_value, lang = lang, alpha = alpha),
      p_adj = p_fmt(x$P_adj, lang = lang, alpha = alpha),
      Method = ifelse(is.na(x$P_value), "-", adjust_label(x$P_adjust_method, lang)),
      Naive = paste0(num_fmt(x$Naive_est, dg, lang), " ",
                     ci_fmt(x$Naive_low, x$Naive_high, dg, lang),
                     ", p = ", p_fmt(x$Naive_p, lang = lang, alpha = alpha)),
      Limit = reactor_limit_cell(x$Rho_limit_state, x$Rho_limit, lang),
      Reason = ifelse(is.na(x$Reason), "", tr_vec(paste0("rx_reason_", x$Reason), lang)),
      stringsAsFactors = FALSE)
  }))
  rownames(out) <- NULL
  names(out) <- tr_vec(c("tbl_parameter", "tbl_comparison", "tbl_estimate",
                         "tbl_ci", "rx_pct", "rx_tbl_se", "tbl_df", "tbl_p",
                         "tbl_padj", "tbl_method", "rx_naive_title",
                         "rx_tbl_limit", "rx_tbl_reason"), lang)
  out
}

#' The model of every response: its status, the correlation between
#' consecutive samplings and the autocorrelation per day it comes from.
table_reactor_model <- function(rx, lang = DEFAULT_LANG) {
  m <- rx$model
  if (is.null(m) || !nrow(m)) return(NULL)
  out <- data.frame(
    Parameter = m$Parameter,
    Status = tr_vec(paste0("rx_status_", m$Status), lang),
    Rho = num_fmt(m$Rho, 2, lang), Rho_used = num_fmt(m$Rho_used, 2, lang),
    Phi = num_fmt(m$Phi, 3, lang),
    Gap = num_fmt(m$Gap, 1, lang), n = m$n_total, k = m$k,
    Role = tr_vec(paste0("role_", m$Family), lang), stringsAsFactors = FALSE)
  names(out) <- tr_vec(c("tbl_parameter", "rx_tbl_status", "rx_rho",
                         "rx_rho_used", "rx_tbl_phi", "rx_tbl_gap", "tbl_n", "rx_tbl_k",
                         "rx_tbl_role"), lang)
  out
}

## ---------------------------------------------------------------------------
## Figure
## ---------------------------------------------------------------------------

#' One response of the reactor over time: every sampling as a point, joined
#' in time order, coloured by stage, with the mean of each stage drawn as a
#' segment across the period it covers. The stages are read on the time axis,
#' never as categories side by side: that is what keeps the figure honest
#' about the confounding of stage and time.
#'
#' @param data the analysed rows.
#' @param rx the result of reactor_analysis().
#' @param response the response to draw.
#' @param time the time of every row of `data` (reactor_time()$t).
plot_reactor <- function(data, rx, response, time, ylab = NULL, title = NULL,
                         lang = DEFAULT_LANG, base_size = 12) {
  y <- as_numeric_response(data[[response]])
  g <- as.character(data[[rx$stage]])
  ok <- !is.na(y) & !is.na(g) & !is.na(time)
  if (!any(ok)) return(NULL)
  d <- data.frame(t = time[ok], y = y[ok],
                  stage = factor(g[ok], levels = rx$levels))
  d <- d[order(d$t), ]
  st <- rx$stages[rx$stages$Parameter == response, , drop = FALSE]
  st$stage <- factor(st$Stage, levels = rx$levels)
  pal <- group_colours(length(rx$levels))
  ggplot2::ggplot(d, ggplot2::aes(x = t, y = y)) +
    ggplot2::geom_line(ggplot2::aes(group = stage), colour = "grey70", linewidth = 0.4) +
    ggplot2::geom_segment(data = st, ggplot2::aes(x = From, xend = To,
                                                  y = Mean, yend = Mean,
                                                  colour = stage),
                          linewidth = 1.1, inherit.aes = FALSE) +
    ggplot2::geom_point(ggplot2::aes(colour = stage), size = 2.2) +
    ggplot2::scale_colour_manual(values = pal, drop = FALSE,
                                 name = tr("rx_tbl_stage", lang)) +
    ggplot2::labs(x = tr("rx_plot_x", lang), y = ylab %||% response,
                  title = title, caption = tr("rx_plot_caption", lang)) +
    app_theme(base_size)
}

## ---------------------------------------------------------------------------
## Methods paragraph
## ---------------------------------------------------------------------------

#' The methods paragraph of an analysis of one reactor (methods_paragraph()
#' hands over to it).
reactor_methods_paragraph <- function(state, lang = DEFAULT_LANG) {
  rx <- state$reactor
  if (is.null(rx)) return("")
  L <- function(key, ...) tr(key, lang, ...)
  o <- state$options %||% list()
  ct <- rx$contrasts
  adj <- unique(ct$P_adjust_method[!is.na(ct$P_value)])
  adj <- adj[!adj %in% c("none", NA)]
  dec <- if (lang == "es") "," else "."
  parts <- c(
    L("meth_software", r = R_version_string(), app = APP_NAME, version = APP_VERSION),
    L("rx_meth_unit", time = rx$time$col),
    L("rx_meth_model"),
    L(if (identical(rx$comparisons, "control")) "rx_meth_control" else "rx_meth_pairs",
      ref = rx$reference %||% rx$levels[1]),
    if (length(adj)) L("rx_meth_adjust", method = paste(adjust_label(adj, lang), collapse = ", ")),
    L("rx_meth_min", n = rx$min_n, rho = format(REACTOR_RHO_MAX, decimal.mark = dec)),
    if (any(ct$Rho_limit_state %in% c("value", "none", "all")))
      L("rx_meth_limit", a = format(o$alpha %||% rx$alpha, decimal.mark = dec)),
    # SC-569: the stages with every sampling equal, left out of the fit
    if (any(rx$stages$n >= rx$min_n & rx$stages$SD %in% 0)) L("rx_meth_constant"),
    L("rx_meth_naive"),
    data_handling_sentence(state, lang),
    L("rx_why_confounded"),
    L("meth_alpha", alpha = format(o$alpha %||% rx$alpha, decimal.mark = dec)))
  paste(parts[nzchar(parts)], collapse = " ")
}

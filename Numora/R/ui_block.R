## ---------------------------------------------------------------------------
## ui_block.R -- the results of treatments set up in blocks (Numora 2.8.0).
## (UTF-8)
##
## Same design as result_cards_html() (ui_helpers.R), one card per response:
## the contrasts between treatments adjusted for the block, with their
## intervals and their p-values corrected within the family; how much the
## blocks differed and how much noise is left; and -- folded -- what the
## comparison would have said ignoring the blocks. Nothing is computed here:
## every number is a field of block_analysis().
## ---------------------------------------------------------------------------

#' The result cards of a blocked analysis, as one HTML string.
block_cards_html <- function(bx, lang = DEFAULT_LANG, source = NULL,
                             pretty_units = FALSE) {
  if (is.null(bx) || !length(bx$responses)) return("")
  L <- function(key, ...) tr(key, lang, ...)
  esc <- html_escape
  alpha <- bx$alpha %||% 0.05
  fact <- function(label, value) {
    if (is.null(value) || !length(value) || is.na(value) || !nzchar(value)) return("")
    paste0("<dt>", esc(label), "</dt><dd>", esc(value), "</dd>")
  }
  block_lab <- column_label(source, bx$block, lang)

  one <- function(r) {
    m <- bx$model[bx$model$Parameter == r, , drop = FALSE]
    ct <- bx$contrasts[bx$contrasts$Parameter == r, , drop = FALSE]
    has_p <- any(!is.na(ct$P_adj))
    any_sig <- has_p && any(ct$P_adj < alpha, na.rm = TRUE)
    expl <- identical(m$Family, "exploratory")
    sig <- if (has_p) {
      kind <- paste0(if (expl) "hint" else "sig", if (any_sig) "_yes" else "_no")
      paste0("<span class='rc-badge rc-sig rc-sig-", if (any_sig) "yes" else "no",
             if (expl) " rc-sig-hint", "' tabindex='0' title='",
             esc(L(paste0("bk_sig_tip_", if (any_sig) "yes" else "no"),
                   alpha = num_fmt(alpha, 2, lang))), "'>",
             esc(L(paste0("sig_", kind))), "</span>")
    } else ""
    badges <- paste0(
      sig,
      "<span class='rc-badge' tabindex='0' title='", esc(L("bk_badge_tip")), "'>",
      esc(L("bk_badge", block = block_lab)), "</span>",
      "<span class='rc-badge' tabindex='0' title='",
      esc(L(paste0("role_tip_", m$Family))), "'>",
      esc(L(paste0("role_", m$Family))), "</span>")
    sub <- paste0(esc(L("estimand_mean")), " · ", esc(L("bk_method_short")))

    lead <- ""
    if (nrow(ct)) {
      dg <- auto_digits(c(ct$Estimate, ct$CI_low, ct$CI_high))
      with_p <- !is.na(ct$P_value)
      conf <- if (any(with_p)) ct$Conf_level[with_p][1] else NA
      ctype <- if (any(with_p)) ct$CI_type[with_p][1] else NA
      ci_head <- if (is.na(conf)) L("tbl_ci") else paste0(
        L("ci_level", conf = round(100 * conf, 1)),
        if (!is.na(ctype)) paste0(" (", L(paste0("ci_", ctype)), ")"))
      meth <- if (any(with_p)) ct$P_adjust_method[with_p][1] else "none"
      mm <- if (any(with_p)) ct$m[with_p][1] else 1
      p_head <- paste0(L("tbl_padj"), if (!meth %in% c("none", NA)) paste0(
        " (", adjust_label(meth, lang), ", m = ", mm, ")"))
      rows <- vapply(seq_len(nrow(ct)), function(j) {
        x <- ct[j, ]
        if (is.na(x$Estimate)) {
          return(paste0("<tr><td>", esc(x$Contrast), "</td><td colspan='4'>",
                        esc(L("bk_reason_no_fit")), "</td></tr>"))
        }
        paste0("<tr><td>", esc(x$Contrast), "</td><td>", num_fmt(x$Estimate, dg, lang),
               "</td><td>", esc(ci_fmt(x$CI_low, x$CI_high, dg, lang)), "</td><td>",
               esc(if (is.finite(x$Pct)) paste0(num_fmt(x$Pct, 1, lang), " %") else "-"),
               "</td><td>", esc(p_fmt(x$P_adj, lang = lang)), "</td></tr>")
      }, character(1))
      title <- if (identical(bx$comparisons, "control")) {
        L("rc_lead_control", level = bx$reference)
      } else L("rc_lead_pairs")
      lead <- paste0(
        "<div class='rc-est'><span class='rc-label'>", esc(title), "</span>",
        "<div class='rc-scroll'><table class='rc-pairs'><thead><tr><th>",
        esc(L("tbl_comparison")), "</th><th>", esc(cap_first(L("est_mean_diff"))),
        "</th><th>", esc(ci_head), "</th><th>", esc(L("bk_pct")), "</th><th>",
        esc(p_head), "</th></tr></thead><tbody>", paste(rows, collapse = ""),
        "</tbody></table></div></div>")
    }

    sdg <- auto_digits(c(m$Block_sd, m$Resid_sd))
    facts <- paste0(
      fact(L("bk_n"), L("bk_n_value", n = m$N, ntrt = m$k, nblk = m$Blocks, ncell = m$Min_cell)),
      if (!is.na(m$Block_sd)) fact(L("bk_spread"), L("bk_spread_value",
                                                      block = num_fmt(m$Block_sd, sdg, lang),
                                                      resid = num_fmt(m$Resid_sd, sdg, lang))),
      if (!is.na(m$P_interaction)) fact(L("bk_interaction"), p_fmt(m$P_interaction, lang = lang)))
    interp <- if (!has_p) L("bk_reason_no_fit") else
      L(if (any_sig) "bk_interp_yes" else "bk_interp_no")

    naive <- if (any(!is.na(ct$Naive_est))) {
      x <- ct[!is.na(ct$Naive_est), , drop = FALSE]
      dg <- auto_digits(c(x$Naive_est, x$Naive_low, x$Naive_high))
      items <- paste0("<dt>", esc(x$Contrast), "</dt><dd>",
                      esc(paste0(num_fmt(x$Naive_est, dg, lang), " ",
                                 ci_fmt(x$Naive_low, x$Naive_high, dg, lang), ", ",
                                 p_eq(x$Naive_p, lang))), "</dd>", collapse = "")
      paste0("<details class='rc-why rc-details'><summary>", esc(L("bk_naive_title")),
             "</summary><p class='rc-interp'>", esc(L("bk_naive_help")),
             "</p><dl class='rc-facts'>", items, "</dl></details>")
    } else ""

    why <- paste0("<details class='rc-why'><summary>", esc(L("res_why")),
                  "</summary><ol>",
                  paste0("<li>", esc(c(L("bk_why_block", block = block_lab),
                                       L("bk_why_model"), L("bk_why_holm"))),
                         "</li>", collapse = ""), "</ol></details>")

    paste0("<div class='rc-card'><div class='rc-head'><span class='rc-name'>",
           esc(column_axis_label(source, r, lang, pretty = pretty_units)),
           "</span>", badges, "</div><div class='rc-sub'>", sub, "</div>", lead,
           if (nzchar(facts)) paste0("<dl class='rc-facts'>", facts, "</dl>"),
           "<p class='rc-interp'>", esc(interp), "</p>", naive, why, "</div>")
  }
  paste0("<div class='rcards'>",
         paste(vapply(bx$responses, one, character(1)), collapse = ""), "</div>")
}

#' "p = 0.03" or "p < 0.001": a p-value in a sentence.
p_eq <- function(p, lang = DEFAULT_LANG) {
  txt <- p_fmt(p, lang = lang)
  ifelse(startsWith(txt, "<"), paste0("p ", txt), paste0("p = ", txt))
}

## ---------------------------------------------------------------------------
## Tables
## ---------------------------------------------------------------------------

#' Each treatment: units, mean, SD and how many blocks it is in.
table_block_desc <- function(bx, lang = DEFAULT_LANG) {
  d <- bx$desc
  if (is.null(d) || !nrow(d)) return(NULL)
  out <- do.call(rbind, lapply(split_ordered(d, d$Parameter), function(x) {
    dg <- auto_digits(c(x$Mean, x$SD))
    data.frame(Parameter = x$Parameter, Group = x$Group, n = x$n,
               Mean = num_fmt(x$Mean, dg, lang), SD = num_fmt(x$SD, dg, lang),
               Blocks = x$Blocks, stringsAsFactors = FALSE)
  }))
  rownames(out) <- NULL
  names(out) <- tr_vec(c("tbl_parameter", "tbl_group", "tbl_n", "rx_tbl_mean",
                         "tbl_sd", "bk_tbl_blocks"), lang)
  out
}

#' Every contrast adjusted for the block, and beside it the same contrast
#' ignoring the block.
table_block_contrasts <- function(bx, lang = DEFAULT_LANG) {
  ct <- bx$contrasts
  if (is.null(ct) || !nrow(ct)) return(NULL)
  out <- do.call(rbind, lapply(split_ordered(ct, ct$Parameter), function(x) {
    dg <- auto_digits(c(x$Estimate, x$CI_low, x$CI_high, x$Naive_est))
    ci <- ifelse(is.na(x$Estimate), "-", paste(
      ci_fmt(x$CI_low, x$CI_high, dg, lang),
      ifelse(is.na(x$CI_type), "", paste0("(", tr_vec(paste0("ci_", x$CI_type), lang), ")"))))
    data.frame(
      Parameter = x$Parameter, Comparison = x$Contrast,
      Estimate = num_fmt(x$Estimate, dg, lang), CI = trimws(ci),
      Pct = ifelse(is.finite(x$Pct), paste0(num_fmt(x$Pct, 1, lang), " %"), "-"),
      SE = num_fmt(x$SE, dg, lang), df = num_fmt(x$df, 1, lang),
      p = p_fmt(x$P_value, lang = lang), p_adj = p_fmt(x$P_adj, lang = lang),
      Method = ifelse(is.na(x$P_value), "-", adjust_label(x$P_adjust_method, lang)),
      Naive = ifelse(is.na(x$Naive_est), "-", paste0(
        num_fmt(x$Naive_est, dg, lang), " ", ci_fmt(x$Naive_low, x$Naive_high, dg, lang),
        ", ", p_eq(x$Naive_p, lang))),
      stringsAsFactors = FALSE)
  }))
  rownames(out) <- NULL
  names(out) <- tr_vec(c("tbl_parameter", "tbl_comparison", "tbl_estimate", "tbl_ci",
                         "bk_pct", "rx_tbl_se", "tbl_df", "tbl_p", "tbl_padj",
                         "tbl_method", "bk_naive_title"), lang)
  out
}

#' The model of every response: blocks, smallest cell, spread between blocks
#' and residual, and the interaction test when there are replicates.
table_block_model <- function(bx, lang = DEFAULT_LANG) {
  m <- bx$model
  if (is.null(m) || !nrow(m)) return(NULL)
  out <- data.frame(
    Parameter = m$Parameter,
    Status = tr_vec(paste0("bk_status_", m$Status), lang),
    Blocks = m$Blocks, Min_cell = m$Min_cell, N = m$N,
    Block_sd = num_fmt(m$Block_sd, 3, lang), Resid_sd = num_fmt(m$Resid_sd, 3, lang),
    P_int = p_fmt(m$P_interaction, lang = lang),
    Role = tr_vec(paste0("role_", m$Family), lang), stringsAsFactors = FALSE)
  names(out) <- tr_vec(c("tbl_parameter", "rx_tbl_status", "bk_tbl_blocks",
                         "bk_tbl_min_cell", "tbl_n", "bk_tbl_block_sd",
                         "bk_tbl_resid_sd", "bk_interaction", "rx_tbl_role"), lang)
  out
}

## ---------------------------------------------------------------------------
## Figure
## ---------------------------------------------------------------------------

#' Every unit by treatment, coloured by block, with the mean of each block
#' joined across the treatments: parallel lines are what the additive model
#' assumes, and the vertical distance between them is what it takes out of
#' the error.
plot_block <- function(data, bx, response, ylab = NULL, title = NULL,
                       lang = DEFAULT_LANG, base_size = 12, block_lab = NULL) {
  y <- as_numeric_response(data[[response]])
  g <- factor(as.character(data[[bx$group]]), levels = bx$levels)
  b <- factor(as.character(data[[bx$block]]))
  ok <- !is.na(y) & !is.na(g) & !is.na(b)
  if (!any(ok)) return(NULL)
  d <- data.frame(g = g[ok], b = b[ok], y = y[ok])
  mb <- stats::aggregate(y ~ g + b, d, mean)
  pal <- group_colours(nlevels(d$b))
  ggplot2::ggplot(d, ggplot2::aes(x = g, y = y, colour = b)) +
    ggplot2::geom_line(data = mb, ggplot2::aes(group = b), linewidth = 0.7, alpha = 0.8) +
    ggplot2::geom_point(position = ggplot2::position_dodge(width = 0.25), size = 2.2) +
    ggplot2::scale_colour_manual(values = pal, name = block_lab %||% bx$block) +
    ggplot2::labs(x = NULL, y = ylab %||% response, title = title,
                  caption = tr("bk_plot_caption", lang)) +
    app_theme(base_size)
}

## ---------------------------------------------------------------------------
## Methods paragraph
## ---------------------------------------------------------------------------

#' The methods paragraph of a blocked analysis (methods_paragraph() hands over
#' to it).
block_methods_paragraph <- function(state, lang = DEFAULT_LANG) {
  bx <- state$block
  if (is.null(bx)) return("")
  L <- function(key, ...) tr(key, lang, ...)
  o <- state$options %||% list()
  ct <- bx$contrasts
  adj <- unique(ct$P_adjust_method[!is.na(ct$P_value)])
  adj <- adj[!adj %in% c("none", NA)]
  dec <- if (lang == "es") "," else "."
  parts <- c(
    L("meth_software", r = R_version_string(), app = APP_NAME, version = APP_VERSION),
    L("bk_meth_model", block = column_label(state, bx$block, lang),
      group = column_label(state, bx$group, lang)),
    L(if (identical(bx$comparisons, "control")) "bk_meth_control" else "bk_meth_pairs",
      ref = bx$reference %||% bx$levels[1]),
    if (length(adj)) L("rx_meth_adjust", method = paste(adjust_label(adj, lang), collapse = ", ")),
    if (any(!is.na(bx$model$P_interaction))) L("bk_meth_interaction"),
    L("bk_meth_naive"),
    correlation_sentence(state, lang),
    unit_sentence(state, lang),
    validation_sentence(state, lang),
    data_handling_sentence(state, lang),
    L("meth_alpha", alpha = format(o$alpha %||% bx$alpha, decimal.mark = dec)))
  paste(parts[nzchar(parts)], collapse = " ")
}

## ---------------------------------------------------------------------------
## ui_paired.R -- the results of a paired design (Numora 3.0.0). (UTF-8)
##
## Same design as block_cards_html() (ui_block.R), one card per response: the
## changes between conditions within units, with their intervals and their
## p-values corrected within the family; how many units were paired and how
## much they resemble themselves from one condition to another; and -- folded
## -- the same changes with the other estimand and as if the units were
## different. Nothing is computed here: every number is a field of
## paired_analysis().
## ---------------------------------------------------------------------------

#' The result cards of a paired analysis, as one HTML string.
paired_cards_html <- function(px, lang = DEFAULT_LANG, source = NULL,
                              pretty_units = FALSE) {
  if (is.null(px) || !length(px$responses)) return("")
  L <- function(key, ...) tr(key, lang, ...)
  esc <- html_escape
  alpha <- px$alpha %||% 0.05
  fact <- function(label, value) {
    if (is.null(value) || !length(value) || is.na(value) || !nzchar(value)) return("")
    paste0("<dt>", esc(label), "</dt><dd>", esc(value), "</dd>")
  }
  id_lab <- column_label(source, px$id_col, lang)
  meth <- c(mean = "t", trimmed = "trimmed", rank = "wilcoxon")[[px$estimand %||% "mean"]]
  is_log <- identical(px$scale, "log")
  # on the log scale the estimate is a ratio (after / before)
  est_key <- paste0(if (is_log) "pa_est_log_" else "pa_est_", meth)
  pct_key <- if (is_log) "pa_pct_log" else "pa_pct"

  one <- function(r) {
    ct <- px$contrasts[px$contrasts$Parameter == r, , drop = FALSE]
    ds <- px$desc[px$desc$Parameter == r, , drop = FALSE]
    fam <- ct$Family[1] %||% "primary"
    has_p <- any(!is.na(ct$P_adj))
    any_sig <- has_p && any(ct$P_adj < alpha, na.rm = TRUE)
    expl <- identical(fam, "exploratory")
    sig <- if (has_p) {
      kind <- paste0(if (expl) "hint" else "sig", if (any_sig) "_yes" else "_no")
      paste0("<span class='rc-badge rc-sig rc-sig-", if (any_sig) "yes" else "no",
             if (expl) " rc-sig-hint", "' tabindex='0' title='",
             esc(L(paste0("pa_sig_tip_", if (any_sig) "yes" else "no"),
                   alpha = num_fmt(alpha, 2, lang))), "'>",
             esc(L(paste0("sig_", kind))), "</span>")
    } else ""
    badges <- paste0(
      sig,
      "<span class='rc-badge' tabindex='0' title='", esc(L("pa_badge_tip")), "'>",
      esc(L("pa_badge", id = id_lab)), "</span>",
      "<span class='rc-badge' tabindex='0' title='",
      esc(L(paste0("role_tip_", fam))), "'>", esc(L(paste0("role_", fam))), "</span>")
    sub <- esc(paste0(L(paste0("pa_method_", meth)),
                      if (is_log) paste0(" · ", L("pa_scale_log"))))

    # why a comparison has no p: too few complete units, or no variation
    no_p_reason <- function(n) {
      if (n < PAIRED_MIN_N) L("pa_reason_few", n = PAIRED_MIN_N) else L("pa_reason_const", n = n)
    }
    lead <- ""
    if (nrow(ct)) {
      dg <- auto_digits(c(ct$Estimate, ct$CI_low, ct$CI_high))
      with_p <- !is.na(ct$P_value)
      conf <- if (any(with_p)) ct$Conf_level[with_p][1] else NA
      ctype <- if (any(with_p)) ct$CI_type[with_p][1] else NA
      ci_head <- if (is.na(conf)) L("tbl_ci") else paste0(
        L("ci_level", conf = round(100 * conf, 1)),
        if (!is.na(ctype)) paste0(" (", L(paste0("ci_", ctype)), ")"))
      am <- if (any(with_p)) ct$P_adjust_method[with_p][1] else "none"
      mm <- if (any(with_p)) ct$m[with_p][1] else 1
      p_head <- paste0(L("tbl_padj"), if (!am %in% c("none", NA)) paste0(
        " (", adjust_label(am, lang), ", m = ", mm, ")"))
      rows <- vapply(seq_len(nrow(ct)), function(j) {
        x <- ct[j, ]
        if (is.na(x$P_value)) {
          return(paste0("<tr><td>", esc(x$Contrast), "</td><td>",
                        num_fmt(x$Estimate, dg, lang), "</td><td colspan='3'>",
                        esc(no_p_reason(x$n_pairs)), "</td></tr>"))
        }
        paste0("<tr><td>", esc(x$Contrast), "</td><td>", num_fmt(x$Estimate, dg, lang),
               "</td><td>", esc(ci_fmt(x$CI_low, x$CI_high, dg, lang)), "</td><td>",
               esc(if (is.finite(x$Pct)) paste0(num_fmt(x$Pct, 1, lang), " %") else "-"),
               "</td><td>", esc(p_fmt(x$P_adj, lang = lang)), "</td></tr>")
      }, character(1))
      title <- if (identical(px$comparisons, "control")) {
        L("rc_lead_control", level = px$reference)
      } else L("rc_lead_pairs")
      lead <- paste0(
        "<div class='rc-est'><span class='rc-label'>", esc(title), "</span>",
        "<div class='rc-scroll'><table class='rc-pairs'><thead><tr><th>",
        esc(L("tbl_comparison")), "</th><th>", esc(L(est_key)),
        "</th><th>", esc(ci_head), "</th><th>", esc(L(pct_key)), "</th><th>",
        esc(p_head), "</th></tr></thead><tbody>", paste(rows, collapse = ""),
        "</tbody></table></div></div>")
    }

    n_units <- length(unique(px$differences$Unit[px$differences$Parameter == r]))
    complete <- min(ct$n_pairs)
    r_txt <- if (any(!is.na(ct$R))) {
      paste(vapply(which(!is.na(ct$R)), function(j) {
        paste0(ct$Contrast[j], ": ", num_fmt(ct$R[j], 2, lang))
      }, character(1)), collapse = "; ")
    }
    facts <- paste0(
      fact(L("pa_n"), L("pa_n_value", n = max(ds$n, n_units), conds = nrow(ds),
                       complete = complete)),
      fact(L("pa_r"), r_txt))
    interp <- if (!has_p) no_p_reason(max(ct$n_pairs)) else
      L(if (any_sig) "pa_interp_yes" else "pa_interp_no")

    folded <- function(title, help, est, lo, hi, p) {
      ok <- !is.na(est)
      if (!any(ok)) return("")
      dg <- auto_digits(c(est[ok], lo[ok], hi[ok]))
      items <- paste0("<dt>", esc(ct$Contrast[ok]), "</dt><dd>",
                      esc(paste0(num_fmt(est[ok], dg, lang), " ",
                                 ci_fmt(lo[ok], hi[ok], dg, lang),
                                 ifelse(is.na(p[ok]), "", paste0(", ", p_eq(p[ok], lang))))),
                      "</dd>", collapse = "")
      paste0("<details class='rc-why rc-details'><summary>", esc(title),
             "</summary><p class='rc-interp'>", esc(help),
             "</p><dl class='rc-facts'>", items, "</dl></details>")
    }
    alt_meth <- c(t = "t", wilcoxon = "wilcoxon", trimmed = "trimmed")[[ct$Alt_method[1] %||% "t"]]
    alt <- folded(paste0(L("pa_alt_title"), ": ", L(paste0("pa_method_", alt_meth))),
                  L("pa_alt_help"), ct$Alt_est, ct$Alt_low, ct$Alt_high, ct$Alt_p)
    naive <- folded(L("pa_naive_title"), L("pa_naive_help"), ct$Naive_est,
                    ct$Naive_low, ct$Naive_high, ct$Naive_p)

    why <- paste0("<details class='rc-why'><summary>", esc(L("res_why")),
                  "</summary><ol>",
                  paste0("<li>", esc(c(L("pa_why_pairs", id = id_lab),
                                       L(paste0("pa_why_", meth)),
                                       if (is_log) L("pa_why_log"), L("pa_why_holm"))),
                         "</li>", collapse = ""), "</ol></details>")

    paste0("<div class='rc-card'><div class='rc-head'><span class='rc-name'>",
           esc(column_axis_label(source, r, lang, pretty = pretty_units)),
           "</span>", badges, "</div><div class='rc-sub'>", sub, "</div>", lead,
           if (nzchar(facts)) paste0("<dl class='rc-facts'>", facts, "</dl>"),
           "<p class='rc-interp'>", esc(interp), "</p>", alt, naive, why, "</div>")
  }
  paste0("<div class='rcards'>",
         paste(vapply(px$responses, one, character(1)), collapse = ""), "</div>")
}

## ---------------------------------------------------------------------------
## Tables
## ---------------------------------------------------------------------------

#' Each condition: units, mean, SD and median.
table_paired_desc <- function(px, lang = DEFAULT_LANG) {
  d <- px$desc
  if (is.null(d) || !nrow(d)) return(NULL)
  out <- do.call(rbind, lapply(split_ordered(d, d$Parameter), function(x) {
    dg <- auto_digits(c(x$Mean, x$SD, x$Median))
    data.frame(Parameter = x$Parameter, Group = x$Group, n = x$n,
               Mean = num_fmt(x$Mean, dg, lang), SD = num_fmt(x$SD, dg, lang),
               Median = num_fmt(x$Median, dg, lang), stringsAsFactors = FALSE)
  }))
  rownames(out) <- NULL
  names(out) <- tr_vec(c("tbl_parameter", "tbl_group", "tbl_n", "rx_tbl_mean",
                         "tbl_sd", "tbl_median"), lang)
  out
}

#' Every change within units, with the other estimand and the comparison as
#' if the units were different beside it.
table_paired_contrasts <- function(px, lang = DEFAULT_LANG) {
  ct <- px$contrasts
  if (is.null(ct) || !nrow(ct)) return(NULL)
  out <- do.call(rbind, lapply(split_ordered(ct, ct$Parameter), function(x) {
    dg <- auto_digits(c(x$Estimate, x$CI_low, x$CI_high, x$Naive_est))
    # the exact signed-rank interval has the level it can reach, stated
    lvl <- ifelse(x$Method == "wilcoxon" & !is.na(x$Conf_level),
                  paste0(", ", num_fmt(100 * x$Conf_level, 1, lang), " %"), "")
    ci <- ifelse(is.na(x$CI_low), "-", paste(
      ci_fmt(x$CI_low, x$CI_high, dg, lang),
      ifelse(is.na(x$CI_type), "", paste0("(", tr_vec(paste0("ci_", x$CI_type), lang), lvl, ")"))))
    other <- function(e, lo, hi, p) {
      ifelse(is.na(e), "-", paste0(
        num_fmt(e, dg, lang), " ", ifelse(is.na(lo), "", ci_fmt(lo, hi, dg, lang)),
        ifelse(is.na(p), "", paste0(", ", p_eq(p, lang)))))
    }
    data.frame(
      Parameter = x$Parameter, Comparison = x$Contrast, Pairs = x$n_pairs,
      Method = tr_vec(paste0("pa_method_", x$Method), lang),
      Estimate = num_fmt(x$Estimate, dg, lang), CI = trimws(ci),
      Pct = ifelse(is.finite(x$Pct), paste0(num_fmt(x$Pct, 1, lang), " %"), "-"),
      SD_diff = num_fmt(x$SD_diff, dg, lang),
      p = p_fmt(x$P_value, lang = lang), p_adj = p_fmt(x$P_adj, lang = lang),
      Adjust = ifelse(is.na(x$P_value), "-", adjust_label(x$P_adjust_method, lang)),
      R = num_fmt(x$R, 2, lang),
      Shapiro = p_fmt(x$Shapiro_p, lang = lang),
      Loo = p_fmt(x$Loo_p_max, lang = lang),
      Alt = other(x$Alt_est, x$Alt_low, x$Alt_high, x$Alt_p),
      Naive = other(x$Naive_est, x$Naive_low, x$Naive_high, x$Naive_p),
      stringsAsFactors = FALSE)
  }))
  rownames(out) <- NULL
  is_log <- identical(px$scale, "log")
  names(out) <- tr_vec(c("tbl_parameter", "tbl_comparison", "pa_tbl_pairs",
                         "pa_tbl_test", if (is_log) "pa_tbl_ratio" else "tbl_estimate",
                         "tbl_ci", if (is_log) "pa_pct_log" else "pa_pct",
                         if (is_log) "pa_tbl_sd_log" else "pa_tbl_sd_diff", "tbl_p", "tbl_padj", "tbl_method",
                         "pa_r", "pa_tbl_shapiro", "pa_tbl_loo", "pa_alt_title",
                         "pa_naive_title"), lang)
  out
}

#' The value of every unit under the two conditions of each comparison, and
#' the difference: the data the test is run on.
table_paired_diffs <- function(px, lang = DEFAULT_LANG) {
  d <- px$differences
  if (is.null(d) || !nrow(d)) return(NULL)
  out <- do.call(rbind, lapply(split_ordered(d, paste(d$Parameter, d$Contrast)),
                               function(x) {
    dg <- auto_digits(c(x$Before, x$After, x$Difference))
    data.frame(Parameter = x$Parameter, Comparison = x$Contrast, Unit = x$Unit,
               From = num_fmt(x$Before, dg, lang), To = num_fmt(x$After, dg, lang),
               Diff = num_fmt(x$Difference, dg, lang), stringsAsFactors = FALSE)
  }))
  rownames(out) <- NULL
  names(out) <- tr_vec(c("tbl_parameter", "tbl_comparison", "pa_tbl_unit",
                         "pa_tbl_from", "pa_tbl_to",
                         if (identical(px$scale, "log")) "pa_tbl_ratio" else "pa_tbl_diff"),
                       lang)
  out
}

## ---------------------------------------------------------------------------
## Figure
## ---------------------------------------------------------------------------

#' Every unit as a line across its conditions, and the mean of each condition:
#' lines that run alike are what makes the pairing gain.
plot_paired <- function(data, px, response, ylab = NULL, title = NULL,
                        lang = DEFAULT_LANG, base_size = 12) {
  y <- as_numeric_response(data[[response]])
  g <- factor(as.character(data[[px$group]]), levels = px$levels)
  id <- trimws(as.character(data[[px$id_col]]))
  ok <- !is.na(y) & !is.na(g) & !is.na(id) & nzchar(id)
  if (!any(ok)) return(NULL)
  d <- data.frame(g = g[ok], id = id[ok], y = y[ok])
  is_log <- identical(px$scale, "log") && all(d$y > 0)
  # on the log scale, the geometric mean of each condition and a log axis
  m <- stats::aggregate(y ~ g, d, if (is_log) function(v) exp(mean(log(v))) else mean)
  col <- group_colours(1)
  p <- ggplot2::ggplot(d, ggplot2::aes(x = g, y = y)) +
    ggplot2::geom_line(ggplot2::aes(group = id), colour = "grey55", linewidth = 0.5) +
    ggplot2::geom_point(colour = "grey40", size = 1.8) +
    ggplot2::geom_point(data = m, shape = 23, size = 4, fill = col, colour = "grey15") +
    ggplot2::labs(x = NULL, y = ylab %||% response, title = title,
                  caption = tr(if (is_log) "pa_plot_caption_log" else "pa_plot_caption", lang)) +
    app_theme(base_size)
  if (is_log) p <- p + ggplot2::scale_y_log10()
  p
}

## ---------------------------------------------------------------------------
## Methods paragraph
## ---------------------------------------------------------------------------

#' The methods paragraph of a paired analysis (methods_paragraph() hands over
#' to it).
paired_methods_paragraph <- function(state, lang = DEFAULT_LANG) {
  px <- state$paired
  if (is.null(px)) return("")
  L <- function(key, ...) tr(key, lang, ...)
  o <- state$options %||% list()
  ct <- px$contrasts
  adj <- unique(ct$P_adjust_method[!is.na(ct$P_value)])
  adj <- adj[!adj %in% c("none", NA)]
  dec <- if (lang == "es") "," else "."
  meth <- c(mean = "t", trimmed = "trimmed", rank = "wilcoxon")[[px$estimand %||% "mean"]]
  parts <- c(
    L("meth_software", r = R_version_string(), app = APP_NAME, version = APP_VERSION),
    L("pa_meth_design", id = column_label(state, px$id_col, lang),
      group = column_label(state, px$group, lang)),
    L(paste0("pa_meth_", meth)),
    if (meth == "wilcoxon" && any(ct$Rank_dist %in% "exact_cond")) L("pa_meth_wilcoxon_cond"),
    if (identical(px$scale, "log")) L("pa_meth_log"),
    L("pa_meth_sim"),
    L(if (identical(px$comparisons, "control")) "pa_meth_control" else "pa_meth_pairs",
      ref = px$reference %||% px$levels[1]),
    if (length(adj)) L("rx_meth_adjust", method = paste(adjust_label(adj, lang), collapse = ", ")),
    L("pa_meth_naive"),
    unit_sentence(state, lang),
    data_handling_sentence(state, lang),
    L("meth_alpha", alpha = format(o$alpha %||% px$alpha, decimal.mark = dec)))
  paste(parts[nzchar(parts)], collapse = " ")
}

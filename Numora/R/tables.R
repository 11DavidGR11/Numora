## ---------------------------------------------------------------------------
## tables.R -- turn raw results into tables a person can read. (UTF-8)
##
## The statistical core returns numbers and keys. This layer decides how many
## decimals each column deserves, translates the keys, and gives the columns
## their final names. Nothing here computes statistics, and nothing in the
## statistical core knows about languages or formatting.
##
## The number of decimals is decided PER VARIABLE, from its own range: a ratio
## between 0 and 1 and a concentration in the hundreds cannot share a rule.
##
## The tables lead with what was estimated -- the effect, its interval, the
## adjusted p-value -- and carry no significance stars: a star turns a
## continuous measure of evidence into a verdict the design may not support.
## ---------------------------------------------------------------------------

#' A confidence interval as "[low, high]" ("[low; high]" with a decimal comma).
ci_fmt <- function(lo, hi, digits = 2, lang = NULL, lo_open = FALSE,
                   hi_open = FALSE) {
  # An open limit (the Hodges-Lehmann interval with ties, N8) is written with
  # a parenthesis: "(0; 3]" does not contain 0.
  lo_open <- rep_len(lo_open %in% TRUE, length(lo))
  hi_open <- rep_len(hi_open %in% TRUE, length(hi))
  ifelse(is.na(lo) | is.na(hi), "-",
         paste0(ifelse(lo_open, "(", "["), ci_lim_fmt(lo, digits, lang),
                list_sep(lang), ci_lim_fmt(hi, digits, lang),
                ifelse(hi_open, ")", "]")))
}

#' Whether an interval leaves zero out: a limit at zero counts only when it
#' is open (ci_fmt()).
ci_excludes_zero <- function(lo, hi, lo_open = FALSE, hi_open = FALSE) {
  lo_open <- rep_len(lo_open %in% TRUE, length(lo))
  hi_open <- rep_len(hi_open %in% TRUE, length(hi))
  lo > 0 | hi < 0 | (lo == 0 & lo_open) | (hi == 0 & hi_open)
}

#' A limit of an interval: a limit that is not zero but rounds to zero keeps
#' the decimals that show its sign ("-0,02", not "-0,0"), because whether an
#' interval includes zero is read from them (N5: 7,3 [-0,02; 14,6]).
ci_lim_fmt <- function(x, digits = 2, lang = NULL) {
  vapply(seq_along(x), function(i) {
    d <- digits
    if (is.finite(x[i]) && x[i] != 0 && round(x[i], d) == 0) {
      d <- min(6, max(d, -floor(log10(abs(x[i])))))
    }
    num_fmt(x[i], d, lang)
  }, character(1))
}

#' An estimate followed by its interval.
#'
#' @param na_ci text shown after an estimate whose interval does not exist
#'   (e.g. tr("ci_not_estimable")); by default the estimate stands alone.
est_ci_fmt <- function(est, lo, hi, digits = 2, na_ci = NULL, lang = NULL,
                       lo_open = FALSE, hi_open = FALSE) {
  alone <- if (is.null(na_ci)) num_fmt(est, digits, lang)
           else paste0(num_fmt(est, digits, lang), " [", na_ci, "]")
  ifelse(is.na(est), "-",
         ifelse(is.na(lo) | is.na(hi), alone,
                paste(num_fmt(est, digits, lang),
                      ci_fmt(lo, hi, digits, lang, lo_open, hi_open))))
}

#' An interval, or the reason it is missing when its estimate exists.
ci_or_reason <- function(est, lo, hi, digits = 2, lang = DEFAULT_LANG,
                         lo_open = FALSE, hi_open = FALSE) {
  ifelse(!is.na(est) & (is.na(lo) | is.na(hi)), tr("ci_not_estimable", lang),
         ci_fmt(lo, hi, digits, lang, lo_open, hi_open))
}

#' Decimals for effect sizes: indices in [0, 1] need three, d-type two.
es_digits <- function(type) {
  if (length(type) && isTRUE(type[1] %in% c("hedges_g", "d_av", "akp_d"))) 2
  else 3
}

#' Are there grouping letters to show?
#'
#' Not when no pairwise table stands behind them: pairwise "never", or only
#' treatment-versus-control comparisons (every letter is then NA). The
#' descriptive table and the letters checkbox of the figure use the same rule.
has_letters <- function(res) {
  d <- res$desc
  !is.null(d) && !identical(res$pairwise, "never") &&
    !all(is.na(d$Letter %||% NA))
}

#' The i18n key that says why there are no letters (has_letters() is FALSE):
#' only comparisons against the control, or no pairwise comparisons.
letters_unavailable_key <- function(res) {
  if (identical(res$comparisons, "control")) "res_letters_control"
  else "res_letters_none"
}

#' A percentage in the style of the language: "12,3 %" in Spanish, "12.3%" in
#' English, "-" when missing.
pct_fmt <- function(x, digits = 1, lang = DEFAULT_LANG) {
  vapply(x, function(v) {
    if (is.na(v)) "-" else tr("fmt_pct", lang, x = num_fmt(v, digits, lang))
  }, character(1), USE.NAMES = FALSE)
}

#' The heading of the column of groups: the label of the grouping factor
#' ("Tratamiento", "Sustrato") instead of a generic "Grupo" (Numora 2.6.0,
#' N11). With two factors crossed in the conditions of a table ("A / 35 °C"),
#' both labels ("Tratamiento / Temperatura").
#'
#' @param group,factor2 the columns of the factors (factor2 only when the
#'   groups of the table cross both); without `group`, "Grupo".
#' @param source what the labels are read from (column_label()); NULL keeps
#'   the column names.
#' @param others the other headings of the table: a label that repeats one of
#'   them would make two columns with the same name, and "Grupo" is kept.
group_header <- function(group, source = NULL, lang = DEFAULT_LANG,
                         factor2 = NULL, others = character(0)) {
  generic <- tr("tbl_group", lang)
  if (length(group) != 1 || is.na(group) || !nzchar(group)) return(generic)
  lab <- column_label(source, group, lang)
  if (length(factor2) == 1 && !is.na(factor2) && nzchar(factor2)) {
    lab <- paste(lab, "/", column_label(source, factor2, lang))
  }
  lab <- as.character(lab)[1]
  if (is.na(lab) || !nzchar(trimws(lab)) || lab %in% others) generic else lab
}

#' Rename the column of groups of a printed table (headed "Grupo") after the
#' grouping factor (group_header()).
with_group_header <- function(tab, group, source = NULL, lang = DEFAULT_LANG,
                              factor2 = NULL) {
  if (!is.data.frame(tab)) return(tab)
  i <- match(tr("tbl_group", lang), names(tab))
  if (is.na(i)) return(tab)
  names(tab)[i] <- group_header(group, source, lang, factor2,
                                others = names(tab)[-i])
  tab
}

#' Descriptive table, ready to print.
#'
#' @param source what the label of the grouping factor is read from (the
#'   analysis state); the column of groups is headed by it (group_header()).
table_desc <- function(res, lang = DEFAULT_LANG, source = NULL) {
  d <- res$desc
  if (is.null(d) || !nrow(d)) return(NULL)
  show_letters <- has_letters(res)

  out <- do.call(rbind, lapply(split_ordered(d, d$Parameter), function(x) {
    dg <- auto_digits(x$Mean)
    data.frame(
      Parameter = x$Parameter,
      Group     = x$Group,
      n         = x$n,
      MeanSD    = paste0(num_fmt(x$Mean, dg, lang), " ± ", num_fmt(x$SD, dg, lang)),
      CI95      = ci_fmt(x$Mean - x$CI95, x$Mean + x$CI95, dg, lang),
      TMean     = num_fmt(x$Trimmed_mean, dg, lang),
      Median    = num_fmt(x$Median, dg, lang),
      Range     = paste0(num_fmt(x$Min, dg, lang), " – ", num_fmt(x$Max, dg, lang)),
      CV        = num_fmt(x$CV, 1, lang),
      Letter    = x$Letter,
      stringsAsFactors = FALSE
    )
  }))
  rownames(out) <- NULL
  keys <- c("tbl_parameter", "tbl_group", "tbl_n", "tbl_mean_sd",
            "tbl_ci95_mean", "tbl_tmean", "tbl_median", "tbl_range",
            "tbl_cv", "tbl_letter")
  if (!show_letters) {
    out$Letter <- NULL
    keys <- setdiff(keys, "tbl_letter")
  }
  names(out) <- tr_vec(keys, lang)
  with_group_header(out, res$group, source, lang)
}

#' The validation controls set aside from the comparisons (Numora 2.6.0, N10),
#' ready to print: n, mean ± SD, 95 % interval of the mean and CV of each, for
#' every response. No test and no p-value.
#'
#' @param state the analysis state (state$validation$table).
table_validation <- function(state, lang = DEFAULT_LANG) {
  v <- state$validation$table
  if (is.null(v) || !nrow(v)) return(NULL)
  out <- do.call(rbind, lapply(split_ordered(v, v$Parameter), function(x) {
    dg <- auto_digits(x$Mean)
    data.frame(
      Parameter = x$Parameter,
      Group     = x$Group,
      n         = x$n,
      MeanSD    = paste0(num_fmt(x$Mean, dg, lang), " ± ", num_fmt(x$SD, dg, lang)),
      CI95      = ci_fmt(x$CI_low, x$CI_high, dg, lang),
      CV        = num_fmt(x$CV, 1, lang),
      stringsAsFactors = FALSE
    )
  }))
  rownames(out) <- NULL
  names(out) <- tr_vec(c("tbl_parameter", "tbl_group", "tbl_n", "tbl_mean_sd",
                         "tbl_ci95_mean", "tbl_cv"), lang)
  with_group_header(out, state$vars$group, state, lang)
}

#' Primary results: one row per response variable.
#'
#' @param show_magnitude whether to add the conventional magnitude label. Off by
#'   default: the thresholds are field-agnostic conventions, and the interval of
#'   the effect size says more than the word attached to its point estimate.
table_global <- function(res, lang = DEFAULT_LANG, show_magnitude = FALSE) {
  g <- res$global
  if (is.null(g) || !nrow(g)) return(NULL)

  rows <- lapply(seq_len(nrow(g)), function(i) {
    r <- g[i, ]
    dg <- auto_digits(c(r$Estimate, r$CI_low, r$CI_high))
    esd <- es_digits(r$ES_type)
    stat <- if (is.na(r$Statistic)) "-" else if (is.na(r$df2)) {
      paste0(num_fmt(r$Statistic, 2, lang), " (", num_fmt(r$df1, 1, lang), ")")
    } else {
      paste0(num_fmt(r$Statistic, 2, lang), " (", num_fmt(r$df1, 0, lang),
             list_sep(lang), num_fmt(r$df2, 1, lang), ")")
    }
    data.frame(
      Parameter = r$Parameter,
      Family    = if (is.na(r$Family)) "-" else tr(paste0("role_", r$Family), lang),
      n         = paste0(r$N, " (", r$n_min, "–", r$n_max, ")"),
      Test      = tr(paste0("test_", r$Test), lang),
      Estimate  = if (is.na(r$Est_type)) "-" else
        paste0(tr(paste0("est_", r$Est_type), lang), " (", r$Contrast, "): ",
               est_ci_fmt(r$Estimate, r$CI_low, r$CI_high, dg,
                          na_ci = tr("ci_not_estimable", lang), lang = lang,
                          lo_open = r$CI_low_open %||% FALSE,
                          hi_open = r$CI_high_open %||% FALSE),
               # An interval adjusted like its p (N5) says its level and kind,
               # "(IC 98,3 % Bonferroni)"; one whose level is not the one asked
               # for (the exact Hodges-Lehmann interval) says which it is.
               if (!is.na(r$CI_type %||% NA_character_)) {
                 es_ci_note(r$CI_low, r$CI_high, r$CI_type, r$Conf_level, lang)
               } else if (is.finite(r$CI_low) && is.finite(r$Conf_level %||% NA) &&
                   abs(r$Conf_level - (1 - (res$alpha %||% 0.05))) > 1e-9) {
                 paste0(" (", tr("ci_level", lang,
                                 conf = round(100 * r$Conf_level, 1)), ")")
               }),
      Stat      = stat,
      p         = p_fmt(r$P_value, lang = lang),
      p_adj     = padj_fmt(r$P_adj, r$P_adjust_method, r$Family_size, lang),
      Effect    = if (is.na(r$ES_type)) "-" else
        paste0(tr(paste0("es_", r$ES_type), lang), " = ",
               est_ci_fmt(r$Effect_size, r$ES_low, r$ES_high, esd, lang = lang),
               es_ci_note(r$ES_low, r$ES_high, r$ES_CI_type, r$ES_conf, lang)),
      Magnitude = if (is.na(r$ES_magnitude)) "-" else
        tr(paste0("mag_", r$ES_magnitude), lang),
      p_perm    = p_fmt(r$P_perm, lang = lang),
      Confidence = if (is.null(r$Confidence) || is.na(r$Confidence)) "-" else
        tr(paste0("conf_", r$Confidence), lang),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  keys <- c("tbl_parameter", "tbl_family", "tbl_n_range", "tbl_test",
            "tbl_estimate_ci", "tbl_stat_df", "tbl_p", "tbl_padj",
            "tbl_effect_ci", "tbl_magnitude", "tbl_pperm", "tbl_confidence")
  if (!show_magnitude) {
    out$Magnitude <- NULL
    keys <- setdiff(keys, "tbl_magnitude")
  }
  if (all(out$p_perm == "-")) {
    out$p_perm <- NULL
    keys <- setdiff(keys, "tbl_pperm")
  }
  if (all(out$Confidence == "-")) {
    out$Confidence <- NULL
    keys <- setdiff(keys, "tbl_confidence")
  }
  names(out) <- tr_vec(keys, lang)
  out
}

#' Translated name of a p-value adjustment.
#' An adjusted p-value with the correction and the size of its family. A
#' family of one hypothesis is not adjusted, and says so.
padj_fmt <- function(p_adj, method, m, lang = DEFAULT_LANG) {
  if (is.na(p_adj)) return("-")
  lab <- if (isTRUE(m > 1)) adjust_label(method, lang)
         else tr("meth_no_adjust", lang)
  paste0(p_fmt(p_adj, lang = lang), " (", lab, ", m = ", m, ")")
}

adjust_label <- function(method, lang = DEFAULT_LANG) {
  key <- c(holm = "an_padj_holm", BH = "an_padj_bh",
           bonferroni = "an_padj_bonf", none = "an_padj_none",
           maxt = "an_padj_maxt")[method]   # against the control (NA-14)
  ifelse(is.na(key), method %||% "-", tr_vec(key, lang))
}

#' Distributional diagnostics: what was looked at, and what it changed.
#'
#' None of these figures chose the test. They decide whether a robust
#' sensitivity analysis is added, and they feed the confidence grade.
table_diagnostics <- function(res, lang = DEFAULT_LANG) {
  g <- res$global
  if (is.null(g) || !nrow(g)) return(NULL)
  shapiro <- ifelse(g$Shapiro_status == "computed", p_fmt(g$Shapiro_p, lang = lang),
                    tr_vec(paste0("shapiro_", g$Shapiro_status), lang))
  out <- data.frame(
    Parameter = g$Parameter,
    Tier      = tr_vec(paste0("tier_", g$Size_tier), lang),
    Imbalance = ifelse(is.na(g$Imbalance), "-",
                       paste0(num_fmt(g$Imbalance, 2, lang), " (",
                              tr_vec(paste0("imb_", vapply(g$Imbalance,
                                     imbalance_level, character(1))), lang),
                              ")")),
    Shapiro   = shapiro,
    Levene    = p_fmt(g$Levene_p, lang = lang),
    VarRatio  = num_fmt(g$Var_ratio, 2, lang),
    Skew      = num_fmt(g$Max_skew, 2, lang),
    Extremes  = ifelse(is.na(g$N_extreme), "-", as.character(g$N_extreme)),
    Influence = num_fmt(g$Influence, 2, lang),
    Robust    = ifelse(g$Sens_flag %in% TRUE, tr("lbl_yes", lang),
                       tr("lbl_no", lang)),
    stringsAsFactors = FALSE
  )
  names(out) <- tr_vec(c("tbl_parameter", "tbl_size_tier", "tbl_imbalance",
                         "tbl_shapiro_res", "tbl_levene", "tbl_var_ratio",
                         "tbl_max_skew", "tbl_extremes", "tbl_influence",
                         "tbl_robust_added"), lang)
  out
}

#' The robust sensitivity analysis next to the primary one.
table_robust <- function(res, lang = DEFAULT_LANG) {
  g <- res$global
  if (is.null(g) || !nrow(g) || all(is.na(g$Robust_test))) return(NULL)
  g <- g[!is.na(g$Robust_test), , drop = FALSE]
  out <- data.frame(
    Parameter = g$Parameter,
    Primary   = tr_vec(paste0("test_", g$Test), lang),
    P1        = p_fmt(g$P_value, lang = lang),
    Robust    = tr_vec(paste0("test_", g$Robust_test), lang),
    Estimate  = vapply(seq_len(nrow(g)), function(i) {
      dg <- auto_digits(c(g$Robust_est[i], g$Robust_low[i], g$Robust_high[i]))
      est_ci_fmt(g$Robust_est[i], g$Robust_low[i], g$Robust_high[i], dg,
                 lang = lang)
    }, character(1)),
    P2        = p_fmt(g$Robust_p, lang = lang),
    Added     = ifelse(g$Sens_flag %in% TRUE, tr("lbl_yes", lang),
                       tr("lbl_no", lang)),
    stringsAsFactors = FALSE
  )
  names(out) <- tr_vec(c("tbl_parameter", "tbl_primary_test", "tbl_p",
                         "tbl_robust_test", "tbl_estimate_ci", "tbl_p",
                         "tbl_robust_flagged"), lang)
  out
}

#' Level and kind of the interval of each pairwise effect size, as
#' " (95% simultaneous CI)" or " (98.3% Bonferroni CI)"; empty when the
#' interval is missing or its level unknown (results saved before 2.4.0).
es_ci_note <- function(lo, hi, type, conf, lang = DEFAULT_LANG) {
  n <- length(lo)
  if (is.null(type)) type <- rep(NA_character_, n)
  if (is.null(conf)) conf <- rep(NA_real_, n)
  vapply(seq_len(n), function(i) {
    if (!is.finite(lo[i]) || !is.finite(hi[i]) || is.na(type[i]) ||
        !is.finite(conf[i])) return("")
    pc <- 100 * conf[i]
    lvl <- pct_fmt(pc, if (abs(pc - round(pc)) < 1e-9) 0 else 1, lang)
    paste0(" (", tr("es_ci_note", lang, level = lvl,
                    type = tr(paste0("ci_", type[i]), lang)), ")")
  }, character(1))
}

#' The method of each pair, as the tables and the cards print it (Numora
#' 1.2.1, NA-3): its own («Games-Howell», «Yuen (Holm)»); in a family of
#' several responses, with the correction across them: the pairs of means at
#' α/m («Games-Howell · α/3 (Bonferroni entre 3 respuestas)»), those of
#' trimmed means and ranks corrected together («Yuen · Holm sobre 18 pares de
#' 3 respuestas»).
#'
#' @param ph rows of a pairwise table (Method, and Family_m, Family_pairs and
#'   Family_adjust when the family corrected them).
pairs_method_label <- function(ph, lang = DEFAULT_LANG) {
  base <- ph$Method
  n <- length(base)
  fm <- ph$Family_m %||% rep(NA_real_, n)
  fp <- ph$Family_pairs %||% rep(NA_real_, n)
  adj <- ph$Family_adjust %||% rep("holm", n)
  vapply(seq_len(n), function(i) {
    if (!is.na(fp[i])) {
      return(paste0(sub(" [(]Holm[)]$", "", base[i]), " · ",
                    tr("ph_family_pool", lang, method = adjust_label(adj[i], lang),
                       n = fp[i], m = fm[i])))
    }
    if (!is.na(fm[i])) return(paste0(base[i], " · ", tr("ph_family_alpha_m", lang, m = fm[i])))
    base[i]
  }, character(1))
}

#' Pairwise contrasts, ready to print.
table_posthoc <- function(res, lang = DEFAULT_LANG, show_magnitude = FALSE) {
  ph <- res$posthoc
  if (is.null(ph) || !nrow(ph)) return(NULL)

  out <- do.call(rbind, lapply(split_ordered(ph, ph$Parameter), function(x) {
    dg <- auto_digits(c(x$Estimate, x$CI_low, x$CI_high))
    esd <- es_digits(x$ES_type)
    data.frame(
      Parameter  = x$Parameter,
      Comparison = x$Contrast,
      Type       = tr_vec(paste0("est_", x$Est_type), lang),
      Estimate   = num_fmt(x$Estimate, dg, lang),
      CI         = paste(ci_or_reason(x$Estimate, x$CI_low, x$CI_high, dg,
                                      lang, x$CI_low_open %||% FALSE,
                                      x$CI_high_open %||% FALSE),
                         ifelse(is.na(x$CI_type), "",
                                paste0("(", tr_vec(paste0("ci_", x$CI_type),
                                                   lang), ")"))),
      Stat       = num_fmt(x$Statistic, 2, lang),
      df         = num_fmt(x$df, 1, lang),
      p_adj      = p_fmt(x$P_adjusted, lang = lang),
      Effect     = ifelse(is.na(x$ES_type), "-",
                          paste0(tr_vec(paste0("es_", x$ES_type), lang), " = ",
                                 est_ci_fmt(x$Effect_size, x$ES_low,
                                            x$ES_high, esd, lang = lang),
                                 es_ci_note(x$ES_low, x$ES_high,
                                            x$ES_CI_type, x$ES_conf, lang))),
      Magnitude  = ifelse(is.na(x$Effect_size), "-", tr_vec(paste0("mag_",
                     vapply(seq_along(x$Effect_size), function(i) {
                       effect_magnitude(x$Effect_size[i], x$ES_type[i])
                     }, character(1))), lang)),
      # and the correction over the pairs of the family (NA-3)
      Method     = pairs_method_label(x, lang),
      stringsAsFactors = FALSE
    )
  }))
  rownames(out) <- NULL
  keys <- c("tbl_parameter", "tbl_comparison", "tbl_est_type", "tbl_estimate",
            "tbl_ci", "tbl_stat", "tbl_df", "tbl_padj", "tbl_effect_ci",
            "tbl_magnitude", "tbl_method")
  if (!show_magnitude) {
    out$Magnitude <- NULL
    keys <- setdiff(keys, "tbl_magnitude")
  }
  if (all(out$df == "-")) {
    out$df <- NULL
    keys <- setdiff(keys, "tbl_df")
  }
  names(out) <- tr_vec(keys, lang)
  out
}

#' "Why was this analysis selected?", one row per sentence.
table_rationale <- function(res, lang = DEFAULT_LANG) {
  if (is.null(res$results) || !length(res$results)) return(NULL)
  rows <- lapply(res$results, function(r) {
    txt <- vapply(r$rationale %||% list(), function(n) {
      do.call(tr, c(list(n$key, lang), n$args))
    }, character(1))
    if (!length(txt)) return(NULL)
    data.frame(Parameter = r$label, Step = seq_along(txt), Text = txt,
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) return(NULL)
  names(out) <- tr_vec(c("tbl_parameter", "tbl_step", "tbl_reason"), lang)
  out
}

#' Confidence grade and its reasons, one row per response variable.
table_confidence <- function(res, lang = DEFAULT_LANG) {
  g <- res$global
  if (is.null(g) || !nrow(g) || is.null(g$Confidence)) return(NULL)
  reasons <- vapply(g$Confidence_reasons, function(x) {
    if (is.na(x) || !nzchar(x)) return(tr("conf_no_reasons", lang))
    paste(tr_vec(strsplit(x, ";", fixed = TRUE)[[1]], lang), collapse = "; ")
  }, character(1))
  out <- data.frame(
    Parameter = g$Parameter,
    Level = ifelse(is.na(g$Confidence), "-",
                   tr_vec(paste0("conf_", g$Confidence), lang)),
    Reasons = unname(reasons),
    stringsAsFactors = FALSE
  )
  names(out) <- tr_vec(c("tbl_parameter", "tbl_confidence", "tbl_reasons"),
                       lang)
  out
}

#' Lag-1 autocorrelation table, ready to print.
#'
#' @param source the analysis state: its conditions are headed by the labels
#'   of the factors that make them (group_header()); NULL keeps "Grupo".
table_independence <- function(indep, lang = DEFAULT_LANG, source = NULL) {
  if (is.null(indep) || !nrow(indep)) return(NULL)
  out <- data.frame(
    Parameter = indep$Variable,
    Group     = indep$Group,
    n         = indep$n,
    r1        = num_fmt(indep$r1, 3, lang),
    Limit     = num_fmt(indep$threshold, 3, lang),
    Status    = tr_vec(indep$Status, lang),
    stringsAsFactors = FALSE
  )
  names(out) <- tr_vec(c("tbl_parameter", "tbl_group", "tbl_n", "tbl_r1",
                         "tbl_limit", "tbl_status"), lang)
  if (is.null(source)) return(out)
  with_group_header(out, source$vars$group, source, lang,
                    factor2 = source$vars$factor2)
}

#' A percentage change with its interval: "+18 % [IC 95 %: 6 %, 31 %]".
#'
#' Whole percentages from 10 % up, one decimal below. The estimate always
#' carries its sign, because "18 %" alone does not say in which direction; the
#' limits carry it only when they are negative.
pct_change_text <- function(est, lo, hi, conf, lang = DEFAULT_LANG) {
  if (!is.finite(est)) return("-")
  dg <- if (max(abs(c(est, lo, hi)), na.rm = TRUE) >= 10) 0 else 1
  fmt <- function(x, flag = "") {
    out <- formatC(x, format = "f", digits = dg, flag = flag)
    # A change that rounds to zero is written without a sign.
    localise_decimal(sub("^[+-](0([.]0*)?)$", "\\1", out), lang)
  }
  if (!is.finite(lo) || !is.finite(hi)) return(fmt(est, "+"))
  tr("pct_change_fmt", lang, est = fmt(est, "+"), conf = conf,
     lo = fmt(lo), hi = fmt(hi))
}

#' Each treatment against the control, ready to print.
table_control <- function(res, lang = DEFAULT_LANG) {
  ct <- res$control
  if (is.null(ct) || !nrow(ct)) return(NULL)
  out <- do.call(rbind, lapply(split_ordered(ct, ct$Parameter), function(x) {
    dg <- auto_digits(c(x$Estimate, x$CI_low, x$CI_high))
    conf <- round(100 * x$Conf_level, 1)
    pct <- vapply(seq_len(nrow(x)), function(i) {
      if (!identical(x$Pct_status[i], "ok")) {
        return(paste0(pct_change_text(x$Pct[i], NA, NA, conf[i], lang), " (",
                      tr(paste0("pct_status_", x$Pct_status[i]), lang), ")"))
      }
      pct_change_text(x$Pct[i], x$Pct_low[i], x$Pct_high[i], conf[i], lang)
    }, character(1))
    tost <- vapply(seq_len(nrow(x)), function(i) {
      if (is.na(x$P_tost[i])) return("-")
      tr("tost_fmt", lang,
         verdict = tr(if (isTRUE(x$Equivalent[i])) "tost_shown"
                      else "tost_not_shown", lang),
         p = p_fmt(x$P_tost_adj[i], lang = lang), margin = x$Tost_margin[i],
         abs = num_fmt(x$Tost_high_abs[i], dg, lang))
    }, character(1))
    data.frame(
      Parameter = x$Parameter,
      Comparison = x$Contrast,
      n = paste0(x$n_group, " / ", x$n_control),
      Difference = est_ci_fmt(x$Estimate, x$CI_low, x$CI_high, dg, lang = lang),
      Level = pct_fmt(conf, if (all(conf == round(conf))) 0 else 1, lang),
      p = p_fmt(x$P_value, lang = lang),
      p_adj = vapply(seq_len(nrow(x)), function(i) {
        # With two groups the family of responses corrects it (N5); with
        # more, Holm within the response and, in a family of several
        # responses, α/m across them (NA-3).
        fm <- x$Family_m[i] %||% NA
        paste0(padj_fmt(x$P_adjusted[i], x$Adjust_method[i] %||% "holm", x$m[i], lang),
               if (!is.na(fm) && !is.na(x$P_adjusted[i])) {
                 paste0(" · ", tr("ph_family_alpha_m", lang, m = fm))
               })
      }, character(1)),
      Effect = paste0(tr("es_d_av", lang), " = ",
                      est_ci_fmt(x$Effect_size, x$ES_low, x$ES_high, 2,
                                 lang = lang)),
      Pct = pct,
      Method = ifelse(is.na(x$Pct_method), "-",
                      tr_vec(paste0("pct_method_", x$Pct_method), lang)),
      Tost = tost,
      stringsAsFactors = FALSE
    )
  }))
  rownames(out) <- NULL
  keys <- c("tbl_parameter", "tbl_comparison", "tbl_n_vs", "tbl_estimate_ci",
            "tbl_ci_level", "tbl_p", "tbl_padj", "tbl_effect_ci",
            "tbl_pct_change", "tbl_pct_method", "tbl_equivalence")
  if (all(out$Tost == "-")) {
    out$Tost <- NULL
    keys <- setdiff(keys, "tbl_equivalence")
  }
  names(out) <- tr_vec(keys, lang)
  out
}

#' Minimum detectable differences for the next trial, ready to print.
table_planning <- function(res, lang = DEFAULT_LANG) {
  pl <- res$planning
  if (is.null(pl) || !nrow(pl)) return(NULL)
  out <- do.call(rbind, lapply(split_ordered(pl, pl$Parameter), function(x) {
    dg <- auto_digits(c(x$MDE, x$SD))
    data.frame(
      Parameter = x$Parameter,
      Reference = x$Reference,
      n = paste0(x$n, ifelse(x$Observed, paste0(" ", tr("lbl_observed", lang)),
                             "")),
      SD = num_fmt(x$SD, dg, lang),
      # The plan speaks in CV ("with n = 3 and a CV of 8% ..."): the same SD,
      # relative to the reference mean, "-" when that mean is not positive.
      CV = ifelse(is.na(x$CV), "-", num_fmt(x$CV, 1, lang)),
      Alpha = paste0(num_fmt(x$Alpha, 2, lang), " / ", x$m),
      MDE = num_fmt(x$MDE, dg, lang),
      MDE_pct = pct_fmt(x$MDE_pct, 1, lang),
      stringsAsFactors = FALSE
    )
  }))
  rownames(out) <- NULL
  names(out) <- tr_vec(c("tbl_parameter", "tbl_reference", "tbl_n_per_group",
                         "tbl_sd_used", "tbl_cv", "tbl_alpha_m", "tbl_mde",
                         "tbl_mde_pct"), lang)
  out
}

#' The percentage changes of one response, for its result card.
#'
#' @return an HTML string (a short list), or "" when there is no control block.
control_card_html <- function(fam, parameter, lang = DEFAULT_LANG) {
  ct <- fam$control
  if (is.null(ct)) return("")
  x <- ct[ct$Parameter == parameter, , drop = FALSE]
  if (!nrow(x)) return("")
  items <- vapply(seq_len(nrow(x)), function(i) {
    conf <- round(100 * x$Conf_level[i], 1)
    pct <- if (identical(x$Pct_status[i], "ok")) {
      pct_change_text(x$Pct[i], x$Pct_low[i], x$Pct_high[i], conf, lang)
    } else if (identical(x$Pct_status[i], "unbounded") && is.finite(x$Pct[i])) {
      # The estimate exists; only its interval is unbounded (N8).
      paste0(pct_change_text(x$Pct[i], NA, NA, conf, lang), " (",
             tr("pct_status_unbounded", lang), ")")
    } else tr(paste0("pct_status_", x$Pct_status[i]), lang)
    eq <- if (!is.na(x$P_tost[i])) {
      paste0("; ", tr(if (isTRUE(x$Equivalent[i])) "tost_shown"
                      else "tost_not_shown", lang))
    } else ""
    paste0("<li>", html_escape(x$Contrast[i]), ": ", html_escape(pct),
           html_escape(eq), "</li>")
  }, character(1))
  paste0("<div class='rc-reasons'>", html_escape(tr("tbl_pct_change", lang)),
         "<ul>", paste(items, collapse = ""), "</ul></div>")
}

#' Readable labels of the two factors of a two-way model (column_label()): the
#' column names, unless the source gives them a label.
#'
#' @param tw the result of two_way_anova() (state$twoway).
#' @param source what the labels are read from (the analysis state, its
#'   provenance or the manifest); NULL keeps the column names.
twoway_factor_labels <- function(tw, source = NULL, lang = DEFAULT_LANG) {
  column_label(source, c(tw$factor1, tw$factor2), lang)
}

#' The names of the model terms (main effects and interaction) with the
#' labels of the factors, from the key of each term.
twoway_term_labels <- function(term_key, term, labs) {
  out <- as.character(term)
  out[term_key %in% "main1"] <- labs[1]
  out[term_key %in% "main2"] <- labs[2]
  out[term_key %in% "interaction"] <- paste(labs[1], "×", labs[2])
  out
}

#' Where a simple effect was estimated ("factor_2 = 35 °C"), with the label of
#' the factor ("Factor 2 (bloque) = 35 °C"), or only the level ("35 °C") when
#' `level_only`. The contrasts themselves keep the column names.
#'
#' @param at,family the At and Family columns of tw$contrasts.
twoway_at_labels <- function(at, family, tw, labs, level_only = FALSE) {
  at <- as.character(at)
  f <- ifelse(family == "simple_A", tw$factor2 %||% NA_character_,
              ifelse(family == "simple_B", tw$factor1 %||% NA_character_,
                     NA_character_))
  l <- ifelse(family == "simple_A", labs[2],
              ifelse(family == "simple_B", labs[1], NA_character_))
  pre <- paste0(f, " = ")
  hit <- !is.na(f) & startsWith(at, pre)
  level <- substring(at[hit], nchar(pre[hit]) + 1)
  at[hit] <- if (level_only) level else paste0(l[hit], " = ", level)
  at
}

#' Two-way model terms, ready to print.
#'
#' @param source what the labels of the factors are read from
#'   (twoway_factor_labels()); NULL keeps the column names.
table_twoway <- function(tw, lang = DEFAULT_LANG, source = NULL) {
  t <- tw$table
  if (is.null(t) || !nrow(t)) return(NULL)
  labs <- twoway_factor_labels(tw, source, lang)
  out <- data.frame(
    Parameter = t$Parameter,
    Term      = twoway_term_labels(t$Term_key, t$Term, labs),
    # «1; 8» in Spanish, where «1, 8» reads as the number 1,8.
    # Welch-James has approximate denominator df: one decimal.
    Df        = paste0(t$Df, list_sep(lang),
                       ifelse(t$Df_res == round(t$Df_res),
                              num_fmt(t$Df_res, 0, lang), num_fmt(t$Df_res, 1, lang))),
    F_value   = num_fmt(t$F_value, 2, lang),
    p         = p_fmt(t$P_value, lang = lang),
    p_adj     = p_fmt(t$P_adj, lang = lang),
    Type      = tr_vec(paste0("tw_", t$Test_type), lang),
    eta2      = est_ci_fmt(t$Partial_eta2, t$PE2_low, t$PE2_high, 3, lang = lang),
    stringsAsFactors = FALSE
  )
  # Partial eta squared comes from the classical sums of squares whatever the
  # test: it is labelled descriptive.
  names(out) <- tr_vec(c("tbl_parameter", "tbl_term", "tbl_df", "tbl_f",
                         "tbl_p", "tbl_padj", "tbl_test_type",
                         "tbl_eta2_descriptive"), lang)
  out
}

#' Estimated cell means of the factorial model.
#'
#' @param source as in table_twoway(): the two factor columns are headed by
#'   their labels.
table_twoway_cells <- function(tw, lang = DEFAULT_LANG, source = NULL) {
  cm <- tw$cell_means
  if (is.null(cm) || !nrow(cm)) return(NULL)
  labs <- twoway_factor_labels(tw, source, lang)
  out <- do.call(rbind, lapply(split_ordered(cm, cm$Parameter), function(x) {
    dg <- auto_digits(x$Mean)
    data.frame(
      Parameter = x$Parameter, A = x$A, B = x$B, n = x$n,
      Mean = est_ci_fmt(x$Mean, x$CI_low, x$CI_high, dg, lang = lang),
      SD = num_fmt(x$SD, dg, lang),
      stringsAsFactors = FALSE)
  }))
  rownames(out) <- NULL
  names(out) <- c(tr("tbl_parameter", lang), labs[1], labs[2],
                  tr("tbl_n", lang),
                  tr("tbl_mean_ci_cell", lang,
                     conf = round(100 * (1 - (tw$alpha %||% 0.05)), 1)),
                  tr("tbl_sd", lang))
  out
}

#' Simple effects and interaction contrasts.
#'
#' @param source as in table_twoway(): the factors are named by their labels,
#'   in the family of each simple effect and in where it was estimated.
table_twoway_contrasts <- function(tw, lang = DEFAULT_LANG, source = NULL) {
  ct <- tw$contrasts
  if (is.null(ct) || !nrow(ct)) return(NULL)
  labs <- twoway_factor_labels(tw, source, lang)
  # Holm, within the response or across its family (NA-5), unless the family
  # is corrected with Bonferroni: then each p says which.
  holm_only <- all((ct$P_adjust_method %||% "holm") %in% c("holm", "none"))
  out <- do.call(rbind, lapply(split_ordered(ct, ct$Parameter), function(x) {
    dg <- auto_digits(c(x$Estimate, x$CI_low, x$CI_high))
    at <- twoway_at_labels(x$At, x$Family, tw, labs)
    p_adj <- p_fmt(x$P_adj, lang = lang)
    if (!holm_only) {
      meth <- x$P_adjust_method
      p_adj <- ifelse(x$Family_size > 1 & !is.na(x$P_adj),
                      paste0(p_adj, " (", adjust_label(meth, lang), ")"), p_adj)
    }
    data.frame(
      Parameter = x$Parameter,
      Family    = vapply(x$Family, function(f) {
        tr(paste0("twc_", f), lang,
           factor = switch(f, simple_A = labs[1], simple_B = labs[2], ""))
      }, character(1), USE.NAMES = FALSE),
      At        = ifelse(nzchar(at), at, "-"),
      Contrast  = x$Contrast,
      Estimate  = est_ci_fmt(x$Estimate, x$CI_low, x$CI_high, dg, lang = lang),
      t         = num_fmt(x$t, 2, lang),
      df        = num_fmt(x$df, 1, lang),
      p_adj     = p_adj,
      m         = x$Family_size,
      stringsAsFactors = FALSE)
  }))
  rownames(out) <- NULL
  names(out) <- tr_vec(c("tbl_parameter", "tbl_contrast_family", "tbl_at",
                         "tbl_comparison", "tbl_estimate_ci_bonf", "tbl_t", "tbl_df",
                         if (holm_only) "tbl_padj_holm" else "tbl_padj",
                         "tbl_family_size"), lang)
  out
}

#' Diagnostics of the factorial model, ready to print.
table_twoway_assumptions <- function(tw, lang = DEFAULT_LANG) {
  a <- tw$assumptions
  if (is.null(a) || !nrow(a)) return(NULL)
  out <- data.frame(
    Parameter = a$Parameter,
    Shapiro   = p_fmt(a$Shapiro_p, lang = lang),
    Levene    = p_fmt(a$Levene_p, lang = lang),
    VarRatio  = num_fmt(a$Var_ratio, 2, lang),
    Type      = tr_vec(paste0("tw_", a$Test_type), lang),
    stringsAsFactors = FALSE
  )
  names(out) <- tr_vec(c("tbl_parameter", "tbl_shapiro_res", "tbl_levene",
                         "tbl_var_ratio", "tbl_test_type"), lang)
  out
}

#' Sensitivity table: every contrast under every scenario.
table_sensitivity <- function(sens, lang = DEFAULT_LANG) {
  s <- sens$long
  if (is.null(s) || !nrow(s)) return(NULL)
  out <- do.call(rbind, lapply(split_ordered(s, s$Parameter), function(x) {
    dg <- auto_digits(c(x$Estimate, x$CI_low, x$CI_high))
    esd <- es_digits(x$ES_type)
    data.frame(
      Parameter = x$Parameter,
      Contrast  = x$Contrast,
      Scenario  = tr_vec(paste0("scen_", x$Scenario), lang),
      n         = x$N,
      Excluded  = pct_fmt(x$Pct_excluded, 1, lang),
      Type      = tr_vec(paste0("est_", x$Est_type), lang),
      Estimate  = est_ci_fmt(x$Estimate, x$CI_low, x$CI_high, dg, lang = lang),
      p         = p_fmt(x$P, lang = lang),
      Effect    = ifelse(is.na(x$ES_type), "-",
                         paste0(tr_vec(paste0("es_", x$ES_type), lang), " = ",
                                est_ci_fmt(x$Effect_size, x$ES_low, x$ES_high,
                                           esd, lang = lang))),
      Width     = num_fmt(x$Width_ratio, 2, lang),
      Status    = tr_vec(x$Status, lang),
      stringsAsFactors = FALSE)
  }))
  rownames(out) <- NULL
  names(out) <- tr_vec(c("tbl_parameter", "tbl_comparison", "tbl_scenario",
                         "tbl_n", "tbl_pct_excluded", "tbl_est_type",
                         "tbl_estimate_ci", "tbl_p", "tbl_effect_ci",
                         "tbl_width_ratio", "tbl_status"), lang)
  out
}

#' One classification per response variable, ready to print.
table_sens_summary <- function(sens, lang = DEFAULT_LANG) {
  a <- sens$summary
  if (is.null(a) || !nrow(a)) return(NULL)
  out <- data.frame(
    Parameter = a$Parameter,
    Scenarios = a$Scenarios,
    Status    = tr_vec(a$Status, lang),
    Reversed  = a$N_reversed,
    Shifted   = a$N_shifted,
    Excluded  = pct_fmt(a$Max_excluded, 1, lang),
    Retention = ifelse(a$Retention_flag, tr("lbl_yes", lang),
                       tr("lbl_no", lang)),
    stringsAsFactors = FALSE
  )
  names(out) <- tr_vec(c("tbl_parameter", "tbl_n_scenarios", "tbl_status",
                         "tbl_n_reversed", "tbl_n_shifted", "tbl_max_excluded",
                         "tbl_retention_flag"), lang)
  out
}

#' Column profile of the loaded file, ready to print.
table_columns <- function(profile, lang = DEFAULT_LANG) {
  if (is.null(profile) || !nrow(profile)) return(NULL)
  out <- data.frame(
    Column   = profile$Column,
    Type     = tr_vec(profile$Type, lang),
    Valid    = profile$N_valid,
    Missing  = profile$N_missing,
    Pct      = num_fmt(profile$Pct_missing, 1, lang),
    Unique   = profile$N_unique,
    Usable   = ifelse(profile$Usable_as_group, tr("lbl_yes", lang),
                      tr("lbl_no", lang)),
    stringsAsFactors = FALSE
  )
  names(out) <- tr_vec(c("tbl_column", "tbl_type", "tbl_valid", "tbl_missing",
                         "tbl_pctmissing", "tbl_unique", "tbl_usable_group"),
                       lang)
  out
}

#' Filter preview, ready to print.
table_filter_preview <- function(cmp, by, lang = DEFAULT_LANG) {
  if (is.null(cmp) || !nrow(cmp)) return(NULL)
  out <- cmp
  nm <- names(out)
  nm[nm == "n_none"] <- tr("filt_none_short", lang)
  nm[nm == "n_diff"] <- "diff"
  nm[nm == "n_tail"] <- "tail"
  nm[nm == "n_mad"]  <- "MAD"
  nm[nm == "n_periods"] <- tr("filt_periods_short", lang)
  nm[nm == "n_bt"] <- "BioTracker"
  nm[nm == "n_top"] <- tr("filt_top_short", lang)
  names(out) <- nm
  out
}

#' The active exclusion rules, ready to print.
#'
#' @param counts how many rows each rule matches on its own; they can add up to
#'   more than the total removed, because two rules may hit the same row.
table_rules <- function(rules, counts = NULL, lang = DEFAULT_LANG) {
  if (!length(rules)) return(NULL)
  out <- data.frame(
    Rule = vapply(rules, rule_text, character(1), lang = lang),
    stringsAsFactors = FALSE
  )
  if (!is.null(counts) && length(counts) == nrow(out)) {
    out$Rows <- as.integer(counts)
  }
  names(out) <- tr_vec(c("clean_rule_lead",
                         if (!is.null(out$Rows)) "clean_rule_rows"), lang)
  out
}

#' Summary of the filter that was actually applied, ready to print.
table_filter_summary <- function(summary_tab, lang = DEFAULT_LANG) {
  if (is.null(summary_tab) || !nrow(summary_tab)) return(NULL)
  out <- summary_tab
  names(out)[names(out) == "n_before"]  <- tr("tbl_nbefore", lang)
  names(out)[names(out) == "n_after"]   <- tr("tbl_nafter", lang)
  names(out)[names(out) == "n_removed"] <- tr("tbl_nremoved", lang)
  out
}

#' Render a list of notes as sentences, one per distinct message.
#'
#' The same note is usually raised for several response variables at once (an
#' unbalanced design concerns all of them). Printing it once per variable buries
#' the notes that matter, so identical messages are merged and the variables
#' they came from are listed after the sentence.
#'
#' @param source what the labels of the responses are read from
#'   (column_label()); NULL keeps the column names. The responses a note
#'   lists in its text (its "vars" argument) are relabelled too.
notes_as_text <- function(notes, lang = DEFAULT_LANG, source = NULL) {
  notes <- Filter(Negate(is.null), notes)
  if (!length(notes)) return(character(0))

  bodies <- vapply(notes, function(n) {
    args <- n$args
    vars <- args[["vars", exact = TRUE]]
    if (!is.null(source) && length(vars) == 1 && !is.na(vars)) {
      v <- strsplit(as.character(vars), ", ", fixed = TRUE)[[1]]
      args[["vars"]] <- paste(column_label(source, v, lang), collapse = ", ")
    }
    do.call(tr, c(list(n$key, lang), args))
  }, character(1))
  params <- vapply(notes, function(n) n$parameter %||% "", character(1))
  if (!is.null(source) && any(nzchar(params))) {
    params[nzchar(params)] <- column_label(source, params[nzchar(params)], lang)
  }

  out <- vapply(unique(bodies), function(b) {
    who <- unique(params[bodies == b & nzchar(params)])
    if (length(who)) paste0(b, " (", paste(who, collapse = ", "), ")") else b
  }, character(1), USE.NAMES = FALSE)

  out
}

#' Render a list of validation issues as a character vector, keeping the level.
#'
#' @param source what the labels of the columns are read from (the manifest,
#'   the analysis state; column_label()): "En BMP neto, ..." rather than "En
#'   bmp_net, ...". NULL keeps the column names.
issues_as_df <- function(issues, lang = DEFAULT_LANG, source = NULL) {
  if (!length(issues)) {
    return(data.frame(level = character(0), text = character(0),
                      stringsAsFactors = FALSE))
  }
  issues <- relabel_issues(issues, source, lang)
  data.frame(
    level = vapply(issues, function(i) i$level, character(1)),
    text  = vapply(issues, function(i) issue_text(i, lang), character(1)),
    stringsAsFactors = FALSE
  )
}

#' Name every response of a results table by its label and unit.
#'
#' When the data come from an Excel for Numora, the Variable column reads
#' "BMP (NmL CH4/g SV)" with the label and unit of its variables sheet
#' (column_axis_label()). Any other file has neither labels nor units, and a table without a Variable column is not a results table:
#' both come back unchanged. Only the printed copy changes: the state, the
#' provenance and the JSON record keep the column names.
#'
#' @param tab a table built by one of the table_*() functions.
#' @param source anything column_label() and response_unit() read: the
#'   analysis state, its provenance or the manifest.
#' @param pretty write the unit for reading (pretty_unit()): only for a table
#'   shown as a page (the screen, the HTML report), never for a file.
with_response_units <- function(tab, source, lang = DEFAULT_LANG,
                                pretty = FALSE) {
  col <- tr("tbl_parameter", lang)
  if (!is.data.frame(tab) || !col %in% names(tab)) return(tab)
  tab[[col]] <- column_axis_label(source, tab[[col]], lang, pretty = pretty)
  tab
}

## ---------------------------------------------------------------------------
## Readable names of the columns (warnings, selectors, figures, cards, tables)
## ---------------------------------------------------------------------------

#' The origin block of an Excel for Numora behind rv$manifest, an analysis
#' state, a provenance record or the block itself; NULL for any other file.
label_source_block <- function(x) {
  if (is.null(x) || !is.list(x)) return(NULL)
  pick <- function(obj, key) if (is.list(obj)) obj[[key, exact = TRUE]]
  pick(pick(x, "numora"), "source") %||%
    pick(pick(x, "provenance"), "source") %||%
    pick(x, "source") %||%
    (if (!is.null(pick(x, "responses")) && !is.null(pick(x, "factors"))) x)
}

#' Readable label of one or more columns, in the language of the interface: a
#' response of an Excel for Numora reads as its label (from its variables
#' sheet); any other column, and every column of any other file, as its name.
#'
#' @param x rv$manifest, an analysis state, its provenance or the origin
#'   block; NULL for any other file.
#' @param col one or more column names.
column_label <- function(x, col, lang = DEFAULT_LANG) {
  response_label(x, as.character(col), lang)
}

#' Readable label of a column followed by its unit, when it has one: the name
#' of an axis or of a card ("BMP neto (NmL CH4 g VS-1)").
#'
#' @param pretty write the unit for reading ("NmL CH₄ g VS⁻¹", pretty_unit()):
#'   for the cards and the tables of a page. Figures and files keep the plain
#'   unit (see pretty_unit()).
column_axis_label <- function(x, col, lang = DEFAULT_LANG, pretty = FALSE) {
  unit <- response_unit(x, col)
  if (isTRUE(pretty)) unit <- pretty_unit(unit)
  with_unit(column_label(x, col, lang), unit)
}

#' Issues whose column (the `col` argument) is named by its readable label,
#' for display. The issues themselves keep the column names.
relabel_issues <- function(issues, source, lang = DEFAULT_LANG) {
  if (is.null(source) || !length(issues)) return(issues)
  lapply(issues, function(i) {
    # [[ ]] with exact matching: `$col` would also find an argument "cols".
    col <- if (is.list(i$args)) i$args[["col", exact = TRUE]]
    if (is.character(col) && length(col) == 1 && !is.na(col) && nzchar(col)) {
      i$args[["col"]] <- column_label(source, col, lang)
    }
    i
  })
}

#' Every printable table of a finished analysis, as a named list.
#'
#' Used by the export module (the CSV and Excel files), so that they offer
#' exactly the tables of the screen and the reports: every response named by
#' its label and unit (with_response_units), every factor by its label. The
#' units stay plain, as a file needs them.
all_tables <- function(state, lang = DEFAULT_LANG) {
  out <- list()
  mag <- isTRUE(state$options$show_magnitude)
  # the designs, from the registry of results (results_registry.R), in the
  # order of the report
  out <- c(out, results_tables(state, lang, "design"))
  ow <- state$oneway
  if (!is.null(ow)) {
    out[[tr("res_desc", lang)]]    <- table_desc(ow, lang, source = state)
    out[[tr("res_validation", lang)]] <- table_validation(state, lang)
    out[[tr("res_global", lang)]]  <- table_global(ow, lang, mag)
    out[[tr("res_why", lang)]]     <- table_rationale(ow, lang)
    out[[tr("res_confidence", lang)]] <- table_confidence(ow, lang)
    out[[tr("res_diag", lang)]]    <- table_diagnostics(ow, lang)
    out[[tr("res_robust", lang)]]  <- table_robust(ow, lang)
    out[[tr("res_posthoc", lang)]] <- table_posthoc(ow, lang, mag)
    out[[tr("res_control", lang)]] <- table_control(ow, lang)
    out[[tr("res_planning", lang)]] <- table_planning(ow, lang)
  }
  if (!is.null(state$independence)) {
    out[[tr("res_indep", lang)]] <- table_independence(state$independence, lang,
                                                       source = state)
  }
  tw <- state$twoway
  if (!is.null(tw) && !is.null(tw$table)) {
    out[[tr("res_twoway", lang)]] <- table_twoway(tw, lang, source = state)
    out[[tr("res_tw_cells", lang)]] <- table_twoway_cells(tw, lang, source = state)
    out[[tr("res_tw_contrasts", lang)]] <-
      table_twoway_contrasts(tw, lang, source = state)
    out[[paste(tr("res_twoway", lang), "-", tr("res_diag", lang))]] <-
      table_twoway_assumptions(tw, lang)
  }
  if (!is.null(state$sensitivity) && !is.null(state$sensitivity$long)) {
    out[[tr("res_sens", lang)]] <- table_sensitivity(state$sensitivity, lang)
    out[[paste(tr("res_sens", lang), "-", tr("tbl_status", lang))]] <-
      table_sens_summary(state$sensitivity, lang)
  }
  if (!is.null(state$filter_summary)) {
    out[[tr("clean_summary", lang)]] <-
      table_filter_summary(state$filter_summary, lang)
  }
  if (length(state$exclusions$rules %||% list())) {
    out[[tr("clean_rules", lang)]] <-
      table_rules(state$exclusions$rules, lang = lang)
  }
  out <- c(out, t3_tables(state, lang))  # Tanda 3 (N20, N21)
  ## --- Tanda 5: the complementary analyses and the edited cells (results_registry.R) ---
  out <- c(out, results_tables(state, lang, "complement"))
  if (!is.null(state$provenance)) {
    out[[tr("res_provenance", lang)]] <- provenance_table(state$provenance, lang)
  }
  lapply(Filter(Negate(is.null), out), with_response_units, state, lang)
}

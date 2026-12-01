## ---------------------------------------------------------------------------
## stats_tanda5.R -- the complementary analyses of Tanda 5, attached to every
## result. (UTF-8)
##
## run_analysis() (pipeline.R) runs the analysis of the design and then hands
## its result to t5_attach(), which adds, when the analyst asked for them in
## step 4 ("Complementary analyses"):
##
##   agreement  Bland-Altman of two responses (stats_agreement.R)
##   partial    partial correlation of the responses, holding others fixed
##   friedman   Friedman for repeated measures or blocks (stats_friedman.R)
##   rank2      ART and ATS for two factors (stats_friedman.R)
##   bayes      default Bayes factors beside the t tests (stats_bayes.R)
##   edits      the cells edited in step 1 (mod_editor.R), always
##
## None of them changes the results of the design: they are read beside them,
## and the analysis without them gives exactly what it gave before.
## ---------------------------------------------------------------------------

#' The options of the complementary analyses, completed with the defaults.
#'
#'   agree, agree_a, agree_b, agree_scale   Bland-Altman of agree_a against
#'                                          agree_b ("diff", "log", "pct")
#'   pcor, pcor_controls                    partial correlation
#'   np, np_posthoc                         Friedman ("conover", "wilcoxon"),
#'                                          ART and ATS
#'   bayes, bayes_r                         Bayes factors, prior scale
t5_options <- function(o = NULL) {
  d <- list(agree = FALSE, agree_a = NULL, agree_b = NULL, agree_scale = "diff",
            pcor = FALSE, pcor_controls = character(0),
            np = FALSE, np_posthoc = "conover",
            bayes = FALSE, bayes_r = BF_R_T)
  if (is.null(o)) return(d)
  utils::modifyList(d, o[intersect(names(o), names(d))])
}

#' Whether any complementary analysis was asked for.
t5_any <- function(o) {
  isTRUE(o$agree) || isTRUE(o$pcor) || isTRUE(o$np) || isTRUE(o$bayes)
}

#' The cells edited in Numora (mod_editor.R), carried by the loaded data as an
#' attribute: data.frame(Row, Column, Before, After, Reason, Time), or NULL.
data_edits_of <- function(df) {
  if (is.null(df)) return(NULL)
  e <- attr(df, "numora_edits", exact = TRUE)
  if (is.null(e) || !nrow(e)) NULL else e
}

#' Add the complementary analyses to a finished result.
#'
#' @param state the result of run_analysis_core().
#' @param data,vars,options,raw the arguments run_analysis() received.
#' @return the state with `tanda5` (a list with the analyses run and the
#'   options) and its issues added; the provenance records the options and the
#'   edited cells.
t5_attach <- function(state, data, vars, options, raw = data) {
  o <- t5_options(options$t5)
  edits <- data_edits_of(raw) %||% data_edits_of(data)
  if (!is.null(edits)) {
    state$provenance$data_edits <- edits
    state$tanda5 <- list(edits = edits, options = o)
  }
  if (!t5_any(o)) return(state)
  v <- vars
  alpha <- options$alpha %||% 0.05
  conf <- 1 - alpha
  rows <- if (isTRUE(v$id_fill)) with_id_fill(data, v, raw) else data
  out <- list(options = o, edits = edits)
  iss <- list()
  design <- if (!is.null(state$reactor)) "reactor" else if (!is.null(state$paired)) "paired"
    else if (!is.null(state$curves)) "curves" else if (!is.null(state$dose)) "dose"
    else if (!is.null(state$block)) "block" else "groups"
  out$design <- design

  ## --- Bland-Altman: two responses measured on the same rows ----------------
  if (isTRUE(o$agree)) {
    num <- v$responses
    a <- o$agree_a %||% num[1]; b <- o$agree_b %||% setdiff(num, a)[1]
    if (length(a) == 1 && length(b) == 1 && !is.na(a) && !is.na(b) &&
        a %in% names(rows) && b %in% names(rows) && !identical(a, b)) {
      out$agreement <- agreement_analysis(rows, a, b, id = v$id_col,
                                          scale = o$agree_scale, conf = conf)
      iss <- c(iss, agreement_issues(out$agreement, alpha))
    } else {
      iss <- c(iss, list(issue("warning", "t5_ba_pair")))
    }
  }

  ## --- partial correlation: one row per unit -----------------------------------
  if (isTRUE(o$pcor)) {
    ctrl <- intersect(o$pcor_controls %||% character(0), names(rows))
    vc <- setdiff(v$responses, ctrl)
    if (design %in% c("reactor", "paired", "curves")) {
      iss <- c(iss, list(issue("info", "t5_pcor_design")))
    } else if (!length(ctrl) || length(vc) < 2) {
      iss <- c(iss, list(issue("warning", "t5_pcor_need")))
    } else {
      vv <- v; vv$responses <- union(v$responses, ctrl)
      ud <- tryCatch(prepare_analysis_data(rows, vv, state$unit$decision),
                     error = function(e) NULL)
      lv <- state$validation$levels
      if (!is.null(ud) && length(lv) && identical(state$validation$status, "out") &&
          !is.null(v$group) && v$group %in% names(ud)) {
        ud <- ud[!as.character(ud[[v$group]]) %in% lv, , drop = FALSE]
      }
      if (!is.null(ud)) {
        out$partial <- partial_correlation(ud, vc, ctrl, alpha)
        out$partial_full <- correlation_analysis(ud, vc, alpha)
        if (!is.null(out$partial) && all(is.na(out$partial$Pearson))) {
          iss <- c(iss, list(issue("warning", "t5_pcor_few", n = length(ctrl) + 5)))
        }
      }
    }
  }

  ## --- non-parametric: Friedman, or ART and ATS ---------------------------------
  if (isTRUE(o$np)) {
    sdat <- state$data
    if (identical(design, "paired") && !is.null(v$id_col)) {
      k <- length(unique(stats::na.omit(as.character(sdat[[v$group]]))))
      if (k >= 3) {
        out$friedman <- friedman_analysis(sdat, v$responses, v$group, v$id_col, o$np_posthoc)
        out$friedman$unit_kind <- "unit"
      } else iss <- c(iss, list(issue("info", "t5_np_two")))
    } else if (identical(design, "block")) {
      out$friedman <- friedman_analysis(sdat, v$responses, v$group, v$block, o$np_posthoc)
      out$friedman$unit_kind <- "block"
    } else if (identical(design, "groups") && !is.null(v$factor2) &&
               v$factor2 %in% names(sdat)) {
      out$rank2 <- rank_twoway_analysis(sdat, v$responses, v$group, v$factor2)
    } else {
      iss <- c(iss, list(issue("info", "t5_np_design")))
    }
    for (f in out$friedman$results) {
      if (!identical(f$status, "ok")) {
        iss <- c(iss, list(issue("info", paste0("t5_fr_", f$status), var = f$response,
                                 n = FRIEDMAN_MIN_N)))
      }
    }
    for (f in out$rank2$results) {
      if (!identical(f$status, "ok")) {
        iss <- c(iss, list(issue("info", "t5_r2_cells", var = f$response, n = RANK2_MIN_CELL)))
      }
    }
  }

  ## --- Bayes factors -------------------------------------------------------------
  if (isTRUE(o$bayes)) {
    r <- suppressWarnings(as.numeric(o$bayes_r))
    if (length(r) != 1 || !is.finite(r) || r <= 0) r <- BF_R_T
    sdat <- state$data
    if (identical(design, "paired") && !is.null(v$id_col)) {
      out$bayes <- bayes_paired(sdat, v$responses, v$group, v$id_col, r = r, conf = conf,
                                comparisons = options$comparisons %||% "all",
                                reference = options$reference_level,
                                log = identical(options$paired_scale, "log"))
    } else if (identical(design, "groups") && !is.null(state$oneway)) {
      out$bayes <- bayes_groups(sdat, v$responses, v$group, r = r, conf = conf,
                                comparisons = options$comparisons %||% "all",
                                reference = options$reference_level)
    } else {
      iss <- c(iss, list(issue("info", "t5_bf_design")))
    }
    if (!is.null(out$bayes)) iss <- c(iss, list(issue("info", "t5_bf_beside")))
    # The Bayes factor of two groups uses Student's t (equal variances),
    # beside a Welch analysis that does not assume them (NB-12): said when
    # the variances of a pair differ more than four-fold.
    bp <- out$bayes$pairs
    if (!is.null(bp) && !is.null(bp$Var_ratio) && any(bp$Var_ratio > BF_VAR_RATIO_WARN, na.rm = TRUE)) {
      w <- bp[!is.na(bp$Var_ratio) & bp$Var_ratio > BF_VAR_RATIO_WARN, , drop = FALSE]
      iss <- c(iss, list(issue("warning", "t5_bf_unequal_var",
                               pairs = paste(unique(paste0(w$Response, ": ", w$Level2, " / ", w$Level1)),
                                             collapse = "; "),
                               ratio = BF_VAR_RATIO_WARN)))
    }
  }

  state$tanda5 <- out
  state$issues <- add_issues(state$issues, iss)
  state$provenance$tanda5 <- o
  state
}

## ---------------------------------------------------------------------------
## Sources (references.R cites them in report_procedures()). DOIs checked
## against the Crossref API (https://api.crossref.org/works/<doi>) on
## 02-10-2026.
## ---------------------------------------------------------------------------
register_refs(
  bland1986 = list(apa = "Bland, J. M., & Altman, D. G. (1986). Statistical methods for assessing agreement between two methods of clinical measurement. The Lancet, 327(8476), 307–310.",
                   doi = "10.1016/S0140-6736(86)90837-8"),
  bland1999 = list(apa = "Bland, J. M., & Altman, D. G. (1999). Measuring agreement in method comparison studies. Statistical Methods in Medical Research, 8(2), 135–160.",
                   doi = "10.1177/096228029900800204"),
  bland2007 = list(apa = "Bland, J. M., & Altman, D. G. (2007). Agreement between methods of measurement with multiple observations per individual. Journal of Biopharmaceutical Statistics, 17(4), 571–582.",
                   doi = "10.1080/10543400701329422"),
  carkeet2015 = list(apa = "Carkeet, A. (2015). Exact parametric confidence intervals for Bland-Altman limits of agreement. Optometry and Vision Science, 92(3), e71–e80.",
                     doi = "10.1097/OPX.0000000000000513"),
  zou2013 = list(apa = "Zou, G. Y. (2013). Confidence interval estimation for the Bland–Altman limits of agreement with multiple observations per individual. Statistical Methods in Medical Research, 22(6), 630–642.",
                 doi = "10.1177/0962280211402548"),
  fisher1915 = list(apa = "Fisher, R. A. (1915). Frequency distribution of the values of the correlation coefficient in samples from an indefinitely large population. Biometrika, 10(4), 507–521.",
                    doi = "10.1093/biomet/10.4.507"),
  baba2004 = list(apa = "Baba, K., Shibata, R., & Sibuya, M. (2004). Partial correlation and conditional correlation as measures of conditional independence. Australian & New Zealand Journal of Statistics, 46(4), 657–664.",
                  doi = "10.1111/j.1467-842X.2004.00360.x"),
  friedman1937 = list(apa = "Friedman, M. (1937). The use of ranks to avoid the assumption of normality implicit in the analysis of variance. Journal of the American Statistical Association, 32(200), 675–701.",
                      doi = "10.1080/01621459.1937.10503522"),
  kendall1939 = list(apa = "Kendall, M. G., & Babington Smith, B. (1939). The problem of m rankings. The Annals of Mathematical Statistics, 10(3), 275–287.",
                     doi = "10.1214/aoms/1177732186"),
  conover1981 = list(apa = "Conover, W. J., & Iman, R. L. (1981). Rank transformations as a bridge between parametric and nonparametric statistics. The American Statistician, 35(3), 124–129.",
                     doi = "10.1080/00031305.1981.10479327"),
  pereira2015 = list(apa = "Pereira, D. G., Afonso, A., & Medeiros, F. M. (2015). Overview of Friedman's test and post-hoc analysis. Communications in Statistics - Simulation and Computation, 44(10), 2636–2653.",
                     doi = "10.1080/03610918.2014.931971"),
  wobbrock2011 = list(apa = "Wobbrock, J. O., Findlater, L., Gergle, D., & Higgins, J. J. (2011). The aligned rank transform for nonparametric factorial analyses using only ANOVA procedures. In Proceedings of the SIGCHI Conference on Human Factors in Computing Systems (pp. 143–146). ACM.",
                      doi = "10.1145/1978942.1978963", kind = "chapter"),
  akritas1997 = list(apa = "Akritas, M. G., Arnold, S. F., & Brunner, E. (1997). Nonparametric hypotheses and rank statistics for unbalanced factorial designs. Journal of the American Statistical Association, 92(437), 258–265.",
                     doi = "10.1080/01621459.1997.10473623"),
  brunner1997 = list(apa = "Brunner, E., Dette, H., & Munk, A. (1997). Box-type approximations in nonparametric factorial designs. Journal of the American Statistical Association, 92(440), 1494–1502.",
                     doi = "10.1080/01621459.1997.10473671"),
  rouder2009 = list(apa = "Rouder, J. N., Speckman, P. L., Sun, D., Morey, R. D., & Iverson, G. (2009). Bayesian t tests for accepting and rejecting the null hypothesis. Psychonomic Bulletin & Review, 16(2), 225–237.",
                    doi = "10.3758/PBR.16.2.225"),
  rouder2012 = list(apa = "Rouder, J. N., Morey, R. D., Speckman, P. L., & Province, J. M. (2012). Default Bayes factors for ANOVA designs. Journal of Mathematical Psychology, 56(5), 356–374.",
                    doi = "10.1016/j.jmp.2012.08.001"),
  jeffreys1961 = list(apa = "Jeffreys, H. (1961). Theory of probability (3rd ed.). Oxford University Press.",
                      kind = "book"),
  lee2013 = list(apa = "Lee, M. D., & Wagenmakers, E.-J. (2013). Bayesian cognitive modeling: A practical course. Cambridge University Press.",
                 doi = "10.1017/CBO9781139087759", kind = "book")
)

## ---------------------------------------------------------------------------
## stats_tanda2b.R -- which of the three analyses of the tanda 2b runs, its
## checks and the warnings that travel with its results (to-do N19).
## (UTF-8)
##
## Step 2 can add to the factor (and the second factor):
##
##   * one or more COVARIATES (numeric columns): then either an ANCOVA
##     (stats_ancova.R; the groups compared at the same value of the
##     covariate) or a MULTIPLE REGRESSION (stats_regression.R; the effect of
##     each predictor), as the analyst chooses (vars$lm_kind);
##   * a THIRD FACTOR, with a second one: the three-factor model
##     (stats_multifactor.R).
##
## Either replaces the comparison of independent groups, as a block or a dose
## do (pipeline.R), and neither combines with a block, a dose, the paired or
## the curves analyses, nor with each other: the checks say so instead.
## ---------------------------------------------------------------------------

#' Which analysis of the tanda the selection asks for: "ancova",
#' "regression", "threeway" or NULL.
t2b_kind <- function(v) {
  if (length(v$covariates %||% character(0))) {
    k <- v$lm_kind %||% "ancova"
    return(if (k %in% c("ancova", "regression")) k else "ancova")
  }
  f3 <- v$factor3
  if (!is.null(f3) && length(f3) == 1 && nzchar(f3)) return("threeway")
  NULL
}

#' Whether a selection asks for an analysis of the tanda.
t2b_active <- function(v) !is.null(t2b_kind(v))

#' The checks that do not depend on the data: what the analysis cannot be
#' combined with.
t2b_design_issues <- function(v, action = NULL) {
  kind <- t2b_kind(v)
  if (is.null(kind)) return(list())
  if (length(v$covariates %||% character(0)) && !is.null(v$factor3) &&
      nzchar(v$factor3 %||% "")) {
    return(list(issue("error", "val_t2b_cov_and_f3")))
  }
  if (!is.null(action) && action %in% c("single_unit", "paired", "curves")) {
    return(list(issue("error", "val_t2b_design", kind = kind)))
  }
  if (!is.null(v$block) || isTRUE(v$dose)) {
    return(list(issue("error", "val_t2b_with_block")))
  }
  list()
}

#' Every check of the analysis of the tanda on the data that will be
#' analysed (list() when the selection asks for none).
validate_t2b <- function(df, v, action = NULL) {
  kind <- t2b_kind(v)
  if (is.null(kind) || is.null(df)) return(list())
  out <- t2b_design_issues(v, action)
  if (has_errors(out)) return(out)
  if (identical(kind, "threeway")) {
    return(validate_threeway(df, v$responses, v$group, v$factor2, v$factor3))
  }
  used <- c(v$responses, v$group, v$factor2, v$id_col)
  for (cv in v$covariates) {
    out <- c(out, t2b_covariate_issues(df, cv, used))
    used <- c(used, cv)
  }
  if (has_errors(out)) return(out)
  A <- as_ordered_factor(df[[v$group]])
  B <- if (!is.null(v$factor2)) as_ordered_factor(df[[v$factor2]])
  X <- lapply(v$covariates, function(cv) as_numeric_response(df[[cv]]))
  for (r in v$responses) {
    y <- as_numeric_response(df[[r]])
    ok <- !is.na(y) & !is.na(A) & Reduce(`&`, lapply(X, function(x) !is.na(x)))
    if (!is.null(B)) ok <- ok & !is.na(B)
    a <- droplevels(A[ok])
    if (identical(kind, "ancova")) {
      if (nlevels(a) < 2 || min(table(a)) < ANCOVA_MIN_PER_GROUP) {
        out <- c(out, list(issue("error", "val_anc_group_small", col = r,
                                 n = ANCOVA_MIN_PER_GROUP)))
        next
      }
      k <- nlevels(a) + length(X)
      if (!is.null(B)) {
        b <- droplevels(B[ok])
        if (nlevels(b) < 2 || any(table(a, b) == 0)) {
          out <- c(out, list(issue("error", "val_t2b_empty_cell", col = r)))
          next
        }
        k <- nlevels(a) * nlevels(b) + length(X)
      }
    } else {
      k <- 1 + length(X)
      if (isTRUE(v$reg_factors)) {
        k <- k + nlevels(a) - 1
        if (!is.null(B)) k <- k + nlevels(droplevels(B[ok])) - 1
      }
    }
    df_res <- sum(ok) - k
    if (df_res < 1) {
      out <- c(out, list(issue("error", "val_t2b_no_df", col = r, n = sum(ok), npar = k)))
    } else if (identical(kind, "regression") && df_res < REG_MIN_DF) {
      out <- c(out, list(issue("warning", "val_reg_few_df", col = r, n = df_res)))
    }
  }
  out
}

#' The values of the covariate typed by the analyst ("10; 12,5; 15"), as
#' numbers; numeric(0) when empty.
t2b_parse_at <- function(txt) {
  if (is.null(txt) || !nzchar(trimws(txt))) return(numeric(0))
  parts <- unlist(strsplit(txt, "[;[:space:]]+"))
  parts <- parts[nzchar(parts)]
  x <- suppressWarnings(as.numeric(sub(",", ".", parts, fixed = TRUE)))
  x[is.finite(x)]
}

#' Run the analysis of the tanda the selection asks for.
#'
#' @param data the analysed units; v the selection; options from
#'   analysis_options() (options$t2b: at, standardize).
t2b_analysis <- function(data, v, options, roles, adjust) {
  kind <- t2b_kind(v)
  o <- options$t2b %||% list()
  switch(kind,
    ancova = ancova_analysis(data, v$responses, v$group, v$covariates,
                             factor2 = v$factor2, alpha = options$alpha,
                             roles = roles, adjust = adjust,
                             comparisons = options$comparisons %||% "all",
                             reference = options$reference_level,
                             at = o$at),
    regression = regression_analysis(data, v$responses, v$covariates,
                                     factors = if (isTRUE(v$reg_factors)) c(v$group, v$factor2),
                                     alpha = options$alpha, roles = roles,
                                     adjust = adjust,
                                     standardize = isTRUE(o$standardize)),
    threeway = threeway_anova(data, v$responses, c(v$group, v$factor2, v$factor3),
                              alpha = options$alpha, roles = roles, adjust = adjust,
                              reference = options$reference_level))
}

#' The warnings that travel with the results.
t2b_issues <- function(x) {
  if (is.null(x)) return(list())
  alpha <- x$alpha %||% 0.05
  out <- list()
  add <- function(...) out[[length(out) + 1]] <<- issue(...)
  sig2 <- function(p) format(signif(p, 2))
  for (r in x$responses) {
    st <- x$results[[r]]$status
    if (!identical(st, "ok")) add("warning", "val_t2b_no_fit", var = r, why = st)
  }
  dg <- x$diag
  if (!is.null(dg)) for (i in seq_len(nrow(dg))) {
    if (isTRUE(dg$Cook_max[i] > 1)) {
      add("warning", "t2b_influential", var = dg$Parameter[i], row = dg$Cook_row[i],
          cook = sig2(dg$Cook_max[i]))
    }
  }
  if (identical(x$kind, "ancova")) {
    pa <- x$parallel
    for (i in seq_len(NROW(pa))) {
      if (isTRUE(pa$P_value[i] < alpha)) {
        add("warning", if (length(x$covariates) == 1) "t2b_anc_nonparallel"
                       else "t2b_anc_nonparallel_multi",
            var = pa$Parameter[i], p = sig2(pa$P_value[i]))
      }
    }
    bl <- x$balance
    for (i in seq_len(NROW(bl))) {
      if (isTRUE(bl$P_value[i] < alpha)) {
        add("warning", "t2b_anc_cov_imbalance", var = bl$Parameter[i],
            cov = bl$Covariate[i], p = sig2(bl$P_value[i]))
      }
      if (nzchar(bl$Outside[i] %||% "")) {
        add("warning", "t2b_anc_extrapolation", var = bl$Parameter[i],
            cov = bl$Covariate[i], levels = bl$Outside[i])
      }
    }
    if (!is.null(dg)) for (i in seq_len(nrow(dg))) {
      if (isTRUE(dg$Levene_p[i] < alpha) || isTRUE(dg$Var_ratio[i] > T2B_VAR_RATIO_WARN)) {
        # the robust tests (HC2) allow it; the classical F, used only when they
        # are not defined, does not
        robust <- isTRUE(x$model$Robust[match(dg$Parameter[i], x$model$Parameter)])
        if (robust) add("info", "t2b_anc_hetero_robust", var = dg$Parameter[i])
        else add("warning", "t2b_anc_hetero", var = dg$Parameter[i])
      }
    }
  }
  if (identical(x$kind, "regression")) {
    tm <- x$terms
    for (r in unique(tm$Parameter)) {
      t <- tm[tm$Parameter == r & is.finite(tm$VIF), , drop = FALSE]
      strong <- t$Term[t$VIF > VIF_STRONG]
      mid <- t$Term[t$VIF > VIF_WARN & t$VIF <= VIF_STRONG]
      if (length(strong)) add("warning", "t2b_reg_vif_strong", var = r,
                              terms = paste(strong, collapse = ", "))
      if (length(mid)) add("warning", "t2b_reg_vif", var = r,
                           terms = paste(mid, collapse = ", "))
    }
    if (!is.null(dg)) for (i in seq_len(nrow(dg))) {
      if (isTRUE(dg$NCV_p[i] < alpha)) add("warning", "t2b_reg_hetero", var = dg$Parameter[i])
    }
  }
  if (identical(x$kind, "threeway")) {
    tb <- x$table
    for (r in x$responses) {
      t <- tb[tb$Parameter == r, , drop = FALSE]
      if (!nrow(t)) next
      if (t$Test_reason[1] %in% c("thin_cell", "pairs", "wj_unavailable")) {
        add("info", paste0("t3_classical_", t$Test_reason[1]), var = r)
      }
      inter <- t$Term[grepl(":", t$Term_key) & t$P_value < alpha]
      if (length(inter)) add("info", "t3_interaction_marginal", var = r,
                             terms = paste(inter, collapse = "; "))
    }
  }
  out
}

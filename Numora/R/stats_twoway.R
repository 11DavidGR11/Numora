## ---------------------------------------------------------------------------
## stats_twoway.R -- factorial analysis of two crossed factors.
##
## One model, y ~ A * B, uses every observation at once and answers three
## questions: a main effect of A, a main effect of B, and an INTERACTION -- does
## the effect of A depend on the level of B?
##
##  * The three tests (main effects and interaction) are WELCH-JAMES tests
##    (Johansen, 1980; Keselman, Wilcox & Lix, 2003): Wald tests of linear
##    hypotheses about the cell means, each cell with its own variance, with
##    Johansen's correction and approximate degrees of freedom. They are the
##    factorial counterpart of the one-way Welch test -- with one factor the
##    statistic IS Welch's F, and a one-degree-of-freedom term is the Welch
##    t-test of its contrast. The hypotheses are about the unweighted cell means
##    (sum-to-zero contrasts, what "type III" tests in a saturated model).
##    Numora 2.3.0 used type-II tests with HC3 errors (car): the simulation of
##    Developer/Numora/tests/simulation/n2/ showed up to 17-19 % false positives
##    for the main effects with 3 units per cell; Welch-James stays at or below
##    5 % in every design tested, also with a cell three times as variable.
##  * The CLASSICAL type-III F (car::Anova, sum-to-zero contrasts: the same
##    hypotheses about the unweighted cell means; type II up to Numora 1.2,
##    NA-15), which assumes equal variances, is
##    used instead, and the table and the methods say so, when Welch-James is
##    not available: a cell with a single observation (no variance of its own),
##    or a cell variance of zero that leaves the statistic undefined; and when
##    no cell has more than 2 units. With every cell of 2, each variance rests
##    on one degree of freedom and Welch-James becomes so conservative (1-2 %
##    false positives) that it detects almost nothing (interaction power 4 %
##    against 12 % for the classical F in the simulation); the classical F
##    keeps 5 % with equal variances, which 2 units per cell cannot check -- a
##    note says it.
##  * The model is then DECOMPOSED rather than abandoned: the cell means
##    (estimated marginal means of the saturated model), the simple effects of
##    each factor at every level of the other, and the interaction contrasts --
##    each a difference of differences for one 2 x 2 sub-table. Each is reported
##    as an estimate with a confidence interval and an adjusted p-value, Holm
##    within each family of contrasts, with Bonferroni intervals (the
##    conservative interval compatible with Holm).
##
## Contrasts use Welch-type standard errors built from the variances of the
## cells involved, with Satterthwaite degrees of freedom -- so a noisy cell does
## not borrow precision from a quiet one. If a cell in a contrast has a single
## observation, the model's pooled residual variance is used for that contrast.
##
## Two figures are DESCRIPTIVE and labelled as such: the partial eta squared
## (from the classical sums of squares, while the tests are Welch-James) and
## the interval of each cell mean, which is not adjusted for the number of
## cells.
## ---------------------------------------------------------------------------

#' Welch-James test of the linear hypothesis C mu = 0 about cell means.
#'
#' T = (C m)' (C S C')^-1 (C m), with S = diag(v / n); T / c is referred to an
#' F(r, df2) distribution, with r = rank(C), c = r + 2A - 6A / (r + 2),
#' df2 = r (r + 2) / (3A) and A = sum_k M_kk^2 / (n_k - 1), where
#' M = S C' (C S C')^-1 C (Johansen, 1980; Lix & Keselman, 1995; the
#' two traces of their A are both M_kk^2 because S is diagonal).
#'
#' @param m,v,n cell means, variances and sizes (every n >= 2).
#' @param C hypothesis matrix, one row per contrast, one column per cell.
#' @return list(F, df1, df2, p); NA values when the statistic is undefined.
welch_james_test <- function(m, v, n, C) {
  na <- list(F = NA_real_, df1 = nrow(C), df2 = NA_real_, p = NA_real_)
  m <- as.numeric(m); S <- as.numeric(v) / n
  if (any(n < 2) || any(!is.finite(S))) return(na)
  r <- nrow(C)
  CSC <- C %*% (S * t(C))
  inv <- tryCatch(solve(CSC), error = function(e) NULL)
  if (is.null(inv)) return(na)
  est <- C %*% m
  stat <- drop(crossprod(est, inv %*% est))
  M <- (S * t(C)) %*% inv %*% C
  A <- sum(diag(M)^2 / (n - 1))
  if (!is.finite(stat) || !is.finite(A) || A <= 0) return(na)
  cc <- r + 2 * A - 6 * A / (r + 2)
  df2 <- r * (r + 2) / (3 * A)
  f <- stat / cc
  list(F = f, df1 = r, df2 = df2, p = stats::pf(f, r, df2, lower.tail = FALSE))
}

#' Hypothesis matrices of the two main effects and the interaction, for cells
#' ordered as expand.grid(A, B) (A varies fastest): sum-to-zero contrasts
#' over the unweighted cell means.
twoway_hypotheses <- function(a, b) {
  ca <- cbind(diag(a - 1), -1)
  cb <- cbind(diag(b - 1), -1)
  list(A = kronecker(matrix(1, 1, b), ca),
       B = kronecker(cb, matrix(1, 1, a)),
       `A:B` = kronecker(cb, ca))
}

#' The Welch-James tests of a factorial data set from its cell statistics
#' (grid as built in two_way_anova()). NULL when any term is undefined.
twoway_welch_james <- function(grid, a, b) {
  H <- twoway_hypotheses(a, b)
  res <- lapply(H, function(C) welch_james_test(grid$mean, grid$var, grid$n, C))
  if (any(!vapply(res, function(x) is.finite(x$p), logical(1)))) return(NULL)
  data.frame(Term = names(H),
             F = vapply(res, `[[`, numeric(1), "F"),
             df1 = vapply(res, `[[`, numeric(1), "df1"),
             df2 = vapply(res, `[[`, numeric(1), "df2"),
             p = vapply(res, `[[`, numeric(1), "p"),
             row.names = names(H), stringsAsFactors = FALSE)
}

#' One linear contrast of cell means.
#'
#' @param coef named numeric vector of coefficients over cells ("a | b").
#' @param cs cell statistics: data frame with key, n, mean, var.
#' @param mse residual mean square and df_res of the full model (fallback).
cell_contrast <- function(coef, cs, mse, df_res, conf) {
  i <- match(names(coef), cs$key)
  n <- cs$n[i]; m <- cs$mean[i]; v <- cs$var[i]
  est <- sum(coef * m)
  if (all(n >= 2) && all(is.finite(v))) {
    terms <- coef^2 * v / n
    se <- sqrt(sum(terms))
    df <- sum(terms)^2 / sum(terms^2 / (n - 1))
    type <- "welch"
  } else {
    se <- sqrt(mse * sum(coef^2 / n))
    df <- df_res
    type <- "pooled"
  }
  if (!is.finite(se) || se <= 0) {
    return(data.frame(Estimate = est, SE = NA_real_, df = NA_real_,
                      t = NA_real_, P_value = NA_real_, CI_low = NA_real_,
                      CI_high = NA_real_, SE_type = type))
  }
  q <- stats::qt(1 - (1 - conf) / 2, df)
  tt <- est / se
  data.frame(Estimate = est, SE = se, df = df, t = tt,
             P_value = 2 * stats::pt(-abs(tt), df),
             CI_low = est - q * se, CI_high = est + q * se, SE_type = type)
}

#' Simple effects and interaction contrasts of one factorial data set.
twoway_contrasts <- function(d, cs, mse, df_res, factor1, factor2, alpha) {
  la <- levels(d$A); lb <- levels(d$B)
  key <- function(a, b) paste(a, b, sep = " | ")
  out <- list()

  add_family <- function(fam, specs) {
    if (!length(specs)) return(NULL)
    m <- length(specs)
    conf_b <- 1 - alpha / m
    rows <- lapply(specs, function(s) {
      cbind(data.frame(Family = fam, At = s$at, Contrast = s$label,
                       stringsAsFactors = FALSE),
            cell_contrast(s$coef, cs, mse, df_res, conf_b))
    })
    res <- do.call(rbind, rows)
    # a contrast without p (cells without spread) still counts in m
    res$P_adj <- stats::p.adjust(res$P_value, method = "holm", n = m)
    res$Family_size <- m
    res
  }

  # Effect of A at each level of B.
  specs <- list()
  for (b in lb) for (p in seq_len(ncol(level_pairs(la)))) {
    pr <- level_pairs(la)[, p]
    specs[[length(specs) + 1]] <- list(
      at = paste(factor2, "=", b), label = contrast_label(pr[1], pr[2]),
      coef = stats::setNames(c(1, -1), c(key(pr[2], b), key(pr[1], b))))
  }
  out$simple_A <- add_family("simple_A", specs)

  # Effect of B at each level of A.
  specs <- list()
  for (a in la) for (p in seq_len(ncol(level_pairs(lb)))) {
    pr <- level_pairs(lb)[, p]
    specs[[length(specs) + 1]] <- list(
      at = paste(factor1, "=", a), label = contrast_label(pr[1], pr[2]),
      coef = stats::setNames(c(1, -1), c(key(a, pr[2]), key(a, pr[1]))))
  }
  out$simple_B <- add_family("simple_B", specs)

  # Interaction contrasts: how the A difference changes between two B levels.
  specs <- list()
  pa <- level_pairs(la); pb <- level_pairs(lb)
  for (i in seq_len(ncol(pa))) for (j in seq_len(ncol(pb))) {
    a1 <- pa[1, i]; a2 <- pa[2, i]; b1 <- pb[1, j]; b2 <- pb[2, j]
    specs[[length(specs) + 1]] <- list(
      at = "",
      label = paste0("(", contrast_label(a1, a2), ") × (",
                     contrast_label(b1, b2), ")"),
      coef = stats::setNames(c(1, -1, -1, 1),
                             c(key(a2, b2), key(a1, b2), key(a2, b1), key(a1, b1))))
  }
  out$interaction <- add_family("interaction", specs)

  res <- do.call(rbind, out)
  rownames(res) <- NULL
  res
}

#' The simple effects and the interaction contrasts of every response of a
#' family, corrected across the responses (NA-5 of the 16-10 audit).
#'
#' twoway_contrasts() corrects each kind of contrast (simple_A, simple_B,
#' interaction) within ONE response: Holm over its contrasts, intervals at
#' 1 - alpha/m. The model terms, though, are corrected across the responses
#' of their family (adjust_by_family()). With three primary responses under
#' the null hypothesis some simple effect of A came out significant in 8.8 %
#' of the data sets (3.3 % with one response), and the interaction contrast
#' of a 2 x 2 card said "significant" while the corrected table, testing the
#' same hypothesis, did not in 7 % of them. As the pairs of one factor do
#' since Numora 1.2.1 (family_pairs_pool(), NA-3), the contrasts of one kind
#' of all the responses of a family corrected with Holm or Bonferroni now
#' form a single family of M hypotheses: the family's correction over the M
#' unadjusted p-values at once, and Bonferroni intervals at 1 - alpha/M.
#' Holm, step by step, controls the familywise error whatever the dependence
#' among the responses. A family with one response, or corrected with BH or
#' none, keeps Holm within each response, as before.
#'
#' @param ct the contrasts of every response (rbind of twoway_contrasts()).
#' @param role_of the family of each response (named by response).
#' @param adjust as in two_way_anova().
#' @return ct with P_adj, CI_low, CI_high and Family_size updated, and two
#'   columns more: P_adjust_method and Family_responses (how many responses
#'   share the family of the contrast; 1 when it is corrected within one).
twoway_contrasts_family <- function(ct, role_of, adjust, alpha) {
  if (is.null(ct) || !nrow(ct)) return(ct)
  ct$P_adjust_method <- ifelse(ct$Family_size > 1, "holm", "none")
  ct$Family_responses <- 1L
  role <- unname(role_of[ct$Parameter])
  for (r in unique(role[!is.na(role)])) {
    meth <- if (r == "exploratory") adjust[["exploratory"]] else adjust[["confirmatory"]]
    if (!isTRUE(meth %in% c("holm", "bonferroni"))) next
    for (kind in unique(ct$Family)) {
      i <- which(role %in% r & ct$Family == kind)
      nr <- length(unique(ct$Parameter[i]))
      if (nr < 2) next
      M <- length(i)
      ok <- i[!is.na(ct$P_value[i])]
      ct$P_adj[i] <- NA_real_
      if (length(ok)) ct$P_adj[ok] <- stats::p.adjust(ct$P_value[ok], method = meth, n = M)
      q <- stats::qt(1 - alpha / (2 * M), ct$df[i])
      ct$CI_low[i] <- ct$Estimate[i] - q * ct$SE[i]
      ct$CI_high[i] <- ct$Estimate[i] + q * ct$SE[i]
      ct$Family_size[i] <- M
      ct$P_adjust_method[i] <- meth
      ct$Family_responses[i] <- nr
    }
  }
  ct
}

#' Two-way model with interaction for a family of response variables.
#'
#' @param data data frame in long format, one row per experimental unit.
#' @param responses character vector of numeric response columns.
#' @param factor1,factor2 names of the two crossed factors.
#' @param alpha significance level; intervals have level 1 - alpha.
#' @param roles,adjust hypothesis families, as in analyse_family(): each model
#'   term is adjusted across the responses of the same family.
#' @param reference reference level of factor1, placed first so its contrasts
#'   read treatment minus control; NULL keeps the order of the data.
#' @return list with table, cells, contrasts, assumptions, results, notes.
two_way_anova <- function(data, responses, factor1, factor2, alpha = 0.05,
                          roles = NULL,
                          adjust = c(confirmatory = "holm", exploratory = "BH"),
                          reference = NULL) {

  stopifnot(all(c(responses, factor1, factor2) %in% names(data)))
  responses <- unique(responses)
  conf <- 1 - alpha

  out <- lapply(responses, function(p) {

    d <- data.frame(
      y = as_numeric_response(data[[p]]),
      A = as_ordered_factor(data[[factor1]]),
      B = as_ordered_factor(data[[factor2]]),
      stringsAsFactors = FALSE
    )
    d <- d[stats::complete.cases(d), , drop = FALSE]
    d$A <- droplevels(d$A)
    d$B <- droplevels(d$B)
    if (length(reference) == 1 && isTRUE(reference %in% levels(d$A))) {
      d$A <- factor(d$A, levels = c(reference, setdiff(levels(d$A), reference)))
    }

    notes <- list()
    cells <- table(d$A, d$B)
    stop_with <- function(key, ...) {
      list(table = NULL, fit = NULL, data = d, cells = cells, cell_means = NULL,
           contrasts = NULL, assumptions = NULL, label = p,
           notes = c(notes, list(note(key, ...))))
    }

    if (nlevels(d$A) < 2 || nlevels(d$B) < 2) return(stop_with("note_twoway_one_level"))
    if (any(cells == 0)) return(stop_with("note_twoway_empty_cell", n = sum(cells == 0)))
    if (nrow(d) <= nlevels(d$A) * nlevels(d$B)) {
      return(stop_with("note_twoway_no_residual_df"))
    }
    thin <- any(cells == 1)
    if (thin) {
      notes <- c(notes, list(note("note_twoway_thin_cell", n = sum(cells == 1))))
    }
    if (length(unique(as.vector(cells))) > 1) {
      notes <- c(notes, list(note("note_unbalanced")))
    }

    fit <- stats::lm(y ~ A * B, data = d)
    # Type III with sum-to-zero contrasts (NA-15): the hypotheses of the
    # Welch-James tests, about the unweighted cell means. Type II, used up to
    # Numora 1.2, tests weighted means when the cells are unbalanced: the
    # fallback changed the question along with the test.
    fit_sum <- stats::lm(y ~ A * B, data = d,
                         contrasts = list(A = "contr.sum", B = "contr.sum"))
    classical <- tryCatch(car::Anova(fit_sum, type = "III"), error = function(e) NULL)
    if (is.null(classical)) return(stop_with("note_twoway_not_estimable"))

    ## --- cell statistics: the tests and the contrasts are built on them -----
    key <- paste(d$A, d$B, sep = " | ")
    grid <- expand.grid(A = levels(d$A), B = levels(d$B),
                        stringsAsFactors = FALSE)
    grid$key <- paste(grid$A, grid$B, sep = " | ")
    grid$n <- as.integer(tapply(d$y, factor(key, levels = grid$key), length))
    grid$mean <- as.numeric(tapply(d$y, factor(key, levels = grid$key), mean))
    grid$var <- as.numeric(tapply(d$y, factor(key, levels = grid$key),
                                  function(v) if (length(v) > 1) stats::var(v)
                                              else NA_real_))

    ## --- the tests: Welch-James, or the classical F when it cannot serve -----
    ## (the reasons, and the simulation behind them, in the header)
    pairs_only <- !thin && max(grid$n) <= 2
    wj <- if (!thin && !pairs_only) {
      tryCatch(twoway_welch_james(grid, nlevels(d$A), nlevels(d$B)),
               error = function(e) NULL)
    }
    test_reason <- if (!is.null(wj)) "" else if (thin) "thin_cell"
                   else if (pairs_only) "pairs" else "wj_unavailable"
    if (pairs_only) {
      notes <- c(notes, list(note("note_twoway_wj_pairs")))
    } else if (is.null(wj)) {
      notes <- c(notes, list(note("note_twoway_wj_unavailable")))
    } else if (!is.null(wj) && any(grid$n == 2)) {
      notes <- c(notes, list(note("note_twoway_wj_small", n = sum(grid$n == 2))))
    }

    df_res <- classical["Residuals", "Df"]
    ss_res <- classical["Residuals", "Sum Sq"]
    mse <- ss_res / df_res
    terms <- intersect(c("A", "B", "A:B"), rownames(classical))

    f_cl <- classical[terms, "F value"]
    p_cl <- classical[terms, "Pr(>F)"]
    df_t <- classical[terms, "Df"]
    pe <- lapply(seq_along(terms), function(i) {
      partial_eta2_ci(f_cl[i], df_t[i], df_res, stats::nobs(fit), conf)
    })

    tab <- data.frame(
      Parameter = p,
      Term = c(A = factor1, B = factor2,
               `A:B` = paste(factor1, "×", factor2))[terms],
      Term_key = c(A = "main1", B = "main2", `A:B` = "interaction")[terms],
      Df = df_t,
      # Welch-James: its approximate denominator df, one per term.
      Df_res = if (!is.null(wj)) wj[terms, "df2"] else df_res,
      F_value = if (!is.null(wj)) wj[terms, "F"] else f_cl,
      P_value = if (!is.null(wj)) wj[terms, "p"] else p_cl,
      Test_type = if (!is.null(wj)) "welch_james" else "classical",
      Test_reason = test_reason,
      F_classical = f_cl, P_classical = p_cl, Df_res_classical = df_res,
      Partial_eta2 = vapply(pe, `[[`, numeric(1), "estimate"),
      PE2_low = vapply(pe, function(x) x$ci[1], numeric(1)),
      PE2_high = vapply(pe, function(x) x$ci[2], numeric(1)),
      row.names = NULL, stringsAsFactors = FALSE
    )

    ## --- cell means and contrasts ---------------------------------------
    se_cell <- ifelse(grid$n >= 2, sqrt(grid$var / grid$n), sqrt(mse / grid$n))
    df_cell <- ifelse(grid$n >= 2, grid$n - 1, df_res)
    q <- stats::qt(1 - alpha / 2, df_cell)
    cell_means <- data.frame(
      Parameter = p, A = grid$A, B = grid$B, n = grid$n, Mean = grid$mean,
      SD = sqrt(grid$var), SE = se_cell,
      CI_low = grid$mean - q * se_cell, CI_high = grid$mean + q * se_cell,
      stringsAsFactors = FALSE
    )

    ct <- twoway_contrasts(d, grid, mse, df_res, factor1, factor2, alpha)
    if (!is.null(ct)) ct <- data.frame(Parameter = p, ct, stringsAsFactors = FALSE)

    if (!is.null(ct) && any(is.na(ct$P_value)) && any(!is.na(ct$P_value))) {
      notes <- c(notes, list(note("note_twoway_no_p", n = sum(is.na(ct$P_value)))))
    }
    notes <- c(notes, list(note("note_twoway_eta_descriptive"),
                           note("note_twoway_cells_unadjusted",
                                conf = round(100 * conf, 1))))


    ## --- diagnostics, for information --------------------------------------
    # The residuals of the full factorial model are those within each cell:
    # standardised within the cell, as in the one-way analysis (N8), so that
    # cells of different spread are not read as non-normality.
    p_shapiro <- shapiro_residuals(d$y, interaction(d$A, d$B, drop = TRUE))$p
    p_levene <- tryCatch(
      car::leveneTest(y ~ A * B, data = d, center = stats::median)[1, "Pr(>F)"],
      error = function(e) NA_real_
    )
    v_ok <- grid$var[is.finite(grid$var) & grid$var > 0]
    var_ratio <- if (length(v_ok) >= 2) max(v_ok) / min(v_ok) else NA_real_

    list(table = tab, fit = fit, data = d, cells = cells, label = p,
         cell_means = cell_means, contrasts = ct,
         assumptions = data.frame(Parameter = p, Shapiro_p = p_shapiro,
                                  Levene_p = p_levene, Var_ratio = var_ratio,
                                  Test_type = tab$Test_type[1],
                                  stringsAsFactors = FALSE),
         notes = notes)
  })
  names(out) <- responses

  bind <- function(field) {
    x <- do.call(rbind, lapply(out, function(o) o[[field]]))
    if (!is.null(x)) rownames(x) <- NULL
    x
  }
  tab <- bind("table")

  # Each term is a hypothesis of its own; it is adjusted across the responses
  # of the same family, exactly as the one-way p-values are.
  if (!is.null(tab)) {
    role_of <- stats::setNames(rep("primary", length(responses)), responses)
    if (length(roles)) {
      hit <- intersect(names(roles), responses)
      role_of[hit] <- roles[hit]
    }
    tab$Family <- unname(role_of[tab$Parameter])
    tab$P_adj <- tab$P_value
    tab$P_adjust_method <- "none"
    for (tk in unique(tab$Term_key)) {
      i <- which(tab$Term_key == tk)
      adj <- adjust_by_family(tab$P_value[i], tab$Family[i], adjust)
      tab$P_adj[i] <- adj$p_adj
      tab$P_adjust_method[i] <- adj$method
    }
  }

  # The contrasts, across the responses of their family too (NA-5), and back
  # into each response.
  contrasts <- bind("contrasts")
  if (!is.null(contrasts)) {
    role_of <- stats::setNames(rep("primary", length(responses)), responses)
    if (length(roles)) {
      hit <- intersect(names(roles), responses)
      role_of[hit] <- roles[hit]
    }
    contrasts <- twoway_contrasts_family(contrasts, role_of, adjust, alpha)
    for (nm in names(out)) {
      if (!is.null(out[[nm]]$contrasts)) {
        x <- contrasts[contrasts$Parameter == nm, , drop = FALSE]
        rownames(x) <- NULL
        out[[nm]]$contrasts <- x
      }
    }
  }

  # The note of a significant interaction reads the ADJUSTED p (NA-16): the
  # unadjusted one flagged interactions that the family does not support.
  if (!is.null(tab)) {
    for (k in which(tab$Term_key == "interaction" & !is.na(tab$P_adj) & tab$P_adj < alpha)) {
      nm <- tab$Parameter[k]
      out[[nm]]$notes <- c(out[[nm]]$notes, list(note("note_twoway_interaction_adj",
                                                      p = signif(tab$P_adj[k], 3))))
    }
  }

  notes <- unlist(lapply(names(out), function(nm) {
    lapply(out[[nm]]$notes, function(x) c(list(parameter = nm), x))
  }), recursive = FALSE)

  list(results = out, table = tab, cell_means = bind("cell_means"),
       contrasts = contrasts, assumptions = bind("assumptions"),
       notes = notes, factor1 = factor1, factor2 = factor2, alpha = alpha,
       responses = responses)
}

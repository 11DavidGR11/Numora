## ---------------------------------------------------------------------------
## stats_multifactor.R -- factorial analysis of three crossed factors. Tanda
## 2b, to-do N19. (UTF-8)
##
## The same logic as stats_twoway.R, one factor further: y ~ A * B * C, seven
## terms (three main effects, three two-factor interactions and the three-
## factor one).
##
##  * The tests are WELCH-JAMES tests on the cell means (Johansen, 1980;
##    Keselman, Wilcox & Lix, 2003), each cell with its own variance, with the
##    sum-to-zero hypothesis matrices built as Kronecker products -- the same
##    test that two_way_anova() uses, and the one its simulation (n2/) chose
##    over HC3 errors. With the same exceptions: a cell of one unit, every
##    cell of two units at most, or a statistic that cannot be computed give
##    the CLASSICAL TYPE III F (car::Anova on sum-to-zero contrasts: the
##    hypotheses of Welch-James, about the unweighted cell means; type II up
##    to Numora 1.2, NA-15 of the audit of 04-10-2026), and the table says
##    which test ran.
##  * When the full model leaves no residual degrees of freedom (one unit per
##    cell, as in an unreplicated 2 x 2 x 2), the THREE-FACTOR INTERACTION IS
##    LEFT OUT, y ~ (A + B + C)^2, and its mean square becomes the error --
##    a classical analysis, said in a warning, because it assumes that
##    interaction is null. Empty cells stop the analysis, as in two factors.
##  * The MARGINAL MEANS of each factor (unweighted means of the cell means)
##    are compared by pairs with Welch-type contrasts of the cell means and
##    Satterthwaite degrees of freedom (cell_contrast(), stats_twoway.R),
##    Holm within each factor, with Bonferroni intervals. When an interaction
##    involving that factor is significant, a note says that the marginal
##    comparison averages effects that differ.
##  * The partial eta squared (from the classical sums of squares) is
##    descriptive, as in two factors.
##
## Calibration: Developer/Numora/tests/simulation/tanda2b/sim_threeway.R.
## ---------------------------------------------------------------------------

#' Sum-to-zero hypothesis matrices of the seven terms of a three-factor
#' design, for cells ordered as expand.grid(A, B, C) (A varies fastest).
threeway_hypotheses <- function(a, b, c) {
  ct <- function(k) cbind(diag(k - 1), -1)
  j <- function(k) matrix(1, 1, k)
  K <- function(z, y, x) kronecker(z, kronecker(y, x))
  list(A = K(j(c), j(b), ct(a)), B = K(j(c), ct(b), j(a)), C = K(ct(c), j(b), j(a)),
       `A:B` = K(j(c), ct(b), ct(a)), `A:C` = K(ct(c), j(b), ct(a)),
       `B:C` = K(ct(c), ct(b), j(a)), `A:B:C` = K(ct(c), ct(b), ct(a)))
}

#' Parameters of the model without the three-factor interaction.
threeway_reduced_params <- function(a, b, c) {
  1 + (a - 1) + (b - 1) + (c - 1) + (a - 1) * (b - 1) + (a - 1) * (c - 1) +
    (b - 1) * (c - 1)
}

#' Checks of the three-factor design, as validate_twoway() for two:
#'
#'   error    no second factor, a repeated or missing column, fewer than two
#'            levels, an empty cell, or no residual degrees of freedom even
#'            without the three-factor interaction
#'   warning  no residual df with the full model (the three-factor interaction
#'            is left out); a cell with a single unit
#'   info     unequal cell sizes
validate_threeway <- function(df, responses, factor1, factor2, factor3) {
  if (is.null(factor3) || !nzchar(factor3 %||% "")) return(list())
  if (is.null(factor2) || !nzchar(factor2 %||% "")) {
    return(list(issue("error", "val_t3_needs_factor2")))
  }
  f <- c(factor1, factor2, factor3)
  if (anyDuplicated(f)) return(list(issue("error", "val_t3_same_factor")))
  if (!all(f %in% names(df))) {
    return(list(issue("error", "val_missing_columns",
                      cols = paste(setdiff(f, names(df)), collapse = ", "))))
  }
  A <- as_ordered_factor(df[[factor1]]); B <- as_ordered_factor(df[[factor2]])
  C <- as_ordered_factor(df[[factor3]])
  out <- list()
  for (r in responses) {
    y <- as_numeric_response(df[[r]])
    ok <- !is.na(y) & !is.na(A) & !is.na(B) & !is.na(C)
    cells <- table(droplevels(A[ok]), droplevels(B[ok]), droplevels(C[ok]))
    if (any(dim(cells) < 2)) {
      out <- c(out, list(issue("error", "val_t3_one_level", col = r)))
      next
    }
    if (any(cells == 0)) {
      out <- c(out, list(issue("error", "val_t3_empty_cell", col = r, n = sum(cells == 0))))
      next
    }
    n <- sum(ok)
    if (n <= length(cells)) {
      if (n > threeway_reduced_params(dim(cells)[1], dim(cells)[2], dim(cells)[3])) {
        out <- c(out, list(issue("warning", "val_t3_reduced", col = r)))
      } else {
        out <- c(out, list(issue("error", "val_t3_no_residual_df", col = r)))
      }
      next
    }
    if (any(cells == 1)) {
      out <- c(out, list(issue("warning", "val_t3_thin_cell", col = r, n = sum(cells == 1))))
    }
    if (length(unique(as.vector(cells))) > 1) {
      out <- c(out, list(issue("info", "val_t3_unbalanced", col = r)))
    }
  }
  out
}

#' Three-factor model for a family of responses.
#'
#' @param factors the three factor columns, the first one the main factor.
#' @param reference reference level of the first factor (placed first).
#' @return list(kind = "threeway", table, cell_means, marginal, contrasts,
#'   assumptions, ...).
threeway_anova <- function(data, responses, factors, alpha = 0.05, roles = NULL,
                           adjust = c(confirmatory = "holm", exploratory = "BH"),
                           reference = NULL) {
  stopifnot(length(factors) == 3, all(c(responses, factors) %in% names(data)))
  responses <- unique(responses)
  role_of <- t2b_roles(responses, roles)
  conf <- 1 - alpha
  term_lab <- c(A = factors[1], B = factors[2], C = factors[3],
                `A:B` = paste(factors[1], "×", factors[2]),
                `A:C` = paste(factors[1], "×", factors[3]),
                `B:C` = paste(factors[2], "×", factors[3]),
                `A:B:C` = paste(factors[1], "×", factors[2], "×", factors[3]))

  out <- lapply(responses, function(p) {
    d <- data.frame(y = as_numeric_response(data[[p]]),
                    A = as_ordered_factor(data[[factors[1]]]),
                    B = as_ordered_factor(data[[factors[2]]]),
                    C = as_ordered_factor(data[[factors[3]]]))
    d <- d[stats::complete.cases(d), , drop = FALSE]
    d$A <- droplevels(d$A); d$B <- droplevels(d$B); d$C <- droplevels(d$C)
    if (length(reference) == 1 && isTRUE(reference %in% levels(d$A))) {
      d$A <- factor(d$A, levels = c(reference, setdiff(levels(d$A), reference)))
    }
    stop_with <- function(status) list(status = status, n = nrow(d), data = d)
    if (nlevels(d$A) < 2 || nlevels(d$B) < 2 || nlevels(d$C) < 2) return(stop_with("one_level"))
    cells <- table(d$A, d$B, d$C)
    if (any(cells == 0)) return(stop_with("empty_cell"))
    a <- nlevels(d$A); b <- nlevels(d$B); cc <- nlevels(d$C)
    reduced <- nrow(d) <= a * b * cc
    if (reduced && nrow(d) <= threeway_reduced_params(a, b, cc)) return(stop_with("no_df"))
    fit <- stats::lm(if (reduced) y ~ (A + B + C)^2 else y ~ A * B * C, data = d)
    # Type III with sum-to-zero contrasts (NA-15, audit of 04-10-2026): the
    # hypotheses of the Welch-James tests, about the unweighted cell means,
    # also when the classical F stands in for them (a cell of one unit).
    fit_sum <- stats::lm(stats::formula(fit), data = d,
                         contrasts = list(A = "contr.sum", B = "contr.sum", C = "contr.sum"))
    classical <- tryCatch(car::Anova(fit_sum, type = "III"), error = function(e) NULL)
    if (is.null(classical) || anyNA(stats::coef(fit))) return(stop_with("no_fit"))

    grid <- expand.grid(A = levels(d$A), B = levels(d$B), C = levels(d$C),
                        stringsAsFactors = FALSE)
    grid$key <- t2b_cell_key(grid, c("A", "B", "C"))
    key <- factor(t2b_cell_key(d, c("A", "B", "C")), levels = grid$key)
    grid$n <- as.integer(tapply(d$y, key, length))
    grid$mean <- as.numeric(tapply(d$y, key, mean))
    grid$var <- as.numeric(tapply(d$y, key, function(v) if (length(v) > 1) stats::var(v) else NA_real_))

    thin <- any(grid$n == 1)
    pairs_only <- !thin && max(grid$n) <= 2
    wj <- NULL
    if (!reduced && !thin && !pairs_only) {
      H <- threeway_hypotheses(a, b, cc)
      r <- lapply(H, function(C) welch_james_test(grid$mean, grid$var, grid$n, C))
      if (all(vapply(r, function(x) is.finite(x$p), logical(1)))) {
        wj <- data.frame(F = vapply(r, `[[`, 0, "F"), df1 = vapply(r, `[[`, 0, "df1"),
                         df2 = vapply(r, `[[`, 0, "df2"), p = vapply(r, `[[`, 0, "p"),
                         row.names = names(H))
      }
    }
    reason <- if (!is.null(wj)) "" else if (reduced) "reduced" else if (thin) "thin_cell"
              else if (pairs_only) "pairs" else "wj_unavailable"

    df_res <- classical["Residuals", "Df"]
    mse <- classical["Residuals", "Sum Sq"] / df_res
    terms <- intersect(names(term_lab), rownames(classical))
    f_cl <- classical[terms, "F value"]; p_cl <- classical[terms, "Pr(>F)"]
    df_t <- classical[terms, "Df"]
    pe <- lapply(seq_along(terms), function(i) partial_eta2_ci(f_cl[i], df_t[i], df_res, stats::nobs(fit), conf))
    tab <- data.frame(
      Term = unname(term_lab[terms]), Term_key = terms, Df = df_t,
      Df_res = if (!is.null(wj)) wj[terms, "df2"] else df_res,
      F_value = if (!is.null(wj)) wj[terms, "F"] else f_cl,
      P_value = if (!is.null(wj)) wj[terms, "p"] else p_cl,
      Test_type = if (!is.null(wj)) "welch_james" else "classical",
      Test_reason = reason, F_classical = f_cl, P_classical = p_cl,
      Partial_eta2 = vapply(pe, `[[`, numeric(1), "estimate"),
      PE2_low = vapply(pe, function(x) x$ci[1], numeric(1)),
      PE2_high = vapply(pe, function(x) x$ci[2], numeric(1)),
      row.names = NULL, stringsAsFactors = FALSE)

    ## cell means
    se_cell <- ifelse(grid$n >= 2, sqrt(grid$var / grid$n), sqrt(mse / grid$n))
    df_cell <- ifelse(grid$n >= 2, grid$n - 1, df_res)
    q <- stats::qt(1 - alpha / 2, df_cell)
    cell_means <- data.frame(A = grid$A, B = grid$B, C = grid$C, n = grid$n,
                             Mean = grid$mean, SD = sqrt(grid$var), SE = se_cell,
                             CI_low = grid$mean - q * se_cell,
                             CI_high = grid$mean + q * se_cell, stringsAsFactors = FALSE)

    ## marginal means and their pairwise contrasts, Holm within each factor
    marg <- list(); ctr <- list()
    for (fk in c("A", "B", "C")) {
      lv <- levels(d[[fk]])
      w_of <- function(l) {
        i <- grid[[fk]] == l
        stats::setNames(rep(1 / sum(i), sum(i)), grid$key[i])
      }
      marg[[fk]] <- do.call(rbind, lapply(lv, function(l) {
        w <- w_of(l)
        r <- cell_contrast(w, grid, mse, df_res, conf)
        data.frame(Factor = factors[match(fk, c("A", "B", "C"))], Level = l,
                   Mean = r$Estimate, SE = r$SE, CI_low = r$CI_low, CI_high = r$CI_high,
                   stringsAsFactors = FALSE)
      }))
      pr <- level_pairs(lv)
      if (!ncol(pr)) next
      m <- ncol(pr)
      rows <- lapply(seq_len(m), function(k) {
        w <- c(w_of(pr[2, k]), -w_of(pr[1, k]))
        cbind(data.frame(Factor = factors[match(fk, c("A", "B", "C"))],
                         Term_key = fk, Contrast = contrast_label(pr[1, k], pr[2, k]),
                         stringsAsFactors = FALSE),
              cell_contrast(w, grid, mse, df_res, 1 - alpha / m))
      })
      x <- do.call(rbind, rows)
      x$P_adj <- stats::p.adjust(x$P_value, "holm", n = m)   # one without p counts in m
      x$Family_size <- m
      ctr[[fk]] <- x
    }
    contrasts <- do.call(rbind, ctr); rownames(contrasts) <- NULL
    marginal <- do.call(rbind, marg); rownames(marginal) <- NULL

    p_shapiro <- shapiro_residuals(d$y, interaction(d$A, d$B, d$C, drop = TRUE))$p
    # with two units per cell the deviations from the median are tied, and
    # lm() warns of a perfect fit: Levene says nothing there
    p_levene <- if (min(grid$n) < 3) NA_real_ else tryCatch(
      suppressWarnings(
        car::leveneTest(y ~ A * B * C, data = d, center = stats::median)[1, "Pr(>F)"]),
      error = function(e) NA_real_)
    v_ok <- grid$var[is.finite(grid$var) & grid$var > 0]
    list(status = "ok", fit = fit, data = d, table = tab, cell_means = cell_means,
         marginal = marginal, contrasts = contrasts, reduced = reduced,
         n = nrow(d), df_res = df_res,
         assumptions = data.frame(Shapiro_p = p_shapiro, Levene_p = p_levene,
                                  Var_ratio = if (length(v_ok) >= 2) max(v_ok) / min(v_ok) else NA_real_,
                                  Test_type = tab$Test_type[1], Reduced = reduced,
                                  stringsAsFactors = FALSE))
  })
  names(out) <- responses

  bind <- function(field) {
    x <- do.call(rbind, lapply(responses, function(r) {
      o <- out[[r]][[field]]
      if (is.null(o) || !nrow(o)) return(NULL)
      cbind(data.frame(Parameter = r, Family = unname(role_of[r]),
                       stringsAsFactors = FALSE), o)
    }))
    if (!is.null(x)) rownames(x) <- NULL
    x
  }
  tab <- t2b_adjust_terms(bind("table"), adjust)
  model <- do.call(rbind, lapply(responses, function(r) {
    o <- out[[r]]
    data.frame(Parameter = r, Family = unname(role_of[r]), Status = o$status,
               N = o$n %||% NA_integer_, Df_res = o$df_res %||% NA_real_,
               Reduced = isTRUE(o$reduced), stringsAsFactors = FALSE)
  }))
  list(kind = "threeway", responses = responses, factors = factors, alpha = alpha,
       roles = role_of, results = out, model = model, table = tab,
       cell_means = bind("cell_means"), marginal = bind("marginal"),
       contrasts = bind("contrasts"), assumptions = bind("assumptions"))
}

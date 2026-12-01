## ---------------------------------------------------------------------------
## stats_ancova.R -- comparison of groups adjusted for a continuous covariate
## (ANCOVA). Tanda 2b, to-do N19. (UTF-8)
##
## A BMP test whose bottles received a slightly different mass of inoculum, a
## reactor series with a different initial load: the covariate moves the
## response, and the groups are compared at the same value of it. The model is
##
##     y ~ A + x            (one factor)
##     y ~ A * B + x        (two factors, with their interaction)
##
## with one common slope for each covariate (parallel slopes), fitted by least
## squares. What it reports:
##
##  * the tests of each term, TYPE III hypotheses with sum-to-zero contrasts
##    (each factor adjusted for the covariate and the other factor, about the
##    unweighted means: the hypotheses of the adjusted means below and of the
##    Welch-James tests of stats_twoway.R; with one factor type II and type III
##    are the same test), each one with HC2 standard errors and the
##    approximate Hotelling T^2 of Pustejovsky & Tipton (2018, the HTZ test,
##    stats_lm_robust.R), which does not assume equal variances; the
##    classical type III F is kept beside it, for the partial eta^2;
##  * the PARALLEL-SLOPES check: the model with one slope per group (or cell)
##    against the common slope, by wild bootstrap of the HC3 Wald statistic
##    (Davidson & Flachaire, 2008). When the slopes differ
##    (p < alpha) the adjusted means answer a question that depends on where
##    the covariate is, and the analysis says so: with one covariate it
##    compares the groups at chosen values of it (the quartiles by default) and
##    gives, for each pair, the Johnson-Neyman region -- the values of the
##    covariate at which the difference is significant (Bauer & Curran, 2005)
##    -- with the Bonferroni critical value over the pairs;
##  * the ADJUSTED MEANS (population marginal means, Searle, Speed & Milliken,
##    1980): each group predicted at the mean of the covariate, averaged with
##    equal weights over the levels of the other factor -- what emmeans gives;
##  * the PAIRWISE CONTRASTS of the adjusted means (every pair or each group
##    against the control), with HC2 standard errors and Bell-McCaffrey
##    degrees of freedom (Bell & McCaffrey, 2002; Imbens & Kolesár, 2016; the
##    adjusted means and the common slopes too), adjusted within the family of
##    each response as the
##    blocked analysis does (stats_block.R): Holm for the confirmatory
##    families and BH for the exploratory one, with the interval of the
##    family's level (family_ci_level());
##  * DIAGNOSTICS: normality of the standardized residuals, Levene on the
##    residuals by group, Cook's distance; and the two checks that ANCOVA needs
##    beyond them (Miller & Chapman, 2001): whether the covariate differs
##    between the groups (then the adjustment extrapolates and changes the
##    question), and whether a group's covariate range leaves out the value at
##    which the groups are compared.
##
## Up to Numora 1.2 the tests were the classical type II F
## (Developer/Numora/tests/simulation/tanda2b/, sim_ancova.R): nominal with
## equal variances, but with groups of different size and the small one three
## times as variable its type I error reached 0.17 to 0.23. The robust tests
## were chosen in Developer/Numora/tests/simulation/ancova-hetero/ (HC3, HC4,
## wild bootstrap, HTZ and Welch-James on the adjusted means compared): the
## HTZ test of the groups stays at 0.037-0.071 where the F went up to 0.23,
## and the HC2 + Bell-McCaffrey pairs at 0.064 at worst; with equal variances
## they lose a little power (0.28 against 0.32 with 6 units per group and an
## effect of 1 SD). The classical F is used only when the robust fit is not
## defined (a unit with leverage 1); then the analysis warns as before
## (t2b_anc_hetero).
## ---------------------------------------------------------------------------

#' Fewest units per group for an ANCOVA (a slope and a mean per group need
#' more than one point to say anything).
ANCOVA_MIN_PER_GROUP <- 2L
#' Wild bootstrap samples of the parallel-slopes test (and its seed: the same
#' data give the same p).
ANCOVA_WB_B <- 1999L
ANCOVA_WB_SEED <- 20261005L
#' Ratio of the largest to the smallest residual variance of the groups above
#' which the classical F is flagged.
T2B_VAR_RATIO_WARN <- 4

## ---------------------------------------------------------------------------
## Linear algebra shared by the three analyses of the tanda
## ---------------------------------------------------------------------------

#' Estimate and standard error of the linear combinations L beta of a fit.
t2b_lincomb <- function(fit, L) {
  b <- stats::coef(fit)
  V <- stats::vcov(fit)
  L <- L[, names(b), drop = FALSE]
  list(est = drop(L %*% b),
       se = sqrt(pmax(0, rowSums((L %*% V) * L))),
       df = fit$df.residual)
}

#' The rows of the design matrix of `fit` for a grid of new values.
t2b_model_rows <- function(fit, grid) {
  tt <- stats::delete.response(stats::terms(fit))
  mf <- stats::model.frame(tt, grid, xlev = fit$xlevels)
  stats::model.matrix(tt, mf, contrasts.arg = fit$contrasts)
}

#' The key of a cell of the factors, as used for the cell factor C.
t2b_cell_key <- function(df, factors) {
  do.call(paste, c(lapply(factors, function(f) as.character(df[[f]])),
                   list(sep = " | ")))
}

#' The coefficient vectors of the marginal means of `by`: the model predicted
#' at every combination of the factors (covariates at `at`), averaged with
#' equal weights over the other factors.
#'
#' @return matrix, one row per level of `by`.
t2b_emm_L <- function(fit, d, by, factors, at) {
  lv <- lapply(factors, function(f) levels(d[[f]]))
  names(lv) <- factors
  grid <- expand.grid(lv, stringsAsFactors = FALSE)
  for (f in factors) grid[[f]] <- factor(grid[[f]], levels = levels(d[[f]]))
  if ("C" %in% names(d)) {
    grid$C <- factor(t2b_cell_key(grid, factors), levels = levels(d$C))
  }
  for (cv in names(at)) grid[[cv]] <- at[[cv]]
  X <- t2b_model_rows(fit, grid)
  L <- do.call(rbind, lapply(levels(d[[by]]), function(l) {
    colMeans(X[grid[[by]] == l, , drop = FALSE])
  }))
  rownames(L) <- levels(d[[by]])
  L
}

#' The pairs of levels compared: every pair, or each level against the
#' reference (the contrast reads b - a).
t2b_pairs <- function(lv, comparisons = "all", reference = NULL) {
  ref <- if (!is.null(reference) && reference %in% lv) reference else lv[1]
  if (identical(comparisons, "control")) {
    return(data.frame(a = ref, b = setdiff(lv, ref), stringsAsFactors = FALSE))
  }
  if (length(lv) < 2) return(data.frame(a = character(0), b = character(0)))
  cb <- utils::combn(seq_along(lv), 2)
  data.frame(a = lv[cb[1, ]], b = lv[cb[2, ]], stringsAsFactors = FALSE)
}

#' Role of each response (primary unless said otherwise).
t2b_roles <- function(responses, roles) {
  role_of <- stats::setNames(rep("primary", length(responses)), responses)
  if (length(roles)) {
    hit <- intersect(names(roles), responses)
    role_of[hit] <- unlist(roles)[hit]
  }
  role_of
}

#' Adjust the p-values of a table of contrasts within each family and give
#' each contrast the interval of its family's level, as block_analysis() does.
#' Rows without a p-value are left alone.
t2b_adjust_contrasts <- function(ct, alpha, adjust) {
  if (is.null(ct) || !nrow(ct)) return(ct)
  adj <- adjust_by_family(ct$P_value, ct$Family, adjust)
  ct$P_adj <- adj$p_adj; ct$P_adjust_method <- adj$method; ct$m <- adj$m
  ct$Conf_level <- NA_real_; ct$CI_type <- NA_character_
  ct$CI_low <- ct$CI_high <- NA_real_
  for (fam in unique(ct$Family)) {
    i <- which(ct$Family == fam & !is.na(ct$P_value))
    if (!length(i)) next
    lvl <- family_ci_level(alpha, ct$P_adjust_method[i[1]], ct$m[i[1]],
                           sum(ct$P_adj[i] < alpha))
    q <- stats::qt(1 - (1 - lvl$conf) / 2, ct$df[i])
    ct$Conf_level[i] <- lvl$conf; ct$CI_type[i] <- lvl$type
    ct$CI_low[i] <- ct$Estimate[i] - q * ct$SE[i]
    ct$CI_high[i] <- ct$Estimate[i] + q * ct$SE[i]
  }
  rownames(ct) <- NULL
  ct
}

#' Adjust the p-values of a table of model terms: each kind of term
#' (Term_key) across the responses of the same family, as two_way_anova()
#' does.
t2b_adjust_terms <- function(tab, adjust) {
  if (is.null(tab) || !nrow(tab)) return(tab)
  tab$P_adj <- tab$P_value
  tab$P_adjust_method <- "none"
  tab$m <- 1L
  for (tk in unique(tab$Term_key)) {
    i <- which(tab$Term_key == tk)
    adj <- adjust_by_family(tab$P_value[i], tab$Family[i], adjust)
    tab$P_adj[i] <- adj$p_adj
    tab$P_adjust_method[i] <- adj$method
    tab$m[i] <- adj$m
  }
  tab
}

#' Residual diagnostics of a linear model, for information.
#'
#' @param groups factor of the groups (cells) for Levene and the variance
#'   ratio, or NULL (regression).
#' @return one-row data frame.
t2b_diagnostics <- function(fit, groups = NULL) {
  n <- length(stats::residuals(fit))
  rs <- tryCatch(stats::rstandard(fit), error = function(e) rep(NA_real_, n))
  rs <- rs[is.finite(rs)]
  p_sw <- if (length(rs) >= 3 && length(rs) <= 5000 &&
              length(unique(signif(rs, 10))) > 2) {
    tryCatch(stats::shapiro.test(rs)$p.value, error = function(e) NA_real_)
  } else NA_real_
  u <- stats::residuals(fit)
  p_lev <- var_ratio <- NA_real_
  if (!is.null(groups)) {
    g <- droplevels(as.factor(groups))
    if (nlevels(g) >= 2 && min(table(g)) >= 2) {
      # with two units per group the deviations from the median are tied
      p_lev <- if (min(table(g)) < 3) NA_real_ else tryCatch(
        suppressWarnings(car::leveneTest(u ~ g, data = data.frame(u = u, g = g),
                                         center = stats::median)[1, "Pr(>F)"]),
        error = function(e) NA_real_)
      v <- tapply(u, g, stats::var)
      v <- v[is.finite(v) & v > 0]
      if (length(v) >= 2) var_ratio <- max(v) / min(v)
    }
  }
  p_ncv <- if (is.null(groups)) {
    tryCatch(suppressWarnings(car::ncvTest(fit)$p), error = function(e) NA_real_)
  } else NA_real_
  cook <- tryCatch(stats::cooks.distance(fit), error = function(e) rep(NA_real_, n))
  h <- tryCatch(stats::hatvalues(fit), error = function(e) rep(NA_real_, n))
  k <- length(stats::coef(fit))
  ok <- is.finite(cook)
  data.frame(Shapiro_p = p_sw, Levene_p = p_lev, Var_ratio = var_ratio,
             NCV_p = p_ncv,
             Cook_max = if (any(ok)) max(cook[ok]) else NA_real_,
             Cook_row = if (any(ok)) as.integer(names(cook)[ok][which.max(cook[ok])]) else NA_integer_,
             N_influential = sum(cook[ok] > 4 / n),
             Leverage_max = if (any(is.finite(h))) max(h, na.rm = TRUE) else NA_real_,
             N_high_leverage = sum(h > 2 * k / n, na.rm = TRUE),
             stringsAsFactors = FALSE)
}

## ---------------------------------------------------------------------------
## Johnson-Neyman
## ---------------------------------------------------------------------------

#' The values of the covariate, inside [lo, hi], at which the difference
#' d0 + d1 x is significant: (d0 + d1 x)^2 > q^2 Var(x), with
#' Var(x) = v00 + 2 x v01 + x^2 v11 (Bauer & Curran, 2005).
#'
#' @return data frame of intervals (Low, High); none when nowhere significant.
jn_region <- function(d0, d1, v00, v01, v11, q, lo, hi) {
  a2 <- d1^2 - q^2 * v11
  a1 <- 2 * (d0 * d1 - q^2 * v01)
  a0 <- d0^2 - q^2 * v00
  roots <- if (abs(a2) < 1e-12) {
    if (abs(a1) < 1e-12) numeric(0) else -a0 / a1
  } else {
    disc <- a1^2 - 4 * a2 * a0
    if (disc < 0) numeric(0) else sort((-a1 + c(-1, 1) * sqrt(disc)) / (2 * a2))
  }
  cuts <- sort(unique(c(lo, roots[roots > lo & roots < hi], hi)))
  sig <- function(x) a2 * x^2 + a1 * x + a0 > 0
  out <- list()
  for (i in seq_len(length(cuts) - 1)) {
    if (sig((cuts[i] + cuts[i + 1]) / 2)) {
      if (length(out) && abs(out[[length(out)]][2] - cuts[i]) < 1e-12) {
        out[[length(out)]][2] <- cuts[i + 1]
      } else {
        out[[length(out) + 1]] <- c(cuts[i], cuts[i + 1])
      }
    }
  }
  if (!length(out)) return(data.frame(Low = numeric(0), High = numeric(0)))
  data.frame(Low = vapply(out, `[`, numeric(1), 1),
             High = vapply(out, `[`, numeric(1), 2))
}

## ---------------------------------------------------------------------------
## The checks
## ---------------------------------------------------------------------------

#' Is a column a usable covariate? It must be numeric (once read as a
#' response would be read) and vary.
t2b_covariate_issues <- function(df, cov, used) {
  if (!cov %in% names(df)) return(list(issue("error", "val_missing_columns", cols = cov)))
  if (cov %in% used) return(list(issue("error", "val_t2b_cov_is_used", cov = cov)))
  x <- as_numeric_response(df[[cov]])
  raw <- df[[cov]]
  bad <- sum(is.na(x) & !is.na(raw) & nzchar(trimws(as.character(raw))))
  if (bad > 0) return(list(issue("error", "val_t2b_cov_not_numeric", cov = cov, n = bad)))
  if (length(unique(x[!is.na(x)])) < 3) {
    return(list(issue("error", "val_t2b_cov_constant", cov = cov)))
  }
  list()
}

## ---------------------------------------------------------------------------
## ANCOVA
## ---------------------------------------------------------------------------

#' The ANCOVA of one response.
#'
#' @param d data frame with y, A, optionally B, and the covariates (columns
#'   named in `covs`), complete cases only.
#' @return list of tables for this response, or list(status = ...) when the
#'   model cannot be fitted.
ancova_one <- function(d, covs, has_B, alpha, pairs, at_values) {
  factors <- c("A", if (has_B) "B")
  d$C <- if (has_B) {
    factor(t2b_cell_key(d, factors),
           levels = t2b_cell_key(expand.grid(A = levels(d$A), B = levels(d$B)), factors))
  } else d$A
  d$C <- droplevels(d$C)
  rhs <- paste(c(if (has_B) "A * B" else "A", covs), collapse = " + ")
  fit <- tryCatch(stats::lm(stats::as.formula(paste("y ~", rhs)), d),
                  error = function(e) NULL)
  if (is.null(fit) || fit$df.residual < 1) return(list(status = "no_df"))
  if (anyNA(stats::coef(fit))) return(list(status = "aliased"))
  # Type III with sum-to-zero contrasts (NA-16): the hypotheses about the
  # unweighted means, the ones the adjusted means estimate.
  ctr <- list(A = "contr.sum"); if (has_B) ctr$B <- "contr.sum"
  fit_sum <- stats::lm(stats::formula(fit), d, contrasts = ctr)
  av <- tryCatch(car::Anova(fit_sum, type = "III"), error = function(e) NULL)
  if (is.null(av)) return(list(status = "no_fit"))
  df_res <- fit$df.residual
  conf <- 1 - alpha
  # the robust inference (stats_lm_robust.R); NULL when some unit has
  # leverage 1, and then the classical one
  rob <- lmr_fit(stats::model.matrix(fit_sum), d$y)
  rob_t <- if (!is.null(rob)) lmr_fit(stats::model.matrix(fit), d$y)

  ## --- the terms ------------------------------------------------------------
  terms <- setdiff(rownames(av), c("Residuals", "(Intercept)"))
  pe <- lapply(terms, function(t) partial_eta2_ci(av[t, "F value"], av[t, "Df"], df_res, stats::nobs(fit), conf))
  key_of <- function(t) {
    if (t == "A") "main1" else if (t == "B") "main2" else if (t == "A:B") "interaction"
    else paste0("cov:", t)
  }
  asg <- attr(stats::model.matrix(fit_sum), "assign")
  tl <- attr(stats::terms(fit_sum), "term.labels")
  ht <- lapply(terms, function(t) {
    if (is.null(rob)) return(NULL)
    Lt <- diag(length(rob$beta))[which(asg == match(t, tl)), , drop = FALSE]
    colnames(Lt) <- names(rob$beta)
    r <- lmr_htz_test(rob, Lt)
    if (is.finite(r$p)) r
  })
  robust <- !is.null(rob_t) && !any(vapply(ht, is.null, logical(1)))
  tab <- data.frame(Term = terms, Term_key = vapply(terms, key_of, ""),
                    Df = av[terms, "Df"],
                    Df_res = if (robust) vapply(ht, `[[`, 0, "df2") else df_res,
                    F_value = if (robust) vapply(ht, `[[`, 0, "stat") else av[terms, "F value"],
                    P_value = if (robust) vapply(ht, `[[`, 0, "p") else av[terms, "Pr(>F)"],
                    Test_type = if (robust) "htz" else "classical",
                    F_classical = av[terms, "F value"], P_classical = av[terms, "Pr(>F)"],
                    Partial_eta2 = vapply(pe, `[[`, numeric(1), "estimate"),
                    PE2_low = vapply(pe, function(x) x$ci[1], numeric(1)),
                    PE2_high = vapply(pe, function(x) x$ci[2], numeric(1)),
                    row.names = NULL, stringsAsFactors = FALSE)
  # linear combinations of the coefficients of `fit`: HC2 and Bell-McCaffrey
  # when the robust fit exists, the classical t otherwise
  lincomb <- function(Lm) {
    if (robust) {
      r <- lmr_contrasts_bm(rob_t, Lm[, names(rob_t$beta), drop = FALSE])
      return(list(est = r$Estimate, se = r$SE, df = r$df))
    }
    r <- t2b_lincomb(fit, Lm)
    list(est = r$est, se = r$se, df = rep(r$df, length(r$est)))
  }

  ## --- the common slopes ------------------------------------------------------
  Lb <- diag(length(stats::coef(fit)))[match(covs, names(stats::coef(fit))), , drop = FALSE]
  colnames(Lb) <- names(stats::coef(fit))
  sb <- lincomb(Lb)
  qb <- stats::qt(1 - alpha / 2, sb$df)
  slopes <- data.frame(Covariate = covs, Slope = sb$est, SE = sb$se, df = sb$df,
                       CI_low = sb$est - qb * sb$se, CI_high = sb$est + qb * sb$se,
                       P_value = 2 * stats::pt(-abs(sb$est / sb$se), sb$df),
                       row.names = NULL, stringsAsFactors = FALSE)

  ## --- parallel slopes ----------------------------------------------------------
  rhs_sep <- paste(c(if (has_B) "A * B" else "A", paste0("C:", covs)), collapse = " + ")
  fit_sep <- tryCatch(stats::lm(stats::as.formula(paste("y ~", rhs_sep)), d),
                      error = function(e) NULL)
  par <- data.frame(F_value = NA_real_, Df = NA_real_, Df_res = NA_real_,
                    P_value = NA_real_, Test_type = NA_character_, B = NA_integer_,
                    F_classical = NA_real_, P_classical = NA_real_, stringsAsFactors = FALSE)
  if (!is.null(fit_sep) && fit_sep$df.residual >= 1 && !anyNA(stats::coef(fit_sep)) &&
      fit_sep$df.residual < df_res) {
    a <- stats::anova(fit, fit_sep)
    par <- data.frame(F_value = a$F[2], Df = a$Df[2], Df_res = a$Res.Df[2],
                      P_value = a[["Pr(>F)"]][2], Test_type = "classical", B = NA_integer_,
                      F_classical = a$F[2], P_classical = a[["Pr(>F)"]][2],
                      stringsAsFactors = FALSE)
    # every group's slope equal to the first group's: wild bootstrap of the
    # HC3 Wald statistic (in ancova-hetero/ the classical F reached 0.32 with
    # a small, variable group; the bootstrap 0.039-0.067)
    rs <- if (robust) lmr_fit(stats::model.matrix(fit_sep), d$y)
    if (!is.null(rs)) {
      Ls <- do.call(rbind, lapply(covs, function(cv) {
        nm <- paste0("C", levels(d$C), ":", cv)
        m <- matrix(0, length(nm) - 1, length(rs$beta), dimnames = list(NULL, names(rs$beta)))
        for (j in seq_len(nrow(m))) { m[j, nm[j + 1]] <- 1; m[j, nm[1]] <- -1 }
        m
      }))
      wb <- lmr_wild_wald(rs, Ls, B = ANCOVA_WB_B, seed = ANCOVA_WB_SEED)
      if (is.finite(wb$p)) {
        par$F_value <- wb$stat; par$P_value <- wb$p
        par$Test_type <- "wild_bootstrap"; par$B <- wb$B
      }
    }
  } else {
    fit_sep <- NULL
  }
  # the slope of each group (cell), for the table and the figure
  group_slopes <- if (!is.null(fit_sep)) {
    cf <- stats::coef(fit_sep)
    do.call(rbind, lapply(covs, function(cv) {
      nm <- paste0("C", levels(d$C), ":", cv)
      data.frame(Covariate = cv, Group = levels(d$C), Slope = unname(cf[nm]),
                 stringsAsFactors = FALSE)
    }))
  }

  ## --- adjusted means and their contrasts -----------------------------------------
  at_mean <- lapply(stats::setNames(covs, covs), function(cv) mean(d[[cv]]))
  L <- t2b_emm_L(fit, d, "A", factors, at_mean)
  em <- lincomb(L)
  q <- stats::qt(1 - alpha / 2, em$df)
  raw <- tapply(d$y, d$A, mean)
  sds <- tapply(d$y, d$A, function(v) if (length(v) > 1) stats::sd(v) else NA_real_)
  means <- data.frame(Group = levels(d$A), n = as.integer(table(d$A)),
                      Mean = as.numeric(raw), SD = as.numeric(sds),
                      Adj_mean = em$est, SE = em$se, df = em$df,
                      CI_low = em$est - q * em$se, CI_high = em$est + q * em$se,
                      stringsAsFactors = FALSE)
  for (cv in covs) means[[paste0("Cov_mean:", cv)]] <- as.numeric(tapply(d[[cv]], d$A, mean))

  usable <- pairs$a %in% levels(d$A) & pairs$b %in% levels(d$A)
  Lc <- L[pairs$b[usable], , drop = FALSE] - L[pairs$a[usable], , drop = FALSE]
  cc <- lincomb(Lc)
  est <- se <- dfc <- rep(NA_real_, nrow(pairs))
  est[usable] <- cc$est; se[usable] <- cc$se; dfc[usable] <- cc$df
  contrasts <- data.frame(Contrast = paste(pairs$b, "−", pairs$a),
                          Group_a = pairs$a, Group_b = pairs$b,
                          Estimate = est, SE = se, df = dfc,
                          t = est / se,
                          P_value = 2 * stats::pt(-abs(est / se), dfc),
                          Test_type = if (robust) "hc2_bm" else "classical",
                          stringsAsFactors = FALSE)

  ## --- comparisons at chosen values of the covariate (one covariate only) -----
  at_tab <- jn <- NULL
  if (!is.null(fit_sep) && length(covs) == 1 && any(usable)) {
    cv <- covs
    x <- d[[cv]]
    pts <- at_values[is.finite(at_values)]
    if (!length(pts)) pts <- unname(stats::quantile(x, c(0.25, 0.5, 0.75)))
    pts <- sort(unique(signif(pts, 6)))
    pu <- pairs[usable, , drop = FALSE]
    rows <- lapply(pts, function(p) {
      Lp <- t2b_emm_L(fit_sep, d, "A", factors, stats::setNames(list(p), cv))
      Lpc <- Lp[pu$b, , drop = FALSE] - Lp[pu$a, , drop = FALSE]
      r <- t2b_lincomb(fit_sep, Lpc)
      data.frame(At = p, Contrast = paste(pu$b, "−", pu$a), Estimate = r$est,
                 SE = r$se, df = r$df,
                 P_value = 2 * stats::pt(-abs(r$est / r$se), r$df),
                 Outside = p < min(x) || p > max(x),
                 stringsAsFactors = FALSE)
    })
    at_tab <- do.call(rbind, rows)
    m <- nrow(at_tab)
    at_tab$P_adj <- stats::p.adjust(at_tab$P_value, "holm")
    at_tab$m <- m
    qb <- stats::qt(1 - alpha / (2 * m), at_tab$df)
    at_tab$Conf_level <- 1 - alpha / m
    at_tab$CI_low <- at_tab$Estimate - qb * at_tab$SE
    at_tab$CI_high <- at_tab$Estimate + qb * at_tab$SE

    # Johnson-Neyman: the difference is linear in x
    L0 <- t2b_emm_L(fit_sep, d, "A", factors, stats::setNames(list(0), cv))
    L1 <- t2b_emm_L(fit_sep, d, "A", factors, stats::setNames(list(1), cv)) - L0
    V <- stats::vcov(fit_sep); b <- stats::coef(fit_sep)
    qj <- stats::qt(1 - alpha / (2 * nrow(pu)), fit_sep$df.residual)
    jn <- do.call(rbind, lapply(seq_len(nrow(pu)), function(j) {
      c0 <- L0[pu$b[j], names(b)] - L0[pu$a[j], names(b)]
      c1 <- L1[pu$b[j], names(b)] - L1[pu$a[j], names(b)]
      reg <- jn_region(sum(c0 * b), sum(c1 * b), drop(c0 %*% V %*% c0),
                       drop(c0 %*% V %*% c1), drop(c1 %*% V %*% c1), qj,
                       min(x), max(x))
      data.frame(Contrast = paste(pu$b[j], "−", pu$a[j]),
                 Intercept = sum(c0 * b), Slope_diff = sum(c1 * b),
                 Region = if (nrow(reg)) {
                   paste(apply(reg, 1, function(z) paste(signif(z, 4), collapse = "|")),
                         collapse = ";")
                 } else "",
                 N_regions = nrow(reg), X_min = min(x), X_max = max(x),
                 Conf_level = 1 - alpha / nrow(pu), stringsAsFactors = FALSE)
    }))
  }

  ## --- the covariate against the groups -------------------------------------------
  balance <- do.call(rbind, lapply(covs, function(cv) {
    x <- d[[cv]]
    pb <- tryCatch({
      a <- stats::anova(stats::lm(x ~ C, data.frame(x = x, C = d$C)))
      a[["Pr(>F)"]][1]
    }, error = function(e) NA_real_)
    xm <- mean(x)
    out_g <- levels(d$A)[vapply(levels(d$A), function(l) {
      v <- x[d$A == l]; xm < min(v) || xm > max(v)
    }, logical(1))]
    data.frame(Covariate = cv, Mean = xm, P_value = pb,
               Outside = paste(out_g, collapse = ", "), stringsAsFactors = FALSE)
  }))

  diag <- t2b_diagnostics(fit, d$C)

  list(status = "ok", fit = fit, fit_sep = fit_sep, data = d, terms = tab,
       slopes = slopes, parallel = par, group_slopes = group_slopes,
       means = means, contrasts = contrasts, at = at_tab, jn = jn,
       balance = balance, diag = diag, n = nrow(d), df_res = df_res,
       sigma = stats::sigma(fit), robust = robust)
}

#' ANCOVA of every response.
#'
#' @param data the analysed units (one row per unit).
#' @param responses,group,covariates,factor2 the columns.
#' @param comparisons "all" or "control"; reference the control level.
#' @param at values of the covariate at which to compare the groups when the
#'   slopes are not parallel (NULL: the quartiles).
#' @return list(kind = "ancova", ...).
ancova_analysis <- function(data, responses, group, covariates, factor2 = NULL,
                            alpha = 0.05, roles = NULL,
                            adjust = c(confirmatory = "holm", exploratory = "BH"),
                            comparisons = "all", reference = NULL, at = NULL) {
  responses <- unique(responses)
  has_B <- !is.null(factor2) && nzchar(factor2)
  role_of <- t2b_roles(responses, roles)
  covs <- paste0("x", seq_along(covariates))
  cov_names <- stats::setNames(covariates, covs)
  lv_all <- levels(droplevels(as_ordered_factor(data[[group]])))
  ref <- if (!is.null(reference) && reference %in% lv_all) reference else lv_all[1]
  lv_all <- c(ref, setdiff(lv_all, ref))
  pairs <- t2b_pairs(lv_all, comparisons, ref)
  at <- suppressWarnings(as.numeric(at %||% numeric(0)))

  res <- lapply(responses, function(r) {
    d <- data.frame(y = as_numeric_response(data[[r]]),
                    A = factor(as.character(data[[group]]), levels = lv_all),
                    stringsAsFactors = FALSE)
    if (has_B) d$B <- as_ordered_factor(data[[factor2]])
    for (i in seq_along(covs)) d[[covs[i]]] <- as_numeric_response(data[[covariates[i]]])
    d$.row <- seq_len(nrow(data))
    d <- d[stats::complete.cases(d), , drop = FALSE]
    rownames(d) <- d$.row
    d$A <- droplevels(d$A)
    if (has_B) d$B <- droplevels(d$B)
    if (nlevels(d$A) < 2 || min(table(d$A)) < ANCOVA_MIN_PER_GROUP ||
        (has_B && (nlevels(d$B) < 2 || any(table(d$A, d$B) == 0)))) {
      return(list(status = "too_few", n = nrow(d)))
    }
    ancova_one(d, covs, has_B, alpha, pairs, at)
  })
  names(res) <- responses

  bind <- function(field, extra = NULL) {
    x <- do.call(rbind, lapply(responses, function(r) {
      o <- res[[r]][[field]]
      if (is.null(o) || !nrow(o)) return(NULL)
      cbind(data.frame(Parameter = r, Family = unname(role_of[r]),
                       stringsAsFactors = FALSE), o)
    }))
    if (!is.null(x)) rownames(x) <- NULL
    x
  }
  rename_cov <- function(x, col) {
    if (!is.null(x) && col %in% names(x)) {
      hit <- x[[col]] %in% names(cov_names)
      x[[col]][hit] <- cov_names[x[[col]][hit]]
    }
    x
  }
  terms <- bind("terms")
  if (!is.null(terms)) {
    lab <- c(A = group, B = factor2 %||% "", `A:B` = paste(group, "×", factor2 %||% ""))
    terms$Term <- ifelse(terms$Term %in% names(lab), lab[terms$Term],
                         cov_names[terms$Term])
    terms$Term_key <- sub("^cov:x([0-9]+)$", "cov\\1", terms$Term_key)
    terms <- t2b_adjust_terms(terms, adjust)
  }
  contrasts <- t2b_adjust_contrasts(bind("contrasts"), alpha, adjust)
  means <- bind("means")
  if (!is.null(means)) {
    nm <- names(means)
    for (cv in covs) nm[nm == paste0("Cov_mean:", cv)] <- paste0("Cov_mean:", cov_names[cv])
    names(means) <- nm
  }
  parallel <- do.call(rbind, lapply(responses, function(r) {
    p <- res[[r]]$parallel
    if (is.null(p)) return(NULL)
    data.frame(Parameter = r, Family = unname(role_of[r]), p, stringsAsFactors = FALSE)
  }))
  model <- do.call(rbind, lapply(responses, function(r) {
    o <- res[[r]]
    data.frame(Parameter = r, Family = unname(role_of[r]), Status = o$status,
               N = o$n %||% NA_integer_, Df_res = o$df_res %||% NA_real_,
               Sigma = o$sigma %||% NA_real_,
               R2 = if (!is.null(o$fit)) summary(o$fit)$r.squared else NA_real_,
               Robust = isTRUE(o$robust), stringsAsFactors = FALSE)
  }))

  list(kind = "ancova", responses = responses, group = group, factor2 = if (has_B) factor2,
       covariates = covariates, cov_names = cov_names, levels = lv_all,
       reference = if (identical(comparisons, "control")) ref,
       comparisons = comparisons, alpha = alpha, roles = role_of,
       results = res, model = model, terms = terms, means = means,
       contrasts = contrasts,
       slopes = rename_cov(bind("slopes"), "Covariate"),
       group_slopes = rename_cov(bind("group_slopes"), "Covariate"),
       parallel = parallel, at = bind("at"), jn = bind("jn"),
       at_covariate = if (length(covariates) == 1) covariates,
       balance = rename_cov(bind("balance"), "Covariate"),
       diag = bind("diag"))
}

## ---------------------------------------------------------------------------
## Sources (references.R cites them when an ANCOVA or a regression ran).
## ---------------------------------------------------------------------------
register_refs(
  bauer2005 = list(apa = "Bauer, D. J., & Curran, P. J. (2005). Probing interactions in fixed and multilevel regression: Inferential and graphical techniques. Multivariate Behavioral Research, 40(3), 373–400.",
                   doi = "10.1207/s15327906mbr4003_5"),
  miller2001 = list(apa = "Miller, G. A., & Chapman, J. P. (2001). Misunderstanding analysis of covariance. Journal of Abnormal Psychology, 110(1), 40–48.",
                    doi = "10.1037/0021-843X.110.1.40"),
  searle1980 = list(apa = "Searle, S. R., Speed, F. M., & Milliken, G. A. (1980). Population marginal means in the linear model: An alternative to least squares means. The American Statistician, 34(4), 216–221.",
                    doi = "10.1080/00031305.1980.10483031"),
  cook1977 = list(apa = "Cook, R. D. (1977). Detection of influential observation in linear regression. Technometrics, 19(1), 15–18.",
                  doi = "10.1080/00401706.1977.10489493")
)

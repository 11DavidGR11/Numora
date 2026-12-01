## ---------------------------------------------------------------------------
## stats_friedman.R -- non-parametric analyses of repeated measures and of two
## factors. (UTF-8)
##
## Tanda 5 (deseables, 02-10-2026):
##
##   * Friedman (1937): three or more conditions measured on the same units
##     (or treatments in blocks with one unit per block and treatment). The
##     conditions are ranked within each unit, and the test asks whether some
##     condition tends to rank higher. Effect size: Kendall's W (Kendall &
##     Babington Smith, 1939), from 0 (no agreement between units) to 1 (every
##     unit ranks the conditions the same way). Pairs afterwards: Conover's
##     test on the rank sums (Conover & Iman, 1981; Pereira et al., 2015) or
##     the Wilcoxon signed-rank test of each pair, both with Holm.
##   * Two factors without normality: the aligned rank transform (ART;
##     Wobbrock et al., 2011) and the ANOVA-type statistic (ATS; Akritas et
##     al., 1997; Brunner et al., 1997). The ART aligns the response for each
##     effect (removes every other effect), ranks it and runs the ordinary
##     factorial ANOVA on the ranks, reading only that effect. The ATS works on
##     the relative effects of the cells and does not assume equal variances;
##     since the closing of Numora 2.0.0 on pseudo-ranks (Brunner et al.,
##     2017: unweighted relative effects, NA-15).
##     Both in base R and car (no ARTool, no rankFD).
##
## Checked against PMCMRplus and rstatix in the tests and by simulation
## (Developer/Numora/tests/simulation/tanda5/).
## ---------------------------------------------------------------------------

#' Fewest complete units for the Friedman test.
FRIEDMAN_MIN_N <- 3L
#' Fewest units in each cell for the two-factor rank analyses.
RANK2_MIN_CELL <- 2L

#' The post hoc procedures offered after Friedman.
FRIEDMAN_POSTHOC <- c("conover", "wilcoxon")

#' Units x conditions matrix of one response (complete units only); several
#' rows of a unit in one condition are averaged.
friedman_matrix <- function(data, response, group, unit) {
  y <- as_numeric_response(data[[response]])
  g <- as_ordered_factor(data[[group]])
  u <- as.character(data[[unit]])
  ok <- !is.na(y) & !is.na(g) & !is.na(u)
  if (!any(ok)) return(NULL)
  m <- tapply(y[ok], list(u[ok], droplevels(g[ok])), mean)
  m <- m[stats::complete.cases(m), , drop = FALSE]
  m
}

#' Conover's all-pairs test after Friedman, on the rank sums within units.
#'
#' |R_i - R_j| / sqrt(2 (n A - sum R^2) / ((n - 1)(k - 1))) is a t with
#' (n - 1)(k - 1) degrees of freedom, where A is the sum of the squared ranks
#' (Conover, 1999; Pereira et al., 2015).
friedman_conover <- function(m) {
  r <- t(apply(m, 1, rank))
  n <- nrow(r); k <- ncol(r)
  Rs <- colSums(r); A <- sum(r^2)
  den <- 2 * (n * A - sum(Rs^2)) / ((n - 1) * (k - 1))
  cb <- utils::combn(k, 2)
  do.call(rbind, lapply(seq_len(ncol(cb)), function(j) {
    i1 <- cb[1, j]; i2 <- cb[2, j]
    tt <- if (den > 0) (Rs[i2] - Rs[i1]) / sqrt(den) else NA_real_
    data.frame(Level1 = colnames(m)[i1], Level2 = colnames(m)[i2],
               Diff_rank = (Rs[i2] - Rs[i1]) / n, Statistic = unname(tt),
               df = (n - 1) * (k - 1),
               P_value = if (is.na(tt)) NA_real_ else 2 * stats::pt(-abs(unname(tt)), (n - 1) * (k - 1)),
               stringsAsFactors = FALSE)
  }))
}

#' The Wilcoxon signed-rank test of each pair of conditions (exact without
#' ties or zeros and with fewer than 50 units, as paired_inference(), and with
#' the differences without floating-point noise, snap_diffs()).
friedman_wilcoxon <- function(m) {
  k <- ncol(m)
  cb <- utils::combn(k, 2)
  do.call(rbind, lapply(seq_len(ncol(cb)), function(j) {
    i1 <- cb[1, j]; i2 <- cb[2, j]
    d <- snap_diffs(m[, i2] - m[, i1])
    exact <- length(d) < 50 && !anyDuplicated(abs(d)) && !any(d == 0)
    w <- tryCatch(suppressWarnings(stats::wilcox.test(d, exact = exact, correct = !exact)),
                  error = function(e) NULL)
    data.frame(Level1 = colnames(m)[i1], Level2 = colnames(m)[i2],
               Diff_rank = stats::median(d),
               Statistic = if (is.null(w)) NA_real_ else unname(w$statistic),
               df = NA_real_, P_value = if (is.null(w)) NA_real_ else w$p.value,
               stringsAsFactors = FALSE)
  }))
}

#' The Friedman test of one response, Kendall's W and the pairs.
#'
#' @param data long data: one row per unit and condition.
#' @param unit the column of the unit (the block).
#' @param posthoc "conover" or "wilcoxon"; the p of the pairs is corrected with
#'   Holm.
#' @return list(response, n, k, statistic, df, p, W, summary (condition, n,
#'   median, mean rank), pairs, posthoc, status).
friedman_one <- function(data, response, group, unit, posthoc = "conover") {
  m <- friedman_matrix(data, response, group, unit)
  out <- list(response = response, n = if (is.null(m)) 0L else nrow(m),
              k = if (is.null(m)) 0L else ncol(m), status = "ok",
              posthoc = if (posthoc %in% FRIEDMAN_POSTHOC) posthoc else "conover")
  if (is.null(m) || ncol(m) < 3) { out$status <- "few_conditions"; return(out) }
  if (nrow(m) < FRIEDMAN_MIN_N) { out$status <- "too_few"; return(out) }
  ft <- stats::friedman.test(m)
  n <- nrow(m); k <- ncol(m)
  out$statistic <- unname(ft$statistic); out$df <- unname(ft$parameter)
  out$p <- ft$p.value
  out$W <- out$statistic / (n * (k - 1))
  r <- t(apply(m, 1, rank))
  out$summary <- data.frame(Level = colnames(m), n = n,
                            Median = apply(m, 2, stats::median),
                            Mean_rank = colMeans(r), stringsAsFactors = FALSE)
  pr <- if (identical(out$posthoc, "wilcoxon")) friedman_wilcoxon(m) else friedman_conover(m)
  pr$P_adj <- stats::p.adjust(pr$P_value, "holm", n = nrow(pr))   # one without p counts in m
  out$pairs <- pr
  out$matrix <- m
  out
}

#' Friedman for every response.
friedman_analysis <- function(data, responses, group, unit, posthoc = "conover") {
  res <- lapply(responses, function(r) friedman_one(data, r, group, unit, posthoc))
  names(res) <- responses
  list(results = res, group = group, unit = unit,
       posthoc = if (posthoc %in% FRIEDMAN_POSTHOC) posthoc else "conover")
}

## ---------------------------------------------------------------------------
## Two factors: aligned rank transform and ANOVA-type statistic
## ---------------------------------------------------------------------------

#' The complete rows of one response with two factors.
rank2_data <- function(data, response, A, B) {
  d <- data.frame(y = as_numeric_response(data[[response]]),
                  A = as_ordered_factor(data[[A]]), B = as_ordered_factor(data[[B]]))
  d <- d[stats::complete.cases(d), , drop = FALSE]
  d$A <- droplevels(d$A); d$B <- droplevels(d$B)
  d
}

#' The aligned rank transform ANOVA of one response (Wobbrock et al., 2011).
#'
#' For each effect the response is aligned: the cell mean is removed (leaving
#' the residual) and the estimated effect is added back (for A, the mean of
#' its level minus the grand mean; for the interaction, the cell mean minus
#' both marginal means plus the grand mean; observation-weighted means, as
#' ARTool). The aligned values are ranked (mid-ranks) and the full factorial
#' model is fitted to the ranks with sum-to-zero contrasts; only the F of that
#' effect is read (type III, car::Anova).
#'
#' @return data.frame(Effect, F, df1, df2, P_value, Eta2_p).
art_anova <- function(d) {
  y <- d$y; A <- d$A; B <- d$B
  gm <- mean(y)
  mA <- stats::ave(y, A); mB <- stats::ave(y, B); mAB <- stats::ave(y, A, B)
  resid <- y - mAB
  eff <- list(A = mA - gm, B = mB - gm, AB = mAB - mA - mB + gm)
  term <- c(A = "A", B = "B", AB = "A:B")
  rows <- lapply(names(eff), function(e) {
    r <- rank(resid + eff[[e]])
    fit <- stats::lm(r ~ A * B, data = data.frame(r = r, A = A, B = B),
                     contrasts = list(A = "contr.sum", B = "contr.sum"))
    an <- car::Anova(fit, type = 3)
    i <- match(term[[e]], rownames(an))
    F <- an[i, "F value"]; df1 <- an[i, "Df"]; df2 <- an["Residuals", "Df"]
    data.frame(Effect = e, F = F, df1 = df1, df2 = df2, P_value = an[i, "Pr(>F)"],
               Eta2_p = F * df1 / (F * df1 + df2), stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

#' The ANOVA-type statistic of a two-factor design on PSEUDO-RANKS (Brunner,
#' Konietschke, Pauly & Puri, 2017; Akritas et al., 1997; Brunner et al.,
#' 1997).
#'
#' The unweighted relative effect of cell i is psi_i = integral G dF_i, with
#' G = (1/d) sum_r F_r the unweighted mean of the d cell distributions; it is
#' estimated with the pseudo-ranks, N G(x) + 1/2 (mid-ranks in the normalised
#' distribution functions). Up to Numora 1.2 the cells were compared on the
#' ordinary ranks among all N, whose relative effects weigh each cell by its
#' size: with unequal cells the hypothesis -- and the answer -- depended on
#' how many units each cell had (NA-15). With equal cells both coincide.
#'
#' Covariance (Brunner et al., 2017): psi_hat - psi is, to first order, a sum
#' over the cells r of independent means of the vectors Y_rk with entries
#' Y_rk,i = 1{i = r} G(X_rk) - (1/d) F_i(X_rk); V = N sum_r S_r / n_r with
#' S_r their sample covariance in cell r. For an effect with contrast matrix
#' C, T = C'(CC')^- C and F = N psi' T psi / tr(T V), referred to an F with
#' f1 = tr(TV)^2 / tr(TVTV) and f2 = tr(TV)^2 / sum_r tr((T V_r)^2) / (n_r - 1),
#' V_r = N S_r / n_r -- with a diagonal V the f2 of Brunner et al. (1997).
#'
#' When the cells compared by an effect do not overlap at all (complete
#' separation; with 4 units per cell under H0 about 1 sample in 200 for the
#' interaction), the estimated variance in its direction is zero and F is not
#' defined. If the relative effects show no effect either (the separated
#' cells balance out), the p-value is 1; otherwise that effect is tested with
#' the ranks among all N (ats_anova_ranks()), whose variances stay positive,
#' and named in the attribute "rank_fallback".
#'
#' @return data.frame(Effect, F, df1, df2, P_value), with the relative effects
#'   of the cells as attribute "cells".
ats_anova <- function(d) {
  N <- nrow(d)
  a <- nlevels(d$A); b <- nlevels(d$B)
  cell <- interaction(d$A, d$B, lex.order = TRUE, drop = FALSE)
  ni <- as.numeric(table(cell))
  if (any(ni < RANK2_MIN_CELL)) return(NULL)
  nc <- length(ni)
  ci <- as.integer(cell)
  # normalised distribution function of each cell at every observation:
  # Fm[k, i] = F_i(X_k) = (#{X_i < x} + #{X_i == x} / 2) / n_i
  Fm <- vapply(seq_len(nc), function(i) {
    yi <- d$y[ci == i]
    (vapply(d$y, function(x) sum(yi < x) + sum(yi == x) / 2, numeric(1))) / ni[i]
  }, numeric(N))
  Fm <- matrix(Fm, N, nc)
  G <- rowMeans(Fm)
  psi <- vapply(seq_len(nc), function(i) mean(G[ci == i]), numeric(1))
  Vr <- lapply(seq_len(nc), function(r) {
    k <- ci == r
    Y <- -Fm[k, , drop = FALSE] / nc
    Y[, r] <- Y[, r] + G[k]
    N * stats::cov(Y) / ni[r]
  })
  V <- Reduce(`+`, Vr)
  Pm <- function(m) diag(m) - matrix(1 / m, m, m)
  Jm <- function(m) matrix(1 / m, 1, m)
  Cs <- list(A = kronecker(Pm(a), Jm(b)), B = kronecker(Jm(a), Pm(b)),
             AB = kronecker(Pm(a), Pm(b)))
  rows <- lapply(names(Cs), function(e) {
    C <- Cs[[e]]
    Tm <- t(C) %*% ginv_svd(C %*% t(C)) %*% C
    TV <- Tm %*% V
    trTV <- sum(diag(TV))
    num <- as.numeric(N * t(psi) %*% Tm %*% psi)
    if (!is.finite(trTV) || trTV <= 1e-12) {
      # no variance in the direction of the effect: with no effect either
      # (the separated cells balance out), nothing to test; otherwise the
      # ranks among all N decide
      if (num > 1e-12) return(NULL)
      return(data.frame(Effect = e, F = 0, df1 = NA_real_, df2 = NA_real_,
                        P_value = 1, stringsAsFactors = FALSE))
    }
    F <- num / trTV
    f1 <- trTV^2 / sum(diag(TV %*% TV))
    f2 <- trTV^2 / sum(vapply(seq_len(nc), function(r) {
      TVr <- Tm %*% Vr[[r]]
      sum(diag(TVr %*% TVr)) / (ni[r] - 1)
    }, numeric(1)))
    data.frame(Effect = e, F = F, df1 = f1, df2 = f2,
               P_value = stats::pf(F, f1, f2, lower.tail = FALSE),
               stringsAsFactors = FALSE)
  })
  fb <- names(Cs)[vapply(rows, is.null, TRUE)]
  if (length(fb)) {
    rk <- ats_anova_ranks(d)
    rows[names(Cs) %in% fb] <- split(rk[rk$Effect %in% fb, , drop = FALSE],
                                     rk$Effect[rk$Effect %in% fb])[fb]
  }
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  attr(out, "cells") <- data.frame(Cell = levels(cell), n = ni, Rel_effect = psi,
                                   stringsAsFactors = FALSE)
  attr(out, "rank_fallback") <- fb
  out
}

#' The ANOVA-type statistic on the ordinary ranks among all N (Brunner et
#' al., 1997), as Numora 1.2 computed it: kept for the simulation of
#' Developer/Numora/tests/simulation/na15/ and for the tests.
ats_anova_ranks <- function(d) {
  N <- nrow(d)
  R <- rank(d$y)
  a <- nlevels(d$A); b <- nlevels(d$B)
  cell <- interaction(d$A, d$B, lex.order = TRUE, drop = FALSE)
  ni <- as.numeric(table(cell))
  if (any(ni < RANK2_MIN_CELL)) return(NULL)
  p <- (tapply(R, cell, mean) - 0.5) / N
  s2 <- tapply(R, cell, stats::var) / N^2
  V <- N * diag(as.numeric(s2 / ni), nrow = length(ni))
  L <- diag(1 / (ni - 1), nrow = length(ni))
  Pm <- function(m) diag(m) - matrix(1 / m, m, m)
  Jm <- function(m) matrix(1 / m, 1, m)
  Cs <- list(A = kronecker(Pm(a), Jm(b)), B = kronecker(Jm(a), Pm(b)),
             AB = kronecker(Pm(a), Pm(b)))
  do.call(rbind, lapply(names(Cs), function(e) {
    C <- Cs[[e]]
    Tm <- t(C) %*% ginv_svd(C %*% t(C)) %*% C
    TV <- Tm %*% V
    trTV <- sum(diag(TV))
    F <- as.numeric(N * t(p) %*% Tm %*% p / trTV)
    f1 <- trTV^2 / sum(diag(TV %*% TV))
    DT <- diag(diag(Tm), nrow = nrow(Tm))
    f2 <- trTV^2 / sum(diag(DT %*% DT %*% V %*% V %*% L))
    data.frame(Effect = e, F = F, df1 = f1, df2 = f2,
               P_value = stats::pf(F, f1, f2, lower.tail = FALSE),
               stringsAsFactors = FALSE)
  }))
}

#' Moore-Penrose inverse (MASS::ginv without MASS).
ginv_svd <- function(X, tol = sqrt(.Machine$double.eps)) {
  s <- svd(X)
  pos <- s$d > max(tol * s$d[1L], 0)
  if (!any(pos)) return(array(0, dim(X)[2L:1L]))
  s$v[, pos, drop = FALSE] %*% ((1 / s$d[pos]) * t(s$u[, pos, drop = FALSE]))
}

#' ART and ATS for every response of a two-factor design.
#' @return list(results = per response list(response, n, status, art, ats),
#'   A, B).
rank_twoway_analysis <- function(data, responses, A, B) {
  res <- lapply(responses, function(r) {
    d <- rank2_data(data, r, A, B)
    out <- list(response = r, n = nrow(d), status = "ok")
    cells <- table(d$A, d$B)
    if (nlevels(d$A) < 2 || nlevels(d$B) < 2 || any(cells < RANK2_MIN_CELL)) {
      out$status <- "cells"
      return(out)
    }
    out$art <- tryCatch(art_anova(d), error = function(e) NULL)
    out$ats <- tryCatch(ats_anova(d), error = function(e) NULL)
    out
  })
  names(res) <- responses
  list(results = res, A = A, B = B)
}

## ---------------------------------------------------------------------------
## stats_lm_robust.R -- inference for a linear model whose errors may have
## different variances: heteroscedasticity-consistent covariances (HC2, HC3,
## HC4), the Bell-McCaffrey degrees of freedom of a contrast, and the wild
## bootstrap of a Wald test. Base R only. (UTF-8)
##
## Cierre de Numora 2.0.0 (05-10-2026), after the audit of 04-10-2026:
##
##
##  * NA-8, treatments in blocks with one unit per cell (stats_block.R): HC2
##    with the Bell-McCaffrey degrees of freedom (Bell & McCaffrey, 2002;
##    Imbens & Kolesár, 2016) instead of HC3 with the residual degrees of
##    freedom;
##  * the ANCOVA with groups of different size and the small one more variable
##    (stats_ancova.R): the tests of the terms with HC2 and the approximate
##    Hotelling T^2 of Pustejovsky & Tipton (2018), the pairs and the adjusted
##    means with HC2 and Bell-McCaffrey, and the parallel-slopes test by wild
##    bootstrap of the HC3 Wald statistic (Wu, 1986; Davidson & Flachaire,
##    2008).
##
## Both chosen by simulation: Developer/Numora/tests/simulation/na8/ and
## Developer/Numora/tests/simulation/ancova-hetero/.
## ---------------------------------------------------------------------------

#' The pieces of a least-squares fit that the robust inference needs.
#'
#' @param X design matrix (full column rank), y response.
#' @return list(X, y, XtXi, beta, fitted, e, h, n, k, df), or NULL when X is
#'   rank deficient or some unit has leverage 1.
lmr_fit <- function(X, y) {
  X <- as.matrix(X)
  qx <- qr(X)
  if (qx$rank < ncol(X)) return(NULL)
  XtXi <- tryCatch(solve(crossprod(X)), error = function(e) NULL)
  if (is.null(XtXi)) return(NULL)
  dimnames(XtXi) <- list(colnames(X), colnames(X))
  beta <- drop(XtXi %*% crossprod(X, y))
  names(beta) <- colnames(X)
  fitted <- drop(X %*% beta)
  h <- rowSums((X %*% XtXi) * X)
  if (any(h > 1 - 1e-8)) return(NULL)
  list(X = X, y = y, XtXi = XtXi, beta = beta, fitted = fitted, e = y - fitted,
       h = h, n = nrow(X), k = ncol(X), df = nrow(X) - ncol(X))
}

#' The weights of the squared residuals in an HC covariance: HC2 divides by
#' 1 - h, HC3 by (1 - h)^2 (MacKinnon & White, 1985), HC4 by (1 - h)^delta
#' with delta = min(4, n h / k) (Cribari-Neto, 2004, doi
#' 10.1016/S0167-9473(02)00366-3; only in the simulation of the ANCOVA).
lmr_hc_scale <- function(h, n, k, type = "HC3") {
  switch(type,
         HC0 = rep(1, length(h)),
         HC2 = 1 / (1 - h),
         HC3 = 1 / (1 - h)^2,
         HC4 = 1 / (1 - h)^pmin(4, n * h / k),
         stop("unknown HC type: ", type))
}

#' Heteroscedasticity-consistent covariance of the coefficients.
lmr_vcov <- function(p, type = "HC3") {
  w <- p$e^2 * lmr_hc_scale(p$h, p$n, p$k, type)
  V <- p$XtXi %*% crossprod(p$X, p$X * w) %*% p$XtXi
  dimnames(V) <- list(names(p$beta), names(p$beta))
  V
}

#' Bell-McCaffrey degrees of freedom of the HC2 variance of the contrast
#' c' beta: the HC2 variance is a quadratic form in the errors, and its
#' Satterthwaite degrees of freedom under homoscedastic errors are
#' tr(D M)^2 / tr(D M D M), with M = I - H and D = diag(a^2 / (1 - h)),
#' a = X (X'X)^-1 c (Bell & McCaffrey, 2002; Imbens & Kolesár, 2016). With a
#' one-way design and the contrast of two groups it is the Welch-Satterthwaite
#' df of those two groups computed with equal variances (2 (n - 1) when both
#' have n units).
#'
#' @param cvec contrast over the coefficients (named like p$beta).
#' @return the degrees of freedom (the residual df when n is too large to
#'   build the n x n matrix: with hundreds of units both agree).
lmr_bm_df <- function(p, cvec) {
  if (p$n > 2000) return(p$df)
  a <- drop(p$X %*% (p$XtXi %*% cvec))
  M <- diag(p$n) - p$X %*% p$XtXi %*% t(p$X)
  DM <- (a^2 / (1 - p$h)) * M
  den <- sum(DM * t(DM))
  if (!is.finite(den) || den <= 0) return(p$df)
  min(p$df, sum(diag(DM))^2 / den)
}

#' Contrasts c' beta with HC2 standard errors and Bell-McCaffrey degrees of
#' freedom.
#'
#' @param C matrix of contrasts, one per row, columns named like p$beta.
#' @return data frame (Estimate, SE, df, t, P_value).
lmr_contrasts_bm <- function(p, C) {
  C <- C[, names(p$beta), drop = FALSE]
  V <- lmr_vcov(p, "HC2")
  est <- drop(C %*% p$beta)
  se <- sqrt(pmax(0, rowSums((C %*% V) * C)))
  df <- vapply(seq_len(nrow(C)), function(i) lmr_bm_df(p, C[i, ]), numeric(1))
  tt <- est / se
  data.frame(Estimate = est, SE = se, df = df, t = tt,
             P_value = 2 * stats::pt(-abs(tt), df), row.names = NULL)
}

#' Test of the linear hypothesis L beta = 0 with the HC2 covariance and the
#' approximate Hotelling T^2 of Pustejovsky & Tipton (2018) -- their HTZ test
#' with every unit its own cluster, where CR2 is HC2. Under homoscedastic
#' normal errors the HC2 estimate of the covariance of L b, standardised by
#' its expectation, is matched to a Wishart with eta degrees of freedom by
#' its total variance: eta = q (q + 1) / sum_{s,t} Var(D_st), each variance
#' 2 tr(C_st M C_st M) for the quadratic form D_st = e' M C_st M e. Then
#' (eta - q + 1) / (eta q) W follows an F(q, eta - q + 1). With q = 1 it is
#' the t of the contrast with HC2 and Bell-McCaffrey degrees of freedom.
#'
#' @return list(stat = the F, df1 = q, df2, p); NA when undefined.
lmr_htz_test <- function(p, L) {
  L <- L[, names(p$beta), drop = FALSE]
  q <- nrow(L)
  na <- list(stat = NA_real_, df1 = q, df2 = NA_real_, p = NA_real_)
  G <- L %*% p$XtXi %*% t(p$X)
  Om <- G %*% t(G)                                   # E(V) / sigma^2
  ev <- eigen(Om, symmetric = TRUE)
  if (any(ev$values <= 1e-12 * max(ev$values))) return(na)
  Wh <- ev$vectors %*% (t(ev$vectors) / sqrt(ev$values))   # Om^(-1/2)
  Gt <- Wh %*% G
  b <- drop(L %*% p$beta)
  V <- G %*% (t(G) * (p$e^2 / (1 - p$h)))
  W <- tryCatch(drop(t(b) %*% solve(V, b)), error = function(e) NA_real_)
  if (!is.finite(W)) return(na)
  if (p$n > 2000) {
    eta <- p$df
  } else {
    M <- diag(p$n) - p$X %*% p$XtXi %*% t(p$X)
    tot <- 0
    for (s in seq_len(q)) for (t in seq_len(q)) {
      CM <- (Gt[s, ] * Gt[t, ] / (1 - p$h)) * M
      tot <- tot + 2 * sum(CM * t(CM))
    }
    eta <- q * (q + 1) / tot
  }
  if (!is.finite(eta) || eta <= q - 1) return(na)
  f <- (eta - q + 1) / (eta * q) * W
  list(stat = f, df1 = q, df2 = eta - q + 1,
       p = stats::pf(f, q, eta - q + 1, lower.tail = FALSE))
}

#' Rademacher weights of a wild bootstrap: n x B signs, reproducible with the
#' seed and without touching the random state of the session.
lmr_rademacher <- function(n, B, seed) {
  with_seed(seed, matrix(sample(c(-1, 1), n * B, replace = TRUE), n, B))
}

#' Wald statistic (L b)' (L V L')^-1 (L b) for each column of a matrix of
#' estimates of L b (q x B) and the entries of L V L' (one row per pair r <= s
#' of the q x q matrix, B columns).
lmr_quad <- function(num, S, q) {
  if (q == 1) return(drop(num)^2 / drop(S))
  idx <- which(upper.tri(diag(q), diag = TRUE), arr.ind = TRUE)
  vapply(seq_len(ncol(num)), function(b) {
    m <- matrix(0, q, q)
    m[idx] <- S[, b]; m[idx[, 2:1, drop = FALSE]] <- S[, b]
    v <- tryCatch(solve(m, num[, b]), error = function(e) NULL)
    if (is.null(v)) NA_real_ else sum(num[, b] * v)
  }, numeric(1))
}

#' Wild bootstrap test of the linear hypothesis L beta = 0 with the HC3 Wald
#' statistic (Wu, 1986; Davidson & Flachaire, 2008): the data are rebuilt
#' from the fit RESTRICTED to the hypothesis plus its residuals, each with a
#' random sign (Rademacher), so that every unit keeps its own variance; the p
#' is the share of rebuilt data sets whose statistic is at least the observed
#' one.
#'
#' @param L q x k hypothesis matrix (columns named like p$beta).
#' @param B bootstrap samples; seed their seed.
#' @return list(stat = Wald / q, df1 = q, p, B).
lmr_wild_wald <- function(p, L, B = 1999L, seed = 20261005L, type = "HC3") {
  L <- L[, names(p$beta), drop = FALSE]
  q <- nrow(L)
  sc <- lmr_hc_scale(p$h, p$n, p$k, type)
  G <- L %*% p$XtXi %*% t(p$X)                       # L b = G y
  idx <- which(upper.tri(diag(q), diag = TRUE), arr.ind = TRUE)
  GG <- t(vapply(seq_len(nrow(idx)), function(i) G[idx[i, 1], ] * G[idx[i, 2], ],
                 numeric(p$n)))
  if (nrow(idx) == 1) GG <- matrix(GG, nrow = 1)
  stat_of <- function(Y, E) {
    lmr_quad(G %*% Y, GG %*% (E^2 * sc), q)
  }
  W <- stat_of(matrix(p$y), matrix(p$e))
  if (!is.finite(W)) return(list(stat = NA_real_, df1 = q, p = NA_real_, B = B))
  # the fit restricted to L beta = 0
  LXL <- L %*% p$XtXi %*% t(L)
  br <- p$beta - drop(p$XtXi %*% t(L) %*% solve(LXL, L %*% p$beta))
  yr <- drop(p$X %*% br); er <- p$y - yr
  V <- lmr_rademacher(p$n, B, seed)
  Ys <- yr + er * V
  Es <- Ys - p$X %*% (p$XtXi %*% crossprod(p$X, Ys))
  Ws <- stat_of(Ys, Es)
  Ws <- Ws[is.finite(Ws)]
  list(stat = W / q, df1 = q, p = (1 + sum(Ws >= W * (1 - 1e-10))) / (length(Ws) + 1),
       B = length(Ws))
}

## ---------------------------------------------------------------------------
## Sources (references.R). DOIs and the URL checked against Crossref and
## Statistics Canada on 05-10-2026.
## ---------------------------------------------------------------------------
register_refs(
  bell2002 = list(apa = "Bell, R. M., & McCaffrey, D. F. (2002). Bias reduction in standard errors for linear regression with multi-stage samples. Survey Methodology, 28(2), 169–181.",
                  url = "https://www150.statcan.gc.ca/n1/en/catalogue/12-001-X20020029058"),
  imbens2016 = list(apa = "Imbens, G. W., & Kolesár, M. (2016). Robust standard errors in small samples: Some practical advice. The Review of Economics and Statistics, 98(4), 701–712.",
                    doi = "10.1162/REST_a_00552"),
  davidson2008 = list(apa = "Davidson, R., & Flachaire, E. (2008). The wild bootstrap, tamed at last. Journal of Econometrics, 146(1), 162–169.",
                      doi = "10.1016/j.jeconom.2008.08.003"),
  pustejovsky2018 = list(apa = "Pustejovsky, J. E., & Tipton, E. (2018). Small-sample methods for cluster-robust variance estimation and hypothesis testing in fixed effects models. Journal of Business & Economic Statistics, 36(4), 672–683.",
                         doi = "10.1080/07350015.2016.1247004"),
  wu1986 = list(apa = "Wu, C. F. J. (1986). Jackknife, bootstrap and other resampling methods in regression analysis. The Annals of Statistics, 14(4), 1261–1295.",
                doi = "10.1214/aos/1176350142"),
  # the pseudo-ranks of the ATS (stats_friedman.R, NA-15)
  brunner2017 = list(apa = "Brunner, E., Konietschke, F., Pauly, M., & Puri, M. L. (2017). Rank-based procedures in factorial designs: Hypotheses about non-parametric treatment effects. Journal of the Royal Statistical Society: Series B (Statistical Methodology), 79(5), 1463–1485.",
                     doi = "10.1111/rssb.12222")
)

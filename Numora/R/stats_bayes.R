## ---------------------------------------------------------------------------
## stats_bayes.R -- default Bayes factors beside the frequentist analysis.
## (UTF-8)
##
## Tanda 5 (deseables, 02-10-2026). A p-value cannot say that there is no
## difference; a Bayes factor can weigh the evidence for "no difference"
## against "some difference", in both directions. Numora shows it BESIDE the
## frequentist result, never instead of it.
##
##   * Two independent groups and paired differences: the JZS Bayes factor of
##     Rouder et al. (2009), a Cauchy prior on the standardised effect delta
##     with scale r (sqrt(2)/2 by default, "medium"), computed from t alone by
##     one-dimensional numerical integration (stats::integrate) over the
##     mixing variance g (their equation 1).
##   * The posterior of delta under that prior: the likelihood of t given
##     delta is a non-central t with non-centrality delta sqrt(N), so the
##     posterior is proportional to dt(t, nu, delta sqrt(N)) dcauchy(delta, 0,
##     r); it is normalised on a fine grid, and its median and equal-tailed
##     credible interval are read from the cumulative sum.
##   * One factor with three or more groups: the default Bayes factor of
##     Rouder et al. (2012) for the one-way ANOVA (fixed effects with one g,
##     scale r = 1/2, "medium"), one integral over g.
##
## Read with the categories of Jeffreys (1961) as relabelled by Lee and
## Wagenmakers (2013). The JZS t assumes equal variances (Student, not Welch):
## the cards say so. The application does not use BayesFactor; the tests
## compare with it.
## ---------------------------------------------------------------------------

#' Default scale of the Cauchy prior of the t tests ("medium").
BF_R_T <- sqrt(2) / 2
#' Default scale of the one-way ANOVA ("medium").
BF_R_ANOVA <- 1 / 2
#' Ratio of the variances of a pair above which the Student t of its Bayes
#' factor is said to rest on an assumption the Welch analysis beside it does
#' not make (Numora 1.2.0, NB-12); four, as the variance-ratio warning of the
#' diagnostics.
BF_VAR_RATIO_WARN <- 4
#' The prior scales offered: medium, wide and ultrawide (Morey & Rouder's
#' names in BayesFactor).
BF_R_CHOICES <- c(medium = sqrt(2) / 2, wide = 1, ultrawide = sqrt(2))

#' The JZS Bayes factor BF10 of a t statistic (Rouder et al., 2009, eq. 1).
#'
#' @param t the t statistic (Student).
#' @param n1 size of the first group, or the number of pairs.
#' @param n2 size of the second group; NULL for one sample (the differences).
#' @param r scale of the Cauchy prior on delta.
#' @return BF10 (evidence for a difference against none).
bf_jzs_t <- function(t, n1, n2 = NULL, r = BF_R_T) {
  if (!is.finite(t)) return(NA_real_)
  if (is.null(n2)) { N <- n1; nu <- n1 - 1 } else { N <- n1 * n2 / (n1 + n2); nu <- n1 + n2 - 2 }
  if (nu < 1) return(NA_real_)
  lnull <- -(nu + 1) / 2 * log1p(t^2 / nu)
  ## the integrand over g on the log scale, divided by the null likelihood so
  ## that it neither overflows nor underflows; g = exp(v)
  lf <- function(v) {
    g <- exp(v)
    a <- 1 + N * g * r^2
    -0.5 * log(a) - (nu + 1) / 2 * log1p(t^2 / (a * nu)) -
      0.5 * log(2 * pi) - 1.5 * v - 1 / (2 * g) + v - lnull
  }
  bf_integrate_log(lf)
}

#' The integral over v = log g of exp(lf(v)), scaled by its largest value so
#' that it neither overflows nor underflows. Values that cannot be computed
#' far in the tails (g so large that g lambda overflows) count as zero.
bf_integrate_log <- function(lf) {
  safe <- function(v) { x <- lf(v); x[!is.finite(x)] <- -Inf; x }
  opt <- stats::optimize(safe, c(-30, 30), maximum = TRUE)
  mx <- opt$objective
  if (!is.finite(mx)) return(NA_real_)
  val <- tryCatch(stats::integrate(function(v) exp(safe(v) - mx), -Inf, Inf,
                                   rel.tol = 1e-10, subdivisions = 2000L)$value,
                  error = function(e) NA_real_)
  exp(log(val) + mx)
}

#' Posterior of the standardised effect delta under the JZS prior.
#'
#' @return list(median, ci = c(low, high), conf), the equal-tailed credible
#'   interval at level conf.
bf_posterior_delta <- function(t, n1, n2 = NULL, r = BF_R_T, conf = 0.95,
                               n_grid = 8001L) {
  if (!is.finite(t)) return(list(median = NA_real_, ci = c(NA_real_, NA_real_), conf = conf))
  if (is.null(n2)) { N <- n1; nu <- n1 - 1 } else { N <- n1 * n2 / (n1 + n2); nu <- n1 + n2 - 2 }
  est <- t / sqrt(N)
  se <- sqrt(1 / N + est^2 / (2 * nu))
  lo <- min(0, est) - 12 * se; hi <- max(0, est) + 12 * se
  d <- seq(lo, hi, length.out = n_grid)
  ld <- suppressWarnings(stats::dt(t, nu, ncp = d * sqrt(N), log = TRUE)) +
    stats::dcauchy(d, 0, r, log = TRUE)
  ld[!is.finite(ld)] <- -Inf
  w <- exp(ld - max(ld))
  cdf <- cumsum((w[-1] + w[-n_grid]) / 2)
  cdf <- c(0, cdf / cdf[length(cdf)])
  q <- function(p) stats::approx(cdf, d, xout = p, ties = "ordered")$y
  a <- (1 - conf) / 2
  list(median = q(0.5), ci = c(q(a), q(1 - a)), conf = conf)
}

#' The default Bayes factor of a one-way ANOVA (Rouder et al., 2012).
#'
#' y = mu + X theta + e with the a levels coded by a - 1 orthonormal contrasts
#' (every level gets the same prior variance), theta ~ N(0, g sigma^2 I), g ~
#' inverse gamma(1/2, r^2/2), Jeffreys priors on mu and sigma^2. Given g,
#' BF10(g) = |I + g X'X|^(-1/2) (1 - y'X (X'X + I/g)^(-1) X'y / y'y)^(-(N-1)/2)
#' on the centred y and X; the integral over g is one-dimensional.
#'
#' @return BF10 against the model with one mean.
bf_anova_oneway <- function(y, g, r = BF_R_ANOVA) {
  ok <- !is.na(y) & !is.na(g)
  y <- y[ok]; g <- droplevels(as.factor(g[ok]))
  a <- nlevels(g); N <- length(y)
  if (a < 2 || N <= a) return(NA_real_)
  ## a - 1 orthonormal contrasts orthogonal to the constant
  Q <- eigen(diag(a) - matrix(1 / a, a, a), symmetric = TRUE)$vectors[, seq_len(a - 1), drop = FALSE]
  X <- stats::model.matrix(~ g - 1) %*% Q
  X <- scale(X, scale = FALSE); yc <- y - mean(y)
  S <- sum(yc^2)
  if (S <= 0) return(NA_real_)
  e <- eigen(crossprod(X), symmetric = TRUE)
  lam <- pmax(e$values, 0)
  bvec <- as.numeric(crossprod(e$vectors, crossprod(X, yc)))
  lf <- function(v) {
    gg <- exp(v)
    vapply(gg, function(gi) {
      quad <- sum(bvec^2 / (1 / gi + lam))
      -0.5 * sum(log1p(gi * lam)) - (N - 1) / 2 * log1p(-min(quad / S, 1 - 1e-15))
    }, numeric(1)) +
      ## inverse gamma(1/2, r^2/2) density of g, times the Jacobian g
      0.5 * log(r^2 / 2) - lgamma(0.5) - 1.5 * v - r^2 / (2 * exp(v)) + v
  }
  bf_integrate_log(lf)
}

#' The category of a Bayes factor (Jeffreys, 1961; Lee & Wagenmakers, 2013):
#' "h1_extreme", "h1_very_strong", "h1_strong", "h1_moderate", "anecdotal",
#' "h0_moderate", ... for BF10.
bf_category <- function(bf10) {
  vapply(bf10, function(b) {
    if (is.na(b)) return(NA_character_)
    side <- if (b >= 1) "h1" else "h0"
    x <- if (b >= 1) b else 1 / b
    if (x < 3) "anecdotal" else paste0(side, "_", if (x < 10) "moderate" else
      if (x < 30) "strong" else if (x < 100) "very_strong" else "extreme")
  }, character(1), USE.NAMES = FALSE)
}

#' The pairs of levels a family compares: every pair, or each level against
#' the reference.
bf_pairs <- function(levels, comparisons = "all", reference = NULL) {
  levels <- as.character(levels)
  if (identical(comparisons, "control") && !is.null(reference) && reference %in% levels) {
    return(lapply(setdiff(levels, reference), function(l) c(reference, l)))
  }
  if (length(levels) < 2) return(list())
  cb <- utils::combn(levels, 2)
  lapply(seq_len(ncol(cb)), function(j) cb[, j])
}

#' One row of the Bayes factor table.
bf_row <- function(response, l1, l2, kind, t, n1, n2, r, conf, est) {
  bf <- bf_jzs_t(t, n1, n2, r)
  po <- bf_posterior_delta(t, n1, n2, r, conf)
  data.frame(Response = response, Level1 = l1, Level2 = l2, Kind = kind,
             n1 = n1, n2 = if (is.null(n2)) NA_real_ else n2, Estimate = est,
             t = t, BF10 = bf, BF01 = 1 / bf, Category = bf_category(bf),
             Delta = po$median, Delta_low = po$ci[1], Delta_high = po$ci[2],
             Conf = conf, r = r, stringsAsFactors = FALSE)
}

#' Bayes factors of independent groups: each pair (Student t) and, with three
#' or more groups, the one-way ANOVA.
#'
#' @return list(pairs = data.frame of bf_row(), anova = data.frame(Response, k,
#'   N, BF10, BF01, Category, r)).
bayes_groups <- function(data, responses, group, r = BF_R_T, conf = 0.95,
                         comparisons = "all", reference = NULL) {
  pairs <- list(); anova <- list()
  for (resp in responses) {
    y <- as_numeric_response(data[[resp]])
    g <- as_ordered_factor(data[[group]])
    ok <- !is.na(y) & !is.na(g)
    y <- y[ok]; g <- droplevels(g[ok])
    lv <- levels(g)
    for (pr in bf_pairs(lv, comparisons, reference)) {
      a <- y[g == pr[1]]; b <- y[g == pr[2]]
      if (length(a) < 2 || length(b) < 2) next
      tt <- tryCatch(stats::t.test(b, a, var.equal = TRUE)$statistic, error = function(e) NA_real_)
      row <- bf_row(resp, pr[1], pr[2], "groups", unname(tt),
                    length(a), length(b), r, conf, mean(b) - mean(a))
      # how much the variances of the pair differ (NB-12)
      va <- stats::var(a); vb <- stats::var(b)
      row$Var_ratio <- if (min(va, vb) > 0) max(va, vb) / min(va, vb) else NA_real_
      pairs[[length(pairs) + 1]] <- row
    }
    if (length(lv) >= 3) {
      ## the scale of the ANOVA prior that corresponds to r of the t:
      ## with two levels, r_anova = r_t / sqrt(2) gives the same BF
      ra <- r / sqrt(2)
      bf <- bf_anova_oneway(y, g, ra)
      anova[[length(anova) + 1]] <- data.frame(
        Response = resp, k = length(lv), N = length(y), BF10 = bf, BF01 = 1 / bf,
        Category = bf_category(bf), r = ra, stringsAsFactors = FALSE)
    }
  }
  list(pairs = if (length(pairs)) do.call(rbind, pairs),
       anova = if (length(anova)) do.call(rbind, anova),
       design = "groups", r = r, conf = conf)
}

#' Bayes factors of the same units under several conditions: the one-sample
#' JZS test of the differences within units of each pair.
#'
#' @param log TRUE to work on the differences of logarithms (the paired
#'   analysis on the ratio scale).
bayes_paired <- function(data, responses, group, unit, r = BF_R_T, conf = 0.95,
                         comparisons = "all", reference = NULL, log = FALSE) {
  pairs <- list()
  for (resp in responses) {
    m <- friedman_matrix(data, resp, group, unit)
    if (is.null(m) || ncol(m) < 2) {
      ## friedman_matrix keeps complete units only; with two levels it is the
      ## pairs themselves
      next
    }
    for (pr in bf_pairs(colnames(m), comparisons, reference)) {
      mm <- friedman_matrix(data[as.character(data[[group]]) %in% pr, , drop = FALSE],
                            resp, group, unit)
      if (is.null(mm) || !all(pr %in% colnames(mm))) next
      a <- mm[, pr[1]]; b <- mm[, pr[2]]
      if (log) { if (any(a <= 0 | b <= 0)) next; a <- log(a); b <- log(b) }
      d <- b - a
      if (length(d) < 2 || stats::sd(d) == 0) next
      tt <- mean(d) / (stats::sd(d) / sqrt(length(d)))
      pairs[[length(pairs) + 1]] <- bf_row(resp, pr[1], pr[2], "paired", tt,
                                           length(d), NULL, r, conf, mean(d))
    }
  }
  list(pairs = if (length(pairs)) do.call(rbind, pairs), anova = NULL,
       design = "paired", r = r, conf = conf, log = log)
}

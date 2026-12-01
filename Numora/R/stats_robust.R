## ---------------------------------------------------------------------------
## stats_robust.R -- trimmed means, Yuen's test and the heteroscedastic
## (Welch-type) one-way test on trimmed means.
##
## These are the robust counterparts of the Welch t-test and Welch's ANOVA. They
## answer the same kind of question -- is the typical value different between
## groups? -- but on the 20% trimmed mean, which a few extreme observations
## cannot drag around. They are used in two places:
##
##   * as the PRIMARY analysis when the analyst chooses the trimmed mean as the
##     target estimand;
##   * as the ROBUST SENSITIVITY ANALYSIS next to a mean-based primary result,
##     which is how a mean-based estimate that depends on a handful of points is
##     detected without deleting anything.
##
## Everything is base R. The formulas are those of Yuen (1974) and of Wilcox's
## t1way (Wilcox, Introduction to Robust Estimation and Hypothesis Testing),
## which with no trimming reduce exactly to Welch's t-test and Welch's ANOVA:
## the same function therefore serves both, and the unit tests check that
## identity against stats::t.test() and stats::oneway.test().
## ---------------------------------------------------------------------------

#' Default proportion trimmed from EACH tail.
TRIM_DEFAULT <- 0.2

#' Whether trimming removes anything from the smallest group.
#'
#' floor(0.2 n) is zero for n <= 4: nothing is trimmed, the "trimmed" mean IS
#' the mean and Yuen's test IS Welch's test. A robust analysis is then not
#' applicable -- showing it would present the same numbers twice, as if the
#' second were an independent confirmation of the first.
trim_applicable <- function(n_min, tr = TRIM_DEFAULT) {
  length(n_min) == 1 && is.finite(n_min) && floor(tr * n_min) >= 1
}

#' Up to this many units in the smallest group, the tests on trimmed means
#' (Yuen and the trimmed-means ANOVA) are said to be approximate (Numora
#' 1.2.1, NA-9). With five units a 20 % trimmed mean rests on three values;
#' the audit of 04-10-2026 saw their type I error at 0.040 (Yuen) and 0.055
#' (the ANOVA) with normal data, which did not confirm a liberal test, so
#' nothing is changed but the text: the results and the methods say it.
TRIM_FEW_N_MAX <- 5L

#' Whether the trimmed means of a smallest group of n_min units are trimmed
#' (trim_applicable()) but rest on so few values that their tests are
#' approximate (TRIM_FEW_N_MAX).
trim_few <- function(n_min, tr = TRIM_DEFAULT) {
  trim_applicable(n_min, tr) && n_min <= TRIM_FEW_N_MAX
}

#' Summary of one group for trimmed-mean inference.
#'
#' @param x numeric vector without missing values.
#' @param tr proportion trimmed from each tail.
#' @return list with n, g (points trimmed per tail), h (effective size),
#'   tmean (trimmed mean), wvar (winsorized variance) and d (the squared
#'   standard error of the trimmed mean).
trim_stats <- function(x, tr = TRIM_DEFAULT) {
  x <- sort(x)
  n <- length(x)
  g <- floor(tr * n)
  h <- n - 2 * g
  w <- x
  if (g > 0) {
    w[seq_len(g)] <- x[g + 1]
    w[(n - g + 1):n] <- x[n - g]
  }
  wvar <- if (n > 1) stats::var(w) else NA_real_
  tmean <- if (g > 0) mean(x[(g + 1):(n - g)]) else mean(x)
  d <- if (h > 1) (n - 1) * wvar / (h * (h - 1)) else NA_real_
  list(n = n, g = g, h = h, tmean = tmean, wvar = wvar, d = d)
}

#' Yuen's test for two independent groups, on trimmed means.
#'
#' Sign convention of the whole application: the estimate is x2 minus x1, i.e.
#' "later level minus earlier level".
#'
#' @param x1,x2 the two samples.
#' @param tr proportion trimmed from each tail (0 gives Welch's t-test).
#' @param conf confidence level of the interval.
#' @return list with estimate, ci, se, statistic (t), df, p.value.
yuen_test <- function(x1, x2, tr = TRIM_DEFAULT, conf = 0.95) {
  bad <- list(estimate = NA_real_, ci = c(NA_real_, NA_real_), se = NA_real_,
              statistic = NA_real_, df = NA_real_, p.value = NA_real_)
  x1 <- x1[!is.na(x1)]
  x2 <- x2[!is.na(x2)]
  if (length(x1) < 2 || length(x2) < 2) return(bad)

  a <- trim_stats(x1, tr)
  b <- trim_stats(x2, tr)
  if (anyNA(c(a$d, b$d)) || (a$d + b$d) <= 0) return(bad)

  est <- b$tmean - a$tmean
  se  <- sqrt(a$d + b$d)
  df  <- (a$d + b$d)^2 / (a$d^2 / (a$h - 1) + b$d^2 / (b$h - 1))
  tt  <- est / se
  q   <- stats::qt(1 - (1 - conf) / 2, df)
  list(estimate = est, ci = est + c(-1, 1) * q * se, se = se,
       statistic = tt, df = df, p.value = 2 * stats::pt(-abs(tt), df))
}

#' Heteroscedastic one-way test on trimmed means (Wilcox's t1way).
#'
#' With tr = 0 it is exactly Welch's ANOVA, the statistic returned by
#' stats::oneway.test(var.equal = FALSE).
#'
#' @param y numeric response.
#' @param g grouping factor.
#' @return list with statistic (F), df1, df2, p.value.
trimmed_welch_anova <- function(y, g, tr = TRIM_DEFAULT) {
  bad <- list(statistic = NA_real_, df1 = NA_real_, df2 = NA_real_,
              p.value = NA_real_)
  g <- droplevels(as.factor(g))
  parts <- split(y, g)
  J <- length(parts)
  if (J < 2) return(bad)
  st <- lapply(parts, trim_stats, tr = tr)
  d  <- vapply(st, `[[`, numeric(1), "d")
  h  <- vapply(st, `[[`, numeric(1), "h")
  xt <- vapply(st, `[[`, numeric(1), "tmean")
  if (anyNA(d) || any(d <= 0) || any(h < 2)) return(bad)
  welch_f_core(xt, d, h)
}

#' The arithmetic shared by Welch's ANOVA and its trimmed-mean version.
#'
#' Kept separate so the permutation test can call it on whole matrices of
#' permuted group summaries at once: every argument may be a vector (one group
#' per element) or a k x b matrix (one permutation per column).
#'
#' @param m group (trimmed) means.
#' @param d squared standard errors of those means.
#' @param h effective group sizes (n for Welch, n - 2g when trimming).
welch_f_core <- function(m, d, h) {
  m <- as.matrix(m); d <- as.matrix(d)
  J <- nrow(m)
  w <- 1 / d
  U <- colSums(w)
  xtil <- colSums(w * m) / U
  A <- colSums(w * sweep(m, 2, xtil)^2) / (J - 1)
  s <- colSums((1 - sweep(w, 2, U, "/"))^2 / (h - 1))
  B <- 2 * (J - 2) * s / (J^2 - 1)
  f <- A / (1 + B)
  df2 <- 1 / (3 * s / (J^2 - 1))
  p <- stats::pf(f, J - 1, df2, lower.tail = FALSE)
  list(statistic = f, df1 = J - 1, df2 = df2, p.value = p)
}

#' Algina-Keselman-Penfield robust standardised difference.
#'
#' The difference between 20% trimmed means divided by the pooled winsorized
#' standard deviation, rescaled by the winsorized SD of the standard normal
#' (0.642 for 20% trimming) so that it equals Cohen's d when the data are
#' normal. It is the effect size that goes with Yuen's test.
akp_d <- function(x1, x2, tr = TRIM_DEFAULT) {
  x1 <- x1[!is.na(x1)]; x2 <- x2[!is.na(x2)]
  n1 <- length(x1); n2 <- length(x2)
  if (n1 < 2 || n2 < 2) return(NA_real_)
  a <- trim_stats(x1, tr); b <- trim_stats(x2, tr)
  sw <- sqrt(((n1 - 1) * a$wvar + (n2 - 1) * b$wvar) / (n1 + n2 - 2))
  if (!is.finite(sw) || sw == 0) return(NA_real_)
  cst <- if (identical(tr, TRIM_DEFAULT)) AKP_CONST_DEFAULT else akp_const(tr)
  cst * (b$tmean - a$tmean) / sw
}

#' The rescaling constant of the AKP d: the winsorized standard deviation of
#' the standard normal at trimming tr, sqrt(integral of z^2 phi(z) between its
#' tr and 1 - tr quantiles + 2 tr q^2), 0.6419 for 20 %. Up to Numora 1.0.1 the
#' rounded 0.642 of Algina et al. (2005) was used, which put the d 0.01 %
#' above the one of WRS2::akp.effect() (external validation, N14).
akp_const <- function(tr = TRIM_DEFAULT) {
  q <- stats::qnorm(tr)
  sqrt(stats::integrate(function(z) z^2 * stats::dnorm(z), q, -q)$value +
         2 * tr * q^2)
}

#' The constant at the trimming the application uses, computed once (the AKP
#' d runs inside a bootstrap of two thousand resamples).
AKP_CONST_DEFAULT <- akp_const(TRIM_DEFAULT)

#' Hodges-Lehmann shift between two samples, with its confidence interval.
#'
#' The median of all pairwise differences x2 - x1. It is the estimand of the
#' Mann-Whitney test, and it is NOT a difference of means: it is labelled a
#' location shift everywhere in the application.
#'
#' Everything is computed here, not taken from wilcox.test(), whose exact
#' interval and the level it reports changed in R 4.6.0 (R 4.5 printed
#' [min, max] as a 95% interval with 3 and 3 units, which reach only 90%), and
#' whose approximate interval depends on the units of the data
#' (hl_asymptotic()). While n1 n2 <= HL_EXACT_MN_MAX (hl_exact_ok()) the interval is the
#' exact one of Bauer (1972): the order
#' statistics d(q) and d(n1 n2 - q + 1) of the pairwise differences, with q the
#' largest integer such that P(W <= q - 1) <= alpha / 2 under the Wilcoxon
#' distribution (hl_exact_level()). Its level is exactly 1 - 2 P(W <= q - 1),
#' usually above the one asked for (4 and 4 give 97.1% for 95%):
#' conf_achieved. When not even q = 1 qualifies (3 and 3: the smallest
#' two-sided p is 2 / choose(6, 3) = 0.1) no interval of that level exists:
#' ci_status "not_estimable", never an infinite interval. Above HL_EXACT_MN_MAX
#' (n1 n2): the normal approximation, also computed here
#' (hl_asymptotic()), at the nominal level.
#'
#' With ties (Numora 2.4.0, to-do N8) the p-value comes from the exact
#' distribution of the mid-rank sum given the ties (rank_sum_exact_p()), as
#' R >= 4.6 computes it, or from the normal approximation with the tie
#' correction, and the interval is the INVERSION OF THAT SAME TEST
#' (hl_invert_ties()): the shifts delta whose test of x2 - delta against x1
#' has p >= alpha. It then excludes zero exactly when p < alpha. Up to 2.3 it
#' was the closed interval [d(q), d(n1 n2 - q + 1)] of the untied
#' distribution: with integer data a limit often fell exactly on 0 with
#' p < 0.05 (11 + 11: [0; 3] with p = 0.017), and with many ties its coverage
#' was 1.000. A limit of the inverted interval can be OPEN: when the shift at a
#' limit (a pairwise difference, where values of both groups tie) is rejected
#' but every shift just inside it is not, the limit is that difference and
#' does not belong to the interval, "(0; 3]" (ci_open). Its coverage is at
#' least the level asked for, since the test is exact given the ties (or
#' approximately so above HL_EXACT_MN_MAX): conf_achieved is then conf.
#'
#' @return list with estimate, ci, ci_open (two logicals: whether each limit
#'   is excluded), p.value, statistic, ci_status ("ok" or "not_estimable"),
#'   conf_achieved, p_min (smallest two-sided p-value that the method used can
#'   give with these group sizes, without ties: hl_min_p()), ties and method
#'   ("exact" or "asymptotic").
hodges_lehmann <- function(x1, x2, conf = 0.95) {
  bad <- list(estimate = NA_real_, ci = c(NA_real_, NA_real_),
              ci_open = c(FALSE, FALSE),
              p.value = NA_real_, statistic = NA_real_, ci_status = "ok",
              conf_achieved = NA_real_, p_min = NA_real_, ties = NA,
              method = NA_character_)
  x1 <- x1[!is.na(x1)]; x2 <- x2[!is.na(x2)]
  n1 <- length(x1); n2 <- length(x2)
  if (!n1 || !n2) return(bad)
  p_min <- hl_min_p(n1, n2)
  ties <- anyDuplicated(c(x2, x1)) > 0

  out <- if (!hl_exact_ok(n1, n2)) {
    a <- hl_asymptotic(x1, x2, conf)
    list(estimate = a$estimate, ci = a$ci, ci_open = c(FALSE, FALSE),
         p.value = a$p.value, statistic = a$statistic,
         ci_status = a$ci_status, conf_achieved = a$conf_achieved,
         p_min = p_min, ties = ties, method = "asymptotic")
  } else {
    r <- rank(c(x2, x1))
    w <- sum(r[seq_len(n2)]) - n2 * (n2 + 1) / 2
    p <- mw_p_value(x1, x2)
    d <- sort(outer(x2, x1, "-"))
    lv <- hl_exact_level(n1, n2, conf)
    est_ok <- lv$q > 0
    list(estimate = stats::median(d),
         ci = if (est_ok) c(d[lv$q], d[n1 * n2 - lv$q + 1]) else
           c(NA_real_, NA_real_),
         ci_open = c(FALSE, FALSE),
         p.value = p, statistic = w,
         ci_status = if (est_ok) "ok" else "not_estimable",
         conf_achieved = lv$achieved, p_min = p_min, ties = ties,
         method = "exact")
  }
  if (ties && identical(out$ci_status, "ok") && all(is.finite(out$ci))) {
    inv <- hl_invert_ties(x1, x2, out$ci, conf, out$method, out$p.value)
    if (is.null(inv) || isTRUE(inv$empty)) {
      # "empty": the test with ties rejects every shift (the groups differ
      # in shape, not only in location); no interval is given.
      out$ci <- c(NA_real_, NA_real_)
      out$ci_status <- if (isTRUE(inv$empty)) "empty" else "not_estimable"
      out$conf_achieved <- NA_real_
    } else {
      out$ci <- inv$ci
      out$ci_open <- inv$open
      out$conf_achieved <- conf
    }
  }
  out
}

#' The two-sided p-value of the Mann-Whitney test of x2 against x1, as the
#' application reports it: exact while n1 n2 <= HL_EXACT_MN_MAX (given the
#' ties when there are any, rank_sum_exact_p()), and from there on the normal
#' approximation with continuity and tie corrections (mw_normal_p()).
mw_p_value <- function(x1, x2) {
  x1 <- x1[!is.na(x1)]; x2 <- x2[!is.na(x2)]
  n1 <- length(x1); n2 <- length(x2)
  if (!n1 || !n2) return(NA_real_)
  r <- rank(c(x2, x1))
  if (!hl_exact_ok(n1, n2)) return(mw_normal_p(r, n2))
  if (anyDuplicated(r) > 0) {
    # The smaller group first: the count of rank_sum_exact_p() grows with the
    # size of the first group and with its largest rank sum (2 against 1250
    # is cheap one way and impossible the other), and the two-sided p-value
    # does not depend on which group comes first.
    if (n2 <= n1) return(rank_sum_exact_p(r, n2))
    return(rank_sum_exact_p(rank(c(x1, x2)), n1))
  }
  w <- sum(r[seq_len(n2)]) - n2 * (n2 + 1) / 2
  min(1, 2 * stats::pwilcox(w, n2, n1),
      2 * stats::pwilcox(w - 1, n2, n1, lower.tail = FALSE))
}

#' Two-sided p-value of the Mann-Whitney test from the pooled mid-ranks, by
#' the normal approximation with the continuity correction and the tie
#' correction (the p-value of wilcox.test(exact = FALSE, correct = TRUE); 1
#' when every value is the same).
#'
#' @param r the mid-ranks of the pooled sample, the first sample first.
#' @param n the size of the first sample.
mw_normal_p <- function(r, n) {
  N <- length(r)
  mn <- as.numeric(n) * (N - n)
  w <- sum(r[seq_len(n)]) - n * (n + 1) / 2
  dz <- w - mn / 2
  t <- as.numeric(rle(sort(r))$lengths)
  s <- sqrt(mn / 12 * ((N + 1) - sum(t^3 - t) / (N * (N - 1))))
  if (s > 0) 2 * stats::pnorm(-abs(dz - sign(dz) * 0.5) / s) else 1
}

#' The Hodges-Lehmann interval with ties, by inverting the test that gives
#' the p-value.
#'
#' The p-value of the test of x2 - delta against x1 is a step function of
#' delta: it changes only at the pairwise differences d = x2 - x1, where values
#' of the two groups tie (and the mid-ranks, and with them the null
#' distribution, change), and is constant on each open gap between two
#' consecutive distinct differences. The interval is the set of shifts with
#' p >= alpha, so each limit is either a difference (closed) or the end of a
#' gap whose difference is rejected (open). The search starts at the limits
#' of the untied interval and walks from there over differences and gaps:
#' outwards while the shift is still accepted, inwards while it is rejected.
#' Differences within tol of each other count as equal (they only differ by
#' rounding). The shift 0 gets the p-value already reported, so that the
#' interval and the p can never disagree.
#'
#' @param start the untied interval (two finite limits).
#' @param method "exact" (rank_sum_exact_p()) or "asymptotic" (mw_normal_p()).
#' @param p0 the p-value at delta = 0.
#' @return list(ci, open); NULL when the accepted set is not bounded; list(empty
#'   = TRUE) when no shift is accepted (the test rejects them all).
hl_invert_ties <- function(x1, x2, start, conf, method, p0) {
  n1 <- length(x1); n2 <- length(x2)
  mn <- as.numeric(n1) * n2
  alpha <- 1 - conf
  tol <- 1e-10 * max(abs(c(x1, x2)))
  x1s <- sort(x1)
  u1 <- unique(x1s)
  # The smaller group first, so that the exact count is cheaper; the
  # two-sided p-value does not depend on which group comes first.
  small2 <- n2 <= n1
  p_at <- function(delta) {
    if (abs(delta) <= tol) return(p0)
    y2 <- x2 - delta
    # a value of x2 - delta within tol of one of x1 ties with it
    j <- findInterval(y2, u1)
    gap <- function(i) {
      out <- rep(Inf, length(y2))
      ok <- i >= 1 & i <= length(u1)
      out[ok] <- abs(y2[ok] - u1[i[ok]])
      out
    }
    lo <- gap(j); hi <- gap(j + 1)
    s_lo <- lo <= tol & lo <= hi
    s_hi <- !s_lo & hi <= tol
    y2[s_lo] <- u1[j[s_lo]]
    y2[s_hi] <- u1[j[s_hi] + 1]
    r <- if (small2) rank(c(y2, x1)) else rank(c(x1, y2))
    n <- if (small2) n2 else n1
    if (identical(method, "exact")) rank_sum_exact_p(r, n) else
      mw_normal_p(r, n)
  }
  accepted <- function(delta) !(p_at(delta) < alpha)
  # Counts and order statistics of the differences, without building them all.
  n_le <- function(v) sum(as.numeric(n1 - findInterval(x2 - v, x1s,
                                                       left.open = TRUE)))
  n_lt <- function(v) sum(as.numeric(n1 - findInterval(x2 - v, x1s)))
  d_at <- function(k) pairwise_diff_order(x2, x1, k)
  # The next distinct difference above (dir = 1) or below (dir = -1) u.
  step_from <- function(u, dir) {
    if (dir > 0) {
      k <- n_le(u + tol)
      if (k >= mn) NA_real_ else d_at(k + 1)
    } else {
      k <- n_lt(u - tol)
      if (k < 1) NA_real_ else d_at(k)
    }
  }
  # A state is a difference (a = b) or the open gap between a and b (either
  # may be NA: beyond the extreme differences).
  point <- function(u) list(a = u, b = u)
  is_point <- function(s) !anyNA(c(s$a, s$b)) && s$a == s$b
  inside <- function(s) {
    if (is_point(s)) return(s$a)
    if (is.na(s$a)) return(s$b - (1 + abs(s$b)))
    if (is.na(s$b)) return(s$a + (1 + abs(s$a)))
    (s$a + s$b) / 2
  }
  move <- function(s, dir) {
    if (is_point(s)) {
      nx <- step_from(s$a, dir)
      return(if (dir > 0) list(a = s$a, b = nx) else list(a = nx, b = s$a))
    }
    to <- if (dir > 0) s$b else s$a
    if (is.na(to)) NULL else point(to)
  }
  limit <- function(start_u, out_dir) {
    s <- point(start_u)
    guard <- 4 * mn + 10
    if (accepted(inside(s))) {
      repeat {
        s2 <- move(s, out_dir)
        if (is.null(s2)) return(NULL)
        if (!is_point(s2) && (is.na(s2$a) || is.na(s2$b)) &&
            accepted(inside(s2))) return(NULL)
        if (!accepted(inside(s2))) break
        s <- s2
        guard <- guard - 1
        if (guard < 0) return(list(value = start_u, open = FALSE))
      }
    } else {
      repeat {
        s <- move(s, -out_dir)
        # no shift is accepted on this side: with many ties and different
        # shapes the test can reject every shift, zero included
        if (is.null(s)) return(list(empty = TRUE))
        if (accepted(inside(s))) break
        guard <- guard - 1
        if (guard < 0) return(list(value = start_u, open = FALSE))
      }
    }
    if (is_point(s)) return(list(value = s$a, open = FALSE))
    # an accepted gap: its end on the outer side is the (excluded) limit
    list(value = if (out_dir < 0) s$a else s$b, open = TRUE)
  }
  lo <- limit(start[1], -1)
  if (isTRUE(lo$empty)) return(list(empty = TRUE))
  hi <- limit(start[2], 1)
  if (isTRUE(hi$empty)) return(list(empty = TRUE))
  if (is.null(lo) || is.null(hi)) return(NULL)
  list(ci = c(lo$value, hi$value), open = c(lo$open, hi$open))
}

#' Groups of this many units or more got the normal approximation of the
#' Mann-Whitney test and of its interval up to Numora 2.5.0, as wilcox.test()
#' does by default. Kept for reference; the rule is now HL_EXACT_MN_MAX.
HL_EXACT_MAX <- 50

#' The exact Mann-Whitney test and Hodges-Lehmann interval are used while the
#' product of the two group sizes is at most this (Numora 2.6.0, to-do
#' N11b); above it, the normal approximation.
#'
#' Up to 2.5.0 the rule was "both groups below 50" (HL_EXACT_MAX): 2 units
#' against 50 got the normal approximation, which at 99 % gives no interval
#' (its smallest p-value is above 0.01), while the exact distribution does.
#' What the exact computation costs depends on n1 n2 (the support of W), not on
#' the larger group: pwilcox() over 0..n1 n2 / 2 takes milliseconds at 2500,
#' and the count with ties (rank_sum_exact_p(), run with the smaller group
#' first) is at most that of 50 against 50, which is as large as the smaller
#' group can be with n1 n2 <= 2500. Every design that was exact before (both
#' below 50, so n1 n2 <= 49 x 49 = 2401) stays exact; 50 x 50 and the
#' unbalanced designs with one group of 50 or more and n1 n2 <= 2500 (2 x 50,
#' 10 x 250, 2 x 1250) become exact.
HL_EXACT_MN_MAX <- 2500

#' Whether the exact Mann-Whitney computation is used for these sizes.
hl_exact_ok <- function(n1, n2) {
  as.numeric(n1) * as.numeric(n2) <= HL_EXACT_MN_MAX
}

#' The most pairwise differences built in memory at once (8 MB of doubles);
#' beyond it pairwise_diff_order() selects its order statistics without
#' building them all.
HL_DIFFS_MAX <- 1e6

#' The Hodges-Lehmann shift and interval from the normal approximation.
#'
#' Used by hodges_lehmann() when n1 n2 is above HL_EXACT_MN_MAX.
#' The shift and the limits are order statistics of the n1 n2 pairwise
#' differences d = x2 - x1, as in the exact path, so they neither depend on a
#' root finder nor on the units of the data. The interval of
#' wilcox.test(exact = FALSE) comes from uniroot() with an absolute tolerance
#' of 1e-4: its limits can be off by up to that amount in the units of the
#' data, a sizeable share of an interval computed in g/L that has no such
#' error in mg/L, and its estimate is any point between the two central
#' differences instead of their median.
#'
#' - estimate: the median of d.
#' - interval: [d(q), d(n1 n2 - q + 1)] with
#'   q = floor(n1 n2 / 2 + 0.5 - z sigma), z = qnorm(1 - alpha / 2)
#'   (Bauer, 1972; Lehmann, 1975). The + 0.5 is the continuity correction of
#'   the Mann-Whitney statistic W: it rounds Lehmann's large-sample
#'   n1 n2 / 2 - z sigma to the nearest integer, and it gives the interval
#'   that wilcox.test(exact = FALSE, correct = TRUE) finds by inverting the
#'   corrected test, without its tolerance. It is kept because, without ties,
#'   q then equals the exact order statistic of hl_exact_level() in most
#'   balanced designs at 90% and 95%, and is never above it in the designs
#'   checked (never a narrower interval than the exact one); without it q is
#'   sometimes one less.
#' - sigma of the interval: the standard deviation of W corrected for the
#'   ties within each group. They are the ties the inversion sees: a
#'   hypothesised shift that is not one of the differences ties no value of
#'   x2 - shift with one of x1.
#' - p-value: W with the continuity correction and the tie correction of the
#'   pooled sample, the p-value of wilcox.test(exact = FALSE, correct = TRUE)
#'   (1 when every value is the same, where wilcox.test() gives NaN).
#'
#' The level reported is the nominal one, as for any large-sample interval.
#' With ties the variance already accounts for them, so there is no lower
#' bound to report as in the exact path. When q < 1 the approximation cannot
#' reach the level asked for with these sizes (one unit against 50: its
#' smallest p-value is 0.096): ci_status "not_estimable", where wilcox.test()
#' returns [min(d), max(d)] labelled with the level asked for.
#'
#' @return list with estimate, ci, p.value, statistic (W of x2), ci_status and
#'   conf_achieved (conf, or NA when not estimable).
hl_asymptotic <- function(x1, x2, conf = 0.95) {
  n1 <- length(x1); n2 <- length(x2)
  N <- n1 + n2
  mn <- as.numeric(n1) * n2
  # The sum of t^3 - t over the runs of tied values of x.
  tie_term <- function(x) {
    t <- as.numeric(rle(sort(x))$lengths)
    sum(t^3 - t)
  }
  sd_w <- function(tt) sqrt(mn / 12 * ((N + 1) - tt / (N * (N - 1))))
  r <- rank(c(x2, x1))
  w <- sum(r[seq_len(n2)]) - n2 * (n2 + 1) / 2
  p <- mw_normal_p(r, n2)
  s_ci <- sd_w(tie_term(x1) + tie_term(x2))
  q <- floor(mn / 2 + 0.5 - stats::qnorm((1 + conf) / 2) * s_ci)
  mid <- if (mn %% 2 == 1) (mn + 1) / 2 else mn / 2 + 0:1
  ok <- q >= 1
  d <- pairwise_diff_order(x2, x1, c(mid, if (ok) c(q, mn - q + 1)))
  list(estimate = mean(d[seq_along(mid)]),
       ci = if (ok) d[length(mid) + 1:2] else c(NA_real_, NA_real_),
       p.value = p, statistic = w,
       ci_status = if (ok) "ok" else "not_estimable",
       conf_achieved = if (ok) conf else NA_real_)
}

#' The smallest two-sided p-value of the Mann-Whitney test with these sizes.
#'
#' For the method hodges_lehmann() uses with them, without ties: 2 / choose(N,
#' n1) for the exact test, and for the normal approximation (n1 n2 above HL_EXACT_MN_MAX) the
#' p-value of W = n1 n2 with the continuity
#' correction. No interval of a level above 1 - p_min exists, which is what
#' the note on a Hodges-Lehmann interval that cannot be estimated says.
hl_min_p <- function(n1, n2) {
  if (!hl_exact_ok(n1, n2)) {
    mn <- as.numeric(n1) * n2
    min(1, 2 * stats::pnorm(-(mn / 2 - 0.5) / sqrt(mn * (n1 + n2 + 1) / 12)))
  } else {
    min(1, 2 / choose(n1 + n2, n1))
  }
}

#' Order statistics of the pairwise differences a[i] - b[j].
#'
#' The k-th smallest of the length(a) length(b) differences, for each k:
#' identical to sort(outer(a, b, "-"))[k]. Up to max_diffs differences they
#' are built and partially sorted. Beyond that the whole set is never built
#' (10^7 differences are 80 MB, and sorting them takes seconds): with a sorted
#' up and b sorted down every row a[i] - b is sorted, so a binary search per
#' row counts the differences below any value, and the search keeps for each
#' row the range of columns that can still hold the k-th one. Each step splits
#' what remains at the weighted median of the middle difference of each row,
#' which discards at least a quarter of it, until at most max_diffs remain;
#' those are built and sorted.
pairwise_diff_order <- function(a, b, k, max_diffs = HL_DIFFS_MAX) {
  a <- as.numeric(a); b <- as.numeric(b)
  m <- length(a); n <- length(b)
  if (as.numeric(m) * n <= max_diffs) {
    return(sort(outer(a, b, "-"), partial = unique(k))[k])
  }
  a <- sort(a)
  b <- sort(b, decreasing = TRUE)
  # How many differences of each row are below v (or at most v, not strict).
  n_below <- function(v, strict) {
    lo <- integer(m)
    hi <- rep.int(n, m)
    repeat {
      open <- which(lo < hi)
      if (!length(open)) return(lo)
      mid <- (lo[open] + hi[open] + 1L) %/% 2L
      d <- a[open] - b[mid]
      in_ <- if (strict) d < v else d <= v
      lo[open[in_]] <- mid[in_]
      hi[open[!in_]] <- mid[!in_] - 1L
    }
  }
  vapply(k, function(kk) {
    # Row i can still hold the kk-th difference in columns lo[i] + 1 .. hi[i].
    lo <- integer(m)
    hi <- rep.int(n, m)
    repeat {
      w <- hi - lo
      left <- sum(as.numeric(w))
      rows <- which(w > 0L)
      if (left <= max_diffs) {
        cand <- unlist(lapply(rows, function(i) a[i] - b[(lo[i] + 1L):hi[i]]))
        j <- kk - sum(as.numeric(lo))
        return(sort(cand, partial = j)[j])
      }
      v <- a[rows] - b[lo[rows] + (w[rows] + 1L) %/% 2L]
      o <- order(v)
      pivot <- v[o][which(cumsum(as.numeric(w[rows][o])) >= left / 2)[1]]
      below <- n_below(pivot, TRUE)
      if (sum(as.numeric(below)) >= kk) {
        hi <- below
        next
      }
      upto <- n_below(pivot, FALSE)
      if (sum(as.numeric(upto)) >= kk) return(pivot)
      lo <- upto
    }
  }, numeric(1))
}

#' The order statistic of the exact Hodges-Lehmann interval, and its level.
#'
#' q is the largest integer such that P(W <= q - 1) <= alpha / 2, W being the
#' Mann-Whitney statistic of n1 and n2 units without ties; the interval
#' [d(q), d(n1 n2 - q + 1)] then has level 1 - 2 P(W <= q - 1) (Bauer, 1972).
#' q = 0 means that no interval of the requested level exists.
#'
#' @return list with q and achieved (NA when q = 0).
hl_exact_level <- function(n1, n2, conf = 0.95) {
  a <- (1 - conf) / 2
  cdf <- stats::pwilcox(0:floor(n1 * n2 / 2), n1, n2)
  # The tolerance of wilcox.test(), so that a level that can be reached
  # exactly (1 - 2 / 70 with 4 and 4) is not lost to rounding.
  q <- sum(cdf <= a + 10 * .Machine$double.eps)
  list(q = q,
       achieved = if (q > 0) 1 - 2 * stats::pwilcox(q - 1, n1, n2) else
         NA_real_)
}

#' Exact two-sided p-value of the Wilcoxon-Mann-Whitney test with ties.
#'
#' The permutation distribution of the mid-rank sum of the first sample given
#' the observed ranks (every choice of its n units among the pooled ones is
#' equally likely under the null hypothesis), counted by dynamic programming
#' on twice the mid-ranks, which are integers. The p-value is
#' min(1, 2 P(S <= s), 2 P(S >= s)), the definition of wilcox.test() in
#' R >= 4.6, computed here so that it does not depend on the version of R
#' (before 4.6, wilcox.test() used the normal approximation with ties).
#'
#' @param r the mid-ranks of the pooled sample, the first sample first.
#' @param n the size of the first sample.
rank_sum_exact_p <- function(r, n) {
  s <- as.integer(round(2 * r))
  top <- sum(sort(s, decreasing = TRUE)[seq_len(n)])
  # cnt[j + 1, t + 1]: the number of subsets of j units whose scores sum t.
  cnt <- matrix(0, n + 1, top + 1)
  cnt[1, 1] <- 1
  for (v in s) {
    to <- (v + 1):(top + 1)
    cnt[-1, to] <- cnt[-1, to, drop = FALSE] +
      cnt[-(n + 1), seq_len(top + 1 - v), drop = FALSE]
  }
  prob <- cnt[n + 1, ] / sum(cnt[n + 1, ])
  obs <- sum(s[seq_len(n)])
  tot <- 0:top
  min(1, 2 * sum(prob[tot <= obs]), 2 * sum(prob[tot >= obs]))
}

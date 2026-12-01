## ---------------------------------------------------------------------------
## stats_effectsize.R -- effect sizes, each with its confidence interval.
##
## An effect size without an interval says how large the effect looked in this
## sample, not how large it might plausibly be. Every estimate below therefore
## comes with a confidence interval computed by a method suited to it:
##
##   d with the average SD  noncentral t inversion at      (mean, k = 2, and
##     (d_av)               Welch's t and df               each pair)
##   Hedges' g              noncentral t inversion        (pooled SD; kept for
##                                                        reference and tests)
##   AKP robust d           percentile bootstrap          (trimmed mean, k = 2)
##   probability of         Newcombe's score interval     (rank, k = 2)
##     superiority          (2006, Method 5)
##   omega squared          noncentral F inversion        (mean, k > 2)
##   epsilon squared        percentile bootstrap          (rank, k > 2;
##     (adjusted, ranks)                                   no magnitude word)
##   partial eta squared    noncentral F inversion        (two-way terms)
##
## Magnitude labels ("small", "medium", "large") are still available, but they
## are OFF by default: the benchmarks are Cohen's generic ones, and what counts
## as a large effect depends on the field and on the response.
##
## Bootstrap intervals are not computed below ten observations per group, where
## the percentile bootstrap is known to undercover; the table then says so
## instead of printing an interval that looks more precise than it is. With
## thousands of units, the percentile interval gives way to the normal one
## with the bootstrap standard error (boot_ci(), NC-7).
## ---------------------------------------------------------------------------

#' Smallest group for which a bootstrap interval is computed.
BOOT_MIN_N <- 10L

#' Evaluate `expr` with a fixed seed, restoring the caller's random stream.
#'
#' Every random step of the application is seeded so that it is reproducible,
#' but none of them may disturb the random state of the R session it runs in.
with_seed <- function(seed, expr) {
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  old <- if (had) get(".Random.seed", envir = globalenv()) else NULL
  on.exit({
    if (had) assign(".Random.seed", old, envir = globalenv())
    else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
      rm(".Random.seed", envir = globalenv())
    }
  })
  set.seed(seed)
  expr
}

#' Distribution function of the noncentral t, accurate at any noncentrality.
#'
#' R's pt() with ncp is accurate only below ncp = 37.62 (its documentation);
#' beyond it the probabilities drift by up to 0.01. There the exact
#' representation T = (Z + ncp) / sqrt(U / df), U ~ chi^2(df), is integrated
#' instead: P(T <= q) = E[Phi(q sqrt(U / df) - ncp)], over the quantiles of U,
#' split where the integrand turns from 0 to 1 (Numora 2.4.0, to-do N4).
pt_nc <- function(q, df, ncp) {
  if (abs(ncp) <= 37) return(suppressWarnings(stats::pt(q, df, ncp)))
  if (q == 0) return(stats::pnorm(-ncp))
  f <- function(v) {
    stats::pnorm(q * sqrt(stats::qchisq(v, df) / df) - ncp)
  }
  v0 <- if (q * ncp > 0) stats::pchisq(df * (ncp / q)^2, df) else 0.5
  v0 <- min(max(v0, 1e-12), 1 - 1e-12)
  int <- function(a, b) {
    stats::integrate(f, a, b, rel.tol = 1e-10, abs.tol = 1e-14,
                     subdivisions = 1000L)$value
  }
  tryCatch(int(0, v0) + int(v0, 1), error = function(e) NA_real_)
}

#' Confidence limits for the noncentrality parameter of a t statistic.
#'
#' The limits are the noncentralities under which the observed t would sit at
#' the upper and lower alpha/2 quantiles (Steiger & Fouladi, 1997). Since each
#' limit is found on the exact distribution (pt_nc()), the lower limit is above
#' zero exactly when the central t puts the observed t beyond its 1 - alpha/2
#' quantile, whatever the size of t: the interval excludes zero exactly when
#' the t test at the same level rejects. (Up to Numora 2.3, beyond |t| = 30 a
#' normal approximation took over, and with few degrees of freedom it could
#' put a limit on the wrong side of zero.) The normal approximation is kept
#' only as a fallback, if the root cannot be found.
ncp_t_ci <- function(t, df, conf = 0.95) {
  if (!is.finite(t) || !is.finite(df) || df <= 0) return(c(NA_real_, NA_real_))
  # The limits of -t are those of t, negated and swapped: solved for |t|.
  if (t < 0) return(-rev(ncp_t_ci(-t, df, conf)))
  a <- (1 - conf) / 2
  half <- stats::qnorm(1 - a) * sqrt(1 + t^2 / (2 * df))
  f <- function(ncp, target) pt_nc(t, df, ncp) - target
  bound <- function(target, fallback) {
    tryCatch(stats::uniroot(f, c(t - 5, t + 5), target = target,
                            extendInt = "downX", tol = 1e-8)$root,
             error = function(e) fallback)
  }
  c(bound(1 - a, t - half), bound(a, t + half))
}

#' Individual confidence level that turns a critical value into a t interval.
#'
#' A multiple-comparison method that declares a pair different when |t| > crit
#' (Games-Howell: crit = qtukey(conf, k, df) / sqrt(2)) gives, for that pair,
#' the same decision as a two-sided t test at level 1 - 2 pt(-crit, df). An
#' interval for the noncentrality built at that level therefore excludes zero
#' exactly when the method rejects, and is the effect-size counterpart of the
#' method's simultaneous interval for the difference (Numora 2.4.0, N4).
conf_from_crit <- function(crit, df) {
  if (!is.finite(crit) || !is.finite(df) || df <= 0) return(NA_real_)
  1 - 2 * stats::pt(-crit, df)
}

#' Confidence limits for the noncentrality parameter of an F statistic.
#'
#' A limit that would have to be negative is set to zero: the noncentrality of
#' an F distribution cannot be below it.
ncp_f_ci <- function(f, df1, df2, conf = 0.95) {
  if (!is.finite(f) || !is.finite(df1) || !is.finite(df2) ||
      df1 <= 0 || df2 <= 0) {
    return(c(NA_real_, NA_real_))
  }
  a <- (1 - conf) / 2
  g <- function(lambda, target) {
    suppressWarnings(stats::pf(f, df1, df2, ncp = lambda)) - target
  }
  bound <- function(target) {
    if (g(0, target) <= 0) return(0)
    hi <- max(10, 2 * f * df1)
    tries <- 0
    while (g(hi, target) > 0 && tries < 60) {
      hi <- hi * 2
      tries <- tries + 1
    }
    tryCatch(stats::uniroot(g, c(0, hi), target = target, tol = 1e-8)$root,
             error = function(e) NA_real_)
  }
  c(bound(1 - a), bound(a))
}

#' Hedges' small-sample factor J, exact form (Hedges, 1981):
#' J(m) = Gamma(m / 2) / (sqrt(m / 2) Gamma((m - 1) / 2)), for a standardiser
#' whose square is a variance with m degrees of freedom. The familiar
#' 1 - 3 / (4 m - 1) is its approximation, which drifts at the few degrees of
#' freedom of small experiments (0.571 instead of 0.564 at m = 2).
hedges_j <- function(m) {
  ifelse(is.finite(m) & m > 1,
         exp(lgamma(m / 2) - lgamma((m - 1) / 2)) / sqrt(m / 2), NA_real_)
}

#' Degrees of freedom of the average of two variances, for the factor J of d_av.
#'
#' Satterthwaite (1946): nu = 2 E[S]^2 / Var[S] for S = s1^2 + s2^2, the same
#' degrees of freedom that Delacre et al. (2021) use for the bias correction of
#' their g*_s (the d with the average SD). With the observed variances plugged
#' in, the plain formula UNDERSTATES nu -- two samples of three differ by
#' chance even when their variances are equal -- and J over-corrects by 7-13 %
#' with 3 + 3 (Developer/Numora/tests/simulation/n3/). Here both moments are
#' estimated without bias instead: Var[S] by 2 D, D = s1^4 / (n1 + 1) +
#' s2^4 / (n2 + 1), and E[S]^2 by S^2 - 2 D, which gives nu = S^2 / D - 2.
#' With equal variances it scatters around n1 + n2 - 2, the pooled degrees of
#' freedom, and may exceed them: capping it there would bring back the
#' one-sided over-correction. It is not allowed below min(n) - 1, the least
#' the true value can be, nor below 2 (with a group of two, a denominator with
#' one degree of freedom has no finite correction). In the simulation the
#' bias of the corrected d_av stays within about 5 % from 3 + 3, with equal or
#' unequal variances; with Welch's degrees of freedom it was 9-11 % low.
d_av_df <- function(v1, v2, n1, n2) {
  D <- v1^2 / (n1 + 1) + v2^2 / (n2 + 1)
  if (!is.finite(D) || D <= 0) return(n1 + n2 - 2)
  max((v1 + v2)^2 / D - 2, min(n1, n2) - 1, 2)
}

#' Hedges' g for two groups, with its confidence interval.
#'
#' The difference between means (x2 minus x1) in pooled standard deviations,
#' with the small-sample correction J at n1 + n2 - 2 degrees of freedom. The
#' interval inverts the noncentral t of the pooled-variance statistic and is
#' NOT multiplied by J: the limits of the noncentrality parameter, rescaled,
#' are already limits for the population effect, and shrinking them by J
#' dropped the coverage to 0.88-0.91 with 3 + 3 and a large effect (Numora
#' 2.4.0, to-do N3; Cumming & Finch, 2001).
#'
#' @return list with estimate, ci and J.
hedges_g_ci <- function(x1, x2, conf = 0.95) {
  bad <- list(estimate = NA_real_, ci = c(NA_real_, NA_real_), J = NA_real_)
  x1 <- x1[!is.na(x1)]; x2 <- x2[!is.na(x2)]
  n1 <- length(x1); n2 <- length(x2)
  if (n1 < 2 || n2 < 2) return(bad)
  sp <- sqrt(((n1 - 1) * stats::var(x1) + (n2 - 1) * stats::var(x2)) /
               (n1 + n2 - 2))
  if (!is.finite(sp) || sp == 0) return(bad)
  df <- n1 + n2 - 2
  d  <- (mean(x2) - mean(x1)) / sp
  J  <- hedges_j(df)
  scale <- sqrt(1 / n1 + 1 / n2)
  list(estimate = d * J, ci = ncp_t_ci(d / scale, df, conf) * scale, J = J)
}

#' Standardised difference with the average SD (d_av), coherent with Welch.
#'
#' The difference between means (x2 minus x1) divided by the square root of the
#' AVERAGE of the two variances, sqrt((s1^2 + s2^2) / 2), instead of a pooled
#' SD: like Welch's test, it does not assume that the groups share a variance.
#'
#' The interval inverts the noncentral t at Welch's statistic and degrees of
#' freedom (Steiger & Fouladi, 1997; Cumming & Finch, 2001) and rescales it by
#' se / s_av, so it excludes zero exactly when the Welch interval of the
#' difference AT THE SAME LEVEL does. It is not multiplied by J. In a family of
#' comparisons the caller passes the level of the comparison: 1 - alpha / m
#' for Bonferroni intervals, and for Games-Howell the individual level that
#' matches its critical value (conf_from_crit()), so that the interval of d_av
#' excludes zero exactly when the pair is declared different.
#'
#' Only the point estimate carries Hedges' factor J (Hedges, 1981), and at the
#' degrees of freedom of its denominator, the average of the two variances
#' (d_av_df()), not at Welch's degrees of freedom of the t: those belong to the
#' standard error of the difference, and with 3 + 3 they range from 2 to 4.
#'
#' @return list with estimate, ci, df (Welch's degrees of freedom of the
#'   interval), df_j (those of J) and J.
d_av_ci <- function(x1, x2, conf = 0.95) {
  bad <- list(estimate = NA_real_, ci = c(NA_real_, NA_real_), df = NA_real_,
              df_j = NA_real_, J = NA_real_)
  x1 <- x1[!is.na(x1)]; x2 <- x2[!is.na(x2)]
  n1 <- length(x1); n2 <- length(x2)
  if (n1 < 2 || n2 < 2) return(bad)
  v1 <- stats::var(x1); v2 <- stats::var(x2)
  s_av <- sqrt((v1 + v2) / 2)
  se <- sqrt(v1 / n1 + v2 / n2)
  if (!is.finite(s_av) || s_av == 0 || se == 0) return(bad)
  df <- se^4 / ((v1 / n1)^2 / (n1 - 1) + (v2 / n2)^2 / (n2 - 1))
  t  <- (mean(x2) - mean(x1)) / se
  df_j <- d_av_df(v1, v2, n1, n2)
  J  <- hedges_j(df_j)
  scale <- se / s_av
  list(estimate = t * scale * J, ci = ncp_t_ci(t, df, conf) * scale,
       df = df, df_j = df_j, J = J)
}

#' Hedges' g computed on a grouping factor (x2 = second level).
hedges_g <- function(y, g) {
  s <- split(y, droplevels(as.factor(g)))
  if (length(s) != 2) return(NA_real_)
  hedges_g_ci(s[[1]], s[[2]])$estimate
}

#' Omega squared of a one-way design, from its F statistic.
#'
#' omega^2 = df1 (F - 1) / (df1 (F - 1) + N), the usual unbiased-ish estimator
#' of the share of the variance explained by the groups, truncated at zero.
#' Computed from Welch's F it is an approximation -- Welch's test does not
#' partition a variance -- and the table says so.
omega2_from_f <- function(f, df1, N) {
  if (!is.finite(f) || !is.finite(df1) || N <= 0) return(NA_real_)
  num <- df1 * (f - 1)
  max(num / (num + N), 0)
}

#' Omega squared with its interval (Steiger, 2004: omega^2 = lambda / (lambda + N)).
omega2_ci <- function(f, df1, df2, N, conf = 0.95) {
  lam <- ncp_f_ci(f, df1, df2, conf)
  list(estimate = omega2_from_f(f, df1, N), ci = lam / (lam + N))
}

#' Partial eta squared of one model term, from its F, with its interval.
#'
#' The limits of the noncentrality become limits of the partial eta squared
#' with the total N of the model, lambda / (lambda + N), as MBESS::ci.pvaf()
#' and Steiger (2004) do: lambda = N f^2 for every term of a fixed design.
#' Up to Numora 2.0.0 the denominator was df1 + df2 + 1, which is N only in a
#' one-way design; with two or three factors, a covariate or several
#' predictors it is smaller, and the interval came out wider and shifted up
#' (in a 3 x 4 design with three units per cell, 93.8-94.1 % coverage at 95 %
#' instead of 95.3-95.7 %; Developer/Numora/tests/simulation/eta2p/).
#'
#' @param n total number of observations of the model (stats::nobs()).
partial_eta2_ci <- function(f, df1, df2, n, conf = 0.95) {
  if (!is.finite(f)) return(list(estimate = NA_real_, ci = c(NA_real_, NA_real_)))
  lam <- ncp_f_ci(f, df1, df2, conf)
  list(estimate = f * df1 / (f * df1 + df2),
       ci = lam / (lam + n))
}

#' Probability of superiority, with its interval.
#'
#' PS = P(X2 > X1) + P(X2 = X1) / 2: the probability that an observation drawn
#' at random from the second group exceeds one drawn from the first. It is the
#' estimand of the Mann-Whitney test. The rank-biserial correlation is the same
#' quantity on a -1 to 1 scale (r = 2 PS - 1), and so is its interval.
#'
#' The interval is Newcombe's Method 5, a score-type interval: the values theta
#' that the estimate is not significantly different from,
#'
#'   (PS - theta)^2 <= z^2 V(theta),
#'   V(theta) = theta (1 - theta) / (n1 n2) *
#'              [1 + (N* - 1) ((1 - theta) / (2 - theta) + theta / (1 + theta))],
#'
#' with N* = (n1 + n2) / 2 (the Hanley-McNeil variance, with both group sizes
#' replaced by their mean so that swapping the groups swaps the interval). The
#' variance is taken at theta, not at the estimate, so the interval always
#' contains the estimate and stays within [0, 1], also at complete separation
#' (PS = 0 or 1), where a Wald or Fisher-z interval can exclude the estimate.
#' Ties enter the estimate as one half; the variance is the continuous one.
#'
#' Newcombe, R. G. (2006). Confidence intervals for an effect size measure
#' based on the Mann-Whitney statistic. Part 2: asymptotic methods and
#' evaluation. Statistics in Medicine, 25(4), 559-573. doi:10.1002/sim.2324
#'
#' With very small groups the score interval is too short at PS = 0.5: with
#' 3 + 3 and no effect it covered 0.90 (complete separation, PS = 0 or 1,
#' happens 10 % of the times, and its interval excludes 0.5 although the
#' exact Mann-Whitney test cannot reject: its smallest p is 0.1), 0.94 with
#' 3 + 4 and 4 + 4 (Numora 2.4.0, to-do N8). So when the Mann-Whitney test
#' that the application reports (mw_p_value(), the one that gives the p-value
#' of the comparison) does not reject at 1 - conf, the interval is widened to
#' reach 0.5: the interval never claims a direction that the test does not
#' support. It contains Newcombe's, so its coverage is never lower anywhere,
#' and at 0.5 it is at least conf, because the test is exact
#' (Developer/Numora/tests/simulation/n8/). From about 6 + 6 it practically
#' never changes anything.
#'
#' @return list with estimate (PS), ci, r (rank-biserial), r_ci and widened
#'   (TRUE when the interval was widened to 0.5).
prob_superiority <- function(x1, x2, conf = 0.95) {
  x1 <- x1[!is.na(x1)]; x2 <- x2[!is.na(x2)]
  n1 <- length(x1); n2 <- length(x2)
  bad <- list(estimate = NA_real_, ci = c(NA_real_, NA_real_),
              r = NA_real_, r_ci = c(NA_real_, NA_real_), widened = FALSE)
  if (!n1 || !n2) return(bad)
  rk <- rank(c(x1, x2))
  u2 <- sum(rk[n1 + seq_len(n2)]) - n2 * (n2 + 1) / 2
  ps <- u2 / (n1 * n2)
  ci <- newcombe_ps_ci(ps, n1, n2, conf)
  widened <- FALSE
  if (ci[1] > 0.5 || ci[2] < 0.5) {
    p <- mw_p_value(x1, x2)
    if (is.finite(p) && !(p < 1 - conf)) {
      ci <- c(min(ci[1], 0.5), max(ci[2], 0.5))
      widened <- TRUE
    }
  }
  list(estimate = ps, ci = ci, r = 2 * ps - 1, r_ci = 2 * ci - 1,
       widened = widened)
}

#' Newcombe's (2006) Method 5 interval for a probability of superiority `ps`
#' estimated from groups of n1 and n2 (see prob_superiority()).
newcombe_ps_ci <- function(ps, n1, n2, conf = 0.95) {
  z <- stats::qnorm(1 - (1 - conf) / 2)
  n_star <- (n1 + n2) / 2
  v <- function(th) {
    th * (1 - th) / (n1 * n2) *
      (1 + (n_star - 1) * ((1 - th) / (2 - th) + th / (1 + th)))
  }
  # Positive outside the interval, -z^2 at the estimate; V > 0 inside (0, 1).
  score <- function(th) (ps - th)^2 / v(th) - z^2
  eps <- 1e-12
  root <- function(a, b) stats::uniroot(score, c(a, b), tol = 1e-12)$root
  c(if (ps <= 0) 0 else root(eps, min(ps, 1 - eps)),
    if (ps >= 1) 1 else root(max(ps, eps), 1 - eps))
}

#' Epsilon squared on ranks: the share of the rank variance explained by the
#' groups, corrected for the share that chance alone explains.
#'
#' The plain share, H / (N - 1) for the tie-corrected Kruskal-Wallis H, is
#' biased upwards: with no effect at all E[H] = k - 1 exactly (under the
#' permutation distribution, also with ties), so it averages (k - 1) / (N - 1)
#' -- 0.25 with three groups of three, where it came out "large" 64 % of the
#' times (Numora 2.4.0, to-do N8). Since Numora 2.4.0 it is
#'
#'   epsilon^2 = (H - (k - 1)) / (N - k),
#'
#' the rank version of the adjusted R^2 (Kelley's epsilon^2, 1935, on the
#' ranks): 1 - (1 - H / (N - 1)) (N - 1) / (N - k). It is 0 on average without
#' an effect, 1 when the groups do not overlap at all, and, like omega^2, it is
#' truncated at zero (a share of variance cannot be negative), which leaves a
#' small upward bias only near zero (Developer/Numora/tests/simulation/n8/).
#'
#' @param adjust FALSE gives the plain H / (N - 1) (for the simulation).
epsilon2_rank <- function(y, g, adjust = TRUE) {
  g <- droplevels(as.factor(g))
  r <- rank(y)
  rc <- r - mean(r)
  sst <- sum(rc^2)
  if (sst <= 0) return(NA_real_)
  si <- as.numeric(tapply(rc, g, sum))
  ni <- tabulate(as.integer(g), nbins = nlevels(g))
  share <- sum(si^2 / ni) / sst
  if (!adjust) return(share)
  N <- length(y); k <- nlevels(g)
  if (N <= k) return(NA_real_)
  h <- share * (N - 1)
  max((h - (k - 1)) / (N - k), 0)
}

#' Values resampled for one bootstrap interval, at most (resamples times
#' units). Below it, the percentile interval with every resample asked for;
#' above it, the normal interval with the bootstrap standard error (NC-7).
BOOT_WORK <- 4e6
#' Resamples of the standard error of the normal interval: as many as
#' BOOT_WORK allows, between these two (Efron & Tibshirani, 1993, ch. 6: 25 to
#' 200 are enough for a standard error).
BOOT_SE_B <- c(min = 100L, max = 400L)
#' Resamples of the percentile interval.
BOOT_B <- 1999L

#' The most units a comparison can have and keep the percentile interval.
boot_percentile_max_n <- function(B = BOOT_B) floor(BOOT_WORK / B)

#' Bootstrap interval, resampling within each group.
#'
#' Up to BOOT_WORK values resampled, the percentile interval with B
#' resamples. With more units (above some 2 000 with B = 1999) the percentile
#' interval would need thousands of resamples of a large table: 50 000 rows
#' took 43 s, two minutes with the permutations, with the interface blocked
#' (Numora 2.0.0, NC-7). There the sampling distribution is close to normal,
#' and the interval is the estimate plus and minus z times the standard
#' deviation of BOOT_SE_B resamples, kept inside `range`.
#'
#' @param parts list of group samples.
#' @param stat function taking a list of resampled groups and returning a number.
#' @param B number of resamples of the percentile interval.
#' @param range the values the statistic can take (ε² lies in [0, 1]).
#' @return list with ci, B (the number of resamples actually used) and type
#'   ("percentile" or "normal"), or NULL when the smallest group is below
#'   BOOT_MIN_N.
boot_ci <- function(parts, stat, conf = 0.95, B = BOOT_B, seed = 1234,
                    range = c(-Inf, Inf)) {
  # The simulation study switches the bootstrap off (it would multiply its cost
  # by two thousand); the application never does.
  if (!isTRUE(getOption("numora.bootstrap", TRUE))) return(NULL)
  n <- vapply(parts, length, integer(1))
  N <- sum(n)
  if (!length(n) || min(n) < BOOT_MIN_N || N > 50000) return(NULL)
  # The sensitivity scenarios (sensitivity_analysis()) only show this interval:
  # their classification uses the estimate, its interval and the p. There the
  # normal interval with the fewest resamples of BOOT_SE_B is enough, and 15
  # groups no longer block the page for 15 s (NB-6, 16-10).
  light <- isTRUE(getOption("numora.bootstrap_light", FALSE))
  normal <- light || B * N > BOOT_WORK
  if (light) {
    B <- BOOT_SE_B[["min"]]
  } else if (normal) {
    B <- min(BOOT_SE_B[["max"]], max(BOOT_SE_B[["min"]], floor(BOOT_WORK / N)))
  }
  B <- as.integer(B)
  vals <- with_seed(seed, vapply(seq_len(B), function(i) {
    stat(lapply(parts, function(x) x[sample.int(length(x), replace = TRUE)]))
  }, numeric(1)))
  vals <- vals[is.finite(vals)]
  a <- (1 - conf) / 2
  if (normal) {
    est <- stat(parts)
    if (length(vals) < BOOT_SE_B[["min"]] / 2 || !is.finite(est)) return(NULL)
    half <- stats::qnorm(1 - a) * stats::sd(vals)
    return(list(ci = pmin(pmax(est + c(-half, half), range[1]), range[2]),
                B = B, type = "normal"))
  }
  if (length(vals) < 100) return(NULL)
  list(ci = as.numeric(stats::quantile(vals, c(a, 1 - a), names = FALSE)),
       B = B, type = "percentile")
}

#' Epsilon squared on ranks with its bootstrap interval.
epsilon2_rank_ci <- function(y, g, conf = 0.95, seed = 1234) {
  g <- droplevels(as.factor(g))
  est <- epsilon2_rank(y, g)
  parts <- split(y, g)
  lv <- factor(rep(names(parts), lengths(parts)), levels = names(parts))
  bt <- boot_ci(parts, function(p) epsilon2_rank(unlist(p, use.names = FALSE), lv),
                conf = conf, seed = seed, range = c(0, 1))
  list(estimate = est, ci = if (is.null(bt)) c(NA_real_, NA_real_) else bt$ci,
       B = if (is.null(bt)) NA_integer_ else bt$B)
}

#' AKP robust d with its bootstrap interval.
akp_d_ci <- function(x1, x2, conf = 0.95, seed = 1234) {
  x1 <- x1[!is.na(x1)]; x2 <- x2[!is.na(x2)]
  est <- akp_d(x1, x2)
  bt <- boot_ci(list(x1, x2), function(p) akp_d(p[[1]], p[[2]]),
                conf = conf, seed = seed)
  list(estimate = est, ci = if (is.null(bt)) c(NA_real_, NA_real_) else bt$ci,
       B = if (is.null(bt)) NA_integer_ else bt$B)
}

#' Optional qualitative reading of an effect size.
#'
#' Only shown when the analyst asks for it. The cut-offs are Cohen's generic
#' benchmarks (and Vargha & Delaney's for the probability of superiority); they
#' are conventions, not properties of the data.
#'
#' Epsilon squared on ranks gets no word (Numora 2.4.0, to-do N8): Cohen's
#' 0.01 / 0.06 / 0.14 are shares of the variance of the raw values, and there
#' is no agreed benchmark for a share of the variance of the ranks.
#'
#' @return one of "negligible", "small", "medium", "large", or NA.
effect_magnitude <- function(value, type) {
  if (length(value) != 1 || is.na(value) || is.na(type)) return(NA_character_)
  if (identical(type, "epsilon2_rank")) return(NA_character_)
  if (type == "prob_superiority") {
    v <- abs(value - 0.5)
    cuts <- c(0.06, 0.14, 0.21)
  } else if (grepl("omega|epsilon|eta", type)) {
    v <- abs(value)
    cuts <- c(0.01, 0.06, 0.14)
  } else {
    v <- abs(value)
    cuts <- c(0.2, 0.5, 0.8)
  }
  if (v < cuts[1]) "negligible"
  else if (v < cuts[2]) "small"
  else if (v < cuts[3]) "medium"
  else "large"
}

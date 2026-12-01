## ---------------------------------------------------------------------------
## stats_posthoc.R -- pairwise comparisons and compact letter display.
##
## Every pairwise method returns the SAME layout, so the table and export layers
## never need to know which one produced it:
##
##   Group_1, Group_2, Contrast, Est_type, Estimate, CI_low, CI_high, CI_type,
##   Statistic, df, P_adjusted, ES_type, Effect_size, ES_low, ES_high,
##   ES_CI_type, ES_conf, Method
##
## The interval of the effect size carries the SAME multiplicity adjustment as
## the comparison it belongs to (Numora 2.4.0, to-do N4): ES_CI_type says
## which ("simultaneous" or "bonferroni") and ES_conf its level (the family
## level for simultaneous intervals, 1 - alpha / m for Bonferroni ones). Up to
## 2.3 it was an individual 95 % interval next to adjusted p-values, and with
## Games-Howell d_av could exclude zero for a pair that was not significant.
##
## Sign convention, identical for all methods and for the two-group tests:
##   Estimate = Group_2 - Group_1, where Group_2 is the LATER level.
##
## One method per estimand, each controlling the familywise error over the
## comparisons of one response by itself:
##
##   mean      Games-Howell (Welch-type SEs, studentized range; simultaneous CIs)
##   trimmed   Yuen's test per pair, Holm-adjusted p, Bonferroni CIs
##   rank      Mann-Whitney per pair, Holm-adjusted p, Bonferroni CIs for the
##             Hodges-Lehmann shift, and the probability of superiority
##
## When the question is each treatment against a control (stats_control.R),
## the family shrinks to those k - 1 pairs: Welch's t per pair with Holm and
## Bonferroni intervals for means, and Yuen or Mann-Whitney on the same pairs
## for the other estimands.
##
## In a family of several responses corrected with Holm or Bonferroni, the
## pairs are corrected across the responses too (Numora 1.2.1, NA-3;
## family_pairs_pool() in stats_oneway.R): with means, each response at
## alpha / m with its own method; with trimmed means and ranks, the pairs of
## every response together: each pair tested on its own (Yuen,
## Mann-Whitney), with its unadjusted p (adjust = FALSE below), and the family
## adjusts them all at once.
##
## Because each of them already controls the error rate across the pairs, they
## do not NEED a significant omnibus test in front of them; whether they are
## shown anyway, only after one, or never, is the analyst's choice.
## ---------------------------------------------------------------------------

#' Text of a contrast, in the direction of its estimate.
contrast_label <- function(g1, g2) paste(g2, "−", g1)

#' All pairs of levels, earlier level first.
level_pairs <- function(lv) {
  if (length(lv) < 2) return(matrix(character(0), nrow = 2))
  utils::combn(lv, 2)
}

#' Games-Howell comparisons, the companion of Welch's ANOVA.
#'
#' Implemented directly rather than through another package, so the sign, the
#' interval and the adjustment are exactly the ones documented here: Welch's
#' standard error and degrees of freedom for each pair, and the studentized
#' range distribution for both the p-values and the simultaneous intervals.
#'
#' The interval of d_av uses the same critical value as the pair: the
#' noncentral t is inverted at the individual level 1 - 2 pt(-q, df), with
#' q = qtukey(conf, k, df) / sqrt(2) and the Welch df of the pair, so it is the
#' simultaneous interval of d_av and excludes zero exactly when the
#' Games-Howell p is below 1 - conf (Numora 2.4.0, to-do N4).
#'
#' The studentized range needs 2 degrees of freedom: two groups of two units
#' give between 1 and 2, and their pair has no p nor interval.
posthoc_games_howell <- function(d, conf = 0.95) {
  lv <- levels(d$g)
  k  <- length(lv)
  pr <- level_pairs(lv)
  if (!ncol(pr)) return(NULL)
  parts <- split(d$y, d$g)
  rows <- lapply(seq_len(ncol(pr)), function(i) {
    x1 <- parts[[pr[1, i]]]; x2 <- parts[[pr[2, i]]]
    n1 <- length(x1); n2 <- length(x2)
    v1 <- stats::var(x1) / n1; v2 <- stats::var(x2) / n2
    est <- mean(x2) - mean(x1)
    se  <- sqrt(v1 + v2)
    df  <- (v1 + v2)^2 / (v1^2 / (n1 - 1) + v2^2 / (n2 - 1))
    tt  <- est / se
    ok  <- is.finite(se) && se > 0 && df >= 2
    p   <- if (ok) stats::ptukey(abs(tt) * sqrt(2), k, df, lower.tail = FALSE)
           else NA_real_
    q   <- if (ok) stats::qtukey(conf, k, df) / sqrt(2) else NA_real_
    es  <- if (ok) d_av_ci(x1, x2, conf_from_crit(q, df)) else d_av_ci(x1, x2)
    if (!ok) es$ci <- c(NA_real_, NA_real_)
    data.frame(
      Group_1 = pr[1, i], Group_2 = pr[2, i],
      Contrast = contrast_label(pr[1, i], pr[2, i]), Est_type = "mean_diff",
      Estimate = est, CI_low = est - q * se, CI_high = est + q * se,
      CI_type = "simultaneous", Statistic = tt, df = df, P_adjusted = p,
      ES_type = "d_av", Effect_size = es$estimate,
      ES_low = es$ci[1], ES_high = es$ci[2],
      ES_CI_type = "simultaneous", ES_conf = conf,
      Method = "Games-Howell", CI_low_open = FALSE, CI_high_open = FALSE,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

#' Welch's t for each pair, Holm-adjusted p-values and Bonferroni intervals.
#'
#' The method of the treatment-versus-control family for means: each comparison
#' is judged on its own two groups, with Welch's standard error and degrees of
#' freedom, so a noisy treatment does not borrow precision from a quiet one.
#' The effect size d_av and its interval use the same (Bonferroni) level as the
#' difference, so both exclude zero together. Holm is more powerful than those
#' Bonferroni intervals, so both can include zero for a pair whose Holm p is
#' below alpha (never the other way round): Holm has no simultaneous interval
#' of its own that would do better (Strassburger & Bretz, 2008). With a single
#' pair it is exactly stats::t.test().
#'
#' @param pairs 2-row matrix of levels (earlier level first); all pairs by
#'   default, control_pairs() for the treatment-versus-control family.
#' @param adjust FALSE for the pairs of a larger family (NA-3): unadjusted
#'   p-values, and each interval at conf itself; the caller corrects them.
posthoc_welch_holm <- function(d, conf = 0.95,
                               pairs = level_pairs(levels(d$g)), adjust = TRUE) {
  pr <- pairs
  m  <- ncol(pr)
  if (!m) return(NULL)
  parts <- split(d$y, d$g)
  conf_b <- if (adjust) 1 - (1 - conf) / m else conf
  rows <- lapply(seq_len(m), function(i) {
    x1 <- parts[[pr[1, i]]]; x2 <- parts[[pr[2, i]]]
    wt <- tryCatch(stats::t.test(x2, x1, var.equal = FALSE,
                                 conf.level = conf_b),
                   error = function(e) NULL)
    es <- d_av_ci(x1, x2, conf_b)
    data.frame(
      Group_1 = pr[1, i], Group_2 = pr[2, i],
      Contrast = contrast_label(pr[1, i], pr[2, i]), Est_type = "mean_diff",
      Estimate = mean(x2) - mean(x1),
      CI_low = if (is.null(wt)) NA_real_ else wt$conf.int[1],
      CI_high = if (is.null(wt)) NA_real_ else wt$conf.int[2],
      CI_type = "bonferroni",
      Statistic = if (is.null(wt)) NA_real_ else unname(wt$statistic),
      df = if (is.null(wt)) NA_real_ else unname(wt$parameter),
      P_adjusted = if (is.null(wt)) NA_real_ else wt$p.value,
      ES_type = "d_av", Effect_size = es$estimate,
      ES_low = es$ci[1], ES_high = es$ci[2],
      ES_CI_type = "bonferroni", ES_conf = conf_b,
      Method = "Welch (Holm)", CI_low_open = FALSE, CI_high_open = FALSE,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  # a pair without p (a group without spread) counts in m
  if (adjust) out$P_adjusted <- stats::p.adjust(out$P_adjusted, method = "holm", n = nrow(out))
  out
}

## ---------------------------------------------------------------------------
## Each treatment against the control with simultaneous intervals that agree
## with the decision (Numora 2.0.0, NA-14)
##
## Up to 1.2.1 the treatment-versus-control family of means had Holm-adjusted
## p-values and Bonferroni intervals: Holm is more powerful than those
## intervals, so a treatment could be declared different from the control with
## zero inside its interval. In simulation (Developer/Numora/tests/simulation/
## na14/LEEME.md), with four treatments of 8 units, all shifted, that happened
## in a third of the trials. Holm's own compatible bounds (Strassburger &
## Bretz, 2008) remove the conflict but stop at 0 for a rejected comparison,
## which says nothing about the size of the effect (up to 70 % of them in the
## same simulation).
##
## The family now uses the single-step maximum-|t| procedure of Dunnett
## (1955) with Welch's standard errors and degrees of freedom, the
## heteroscedastic version of Hasler & Hothorn (2008), in its balanced form:
## each |t_i| is taken to the scale of its own Welch t (its p-value), so the
## maximum of the |t| becomes the minimum of the p (the single-step min-p of
## Westfall & Young, 1993). In the plain maximum of the |t| the comparison
## with the fewest degrees of freedom set the critical value of all the
## others, and a treatment with many units could get an adjusted p above
## Bonferroni's. Under the null, the means and variances of the groups are
## drawn as normal samples with the observed variances -- means N(0, s^2 / n),
## variances s^2 chi^2_(n-1) / (n-1) --, B = 20000 times with a fixed seed, so
## the result is the same each time; each replicate gives every treatment its
## Welch p (with that replicate's Welch df), and the minimum over the
## treatments gives the distribution of the family. The adjusted p of a
## treatment is the probability that the minimum is at or below its p, and
## its interval is the Welch interval at level 1 - c, with c the critical
## level of the family, so the interval excludes zero exactly when the
## adjusted p is below alpha. It needs no package.
##
## The simulation (Developer/Numora/tests/simulation/na14/LEEME.md) compared
## it with the plain maximum of the |t| and with a min-p on the bootstrap
## distribution of each |t| itself: the latter went up to 0.073 with unequal
## variances (Welch's t, 0.066), this one stays where Welch's t is. The
## intervals are narrower than the Bonferroni ones (up to 12 %); the power per
## treatment is higher than Holm's when only some treatments differ and
## slightly lower when all of them do. With a single treatment it is Welch's
## t itself.
## ---------------------------------------------------------------------------

#' Bootstrap replicates of the treatment-versus-control family.
CONTROL_MAXT_B <- 20000L

#' The bootstrap null distribution of the smallest Welch p (the largest |t|,
#' each on the scale of its own Welch t) over the treatments.
#'
#' @param v,n variance and size of each group, the control first.
#' @param ok which treatments enter the minimum (a finite standard error).
#' @return the B minima, sorted increasingly.
maxt_null <- function(v, n, ok, B = CONTROL_MAXT_B, seed = 1234) {
  k <- length(v)
  draw <- with_seed(seed, list(
    m = matrix(vapply(seq_len(k), function(j)
      stats::rnorm(B, 0, sqrt(v[j] / n[j])), numeric(B)), nrow = B),
    v = matrix(vapply(seq_len(k), function(j)
      v[j] * stats::rchisq(B, n[j] - 1) / (n[j] - 1) / n[j], numeric(B)), nrow = B)))
  mb <- draw$m; vb <- draw$v
  tr <- which(ok) + 1L
  vt <- vb[, tr, drop = FALSE]
  tb <- (mb[, tr, drop = FALSE] - mb[, 1]) / sqrt(vt + vb[, 1])
  dfb <- (vt + vb[, 1])^2 /
    (sweep(vt^2, 2, n[tr] - 1, "/") + vb[, 1]^2 / (n[1] - 1))
  sort(apply(2 * stats::pt(-abs(tb), dfb), 1, min))
}

#' The critical level of the sorted minima that agrees with the adjusted p:
#' (1 + #{min* <= p}) / (B + 1) < alpha exactly when p < c.
maxt_crit <- function(mn, alpha) {
  B <- length(mn)
  r <- sum((1 + 0:B) / (B + 1) < alpha) - 1L   # the largest count that rejects
  if (r < 0) return(0)
  mn[r + 1L]
}

#' Welch's t for each treatment against the control, with the balanced
#' single-step maximum-|t| adjustment (Dunnett's, heteroscedastic; the
#' minimum of the Welch p) and its simultaneous intervals; the same columns
#' as posthoc_welch_holm(). Every interval is the Welch interval at level
#' 1 - c, and so is the one of the effect size d_av, which then excludes zero
#' together with the difference. With one treatment it is
#' posthoc_welch_holm().
#'
#' @param pairs control_pairs(): the control (first row) is the same in all.
#' @return data frame, with attributes "crit" (the critical level c) and "B".
posthoc_welch_maxt <- function(d, conf = 0.95,
                               pairs = control_pairs(levels(d$g)), seed = 1234) {
  pr <- pairs
  m <- ncol(pr)
  if (!m) return(NULL)
  if (m == 1) return(posthoc_welch_holm(d, conf, pr))
  parts <- split(d$y, d$g)
  xc <- parts[[pr[1, 1]]]
  xs <- lapply(pr[2, ], function(t) parts[[t]])
  n <- c(length(xc), lengths(xs))
  sv <- function(x) if (length(x) > 1) stats::var(x) else NA_real_
  v <- c(sv(xc), vapply(xs, sv, numeric(1)))
  vm <- v / n
  se <- sqrt(vm[-1] + vm[1])
  df <- (vm[-1] + vm[1])^2 / (vm[-1]^2 / (n[-1] - 1) + vm[1]^2 / (n[1] - 1))
  est <- vapply(xs, mean, numeric(1)) - mean(xc)
  ok <- is.finite(se) & se > 0 & is.finite(df)
  tt <- ifelse(ok, est / se, NA_real_)
  praw <- ifelse(ok, 2 * stats::pt(-abs(tt), df), NA_real_)
  cr <- NA_real_
  p <- rep(NA_real_, m)
  if (any(ok)) {
    mn <- maxt_null(v, n, ok, seed = seed)
    cr <- maxt_crit(mn, 1 - conf)
    # Never below the unadjusted Welch p (the bootstrap resolves 1/(B + 1));
    # it keeps the agreement with the interval, as p < alpha still means praw < c.
    p[ok] <- pmax((1 + findInterval(praw[ok], mn)) / (length(mn) + 1), praw[ok])
  }
  conf_i <- if (is.finite(cr) && cr > 0) 1 - cr else NA_real_
  rows <- lapply(seq_len(m), function(i) {
    q <- if (ok[i] && is.finite(cr)) {
      if (cr > 0) stats::qt(1 - cr / 2, df[i]) else Inf
    } else NA_real_
    es <- if (ok[i] && is.finite(conf_i)) d_av_ci(xc, xs[[i]], conf_i) else d_av_ci(xc, xs[[i]])
    data.frame(
      Group_1 = pr[1, i], Group_2 = pr[2, i],
      Contrast = contrast_label(pr[1, i], pr[2, i]), Est_type = "mean_diff",
      Estimate = est[i],
      CI_low = if (ok[i]) est[i] - q * se[i] else NA_real_,
      CI_high = if (ok[i]) est[i] + q * se[i] else NA_real_,
      CI_type = "simultaneous", Statistic = tt[i],
      df = if (ok[i]) df[i] else NA_real_, P_adjusted = p[i],
      ES_type = "d_av", Effect_size = es$estimate,
      ES_low = if (ok[i] && is.finite(conf_i)) es$ci[1] else NA_real_,
      ES_high = if (ok[i] && is.finite(conf_i)) es$ci[2] else NA_real_,
      ES_CI_type = "simultaneous", ES_conf = if (ok[i]) conf_i else NA_real_,
      Method = "Welch (Dunnett)", CI_low_open = FALSE, CI_high_open = FALSE,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  attr(out, "crit") <- cr
  attr(out, "B") <- CONTROL_MAXT_B
  out
}

#' Pairwise Yuen tests on 20% trimmed means.
#'
#' Holm's adjustment for the p-values; Holm has no matching interval, so the
#' intervals are Bonferroni-adjusted, which is the conservative choice that is
#' always compatible with it. The bootstrap interval of the AKP robust d is
#' built at the same Bonferroni level; being a bootstrap, not the inversion of
#' Yuen's test, it may disagree with the test near the border.
#'
#' @param pairs 2-row matrix of levels; all pairs by default.
#' @param adjust FALSE: unadjusted p-values and intervals at conf (NA-3).
posthoc_yuen <- function(d, conf = 0.95, seed = 1234,
                         pairs = level_pairs(levels(d$g)), adjust = TRUE) {
  pr <- pairs
  m  <- ncol(pr)
  if (!m) return(NULL)
  parts <- split(d$y, d$g)
  conf_b <- if (adjust) 1 - (1 - conf) / m else conf
  rows <- lapply(seq_len(m), function(i) {
    x1 <- parts[[pr[1, i]]]; x2 <- parts[[pr[2, i]]]
    yt <- yuen_test(x1, x2, conf = conf_b)
    es <- akp_d_ci(x1, x2, conf = conf_b, seed = seed)
    data.frame(
      Group_1 = pr[1, i], Group_2 = pr[2, i],
      Contrast = contrast_label(pr[1, i], pr[2, i]), Est_type = "trimmed_diff",
      Estimate = yt$estimate, CI_low = yt$ci[1], CI_high = yt$ci[2],
      CI_type = "bonferroni", Statistic = yt$statistic, df = yt$df,
      P_adjusted = yt$p.value, ES_type = "akp_d", Effect_size = es$estimate,
      ES_low = es$ci[1], ES_high = es$ci[2],
      ES_CI_type = "bonferroni", ES_conf = conf_b,
      Method = "Yuen (Holm)", CI_low_open = FALSE, CI_high_open = FALSE,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  # a pair without p (a group without spread) counts in m
  if (adjust) out$P_adjusted <- stats::p.adjust(out$P_adjusted, method = "holm", n = nrow(out))
  out
}

#' Pairwise Mann-Whitney tests, with the estimand made explicit.
#'
#' Each pair reports the Hodges-Lehmann location shift (never a "mean
#' difference") with a Bonferroni-adjusted interval, and the probability of
#' superiority with its interval at the same Bonferroni level. Each test is
#' judged on the two groups it compares, so the p-value and the estimate always
#' refer to the same pair. Newcombe's interval is a score interval, not the
#' inversion of the Mann-Whitney test: it is widened to reach 0.5 when the
#' test of the pair does not reject at the Bonferroni level
#' (prob_superiority()), but it may still keep 0.5 inside for a pair that the
#' test rejects. The interval of the shift inverts the test itself, also with
#' ties, so it excludes zero exactly when the unadjusted p of the pair is below
#' the Bonferroni level (hodges_lehmann()); a limit may then be open
#' (CI_low_open, CI_high_open).
posthoc_mann_whitney <- function(d, conf = 0.95,
                                 pairs = level_pairs(levels(d$g)), adjust = TRUE) {
  pr <- pairs
  m  <- ncol(pr)
  if (!m) return(NULL)
  parts <- split(d$y, d$g)
  conf_b <- if (adjust) 1 - (1 - conf) / m else conf
  rows <- lapply(seq_len(m), function(i) {
    x1 <- parts[[pr[1, i]]]; x2 <- parts[[pr[2, i]]]
    hl <- hodges_lehmann(x1, x2, conf = conf_b)
    ps <- prob_superiority(x1, x2, conf = conf_b)
    data.frame(
      Group_1 = pr[1, i], Group_2 = pr[2, i],
      Contrast = contrast_label(pr[1, i], pr[2, i]), Est_type = "hl_shift",
      Estimate = hl$estimate, CI_low = hl$ci[1], CI_high = hl$ci[2],
      CI_type = "bonferroni", Statistic = hl$statistic, df = NA_real_,
      P_adjusted = hl$p.value, ES_type = "prob_superiority",
      Effect_size = ps$estimate, ES_low = ps$ci[1], ES_high = ps$ci[2],
      ES_CI_type = "bonferroni", ES_conf = conf_b,
      Method = "Mann-Whitney (Holm)",
      # A limit of the shift interval that is excluded (ties; N8).
      CI_low_open = isTRUE(hl$ci_open[1]), CI_high_open = isTRUE(hl$ci_open[2]),
      .hl_status = hl$ci_status, .hl_method = hl$method,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  # a pair without p (a group without spread) counts in m
  if (adjust) out$P_adjusted <- stats::p.adjust(out$P_adjusted, method = "holm", n = nrow(out))
  # pairs whose test rejects every shift (ties, N8): said in a note
  empty <- any(out$.hl_status %in% "empty")
  out$.hl_status <- NULL
  # exact or normal approximation, per pair (N11b)
  hl_methods <- unique(out$.hl_method[!is.na(out$.hl_method)])
  out$.hl_method <- NULL
  attr(out, "hl_empty") <- empty
  attr(out, "hl_methods") <- hl_methods
  out
}

#' The pairwise method that belongs to an estimand.
#'
#' @param comparisons "all" pairs, or each treatment against the "control"
#'   (the first level of d$g).
#' @param adjust FALSE for the pairs of a family of several responses (NA-3):
#'   each pair on its own, with its unadjusted p and its interval at conf, so
#'   that the family corrects them all together. For means and every pair that
#'   is Welch's t per pair, not Games-Howell, whose p is already corrected
#'   within the response.
posthoc_for <- function(estimand, d, conf = 0.95, seed = 1234,
                        comparisons = "all", adjust = TRUE) {
  pr <- if (identical(comparisons, "control")) control_pairs(levels(d$g)) else
    level_pairs(levels(d$g))
  if (identical(comparisons, "control") || !adjust) {
    return(switch(estimand,
      # against the control, the maximum-|t| family (NA-14)
      mean    = if (adjust) posthoc_welch_maxt(d, conf, pr, seed) else
        posthoc_welch_holm(d, conf, pr, adjust = adjust),
      trimmed = posthoc_yuen(d, conf, seed, pr, adjust = adjust),
      rank    = posthoc_mann_whitney(d, conf, pr, adjust = adjust)
    ))
  }
  switch(estimand,
    mean    = posthoc_games_howell(d, conf),
    trimmed = posthoc_yuen(d, conf, seed),
    rank    = posthoc_mann_whitney(d, conf)
  )
}

#' Compact letter display.
#'
#' The pairwise table lists every pair of levels, which is impractical in a
#' manuscript table. The compact letter display turns it into the usual
#' superscripts: TWO GROUPS THAT SHARE A LETTER WERE NOT DECLARED DIFFERENT at
#' the chosen level, after adjustment. It is a summary of adjusted p-values, and
#' it inherits their limits: sharing a letter is not evidence of equality.
#'
#' Letters are re-assigned in decreasing order of the group means, so that "a"
#' always identifies the highest level.
#'
#' The p-values reach multcompLetters() as a symmetric matrix named by the
#' levels (Numora 1.2.0, NA-2). Up to 1.1.0 they went as a vector named
#' "g1-g2", which multcompLetters() splits at the hyphen: a level with a hyphen
#' of its own ("Lodo-A", "T-1", a date) made it fail, and the failure gave "a"
#' to every group, the display of "no difference", when every group differed.
#' Now a pair without a p-value (not reported, or NaN when a group has no
#' spread) or a failure gives no letters at all (NA, with the attribute
#' "letters_na" saying why), never letters that claim something.
#'
#' @param levels_v character vector of all levels, in display order.
#' @param group1,group2 the two group columns of the pairwise table.
#' @param p_adj adjusted p-values of those comparisons.
#' @param means optional named vector of group means, used to reorder letters.
#' @return named character vector, one letter group per level.
compact_letters <- function(levels_v, group1, group2, p_adj,
                            means = NULL, alpha = 0.05) {

  levels_v <- as.character(levels_v)
  none <- function(why) {
    structure(stats::setNames(rep(NA_character_, length(levels_v)), levels_v),
              letters_na = why)
  }
  if (length(levels_v) < 2) {
    return(stats::setNames(rep("a", length(levels_v)), levels_v))
  }
  if (is.null(p_adj) || !length(p_adj)) return(none("missing_p"))

  M <- matrix(NA_real_, length(levels_v), length(levels_v),
              dimnames = list(levels_v, levels_v))
  diag(M) <- 1
  g1 <- as.character(group1); g2 <- as.character(group2)
  ok <- g1 %in% levels_v & g2 %in% levels_v
  M[cbind(g1[ok], g2[ok])] <- as.numeric(p_adj)[ok]
  M[cbind(g2[ok], g1[ok])] <- as.numeric(p_adj)[ok]
  if (anyNA(M)) return(none("missing_p"))
  if (all(M >= alpha)) return(stats::setNames(rep("a", length(levels_v)), levels_v))

  lt <- tryCatch(
    multcompView::multcompLetters(M, threshold = alpha)$Letters[levels_v],
    error = function(e) NULL
  )
  if (is.null(lt) || anyNA(lt)) return(none("failed"))

  # Re-map the letters so that "a" corresponds to the largest mean.
  if (!is.null(means) && all(levels_v %in% names(means))) {
    ord  <- names(sort(means[levels_v], decreasing = TRUE))
    seen <- character(0)
    for (grp in ord) {
      for (ch in strsplit(lt[[grp]], "")[[1]]) {
        if (!(ch %in% seen)) seen <- c(seen, ch)
      }
    }
    map <- stats::setNames(letters[seq_along(seen)], seen)
    lt  <- vapply(lt, function(s) {
      ch <- strsplit(s, "")[[1]]
      paste(sort(map[ch]), collapse = "")
    }, character(1))
  }

  lt[levels_v]
}

## ---------------------------------------------------------------------------
## Dunn's comparisons on the joint ranks, with their exact permutation p
## (Numora 2.0.0, NA-4).
##
## Mann-Whitney ranks the two groups of each pair on their own: with k >= 3
## groups of four units or fewer, its smallest p (2 / choose(n1 + n2, n1),
## 0.029 with four and four) multiplied by Holm cannot reach alpha, and no
## pair could ever be significant. Dunn's statistic (Dunn, 1964) compares the
## mean ranks of the two groups on the ranks of ALL the units, the ranks of
## the Kruskal-Wallis test, and its p here is the exact permutation p of that
## difference when the labels of all the units are exchangeable (no
## difference among any group): with three groups of three it can go down to
## 2 / 1680. Each pair keeps its own unadjusted p, so Holm corrects them
## within the response or, in a family of several responses, over every pair
## of the family (NA-3).
##
## Developer/Numora/tests/simulation/na4/LEEME.md: the familywise error under
## the null and under partial nulls, and the power, against Mann-Whitney with
## Holm and Dunn with the normal approximation, for 2 to 5 units and 3 to 5
## groups.
## ---------------------------------------------------------------------------

#' Greatest common divisor of a vector of whole numbers.
gcd_int <- function(x) {
  x <- abs(round(x[x != 0]))
  if (!length(x)) return(1)
  g <- x[1]
  for (v in x[-1]) {
    a <- g; b <- v
    while (b > 0) { t <- a %% b; a <- b; b <- t }
    g <- a
  }
  max(1, g)
}

#' Most cells of the exact distribution of one Dunn pair; above it the p is a
#' Monte Carlo one, with its seed.
DUNN_EXACT_CELLS_MAX <- 4e6
#' Permutations of the Monte Carlo p of a Dunn pair.
DUNN_MC_B <- 19999L

#' Exact permutation distribution of the difference of the mean ranks of
#' groups i and j when n_i + n_j of the N joint ranks are drawn at random and
#' split between them.
#'
#' A dynamic programme over the ranks (each goes to i, to j or to neither):
#' the states are the units already given to i and to j and the value
#' reached by n_i S_j - n_j S_i, in whole units (mid-ranks doubled, divided
#' by common factors). The difference of mean ranks is value * scale /
#' (n_i n_j).
#'
#' @param r joint ranks of every unit (mid-ranks with ties).
#' @return list(values, prob, scale), or NULL when it would need more than
#'   DUNN_EXACT_CELLS_MAX cells.
dunn_pair_distribution <- function(r, ni, nj) {
  r2 <- round(2 * r)
  gr <- gcd_int(r2)
  ri <- r2 / gr
  g  <- gcd_int(c(ni, nj))
  wi <- nj / g; wj <- ni / g          # value = wj S_j - wi S_i
  s  <- sort(ri, decreasing = TRUE)
  lo <- -wi * sum(s[seq_len(ni)])
  hi <-  wj * sum(s[seq_len(nj)])
  L  <- hi - lo + 1
  if ((ni + 1) * (nj + 1) * L > DUNN_EXACT_CELLS_MAX) return(NULL)
  A <- array(0, c(ni + 1, nj + 1, L))
  A[1, 1, 1 - lo] <- 1
  ci <- 0; cj <- 0
  for (v in ri) {
    B  <- A
    si <- wi * v; sj <- wj * v
    if (si < L) {
      a <- seq_len(min(ci, ni - 1) + 1)
      B[a + 1, , 1:(L - si)] <- B[a + 1, , 1:(L - si), drop = FALSE] +
        A[a, , (si + 1):L, drop = FALSE]
    }
    if (sj < L) {
      b <- seq_len(min(cj, nj - 1) + 1)
      B[, b + 1, (sj + 1):L] <- B[, b + 1, (sj + 1):L, drop = FALSE] +
        A[, b, 1:(L - sj), drop = FALSE]
    }
    ci <- min(ni, ci + 1); cj <- min(nj, cj + 1)
    A <- B
  }
  cnt <- A[ni + 1, nj + 1, ]
  keep <- cnt > 0
  list(values = (lo:hi)[keep], prob = cnt[keep] / sum(cnt[keep]),
       scale = gr * g / 2)
}

#' The smallest two-sided p a Dunn pair can reach with these sizes, without
#' ties: the two extreme splits (i the lowest ranks and j the highest, or the
#' reverse) out of every way of drawing them, 2 n_i! n_j! (N - n_i - n_j)! / N!.
dunn_min_p <- function(N, ni, nj) {
  min(1, 2 * exp(lfactorial(ni) + lfactorial(nj) + lfactorial(N - ni - nj) -
                   lfactorial(N)))
}

#' Dunn's comparisons of the given pairs, on the joint ranks.
#'
#' For each pair: the difference of the mean ranks (Group_2 minus Group_1),
#' Dunn's z with the correction for ties, and the exact permutation p of that
#' difference (dunn_pair_distribution()); when the exact distribution is too
#' large, a Monte Carlo p with DUNN_MC_B permutations and the seed,
#' (1 + b) / (B + 1). Each p is unadjusted.
#'
#' @param y,g the responses and the groups of every unit (all the groups of
#'   the response: their ranks are the joint ones).
#' @param pairs 2-row matrix of levels (earlier level first).
#' @return data.frame with Group_1, Group_2, Rank_diff, Z, P (unadjusted),
#'   P_method ("exact" or "monte_carlo") and P_min (the smallest attainable).
dunn_pairs <- function(y, g, pairs, seed = 1234) {
  g <- droplevels(as.factor(g))
  r <- rank(y)
  N <- length(r)
  tie <- table(r)
  s2 <- (N * (N + 1) / 12) - sum(tie^3 - tie) / (12 * (N - 1))
  rows <- lapply(seq_len(ncol(pairs)), function(i) {
    a <- pairs[1, i]; b <- pairs[2, i]
    ia <- which(g == a); ib <- which(g == b)
    na <- length(ia); nb <- length(ib)
    dr <- mean(r[ib]) - mean(r[ia])
    z <- if (s2 > 0) dr / sqrt(s2 * (1 / na + 1 / nb)) else NA_real_
    dist <- dunn_pair_distribution(r, na, nb)
    if (!is.null(dist)) {
      obs <- dr * na * nb / dist$scale
      p <- sum(dist$prob[abs(dist$values) >= abs(obs) - 1e-6])
      meth <- "exact"
    } else {
      sims <- with_seed(seed, vapply(seq_len(DUNN_MC_B), function(k) {
        sh <- sample.int(N, na + nb)
        mean(r[sh[(na + 1):(na + nb)]]) - mean(r[sh[seq_len(na)]])
      }, numeric(1)))
      p <- (1 + sum(abs(sims) >= abs(dr) - 1e-9)) / (DUNN_MC_B + 1)
      meth <- "monte_carlo"
    }
    data.frame(Group_1 = a, Group_2 = b, Rank_diff = dr, Z = z,
               P = min(1, p), P_method = meth, P_min = dunn_min_p(N, na, nb),
               stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

#' The smallest adjusted p the Mann-Whitney pairs of a response can reach
#' when a correction multiplies the smallest p by m: m times the smallest
#' 2 / choose(n1 + n2, n1) of its pairs (hl_min_p()).
mw_pairs_min_p <- function(g1, g2, n, m) {
  if (!length(g1)) return(NA_real_)
  min(1, m * min(mapply(function(a, b) hl_min_p(n[[a]], n[[b]]), g1, g2)))
}

#' When the pairs of ranks go to Dunn (NA-4): only when no Mann-Whitney pair
#' could be significant, whatever the data -- the smallest adjusted p it can
#' reach (mw_pairs_min_p(), with the m or the M of its correction) is not
#' below alpha. It depends on the group sizes only, never on the values.
#'
#' Where Mann-Whitney can reach alpha it stays: with five units per group and
#' three groups it was more powerful than Dunn in the simulation (a trend
#' from 0 to 3 SD: 0.52 of the pairs detected against 0.35), and its
#' Hodges-Lehmann interval inverts the test of each pair. Where it cannot,
#' that interval does not exist at the level of the correction either (the
#' same bound), so the decision of Dunn never disagrees with an interval.
rank_pairs_use_dunn <- function(mw_min_p, alpha) isTRUE(mw_min_p >= alpha)

#' The Mann-Whitney pairs of a response, tested with Dunn instead (NA-4).
#'
#' Keeps the Hodges-Lehmann shift and its interval (not estimable at the
#' level of the correction, which is what makes Dunn necessary), and the
#' probability of superiority; the statistic becomes Dunn's z and the p the
#' exact permutation p of the difference of the mean joint ranks
#' (dunn_pairs()), Holm-adjusted within the response unless adjust = FALSE
#' (the pairs of a family of responses, which the family corrects, NA-3).
#'
#' @param ph the pairs of posthoc_mann_whitney() (any adjust).
#' @param d the data of the response (y, g), every group: the joint ranks.
#' @return ph, with the attributes "dunn_min_p" (the smallest unadjusted p
#'   of each pair) and "dunn_methods" ("exact", "monte_carlo").
rank_pairs_to_dunn <- function(ph, d, seed = 1234, adjust = TRUE) {
  if (is.null(ph) || !nrow(ph)) return(ph)
  keep <- attributes(ph)[c("hl_empty", "hl_methods")]
  dn <- dunn_pairs(d$y, d$g, rbind(ph$Group_1, ph$Group_2), seed)
  ph$Statistic <- dn$Z
  ph$df <- NA_real_
  ph$P_adjusted <- if (adjust) stats::p.adjust(dn$P, method = "holm") else dn$P
  ph$Method <- "Dunn (Holm)"
  for (a in names(keep)) attr(ph, a) <- keep[[a]]
  attr(ph, "dunn_min_p") <- dn$P_min
  attr(ph, "dunn_methods") <- unique(dn$P_method)
  ph
}

## ---------------------------------------------------------------------------
## Sources of Numora 2.0.0 (NA-4, NA-14). DOIs SIN VERIFICAR: written without
## network on 05-10-2026, not yet checked against Crossref as the others were;
## check them before the release (to-do list).
## ---------------------------------------------------------------------------
register_refs(
  dunn1964 = list(apa = "Dunn, O. J. (1964). Multiple comparisons using rank sums. Technometrics, 6(3), 241–252.",
                  doi = "10.1080/00401706.1964.10490181"),   # sin verificar
  hasler2008 = list(apa = "Hasler, M., & Hothorn, L. A. (2008). Multiple contrast tests in the presence of heteroscedasticity. Biometrical Journal, 50(5), 793–800.",
                    doi = "10.1002/bimj.200710466"),         # sin verificar
  westfall1993 = list(apa = "Westfall, P. H., & Young, S. S. (1993). Resampling-based multiple testing: Examples and methods for p-value adjustment. John Wiley & Sons.",
                      kind = "book")
)

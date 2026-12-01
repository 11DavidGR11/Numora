## ---------------------------------------------------------------------------
## stats_paired.R -- the same units under two or more conditions. (UTF-8)
##
## Numora 3.0.0, phase D (first delivery) of Developer/Numora/PLAN_AMPLIACION.md.
## Before and after, or every reactor under each of its conditions: each unit
## is its own control. The question is how much each unit changed, and the
## answer is read on the differences within units, never on the conditions
## as if they held different units: that would leave the differences between
## units in the error (a wider interval when units differ a lot) and, worse,
## count each unit once per condition.
##
## The method of each estimand was checked by simulation
## (Developer/Numora/tests/simulation/fase_d/): the paired t on the
## differences, the Wilcoxon signed-rank test with the Hodges-Lehmann
## interval, and the trimmed mean of the differences.
## ---------------------------------------------------------------------------

#' Fewest complete pairs for which a contrast gets a p-value: with 2 the t has
#' one degree of freedom and the interval spans almost anything.
PAIRED_MIN_N <- 3L

#' Fewest pairs with which the signed-rank test can reach p < 0.05 (two-sided,
#' exact): with n pairs the smallest p is 2 / 2^n, 0.0625 with 5.
PAIRED_RANK_MIN_N <- 6L

#' Fewest pairs for the trimmed mean of the differences: with 5 its type I
#' error reached 0.073 in the simulation (0.058-0.069 from 6 on; fase_d_out.txt).
#' Below it the mean is used, as with nothing to trim.
PAIRED_TRIM_MIN_N <- 6L
#' Units this many times larger than others suggest a proportional change.
PAIRED_LOG_HINT <- 3

#' Words that name the baseline of a before-and-after design: proposed as the
#' reference, so that every contrast reads "after - before".
BASELINE_WORDS <- c("antes", "pre", "before", "inicial", "initial", "inicio",
                    "basal", "baseline", "t0", "dia 0", "day 0", "cero")

#' The reference proposed for a paired design: a level named like a baseline,
#' otherwise what default_reference() proposes (the manifest, a control, the
#' first level).
#'
#' @return list(level, source, positive), as default_reference(); source is
#'   "baseline" when a level is named like one.
paired_reference_default <- function(levels, manifest = NULL) {
  levels <- as.character(levels)
  pattern <- paste0("(^|[^[:alnum:]])(", paste(BASELINE_WORDS, collapse = "|"),
                    ")([^[:alnum:]]|$)")
  hit <- levels[grepl(pattern, fold_label(levels))]
  if (length(hit)) {
    return(list(level = hit[1], source = "baseline", positive = character(0)))
  }
  default_reference(levels, manifest)
}

#' The level proposed as the reference of a paired design (NULL with none).
paired_reference <- function(levels) {
  if (!length(levels)) return(NULL)
  paired_reference_default(levels)$level
}

#' Checks of a paired design: no second factor and no block yet (the mixed
#' model of the second delivery), at least two conditions, and on the log
#' scale only positive values.
validate_paired <- function(df, group, factor2 = NULL, block = NULL,
                            responses = NULL, scale = "diff") {
  if (!is.null(factor2) && nzchar(factor2 %||% "")) {
    return(list(issue("error", "val_paired_factor2", f2 = factor2)))
  }
  if (!is.null(block) && nzchar(block %||% "")) {
    return(list(issue("error", "val_paired_block", block = block)))
  }
  g <- df[[group]]
  if (length(unique(stats::na.omit(as.character(g)))) < 2) {
    return(list(issue("error", "val_paired_one_condition", group = group)))
  }
  out <- list()
  if (identical(scale, "log")) {
    for (r in intersect(responses %||% character(0), names(df))) {
      y <- as_numeric_response(df[[r]])
      bad <- sum(!is.na(y) & y <= 0)
      if (bad) out <- c(out, list(issue("error", "val_paired_log_nonpositive",
                                        col = r, n = bad)))
    }
  }
  out
}

## ---------------------------------------------------------------------------
## The signed-rank test with ties or zeros: exact conditional distribution
## (NA-12, audit of 04-10-2026)
## ---------------------------------------------------------------------------

#' Below this many pairs, the signed-rank test with ties or zeros uses the
#' exact conditional distribution; from it on, the normal approximation with
#' the tie correction (as R does), already accurate.
PAIRED_RANK_EXACT_MAX <- 50L

#' Exact distribution of the signed-rank statistic W+ given the ranks of the
#' absolute differences (mid-ranks with ties): every sign pattern equally
#' likely (Pratt, 1959; Lehmann, 1975, chapter 3). Mid-ranks are multiples of
#' 1/2, so twice the ranks are integers and the distribution is built by
#' convolution, one difference at a time.
#'
#' @param r ranks of the nonzero absolute differences.
#' @return list(w = the values of W+, prob).
signrank_cond_dist <- function(r) {
  r2 <- as.integer(round(2 * r))
  tot <- sum(r2)
  f <- c(1, numeric(tot))
  for (x in r2) {
    if (x > 0) f <- (f + c(numeric(x), f[seq_len(tot + 1 - x)])) / 2
  }
  list(w = (0:tot) / 2, prob = f)
}

#' Differences without the floating-point noise of the subtraction: 1.2 - 0.9
#' and 0.5 - 0.2 are the same 0.3 on paper but not in binary, so as they come
#' they get different ranks, or count as different values. Rounded to
#' `figures` significant figures of the largest one (`s`).
snap_diffs <- function(d, s = max(abs(d)), figures = 10) {
  if (!length(d) || !is.finite(s) || s <= 0) return(d)
  round(d, figures - floor(log10(s)))
}

#' Two-sided exact conditional p of the signed-rank test of a shift theta,
#' Wilcoxon's convention for zeros (dropped, as wilcox.test does), and the
#' size the test really has at level alpha (its distribution is discrete).
#' Differences that are equal on paper are ties (snap_diffs()).
#'
#' @return list(p, w = W+, n = nonzero differences, size).
signrank_cond_test <- function(d, theta = 0, alpha = NULL) {
  z <- snap_diffs(d - theta, max(abs(d)), 12)
  z <- z[z != 0]
  n <- length(z)
  if (!n) return(list(p = 1, w = 0, n = 0L, size = 0))
  r <- rank(abs(z))
  w <- sum(r[z > 0])
  ds <- signrank_cond_dist(r)
  eps <- 1e-9
  lo <- sum(ds$prob[ds$w <= w + eps]); hi <- sum(ds$prob[ds$w >= w - eps])
  out <- list(p = min(1, 2 * min(lo, hi)), w = w, n = n, size = NA_real_)
  if (!is.null(alpha)) {
    cdf <- cumsum(ds$prob)
    out$size <- 2 * max(c(0, cdf[2 * cdf <= alpha + 1e-12]))
  }
  out
}

#' Hodges-Lehmann interval by inversion of the exact conditional test: the
#' shifts theta that the test does not reject at 1 - conf. The test only
#' changes at the Walsh averages, so it is evaluated there and halfway between
#' consecutive ones, from the outside in (the interval is the hull of the
#' accepted shifts). Its real level is not exactly conf: the distribution is
#' discrete and depends on the ties; the level reported is that of the test at
#' the estimate, 1 - its real size (signrank_cond_test()).
#'
#' @return list(ci, conf = the real level, bounded = FALSE when no shift is
#'   rejected).
signrank_cond_ci <- function(d, conf, estimate) {
  n <- length(d)
  wa <- sort(unique(snap_diffs(outer(d, d, "+")[upper.tri(diag(n), diag = TRUE)] / 2,
                               max(abs(d)), 12)))
  K <- length(wa)
  cand <- if (K > 1) sort(c(wa, (wa[-1] + wa[-K]) / 2)) else wa
  alpha <- 1 - conf
  acc <- function(th) signrank_cond_test(d, th)$p > alpha + 1e-12
  lo <- NA_real_; hi <- NA_real_
  for (i in seq_along(cand)) if (acc(cand[i])) {
    # an accepted open gap between two Walsh averages: its closure
    lo <- if (i > 1 && !(cand[i] %in% wa)) cand[i - 1] else cand[i]
    break
  }
  for (i in rev(seq_along(cand))) if (acc(cand[i])) {
    hi <- if (i < length(cand) && !(cand[i] %in% wa)) cand[i + 1] else cand[i]
    break
  }
  # beyond the data every difference has the same sign: p = 2 / 2^n
  bounded <- 2 / 2^n <= alpha + 1e-12
  if (!bounded || is.na(lo)) {
    return(list(ci = range(d), conf = 1 - 2 / 2^n, bounded = FALSE))
  }
  # the real size of the test at a shift just off the estimate (no zeros)
  gap <- if (K > 1) min(diff(wa)) else 1
  at <- estimate + min(gap, 1) * 1e-3
  size <- signrank_cond_test(d, at, alpha)$size
  list(ci = c(lo, hi), conf = 1 - size, bounded = TRUE)
}

## ---------------------------------------------------------------------------
## One contrast
## ---------------------------------------------------------------------------

#' The inference of one estimand on the differences within units.
#'
#'   mean     paired t: the mean difference, its interval and p (Student, 1908)
#'   trimmed  the 20 % trimmed mean of the differences, with the winsorized
#'            standard error and h - 1 degrees of freedom (Tukey & McLaughlin,
#'            1963; Wilcox, 2017); with fewer than PAIRED_TRIM_MIN_N pairs, the t
#'   rank     the Wilcoxon signed-rank test (Wilcoxon, 1945), exact without
#'            ties or zeros, and the Hodges-Lehmann estimate with its interval
#'            (the median of the Walsh averages; Hodges & Lehmann, 1963).
#'            With ties or zeros and fewer than PAIRED_RANK_EXACT_MAX pairs,
#'            the exact conditional distribution (dist "exact_cond"):
#'            the p of the permutation of the signs, and the interval by
#'            inverting it, with its real level in `conf`
#'
#' @param d the differences (b - a), without missing values. Differences equal
#'   on paper count as equal (snap_diffs()): with every difference the same
#'   there is no variation between units, and the mean and the trimmed mean
#'   have no p.
#' @param ci FALSE to skip the interval (only the p is wanted).
#' @return list(estimate, se, df, ci, p, conf, method).
paired_inference <- function(d, estimand = "mean", conf = 0.95, ci = TRUE) {
  n <- length(d)
  out <- list(estimate = NA_real_, se = NA_real_, df = NA_real_,
              ci = c(NA_real_, NA_real_), p = NA_real_, conf = conf,
              method = switch(estimand, rank = "wilcoxon",
                              trimmed = "trimmed", "t"))
  if (n < 2) return(out)
  if (identical(estimand, "rank")) {
    d <- snap_diffs(d)
    out$estimate <- stats::median(outer(d, d, "+")[upper.tri(diag(n), diag = TRUE)] / 2)
    if (n < PAIRED_MIN_N || all(d == 0)) return(out)
    exact <- n < 50 && !anyDuplicated(abs(d)) && !any(d == 0)
    # ties or zeros: the exact conditional distribution (NA-12); the normal
    # approximation gave intervals whose real level went from 0 to 0.9
    if (!exact && n < PAIRED_RANK_EXACT_MAX) {
      out$dist <- "exact_cond"
      out$p <- signrank_cond_test(d, 0)$p
      if (ci) {
        ic <- signrank_cond_ci(d, conf, out$estimate)
        out$ci <- ic$ci
        out$conf <- ic$conf
      }
      return(out)
    }
    w <- tryCatch(suppressWarnings(stats::wilcox.test(
      d, exact = exact, correct = !exact, conf.int = TRUE, conf.level = conf)),
      error = function(e) NULL)
    if (is.null(w)) return(out)
    out$dist <- if (exact) "exact" else "normal"
    out$p <- w$p.value
    out$ci <- as.numeric(w$conf.int)
    out$conf <- attr(w$conf.int, "conf.level") %||% conf
    # With few pairs the exact level asked for may not be reachable (six pairs
    # reach 96.9 % at most, so a Bonferroni 97.5 % is out): R then returns an
    # unbounded interval. The widest finite one is the range of the Walsh
    # averages, from the smallest to the largest difference, with its own
    # level 1 - 2 / 2^n, which the table states.
    if (exact && !all(is.finite(out$ci))) {
      out$ci <- range(d)
      out$conf <- 1 - 2 / 2^n
    }
    out$estimate <- unname(w$estimate)
    return(out)
  }
  if (identical(estimand, "trimmed") && n >= PAIRED_TRIM_MIN_N) {
    ts <- trim_stats(d)
    se <- sqrt(ts$d)
    df <- ts$h - 1
    est <- ts$tmean
  } else {
    est <- mean(d)
    se <- stats::sd(d) / sqrt(n)
    df <- n - 1
    if (identical(estimand, "trimmed")) out$method <- "t"
  }
  out$estimate <- est
  if (n < PAIRED_MIN_N || !is.finite(se) || se <= 0 ||
      length(unique(snap_diffs(d))) == 1) return(out)
  q <- stats::qt(1 - (1 - conf) / 2, df)
  out$se <- se
  out$df <- df
  out$ci <- c(est - q * se, est + q * se)
  out$p <- 2 * stats::pt(-abs(est / se), df)
  out
}

#' What the comparison of the two conditions would say as if they held
#' different units (Welch), on every value of each condition.
paired_naive <- function(a, b, conf = 0.95) {
  a <- a[!is.na(a)]; b <- b[!is.na(b)]
  if (length(a) < 2 || length(b) < 2) return(rep(NA_real_, 4))
  va <- stats::var(a) / length(a); vb <- stats::var(b) / length(b)
  se <- sqrt(va + vb)
  if (!is.finite(se) || se <= 0) return(rep(NA_real_, 4))
  dfw <- (va + vb)^2 / (va^2 / (length(a) - 1) + vb^2 / (length(b) - 1))
  q <- stats::qt(1 - (1 - conf) / 2, dfw); e <- mean(b) - mean(a)
  c(e, e - q * se, e + q * se, 2 * stats::pt(-abs(e / se), dfw))
}

## ---------------------------------------------------------------------------
## Every response
## ---------------------------------------------------------------------------

#' The value of every unit under every condition: one column per condition,
#' one row per unit (rows of one unit and condition already averaged).
paired_wide <- function(data, response, group, id_col, levels) {
  y <- as_numeric_response(data[[response]])
  id <- trimws(as.character(data[[id_col]]))
  g <- as.character(data[[group]])
  ok <- !is.na(y) & !is.na(g) & !is.na(id) & nzchar(id)
  units <- unique(id[ok])
  w <- matrix(NA_real_, length(units), length(levels),
              dimnames = list(units, levels))
  for (i in which(ok)) {
    if (g[i] %in% levels) w[id[i], g[i]] <- y[i]
  }
  w
}

#' The conditions compared within units, response by response.
#'
#' Each contrast b - a uses the units measured under both conditions; a unit
#' missing one of them is left out of that contrast only (and said). The
#' p-values are corrected within each family of responses (primary, secondary,
#' exploratory) over every contrast of the family, and the intervals take the
#' level that goes with that correction (family_ci_level()).
#'
#' @param data the analysed rows: one per unit and condition.
#' @param estimand "mean", "trimmed" or "rank".
#' @param comparisons "all" (every pair) or "control" (each condition against
#'   the reference).
#' @param scale "diff" (after - before) or "log" (log(after / before), for a
#'   change proportional to the size of each unit: the estimate and its
#'   interval are given back as a ratio, Keene, 1995). Simulation
#'   (fase_d_log.R): with units of very different size and a proportional
#'   change, the same error rate and two to three times the power.
#' @return list(kind = "paired", desc, contrasts, ...).
paired_analysis <- function(data, responses, group, id_col, estimand = "mean",
                            alpha = 0.05, roles = NULL,
                            adjust = c(confirmatory = "holm", exploratory = "BH"),
                            comparisons = "all", reference = NULL,
                            scale = "diff") {
  estimand <- estimand %||% "mean"
  is_log <- identical(scale, "log")
  lv <- levels(droplevels(as_ordered_factor(data[[group]])))
  ref <- if (!is.null(reference) && reference %in% lv) reference
         else paired_reference(lv)
  # the reference first: every contrast against it reads "other - reference"
  lv <- c(ref, setdiff(lv, ref))
  role_of <- stats::setNames(rep("primary", length(responses)), responses)
  if (length(roles)) {
    hit <- intersect(names(roles), responses)
    role_of[hit] <- roles[hit]
  }
  pairs <- if (identical(comparisons, "control")) {
    data.frame(a = ref, b = setdiff(lv, ref), stringsAsFactors = FALSE)
  } else {
    cb <- utils::combn(seq_along(lv), 2)
    data.frame(a = lv[cb[1, ]], b = lv[cb[2, ]], stringsAsFactors = FALSE)
  }
  alt <- if (identical(estimand, "rank")) "mean" else "rank"
  desc <- list(); contrasts <- list(); diffs <- list()
  for (r in responses) {
    w <- paired_wide(data, r, group, id_col, lv)
    desc[[r]] <- do.call(rbind, lapply(lv, function(l) {
      v <- w[, l]; v <- v[!is.na(v)]
      data.frame(Parameter = r, Group = l, n = length(v),
                 Mean = if (length(v)) mean(v) else NA_real_,
                 SD = if (length(v) > 1) stats::sd(v) else NA_real_,
                 Median = if (length(v)) stats::median(v) else NA_real_,
                 stringsAsFactors = FALSE)
    }))
    # units of very different size: a hint that the change may be
    # proportional (only said on the difference scale, with positive values)
    lev <- rowMeans(w, na.rm = TRUE)
    lev <- lev[is.finite(lev)]
    size_ratio <- if (length(lev) >= 2 && all(w > 0, na.rm = TRUE) && min(lev) > 0) {
      max(lev) / min(lev)
    } else NA_real_
    if (is_log) w <- log(w)
    rows <- lapply(seq_len(nrow(pairs)), function(j) {
      a <- w[, pairs$a[j]]; b <- w[, pairs$b[j]]
      both <- !is.na(a) & !is.na(b)
      d <- b[both] - a[both]
      diffs[[paste(r, j)]] <<- data.frame(
        Parameter = r, Contrast = paste(pairs$b[j], "−", pairs$a[j]),
        Unit = rownames(w)[both],
        Before = if (is_log) exp(a[both]) else a[both],
        After = if (is_log) exp(b[both]) else b[both],
        Difference = d, stringsAsFactors = FALSE)
      inf <- paired_inference(d, estimand, 1 - alpha)
      ai <- paired_inference(d, alt, 1 - alpha)
      nv <- paired_naive(a, b, 1 - alpha)
      # does the answer hang on one unit? the largest p leaving each out
      loo <- if (sum(both) > PAIRED_MIN_N && !is.na(inf$p)) {
        max(vapply(seq_along(d), function(k) {
          paired_inference(d[-k], estimand, 1 - alpha, ci = FALSE)$p
        }, numeric(1)), na.rm = TRUE)
      } else NA_real_
      sw <- if (identical(estimand, "mean") && sum(both) >= 3 &&
                stats::sd(d) > 0) {
        tryCatch(stats::shapiro.test(d)$p.value, error = function(e) NA_real_)
      } else NA_real_
      r_ab <- if (sum(both) >= 3 && stats::sd(a[both]) > 0 &&
                  stats::sd(b[both]) > 0) {
        stats::cor(a[both], b[both])
      } else NA_real_
      mean_a <- mean(a[both])
      data.frame(
        Parameter = r, Contrast = paste(pairs$b[j], "−", pairs$a[j]),
        Group_a = pairs$a[j], Group_b = pairs$b[j], n_pairs = sum(both),
        n_incomplete = sum(xor(!is.na(a), !is.na(b))),
        Method = inf$method, Rank_dist = inf$dist %||% NA_character_, Estimate = inf$estimate, SE = inf$se, df = inf$df,
        Pct = if (is_log) 100 * (exp(inf$estimate) - 1)
              else if (is.finite(mean_a) && mean_a != 0) 100 * inf$estimate / abs(mean_a)
              else NA_real_,
        SD_diff = if (sum(both) > 1) stats::sd(d) else NA_real_,
        P_value = inf$p, R = r_ab, Shapiro_p = sw, Loo_p_max = loo,
        Alt_method = ai$method, Alt_est = ai$estimate, Alt_low = ai$ci[1],
        Alt_high = ai$ci[2], Alt_p = ai$p,
        Naive_est = nv[1], Naive_low = nv[2], Naive_high = nv[3], Naive_p = nv[4],
        Family = unname(role_of[r]), Size_ratio = size_ratio,
        stringsAsFactors = FALSE)
    })
    contrasts[[r]] <- do.call(rbind, rows)
  }
  ct <- do.call(rbind, contrasts)
  adj <- adjust_by_family(ct$P_value, ct$Family, adjust)
  ct$P_adj <- adj$p_adj; ct$P_adjust_method <- adj$method; ct$m <- adj$m
  ct$Conf_level <- NA_real_; ct$CI_type <- NA_character_
  ct$CI_low <- ct$CI_high <- NA_real_
  dd <- do.call(rbind, diffs)
  for (fam in unique(ct$Family)) {
    i <- which(ct$Family == fam & !is.na(ct$P_value))
    if (!length(i)) next
    lvl <- family_ci_level(alpha, ct$P_adjust_method[i[1]], ct$m[i[1]],
                           sum(ct$P_adj[i] < alpha))
    for (k in i) {
      d <- dd$Difference[dd$Parameter == ct$Parameter[k] &
                           dd$Contrast == ct$Contrast[k]]
      inf <- paired_inference(d, estimand, lvl$conf)
      ct$CI_low[k] <- inf$ci[1]; ct$CI_high[k] <- inf$ci[2]
      ct$Conf_level[k] <- inf$conf; ct$CI_type[k] <- lvl$type
    }
  }
  # back from the log scale: ratios (after / before), the change per unit too
  if (is_log) {
    for (f in c("Estimate", "CI_low", "CI_high", "Alt_est", "Alt_low",
                "Alt_high", "Naive_est", "Naive_low", "Naive_high")) {
      ct[[f]] <- exp(ct[[f]])
    }
    dd$Difference <- exp(dd$Difference)
  }
  rownames(ct) <- NULL; rownames(dd) <- NULL
  list(kind = "paired", responses = responses, group = group, id_col = id_col,
       estimand = estimand, scale = if (is_log) "log" else "diff",
       levels = lv, reference = ref,
       comparisons = comparisons, alpha = alpha, roles = role_of,
       desc = do.call(rbind, desc), contrasts = ct, differences = dd)
}

#' What travels with the results of a paired analysis: too few pairs for a p,
#' a rank test that cannot reach the level, units left out of a contrast for
#' a missing condition, and an answer that hangs on one unit.
paired_issues <- function(px) {
  if (is.null(px)) return(list())
  out <- list()
  ct <- px$contrasts
  alpha <- px$alpha %||% 0.05
  for (k in seq_len(nrow(ct))) {
    x <- ct[k, ]
    args <- list(var = x$Parameter, contrast = x$Contrast, n = x$n_pairs)
    if (x$n_pairs < PAIRED_MIN_N) {
      out <- c(out, list(do.call(issue, c(list("warning", "val_paired_too_few"),
                                          args, list(min = PAIRED_MIN_N)))))
      next
    }
    # The exact signed-rank p is never below 2 / 2^n (0.031 with six pairs),
    # and Holm or Bonferroni multiply the smallest p by the size of the
    # family: the pairs needed for an adjusted p below alpha.
    if (identical(px$estimand, "rank")) {
      m <- if (x$P_adjust_method %in% c("holm", "bonferroni")) max(1, x$m) else 1
      need <- max(PAIRED_RANK_MIN_N, ceiling(log2(2 * m / alpha) - 1e-9))
      if (x$n_pairs < need) {
        out <- c(out, list(do.call(issue, c(list("warning", "val_paired_rank_small"),
                                            args, list(min = need, m = m)))))
      }
    }
    # very skewed changes: the t drifted to 0.14-0.18 in the simulation
    if (isTRUE(x$Shapiro_p < 0.05)) {
      out <- c(out, list(do.call(issue, c(list("warning", "val_paired_skew"),
                                          args))))
    }
    if (!is.na(x$P_value) && !is.na(x$Alt_p) &&
        (x$P_value < alpha) != (x$Alt_p < alpha)) {
      out <- c(out, list(do.call(issue, c(list("info", "val_paired_alt_disagrees"),
                                          args, list(p = format(signif(x$P_value, 2)),
                                                     p_alt = format(signif(x$Alt_p, 2)))))))
    }
    if (isTRUE(x$P_adj < alpha) && isTRUE(x$Loo_p_max >= alpha)) {
      out <- c(out, list(do.call(issue, c(list("info", "val_paired_one_unit"), args))))
    }
  }
  # units three times larger than others or more, every value positive: the
  # change may be proportional (once per response)
  if (!identical(px$scale, "log") && "Size_ratio" %in% names(ct)) {
    for (r in unique(ct$Parameter[!is.na(ct$Size_ratio) & ct$Size_ratio >= PAIRED_LOG_HINT])) {
      sr <- ct$Size_ratio[ct$Parameter == r][1]
      out <- c(out, list(issue("info", "val_paired_log_hint", var = r,
                               ratio = format(round(sr, 1)))))
    }
  }
  inc <- ct[ct$n_incomplete > 0, , drop = FALSE]
  if (nrow(inc)) {
    out <- c(out, list(issue("info", "val_paired_incomplete",
                             n = max(inc$n_incomplete),
                             contrasts = paste(unique(inc$Contrast), collapse = "; "))))
  }
  out
}

## ---------------------------------------------------------------------------
## Sources (references.R), cited by the report when pairs were analysed.
## ---------------------------------------------------------------------------
register_refs(
  student1908 = list(apa = "Student. (1908). The probable error of a mean. Biometrika, 6(1), 1–25.",
                     doi = "10.1093/biomet/6.1.1"),
  wilcoxon1945 = list(apa = "Wilcoxon, F. (1945). Individual comparisons by ranking methods. Biometrics Bulletin, 1(6), 80–83.",
                      doi = "10.2307/3001968"),
  keene1995 = list(apa = "Keene, O. N. (1995). The log transformation is special. Statistics in Medicine, 14(8), 811–819.",
                   doi = "10.1002/sim.4780140810")
)

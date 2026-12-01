## ---------------------------------------------------------------------------
## stats_assumptions.R -- diagnostics, the independence check and the
## permutation-based sensitivity analysis.
##
## NOTHING IN THIS FILE CHOOSES A TEST. That is the central change of the
## engine: Shapiro-Wilk, Levene, skewness, extreme observations and influence
## are reported as evidence about how far the chosen model can be trusted, and
## they feed the warnings, the confidence grade and the robust sensitivity
## analysis -- never a switch between tests.
##
##  * A non-significant Shapiro-Wilk test does not show normality, and with a
##    handful of points per group it has almost no power at all.
##  * A significant one, with thousands of points, flags departures too small to
##    matter for a comparison of means.
##  * A non-significant Levene test does not show equal variances, which is why
##    the default tests (Welch's) never assume them in the first place.
## ---------------------------------------------------------------------------

#' Largest sample on which R computes Shapiro-Wilk.
SHAPIRO_MAX_N <- 5000L

#' Groups of at least this many units get the usual p-value of Shapiro-Wilk
#' on the standardised residuals; below it the p-value is a Monte Carlo one
#' (shapiro_residuals()).
SHAPIRO_MC_BELOW <- 10L

#' Number of simulated samples of the Monte Carlo p-value of Shapiro-Wilk.
SHAPIRO_MC_B <- 1999L

#' Residuals standardised within each group: (y - group mean) / group SD.
#'
#' Groups with fewer than three units, or without variation, are left out
#' (NA): with two units the standardised residuals are always -0.71 and 0.71,
#' and say nothing about the shape.
std_group_residuals <- function(y, g) {
  g <- droplevels(as.factor(g))
  n <- stats::ave(y, g, FUN = length)
  s <- stats::ave(y, g, FUN = function(v) if (length(v) > 1) stats::sd(v) else NA_real_)
  z <- (y - stats::ave(y, g)) / s
  z[n < 3 | !is.finite(s) | s <= 0] <- NA_real_
  z
}

#' Monte Carlo null distribution of Shapiro-Wilk's W on residuals
#' standardised within groups of these sizes, cached by the sizes.
shapiro_null_w <- local({
  cache <- new.env(parent = emptyenv())
  function(sizes, B = SHAPIRO_MC_B, seed = 1234) {
    key <- paste(c(sort(sizes), B, seed), collapse = ",")
    if (!is.null(cache[[key]])) return(cache[[key]])
    sizes <- sort(sizes)
    # one row per simulated sample: each group standardised by its own SD
    z <- with_seed(seed, do.call(cbind, lapply(sizes, function(n) {
      x <- matrix(stats::rnorm(B * n), B, n)
      m <- rowMeans(x)
      s <- sqrt(rowSums((x - m)^2) / (n - 1))
      (x - m) / s
    })))
    w <- vapply(seq_len(B), function(i) {
      unname(stats::shapiro.test(z[i, ])$statistic)
    }, numeric(1))
    cache[[key]] <- w
    w
  }
})

#' Shapiro-Wilk test on the residuals of the one-way model, STANDARDISED
#' WITHIN EACH GROUP (Numora 2.4.0, to-do N8).
#'
#' Up to 2.3 the raw residuals (y minus its group mean) of all the groups were
#' pooled: with normal groups of SD 1, 3 and 5 that mixture of normals of
#' different spread was rejected 33 % of the times with 10 per group and 63 %
#' with 20, which clashes with Welch's analysis, built precisely for unequal
#' variances. Standardised by the SD of their own group they are rejected 5 %
#' of the times from about 10 per group, but not with fewer: a standardised
#' residual of a group of three can never exceed 1.15 in absolute value, and
#' the pooled sample looks too light-tailed (14-16 % of rejections with three
#' groups of three, 73 % with six). Their distribution under normality,
#' however, does not depend on the means or the variances of the groups, only
#' on their sizes: below SHAPIRO_MC_BELOW units in some group the p-value is
#' therefore the Monte Carlo one, the share of SHAPIRO_MC_B samples of
#' standard normals with the same group sizes whose W is at most the observed
#' one (seeded, and cached by the sizes), which is exact up to its Monte Carlo
#' error whatever the variances (Developer/Numora/tests/simulation/n8/).
#' Groups of fewer than three units are left out.
#'
#' @return list with p and status: "computed", "too_large" (N above 5000,
#'   where the test is not used at all), "too_small" (fewer than three
#'   residuals in groups of three or more) or "degenerate"; and method
#'   ("asymptotic" or "monte_carlo").
shapiro_residuals <- function(y, g) {
  g <- droplevels(as.factor(g))
  if (length(y) > SHAPIRO_MAX_N) return(list(p = NA_real_, status = "too_large"))
  z <- std_group_residuals(y, g)
  keep <- is.finite(z)
  if (sum(keep) < 3) return(list(p = NA_real_, status = "too_small"))
  z <- z[keep]
  if (length(unique(signif(z, 10))) <= 2) {
    return(list(p = NA_real_, status = "degenerate"))
  }
  w <- tryCatch(unname(stats::shapiro.test(z)$statistic),
                error = function(e) NA_real_)
  if (is.na(w)) return(list(p = NA_real_, status = "degenerate"))
  sizes <- as.integer(table(droplevels(g[keep])))
  if (min(sizes) >= SHAPIRO_MC_BELOW) {
    p <- tryCatch(stats::shapiro.test(z)$p.value, error = function(e) NA_real_)
    method <- "asymptotic"
  } else {
    w0 <- shapiro_null_w(sizes)
    p <- (1 + sum(w0 <= w)) / (length(w0) + 1)
    method <- "monte_carlo"
  }
  list(p = p, status = if (is.na(p)) "degenerate" else "computed",
       method = method)
}

#' Levene's test for equality of variances, centred on the median
#' (Brown-Forsythe variant). Informative only.
levene_median <- function(y, g) {
  tryCatch({
    d <- data.frame(y = y, g = droplevels(as.factor(g)))
    car::leveneTest(y ~ g, data = d, center = stats::median)[1, "Pr(>F)"]
  }, error = function(e) NA_real_)
}

#' Adjusted Fisher-Pearson skewness (G1) of one sample.
skewness_g1 <- function(x) {
  n <- length(x)
  if (n < 3) return(NA_real_)
  m2 <- mean((x - mean(x))^2)
  if (m2 <= 0) return(0)
  g1 <- mean((x - mean(x))^3) / m2^1.5
  g1 * sqrt(n * (n - 1)) / (n - 2)
}

#' Modified z-scores (Iglewicz & Hoaglin, 1993) of one sample.
#'
#' Built on the median and the median absolute deviation, so the points being
#' judged cannot mask themselves by inflating the scale. When more than half of
#' the values coincide the MAD is zero, and the mean absolute deviation takes
#' its place (with its own consistency constant).
modified_z <- function(x) {
  med <- stats::median(x)
  mad_raw <- stats::median(abs(x - med))
  if (mad_raw > 0) return(0.6745 * (x - med) / mad_raw)
  mean_ad <- mean(abs(x - med))
  if (mean_ad > 0) return((x - med) / (1.253314 * mean_ad))
  rep(0, length(x))
}

#' Modified z-score beyond which an observation is reported as extreme.
EXTREME_Z <- 3.5

#' Smallest group on which extremes and skewness are assessed: below it, any
#' single point looks extreme and any sample looks skewed.
DIAG_MIN_N <- 5L

#' Everything the engine looks at before trusting a comparison of groups.
#'
#' @param y numeric response (no missing values).
#' @param g grouping factor.
#' @return list with the Shapiro-Wilk result, Levene's p, the ratio of the
#'   largest to the smallest group variance, the largest absolute skewness, the
#'   smallest value and the largest coefficient of variation of a group, the
#'   extreme observations (a logical vector over y), the largest standardised
#'   leave-one-out influence, and the reasons -- if any -- for which the
#'   mean-based estimate should be checked against a robust one.
distribution_diagnostics <- function(y, g) {
  g <- droplevels(as.factor(g))
  parts <- split(seq_along(y), g)
  n_j <- lengths(parts)
  v_j <- vapply(parts, function(i) if (length(i) > 1) stats::var(y[i]) else NA_real_,
                numeric(1))
  m_j <- vapply(parts, function(i) mean(y[i]), numeric(1))

  sw <- shapiro_residuals(y, g)
  lev <- levene_median(y, g)

  v_ok <- v_j[is.finite(v_j)]
  var_ratio <- if (length(v_ok) >= 2 && min(v_ok) > 0) max(v_ok) / min(v_ok) else NA_real_

  skew <- vapply(parts, function(i) {
    if (length(i) >= 8) skewness_g1(y[i]) else NA_real_
  }, numeric(1))
  max_skew <- if (all(is.na(skew))) NA_real_ else max(abs(skew), na.rm = TRUE)

  # Positive data whose spread grows with the level, the sign of a skewed
  # distribution that can be read with 5 per group, where the skewness above
  # is not computed (NA-3 of the audit of 16-10-2026; skew_spread_risk()):
  # the smallest value and the largest coefficient of variation (SD / mean).
  min_value <- if (length(y)) min(y) else NA_real_
  cv_j <- ifelse(is.finite(v_j) & m_j > 0, sqrt(v_j) / m_j, NA_real_)
  max_cv <- if (all(is.na(cv_j))) NA_real_ else max(cv_j, na.rm = TRUE)

  extreme <- logical(length(y))
  for (i in parts) {
    if (length(i) >= DIAG_MIN_N) extreme[i] <- abs(modified_z(y[i])) > EXTREME_Z
  }

  # Leave-one-out influence on the mean-based contrasts, in closed form: taking
  # observation i out of group j moves that group's mean by (mean_j - y_i) /
  # (n_j - 1), and that is the change of every contrast involving group j. It
  # is divided by the standard error of the most precise such contrast, so a
  # value above 1 means one single observation moves an estimate by more than
  # its own standard error.
  influence <- NA_real_
  se_min <- vapply(seq_along(parts), function(j) {
    others <- setdiff(seq_along(parts), j)
    se <- sqrt(v_j[j] / n_j[j] + v_j[others] / n_j[others])
    se <- se[is.finite(se) & se > 0]
    if (length(se)) min(se) else NA_real_
  }, numeric(1))
  infl <- unlist(lapply(seq_along(parts), function(j) {
    i <- parts[[j]]
    if (length(i) < 2 || !is.finite(se_min[j])) return(numeric(0))
    abs(m_j[j] - y[i]) / (length(i) - 1) / se_min[j]
  }), use.names = FALSE)
  if (length(infl)) influence <- max(infl)

  reasons <- character(0)
  if (sum(extreme)) reasons <- c(reasons, "extremes")
  if (isTRUE(influence > 1)) reasons <- c(reasons, "influence")
  if (isTRUE(max_skew > 1)) reasons <- c(reasons, "skew")

  list(shapiro_p = sw$p, shapiro_status = sw$status, levene_p = lev,
       var_ratio = var_ratio, skew = skew, max_skew = max_skew,
       min_value = min_value, max_cv = max_cv,
       extreme = extreme, n_extreme = sum(extreme),
       influence = influence, sens_reasons = reasons)
}

#' Lag-1 autocorrelation of the observations of every group.
#'
#' This is the assumption that matters when the replicates of a condition are
#' consecutive samples of one continuous run rather than independent units.
#' Consecutive samples tend to be correlated, which inflates the effective
#' sample size and makes every test anticonservative (too easy to reject H0).
#' Neither Shapiro-Wilk nor Levene detects it.
#'
#' As a rule of thumb, |r1| above 2/sqrt(n) indicates appreciable serial
#' correlation, and the p-values of that variable should then be read as
#' indicative rather than as strict evidence.
#'
#' @param y numeric response.
#' @param g grouping vector.
#' @param order_index optional vector giving the sampling order. When supplied,
#'   observations are sorted by it inside each group; otherwise the order of the
#'   rows is taken to be the sampling order.
#' @return data frame with one row per group: Group, n, r1, threshold, Status.
#'   Status is a language-neutral key translated by the table layer.
lag1_autocorrelation <- function(y, g, order_index = NULL) {
  d <- data.frame(y = as_numeric_response(y), g = as.character(g),
                  stringsAsFactors = FALSE)
  d$ord <- if (is.null(order_index)) seq_len(nrow(d)) else order_index
  d <- d[!is.na(d$y) & !is.na(d$g), , drop = FALSE]

  empty <- data.frame(Group = character(0), n = integer(0), r1 = numeric(0),
                      threshold = numeric(0), Status = character(0),
                      stringsAsFactors = FALSE)
  if (!nrow(d)) return(empty)

  parts <- split(d, factor(d$g, levels = unique(d$g)))

  out <- lapply(parts, function(p) {
    p <- p[order(p$ord), , drop = FALSE]
    v <- p$y
    n <- length(v)
    if (n < 4 || stats::sd(v) == 0) {
      return(data.frame(n = n, r1 = NA_real_, threshold = NA_real_))
    }
    r1 <- suppressWarnings(
      stats::acf(v, lag.max = 1, plot = FALSE, demean = TRUE)$acf[2]
    )
    data.frame(n = n, r1 = as.numeric(r1), threshold = 2 / sqrt(n))
  })

  res <- do.call(rbind, out)
  res <- data.frame(Group = names(parts), res, row.names = NULL,
                    stringsAsFactors = FALSE)
  res$Status <- ifelse(
    is.na(res$r1), "acf_not_evaluable",
    ifelse(abs(res$r1) > res$threshold, "acf_appreciable", "acf_not_detected")
  )
  res
}

## ---------------------------------------------------------------------------
## Permutation-based sensitivity analysis
## ---------------------------------------------------------------------------

#' Between-groups sums of squares of many permutations at once.
#'
#' Permuting the labels and permuting the response are the same experiment: both
#' redistribute the observed values over groups of the SAME sizes. Permuting the
#' response is what makes the computation vectorisable, because the groups then
#' occupy fixed positions and the group sums of a whole block of permutations are
#' a single matrix product. Used for the rank statistic, where the total sum of
#' squares does not change under permutation and SSB alone orders the outcomes.
perm_ssb_block <- function(ymat, ni, z) {
  n <- nrow(ymat)
  sums <- crossprod(z, ymat)                       # k x b group sums
  colSums(sums * sums / ni) - colSums(ymat)^2 / n
}

#' Variances with the rounding error of a constant group taken as 0 (relative
#' to the mean square of the whole response, the same in every permutation).
perm_flat <- function(v, ymat) {
  v[v <= 1e-12 * rep(colMeans(ymat * ymat), each = nrow(v))] <- 0
  v
}

#' The squared Welch t of two groups (equal to Welch's F), one value per
#' column: every allocation counts. With both groups constant it is 0 if their
#' means are equal and infinite (1e300) if not; NA only for a constant response.
#'
#' @param m,d 2 x b matrices of (trimmed) means and their squared errors.
#' @param scale mean square of the response of each column.
perm_t2 <- function(m, d, scale) {
  num <- (m[1, ] - m[2, ])^2
  num[num <= 1e-12 * scale] <- 0
  den <- d[1, ] + d[2, ]
  out <- ifelse(den > 0, num / den, ifelse(num > 0, 1e300, 0))
  out[!(scale > 0)] <- NA_real_
  out
}

#' Welch's F of every column of a matrix of permuted responses. With two
#' groups, its closed form (perm_t2()); with more, the allocations that leave
#' a group without spread have no statistic and are left out.
perm_welch_block <- function(ymat, ni, z) {
  S <- crossprod(z, ymat)
  Q <- crossprod(z, ymat * ymat)
  m <- S / ni
  v <- perm_flat((Q - S * S / ni) / (ni - 1), ymat)
  if (length(ni) == 2) return(perm_t2(m, v / ni, colMeans(ymat * ymat)))
  v[v <= 0] <- NA_real_
  welch_f_core(m, v / ni, ni)$statistic
}

#' Trimmed-mean Welch F of every column of a matrix of permuted responses
#' (with two groups, its closed form, as perm_welch_block()).
perm_trimmed_block <- function(ymat, idx, tr) {
  k <- length(idx)
  b <- ncol(ymat)
  m <- d <- matrix(NA_real_, k, b)
  h <- numeric(k)
  for (j in seq_len(k)) {
    sub <- ymat[idx[[j]], , drop = FALSE]
    nj  <- nrow(sub)
    s   <- matrix(sub[order(col(sub), sub)], nrow = nj)    # columns sorted
    gj  <- floor(tr * nj)
    hj  <- nj - 2 * gj
    if (gj > 0) {
      m[j, ] <- colMeans(s[(gj + 1):(nj - gj), , drop = FALSE])
      s[seq_len(gj), ] <- rep(s[gj + 1, ], each = gj)
      s[(nj - gj + 1):nj, ] <- rep(s[nj - gj, ], each = gj)
    } else {
      m[j, ] <- colMeans(s)
    }
    wv <- (colSums(s * s) - colSums(s)^2 / nj) / (nj - 1)
    wv <- perm_flat(matrix(wv, 1), ymat)[1, ]
    d[j, ] <- (nj - 1) * wv / (hj * (hj - 1))
    h[j] <- hj
  }
  if (k == 2) return(perm_t2(m, d, colMeans(ymat * ymat)))
  d[d <= 0] <- NA_real_
  welch_f_core(m, d, h)$statistic
}

#' Keys of the statistics the permutation analysis can use.
PERM_STATISTICS <- c(mean = "perm_welch", trimmed = "perm_trimmed",
                     rank = "perm_rank")

#' Largest number of distinct allocations that is enumerated exactly.
PERM_EXACT_MAX <- 20000L

#' Number of distinct allocations of the units to groups of sizes ni.
n_allocations <- function(ni) {
  round(exp(lfactorial(sum(ni)) - sum(lfactorial(ni))))
}

#' Every allocation of units 1..N to groups of sizes ni.
#'
#' @return integer matrix with N rows and one column per allocation: its first
#'   ni[1] rows hold the units given to group 1, the next ni[2] those given to
#'   group 2, and so on.
enumerate_allocations <- function(ni) {
  build <- function(pool, sizes) {
    if (length(sizes) == 1) return(matrix(pool, ncol = 1))
    first <- utils::combn(length(pool), sizes[1])
    blocks <- lapply(seq_len(ncol(first)), function(j) {
      pick <- pool[first[, j]]
      rest <- build(pool[-first[, j]], sizes[-1])
      rbind(matrix(pick, nrow = length(pick), ncol = ncol(rest)), rest)
    })
    do.call(cbind, blocks)
  }
  build(seq_len(sum(ni)), ni)
}

#' Permutation-based sensitivity analysis of a one-way comparison.
#'
#' The response is reshuffled over groups of the observed sizes `n_perm` times
#' and the statistic recomputed each time. The statistic is STUDENTIZED --
#' Welch's F, or its trimmed-mean version -- because a raw F is not a valid
#' permutation statistic when the variances differ: it would test equality of
#' distributions, not of means. The studentized version is asymptotically valid
#' for the means under unequal variances (Janssen, 1997; Chung & Romano, 2013),
#' and exact when the groups are exchangeable. For the rank estimand the
#' statistic is the between-groups sum of squares of the ranks, i.e. the
#' Kruskal-Wallis statistic, whose permutation distribution is exact.
#'
#' It is a SENSITIVITY analysis, not a validation: agreement with the model
#' p-value does not make the result "solid", and disagreement does not make it
#' wrong. Both are simply reported.
#'
#' When the groups are small enough for every distinct allocation to be listed
#' (at most PERM_EXACT_MAX: 20 for 3 + 3 units, 1680 for three groups of 3),
#' the test is EXACT: all of them are enumerated, p is their share at or above
#' the observed statistic (Ernst, 2004), and the smallest p any data could
#' give -- p_min -- is reported, because with so few allocations it can be
#' larger than alpha (with 3 + 3 units, 2/20 = 0.1). Otherwise `n_perm`
#' random permutations are drawn and p = (b + 1) / (n_perm + 1) (Phipson &
#' Smyth, 2010).
#'
#' @param statistic "mean", "trimmed" or "rank".
#' @return list with p, statistic (a key), n_perm, n_valid, seed, exact,
#'   n_total (the number of distinct allocations) and p_min.
permutation_test <- function(y, g, statistic = "mean", n_perm = 4999,
                             seed = 1234, tr = TRIM_DEFAULT, progress = NULL) {
  g <- droplevels(as.factor(g))
  out <- list(p = NA_real_, statistic = PERM_STATISTICS[[statistic]],
              n_perm = as.integer(n_perm), n_valid = 0L, seed = seed,
              exact = FALSE, n_total = NA_real_, p_min = NA_real_)
  if (nlevels(g) < 2 || length(y) < 3 || n_perm < 1) return(out)

  n  <- length(y)
  k  <- nlevels(g)
  ni <- tabulate(as.integer(g), nbins = k)
  if (any(ni < 2)) return(out)
  out$n_total <- n_allocations(ni)
  z  <- matrix(0, nrow = n, ncol = k)
  z[cbind(seq_len(n), as.integer(g))] <- 1
  idx <- split(seq_len(n), g)

  base <- switch(statistic,
    rank = rank(y) - (n + 1) / 2,
    y - mean(y)
  )
  stat_of <- switch(statistic,
    mean    = function(ymat) perm_welch_block(ymat, ni, z),
    trimmed = function(ymat) perm_trimmed_block(ymat, idx, tr),
    rank    = function(ymat) perm_ssb_block(ymat, ni, z)
  )

  # The observed value goes through exactly the same arithmetic as the permuted
  # ones, so a permutation that reproduces the data is counted as such rather
  # than lost to a rounding difference between two code paths.
  obs <- stat_of(matrix(base, ncol = 1))
  if (!is.finite(obs)) return(out)
  tol <- 1e-10 * max(1, abs(obs))

  if (out$n_total <= PERM_EXACT_MAX) {
    # Exact: every distinct allocation once. Row i of `alloc` names the unit
    # placed at the i-th position of unlist(idx), i.e. group by group.
    alloc <- enumerate_allocations(ni)
    ymat <- matrix(0, nrow = n, ncol = ncol(alloc))
    ymat[unlist(idx, use.names = FALSE), ] <- base[alloc]
    vals <- stat_of(ymat)
    if (!is.null(progress)) progress(1)
    valid <- is.finite(vals)
    out$n_valid <- sum(valid)
    if (!out$n_valid) return(out)
    out$exact <- TRUE
    out$p <- sum(vals[valid] >= obs - tol) / out$n_valid
    out$p_min <- sum(vals[valid] >= max(vals[valid]) - tol) / out$n_valid
    return(out)
  }

  n_blocks  <- if (is.null(progress)) 1L else 20L
  sizes     <- diff(round(seq(0, n_perm, length.out = n_blocks + 1)))
  max_chunk <- max(1L, as.integer(2e6 %/% max(n, 1L)))

  vals <- numeric(n_perm)
  done <- 0L
  with_seed(seed, {
    for (i in seq_along(sizes)) {
      left <- sizes[i]
      while (left > 0) {
        b <- min(left, max_chunk)
        ymat <- matrix(base[replicate(b, sample.int(n))], nrow = n, ncol = b)
        vals[done + seq_len(b)] <- stat_of(ymat)
        done <- done + b
        left <- left - b
      }
      if (!is.null(progress)) progress(i / length(sizes))
    }
  })

  valid <- is.finite(vals)
  out$n_valid <- sum(valid)
  if (!out$n_valid) return(out)
  out$p <- (sum(vals[valid] >= obs - tol) + 1) / (out$n_valid + 1)
  out$p_min <- 1 / (out$n_valid + 1)
  out
}

#' Descriptive statistics per group.
#'
#' Nothing is reported without the sample size that supports it. The 95%
#' confidence interval of each mean uses Student's t, so it widens
#' automatically when n is small; the trimmed mean is given next to the mean
#' and the median so the three summaries of location can be compared at a
#' glance.
describe_groups <- function(y, g) {
  d <- data.frame(y = as.numeric(y), g = g)
  d <- d[!is.na(d$y), , drop = FALSE]
  if (!nrow(d)) {
    return(data.frame(Group = character(0), n = integer(0), Mean = numeric(0),
                      SD = numeric(0), SE = numeric(0), CI95 = numeric(0),
                      Trimmed_mean = numeric(0),
                      Median = numeric(0), Min = numeric(0), Max = numeric(0),
                      CV = numeric(0), stringsAsFactors = FALSE))
  }
  d$g <- droplevels(as.factor(d$g))
  parts <- split(d$y, d$g)

  out <- do.call(rbind, lapply(parts, function(v) {
    n  <- length(v)
    sd <- if (n > 1) stats::sd(v) else NA_real_
    m  <- mean(v)
    data.frame(
      n      = n,
      Mean   = m,
      SD     = sd,
      SE     = if (n > 1) sd / sqrt(n) else NA_real_,
      CI95   = if (n > 1) stats::qt(0.975, n - 1) * sd / sqrt(n) else NA_real_,
      Trimmed_mean = mean(v, trim = TRIM_DEFAULT),
      Median = stats::median(v),
      Min    = min(v),
      Max    = max(v),
      CV     = if (m != 0 && n > 1) 100 * sd / abs(m) else NA_real_
    )
  }))

  data.frame(Group = names(parts), out, row.names = NULL,
             stringsAsFactors = FALSE)
}

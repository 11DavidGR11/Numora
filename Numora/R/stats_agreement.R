## ---------------------------------------------------------------------------
## stats_agreement.R -- agreement between two methods (Bland-Altman) and
## partial correlation. (UTF-8)
##
## Tanda 5 (deseables, 02-10-2026). Two questions that the comparison of
## groups does not answer:
##
##   * Do two methods that measure the same thing (GC and an online sensor, a
##     kit and a titration) agree? A correlation says they move together, not
##     that they agree: Bland and Altman (1986) look at the differences, their
##     mean (the bias) and the range that holds 95 % of them (the limits of
##     agreement). With several pairs per unit (repeated measurements of the
##     same reactor or sample) the differences are not independent, and the
##     variance of a single difference has a between-unit and a within-unit
##     part (Bland & Altman, 1999, section 5; 2007).
##   * Do two responses go together once one or more other variables are held
##     fixed? The partial correlation (Pearson, and Spearman on ranks) with its
##     Fisher z interval on n - 3 - k degrees of freedom (Fisher, 1915; Baba et
##     al., 2004).
##
## Nothing here draws or translates: ui_tanda5.R does. The calibration of the
## intervals was checked by simulation (Developer/Numora/tests/simulation/
## tanda5/).
## ---------------------------------------------------------------------------

#' Fewest pairs for limits of agreement.
BA_MIN_N <- 5L

#' The scales of a Bland-Altman analysis: the raw difference, the difference of
#' logarithms (read back as a ratio) and the difference as a percentage of the
#' mean of the two methods.
BA_SCALES <- c("diff", "log", "pct")

#' The exact confidence interval of a limit of agreement, mean + z * SD.
#'
#' The upper limit is a normal quantile, and its estimate d + z s has, scaled,
#' a non-central t distribution with n - 1 degrees of freedom and
#' non-centrality z sqrt(n) (the exact interval of Carkeet, 2015; the usual
#' approximation of Bland and Altman, 1999, uses s sqrt(1/n + z^2 / (2 (n -
#' 1))) and is narrower with few pairs).
#'
#' @return c(low, high) of the limit mean + z SD (z > 0); for the lower limit
#'   call it with -z and swap nothing: it returns the ordered interval.
ba_loa_ci <- function(mean, sd, n, z, conf = 0.95) {
  a <- (1 - conf) / 2
  ncp <- abs(z) * sqrt(n)
  q <- suppressWarnings(stats::qt(c(a, 1 - a), df = n - 1, ncp = ncp)) / sqrt(n)
  if (z >= 0) mean + sd * q else mean - sd * rev(q)
}

#' The MOVER interval of the limits of agreement with several pairs per unit
#' (Zou, 2013): the interval of the bias (l1, u1) and that of the total SD
#' (l2, u2), the latter from the variance c1 MSB + c2 MSW with chi-square
#' limits for each mean square, are recovered into the interval of
#' bias + z SD.
#'
#' @return list(low = c(l, u), high = c(l, u)).
ba_loa_mover <- function(bias, bias_ci, msb, msw, k, N, lambda, z, conf = 0.95) {
  a <- (1 - conf) / 2
  c1 <- 1 / lambda; c2 <- max(0, 1 - 1 / lambda)
  s2 <- max(c1 * msb + c2 * msw, msw)
  d1 <- k - 1; d2 <- N - k
  lo_v <- s2 - sqrt((c1 * msb * (1 - d1 / stats::qchisq(1 - a, d1)))^2 +
                      (c2 * msw * (1 - d2 / stats::qchisq(1 - a, d2)))^2)
  hi_v <- s2 + sqrt((c1 * msb * (d1 / stats::qchisq(a, d1) - 1))^2 +
                      (c2 * msw * (d2 / stats::qchisq(a, d2) - 1))^2)
  s <- sqrt(s2); l2 <- sqrt(max(lo_v, 0)); u2 <- sqrt(hi_v)
  l1 <- bias_ci[1]; u1 <- bias_ci[2]
  up <- bias + z * s
  lw <- bias - z * s
  list(high = c(up - sqrt((bias - l1)^2 + z^2 * (s - l2)^2),
                up + sqrt((u1 - bias)^2 + z^2 * (u2 - s)^2)),
       low = c(lw - sqrt((bias - l1)^2 + z^2 * (u2 - s)^2),
               lw + sqrt((u1 - bias)^2 + z^2 * (s - l2)^2)))
}

#' Bland-Altman analysis of two methods measured on the same samples.
#'
#' @param data the rows: one row per sample measured by both methods.
#' @param a,b the two columns (method A and method B); the difference is A - B.
#' @param id optional column of the unit; with several pairs per unit the
#'   variance of the differences is split into a between-unit and a
#'   within-unit part (Bland & Altman, 1999, sec. 5.2; 2007) and the limits
#'   get the MOVER interval of Zou (2013). A cluster bootstrap was tried
#'   first and covered only 0.80-0.90 with 8 to 30 units; MOVER covered
#'   0.94-0.98 (tests/simulation/tanda5).
#' @param scale "diff" (A - B), "log" (log A - log B, read as the ratio A / B)
#'   or "pct" (100 (A - B) / mean of A and B).
#' @param conf level of the intervals; the limits hold 95 % of the differences
#'   (z = 1.96) whatever conf is.
#' @return list(a, b, scale, n, n_units, repeated, bias, bias_ci, sd, sd_between,
#'   sd_within, loa, loa_low_ci, loa_high_ci, ci_method ("exact" or "mover"),
#'   prop (slope, ci, p), shapiro_p, points (mean, diff, unit), back (the
#'   ratio scale for "log"), status ("ok", "too_few", "nonpositive",
#'   "one_unit": several pairs but all of one unit, so the variation between
#'   units cannot be estimated; "not_estimable": the limits are not numbers).
#'   Only "ok" carries limits.
agreement_analysis <- function(data, a, b, id = NULL, scale = "diff", conf = 0.95) {
  scale <- if (scale %in% BA_SCALES) scale else "diff"
  x <- as_numeric_response(data[[a]]); y <- as_numeric_response(data[[b]])
  u <- if (!is.null(id) && length(id) == 1 && nzchar(id) && id %in% names(data)) {
    as.character(data[[id]])
  } else NULL
  ok <- !is.na(x) & !is.na(y) & is.finite(x) & is.finite(y)
  if (!is.null(u)) ok <- ok & !is.na(u) & nzchar(u)
  out <- list(a = a, b = b, scale = scale, conf = conf, n = sum(ok),
              n_units = NA_integer_, repeated = FALSE, status = "ok")
  if (identical(scale, "log") && any(ok & (x <= 0 | y <= 0))) {
    out$status <- "nonpositive"
    out$n_nonpositive <- sum(ok & (x <= 0 | y <= 0))
    return(out)
  }
  x <- x[ok]; y <- y[ok]; if (!is.null(u)) u <- u[ok]
  n <- length(x)
  if (n < BA_MIN_N) { out$status <- "too_few"; return(out) }
  m <- (x + y) / 2
  d <- switch(scale, log = log(x) - log(y), pct = 100 * (x - y) / m, x - y)
  if (identical(scale, "pct") && any(!is.finite(d))) {
    keep <- is.finite(d)
    x <- x[keep]; y <- y[keep]; m <- m[keep]; d <- d[keep]
    if (!is.null(u)) u <- u[keep]
    n <- length(d)
    if (n < BA_MIN_N) { out$status <- "too_few"; return(out) }
  }
  out$n <- n
  z <- stats::qnorm(0.975)
  al <- (1 - conf) / 2
  reps <- if (!is.null(u)) table(u) else NULL
  repeated <- !is.null(reps) && any(reps > 1)
  out$n_units <- if (is.null(u)) n else length(reps)
  out$repeated <- repeated
  out$points <- data.frame(mean = m, diff = d,
                           unit = if (is.null(u)) as.character(seq_len(n)) else u,
                           stringsAsFactors = FALSE)
  # SC-567: several pairs of a single unit. The between-unit mean
  # square has k - 1 = 0 degrees of freedom, so the SD, the limits and their
  # interval came out NaN with status "ok". With one pair per unit there is
  # no repetition and the classic branch below applies; with every pair from
  # one unit there is nothing to fall back on (they are not independent
  # samples): it is said, and no limits are given.
  if (repeated && length(reps) < 2) {
    out$status <- "one_unit"
    return(out)
  }
  if (!repeated) {
    bias <- mean(d); s <- stats::sd(d)
    tq <- stats::qt(1 - al, n - 1)
    out$bias <- bias
    out$bias_ci <- bias + c(-1, 1) * tq * s / sqrt(n)
    out$sd <- s
    out$loa <- bias + c(-1, 1) * z * s
    out$loa_low_ci <- ba_loa_ci(bias, s, n, -z, conf)
    out$loa_high_ci <- ba_loa_ci(bias, s, n, z, conf)
    out$ci_method <- "exact"
    prop_d <- d; prop_m <- m
  } else {
    ## several pairs per unit: one-way analysis of variance of the differences
    ## on the units (Bland & Altman, 1999, sec. 5.2; 2007, true value varying)
    f <- factor(u)
    k <- nlevels(f); mi <- as.numeric(table(f)); N <- sum(mi)
    um <- tapply(d, f, mean)
    msw <- sum((d - um[as.integer(f)])^2) / (N - k)
    msb <- sum(mi * (um - mean(d))^2) / (k - 1)
    lambda <- (N^2 - sum(mi^2)) / ((k - 1) * N)
    s2b <- max(0, (msb - msw) / lambda)
    s2 <- s2b + msw
    bias <- mean(d)
    se_bias <- sqrt(s2b * sum(mi^2) / N^2 + msw / N)
    tq <- stats::qt(1 - al, k - 1)
    out$bias <- bias
    out$bias_ci <- bias + c(-1, 1) * tq * se_bias
    out$sd <- sqrt(s2); out$sd_between <- sqrt(s2b); out$sd_within <- sqrt(msw)
    out$loa <- bias + c(-1, 1) * z * sqrt(s2)
    ## the interval of the limits: MOVER (Zou, 2013)
    mv <- ba_loa_mover(bias, out$bias_ci, msb, msw, k, N, lambda, z, conf)
    out$loa_low_ci <- mv$low; out$loa_high_ci <- mv$high
    out$ci_method <- "mover"
    ## proportional bias on the means of each unit (one point per unit)
    prop_d <- as.numeric(um); prop_m <- as.numeric(tapply(m, f, mean))
  }
  # SC-567: never "ok" with limits that are not numbers (a difference
  # that overflows, for instance): no limits, and the status says why.
  if (!all(is.finite(c(out$loa, out$loa_low_ci, out$loa_high_ci)))) {
    out[c("loa", "loa_low_ci", "loa_high_ci", "ci_method")] <- NULL
    out$status <- "not_estimable"
    return(out)
  }
  ## proportional bias: the regression of the difference on the mean
  ## (Bland & Altman, 1999, sec. 3.2)
  out$prop <- list(slope = NA_real_, ci = c(NA_real_, NA_real_), p = NA_real_)
  if (length(prop_d) >= 3 && stats::sd(prop_m) > 0) {
    fit <- stats::lm(prop_d ~ prop_m)
    cf <- summary(fit)$coefficients
    if (nrow(cf) >= 2 && is.finite(cf[2, 2])) {
      out$prop <- list(slope = cf[2, 1],
                       ci = as.numeric(stats::confint(fit, level = conf)[2, ]),
                       p = cf[2, 4], intercept = cf[1, 1])
    }
  }
  out$shapiro_p <- if (length(d) >= 3 && length(d) <= 5000 && stats::sd(d) > 0) {
    tryCatch(stats::shapiro.test(d)$p.value, error = function(e) NA_real_)
  } else NA_real_
  ## the log scale read as ratios A / B (and as a percentage)
  if (identical(scale, "log")) {
    out$back <- list(bias = exp(out$bias), bias_ci = exp(out$bias_ci),
                     loa = exp(out$loa), loa_low_ci = exp(out$loa_low_ci),
                     loa_high_ci = exp(out$loa_high_ci))
  }
  out
}

#' The issues of a Bland-Altman analysis (too few pairs, values that cannot be
#' logged, a proportional bias, differences far from normal).
agreement_issues <- function(ag, alpha = 0.05) {
  if (is.null(ag)) return(list())
  if (identical(ag$status, "too_few")) {
    return(list(issue("warning", "t5_ba_too_few", a = ag$a, b = ag$b, n = BA_MIN_N)))
  }
  if (identical(ag$status, "nonpositive")) {
    return(list(issue("warning", "t5_ba_nonpositive", a = ag$a, b = ag$b,
                      n = ag$n_nonpositive)))
  }
  # SC-567: one unit with several pairs, or limits that are not numbers
  if (identical(ag$status, "one_unit")) {
    return(list(issue("warning", "t5_ba_one_unit", a = ag$a, b = ag$b, n = ag$n)))
  }
  if (identical(ag$status, "not_estimable")) {
    return(list(issue("warning", "t5_ba_not_estimable", a = ag$a, b = ag$b)))
  }
  out <- list()
  if (isTRUE(ag$prop$p < alpha)) {
    out <- c(out, list(issue("warning", "t5_ba_proportional", a = ag$a, b = ag$b)))
  }
  if (isTRUE(ag$shapiro_p < 0.01)) {
    out <- c(out, list(issue("info", "t5_ba_nonnormal", a = ag$a, b = ag$b)))
  }
  if (isTRUE(ag$repeated)) {
    out <- c(out, list(issue("info", "t5_ba_repeated", n = ag$n, units = ag$n_units)))
  }
  out
}

## ---------------------------------------------------------------------------
## Partial correlation
## ---------------------------------------------------------------------------

#' The residuals of `v` after a linear regression on the columns of `ctrl`.
residualize <- function(v, ctrl) {
  if (is.null(ctrl) || !ncol(ctrl)) return(v - mean(v))
  as.numeric(stats::lm.fit(cbind(1, as.matrix(ctrl)), v)$residuals)
}

#' Partial correlation of every pair of variables controlling for others.
#'
#' Pearson's partial correlation is the correlation of the residuals of each
#' variable regressed on the controls; Spearman's is the same on the ranks of
#' every column (the controls included). The test is the t of a correlation
#' with n - 2 - k degrees of freedom (the t of the coefficient of one variable
#' in the regression of the other on it and the controls); the interval is
#' Fisher's z with standard error 1 / sqrt(n - 3 - k), and for Spearman
#' sqrt(1.06 / (n - 3 - k)) (Fieller et al., 1957; Bonett & Wright, 2000).
#' The p-values of the pairs are corrected with Holm, Spearman and Pearson
#' each in its own family, as in correlation_analysis().
#'
#' @param data one row per unit.
#' @param vars the variables to correlate (two or more).
#' @param controls the variables held fixed (one or more).
#' @return data.frame(Var1, Var2, Controls, n, k, Spearman, S_low, S_high, S_p,
#'   S_p_adj, Pearson, P_low, P_high, P_p, P_p_adj), or NULL.
partial_correlation <- function(data, vars, controls, alpha = 0.05) {
  vars <- setdiff(vars, controls)
  if (length(vars) < 2 || !length(controls)) return(NULL)
  num <- function(col) as_numeric_response(data[[col]])
  M <- vapply(c(vars, controls), num, numeric(nrow(data)))
  if (is.null(dim(M))) M <- matrix(M, nrow = 1, dimnames = list(NULL, c(vars, controls)))
  q <- stats::qnorm(1 - alpha / 2)
  k <- length(controls)
  cb <- utils::combn(vars, 2)
  rows <- lapply(seq_len(ncol(cb)), function(j) {
    cols <- c(cb[1, j], cb[2, j], controls)
    ok <- stats::complete.cases(M[, cols, drop = FALSE])
    n <- sum(ok)
    base <- data.frame(Var1 = cb[1, j], Var2 = cb[2, j],
                       Controls = paste(controls, collapse = ", "), n = n, k = k,
                       stringsAsFactors = FALSE)
    na <- data.frame(Spearman = NA_real_, S_low = NA_real_, S_high = NA_real_, S_p = NA_real_,
                     Pearson = NA_real_, P_low = NA_real_, P_high = NA_real_, P_p = NA_real_)
    if (n - 3 - k < 2) return(cbind(base, na))
    X <- M[ok, cols, drop = FALSE]
    one <- function(X, var_fac) {
      ctrl <- X[, -(1:2), drop = FALSE]
      r1 <- residualize(X[, 1], ctrl); r2 <- residualize(X[, 2], ctrl)
      if (stats::sd(r1) == 0 || stats::sd(r2) == 0) return(rep(NA_real_, 4))
      r <- stats::cor(r1, r2)
      df <- n - 2 - k
      tt <- r * sqrt(df / max(1 - r^2, .Machine$double.eps))
      p <- 2 * stats::pt(-abs(tt), df)
      zr <- atanh(min(max(r, -0.9999999), 0.9999999))
      se <- sqrt(var_fac / (n - 3 - k))
      c(r, tanh(zr - q * se), tanh(zr + q * se), p)
    }
    pe <- one(X, 1)
    sp <- one(apply(X, 2, rank), 1.06)
    cbind(base, data.frame(Spearman = sp[1], S_low = sp[2], S_high = sp[3], S_p = sp[4],
                           Pearson = pe[1], P_low = pe[2], P_high = pe[3], P_p = pe[4]))
  })
  out <- do.call(rbind, rows)
  out$S_p_adj <- stats::p.adjust(out$S_p, "holm")
  out$P_p_adj <- stats::p.adjust(out$P_p, "holm")
  out
}

#' The correlation matrix of every pair of responses, for the figure: the
#' pairs of correlation_analysis() (or of partial_correlation()) as a square.
#'
#' @param cx a table with Var1, Var2 and the coefficient and adjusted p.
#' @param coef,padj the columns to use.
#' @return data.frame(Var1, Var2, r, p_adj) with both triangles and the
#'   diagonal (r = 1).
correlation_matrix_long <- function(cx, coef = "Spearman", padj = "S_p_adj") {
  if (is.null(cx) || !nrow(cx)) return(NULL)
  v <- unique(c(cx$Var1, cx$Var2))
  up <- data.frame(Var1 = cx$Var1, Var2 = cx$Var2, r = cx[[coef]], p_adj = cx[[padj]],
                   stringsAsFactors = FALSE)
  lo <- data.frame(Var1 = cx$Var2, Var2 = cx$Var1, r = cx[[coef]], p_adj = cx[[padj]],
                   stringsAsFactors = FALSE)
  dg <- data.frame(Var1 = v, Var2 = v, r = 1, p_adj = NA_real_, stringsAsFactors = FALSE)
  out <- rbind(up, lo, dg)
  out$Var1 <- factor(out$Var1, levels = v); out$Var2 <- factor(out$Var2, levels = rev(v))
  out
}

## ---------------------------------------------------------------------------
## stats_dose.R -- dose–response and correlation between responses. (UTF-8)
##
## Numora 2.9.0, phase C of Developer/Numora/PLAN_AMPLIACION.md.
##
## Dose. When the levels of the factor are numbers (0, 1, 2, 4 g/L of
## methanol), comparing them as unordered groups wastes what is known and
## does not answer «how much does the response change per g/L?». A straight
## line through the units answers it: the slope with its interval. Whether a
## line is enough is checked against the dose means (lack of fit) when there
## are replicates at each dose; when it is not, the comparison by groups
## remains the analysis.
##
## Correlation. Whether two responses go together (VFA and CH4), one row per
## experimental unit: Pearson with the Fisher z interval and Spearman with
## the Fieller variance.
##
## The methods were chosen by simulation (Developer/Numora/tests/simulation/
## fase_c/).
## ---------------------------------------------------------------------------

#' The numeric value of each level of a factor, or NULL when some level is
#' not a number ("0", "1,5", "1e-04", "2 g/L" are; "Lodo" is not).
#'
#' A numeric column keeps its values; a text cell is read whole first, and
#' only then is a leading number taken from it, exponent included (Numora
#' 1.2.0, NB-1). Up to 1.1.0 the leading digits were always cut from the text,
#' and R writes 0.0001 as "1e-04": the dose was read as 1, and the slope could
#' change sign.
dose_values <- function(x) {
  keep <- !is.na(x)
  lv <- unique(trimws(as.character(x[keep])))
  if (!length(lv)) return(NULL)
  if (is.numeric(x)) {
    v <- x[keep]
    num <- v[match(lv, trimws(as.character(v)))]
    return(stats::setNames(as.numeric(num), lv))
  }
  txt <- gsub(",", ".", lv, fixed = TRUE)
  num <- suppressWarnings(as.numeric(txt))
  lead <- sub("^([-+]?([0-9]+[.]?[0-9]*|[.][0-9]+)([eE][-+]?[0-9]+)?)([^0-9.].*)?$",
              "\\1", txt[is.na(num)])
  num[is.na(num)] <- suppressWarnings(as.numeric(lead))
  if (anyNA(num)) return(NULL)
  stats::setNames(num, lv)
}

#' Heteroscedasticity-consistent covariance of a linear model (HC2 or HC3),
#' over its estimable coefficients.
hc_vcov <- function(m, type = "HC3") {
  keep <- !is.na(stats::coef(m))
  X <- stats::model.matrix(m)[, keep, drop = FALSE]
  u <- stats::residuals(m); h <- stats::hatvalues(m)
  w <- switch(type, HC2 = u^2 / (1 - h), HC3 = u^2 / (1 - h)^2)
  XtXi <- solve(crossprod(X))
  V <- XtXi %*% crossprod(X * sqrt(w)) %*% XtXi
  dimnames(V) <- list(colnames(X), colnames(X))
  V
}

## ---------------------------------------------------------------------------
## Dose–response
## ---------------------------------------------------------------------------

#' Fewest doses a line needs: two points always fit a line, three can tell
#' it from a curve.
DOSE_MIN_LEVELS <- 3L

#' Ratio between the largest and the smallest SD of the doses above which,
#' with three units per dose or fewer, the Welch slope can be somewhat liberal
#' (phase C: 0.06 to 0.08 with a five-fold SD ratio). With three units per
#' dose a sample ratio of 3 is common by chance alone, so the warning waits
#' for 5.
DOSE_SD_RATIO_WARN <- 5

#' The slope of the dose means, Welch style: the least-squares slope of the
#' unweighted dose means is a linear contrast of them, c = (x - mean x) /
#' sum (x - mean x)^2; its standard error uses each dose's own variance and
#' its degrees of freedom are Satterthwaite's (welch_james_test() with one
#' row). Chosen in phase C (fase_c_ronda2.txt, 5000 replicates): type I error
#' 0.03 to 0.05 with equal SDs or one noisy dose, 0.06 to 0.08 with the SD
#' growing five-fold along the doses (ordinary least squares 0.11 to 0.18,
#' HC3 0.07 to 0.11), coverage at least 0.92.
#'
#' The lack of fit -- is a line enough? -- is the Welch-James test of the
#' k - 2 contrasts of the dose means orthogonal to the line: type I error at
#' most 0.054 in every scenario (the classical F with pure error 0.097 when
#' the dose 0 was noisier).
#'
#' A dose with a single unit, or whose units are all equal (a complete
#' inhibition: every unit at zero), has no variance of its own, and the Welch
#' slope cannot be computed (NB-7). Up to 1.1.0 the whole response was then
#' left without a slope, with the message that three doses were needed. Now the
#' slope is the least-squares one over every unit, with the HC3 standard error
#' (MacKinnon & White, 1985; Long & Ervin, 2000) and n - 2 degrees of freedom:
#' no dose is dropped (the inhibited one is often the most informative), the
#' lack of fit is not tested, and the method and its reason are reported.
#'
#' @return list(est, se, df, p, lof_p, r2, method = "welch" or "hc3",
#'   single and flat = the doses with one unit and with no variation) or NULL
#'   with fewer than DOSE_MIN_LEVELS doses.
dose_fit <- function(y, x) {
  ok <- !is.na(y) & !is.na(x)
  y <- y[ok]; x <- x[ok]
  if (!length(y)) return(NULL)
  st <- do.call(rbind, lapply(split(y, x), function(z) {
    c(m = mean(z), v = if (length(z) > 1) stats::var(z) else NA_real_, n = length(z))
  }))
  xx <- as.numeric(rownames(st))
  if (nrow(st) < DOSE_MIN_LEVELS) return(NULL)
  single <- xx[st[, "n"] < 2]
  flat <- xx[st[, "n"] >= 2 & st[, "v"] <= 0]
  if (length(single) || length(flat)) {
    return(dose_fit_hc3(y, x, st, xx, single, flat))
  }
  cvec <- (xx - mean(xx)) / sum((xx - mean(xx))^2)
  wj <- welch_james_test(st[, "m"], st[, "v"], st[, "n"], matrix(cvec, nrow = 1))
  est <- sum(cvec * st[, "m"])
  se <- sqrt(sum(cvec^2 * st[, "v"] / st[, "n"]))
  Q <- qr.Q(qr(cbind(1, xx)), complete = TRUE)[, -(1:2), drop = FALSE]
  lof <- if (ncol(Q)) welch_james_test(st[, "m"], st[, "v"], st[, "n"], t(Q))$p else NA_real_
  ols <- stats::lm(y ~ x)
  list(est = est, se = se, df = wj$df2, p = 2 * stats::pt(-abs(est / se), wj$df2),
       lof_p = lof, r2 = summary(ols)$r.squared,
       ols_est = unname(stats::coef(ols)[2]),
       ols_p = summary(ols)$coefficients[2, 4],
       sd_ratio = max(sqrt(st[, "v"])) / min(sqrt(st[, "v"])),
       n_max = max(st[, "n"]), method = "welch",
       single = numeric(0), flat = numeric(0),
       doses = data.frame(Dose = xx, n = st[, "n"], Mean = st[, "m"], SD = sqrt(st[, "v"])))
}

#' The least-squares slope over every unit with the HC3 standard error, for a
#' dose without variance of its own (dose_fit()).
dose_fit_hc3 <- function(y, x, st, xx, single, flat) {
  ols <- stats::lm(y ~ x)
  df <- ols$df.residual
  b <- unname(stats::coef(ols)[2])
  if (!is.finite(b) || df < 1) return(NULL)
  se <- sqrt(hc_vcov(ols, "HC3")[2, 2])
  if (!is.finite(se) || se <= 0) return(NULL)
  list(est = b, se = se, df = df, p = 2 * stats::pt(-abs(b / se), df),
       lof_p = NA_real_, r2 = summary(ols)$r.squared, ols_est = b,
       ols_p = summary(ols)$coefficients[2, 4], sd_ratio = NA_real_,
       n_max = max(st[, "n"]), method = "hc3", single = single, flat = flat,
       intercept = unname(stats::coef(ols)[1]),
       doses = data.frame(Dose = xx, n = st[, "n"], Mean = st[, "m"], SD = sqrt(st[, "v"])))
}

#' The slope of every response against the dose (the levels of the factor,
#' read as numbers).
#'
#' @return list(kind = "dose", slopes, doses, ...).
dose_analysis <- function(data, responses, group, alpha = 0.05, roles = NULL,
                          adjust = c(confirmatory = "holm", exploratory = "BH")) {
  vals <- dose_values(data[[group]])
  x <- unname(vals[trimws(as.character(data[[group]]))])
  role_of <- stats::setNames(rep("primary", length(responses)), responses)
  if (length(roles)) {
    hit <- intersect(names(roles), responses)
    role_of[hit] <- roles[hit]
  }
  slopes <- list(); doses <- list()
  for (r in responses) {
    y <- as_numeric_response(data[[r]])
    f <- dose_fit(y, x)
    if (!is.null(f)) doses[[r]] <- cbind(Parameter = r, f$doses, stringsAsFactors = FALSE)
    slopes[[r]] <- data.frame(
      Parameter = r, Status = if (is.null(f)) "too_few" else "ok",
      Estimate = f$est %||% NA_real_, SE = f$se %||% NA_real_, df = f$df %||% NA_real_,
      P_value = f$p %||% NA_real_, LOF_p = f$lof_p %||% NA_real_, R2 = f$r2 %||% NA_real_,
      OLS_est = f$ols_est %||% NA_real_, OLS_p = f$ols_p %||% NA_real_,
      SD_ratio = f$sd_ratio %||% NA_real_, n_max = f$n_max %||% NA_real_,
      Method = f$method %||% NA_character_,
      Dose_single = paste(as.character(signif(f$single %||% numeric(0), 6)), collapse = ", "),
      Dose_flat = paste(as.character(signif(f$flat %||% numeric(0), 6)), collapse = ", "),
      Intercept = f$intercept %||% NA_real_,
      Family = unname(role_of[r]), stringsAsFactors = FALSE)
  }
  sl <- do.call(rbind, slopes)
  adj <- adjust_by_family(sl$P_value, sl$Family, adjust)
  sl$P_adj <- adj$p_adj; sl$P_adjust_method <- adj$method; sl$m <- adj$m
  sl$Conf_level <- NA_real_; sl$CI_type <- NA_character_; sl$CI_low <- sl$CI_high <- NA_real_
  for (fam in unique(sl$Family)) {
    i <- which(sl$Family == fam & !is.na(sl$P_value))
    if (!length(i)) next
    lvl <- family_ci_level(alpha, sl$P_adjust_method[i[1]], sl$m[i[1]],
                           sum(sl$P_adj[i] < alpha))
    q <- stats::qt(1 - (1 - lvl$conf) / 2, sl$df[i])
    sl$Conf_level[i] <- lvl$conf; sl$CI_type[i] <- lvl$type
    sl$CI_low[i] <- sl$Estimate[i] - q * sl$SE[i]
    sl$CI_high[i] <- sl$Estimate[i] + q * sl$SE[i]
  }
  rownames(sl) <- NULL
  list(kind = "dose", responses = responses, group = group, values = vals,
       alpha = alpha, roles = role_of, slopes = sl,
       doses = if (length(doses)) do.call(rbind, doses), x = x)
}

#' What travels with a dose–response: a line that is not enough, few doses or
#' units, and the case where the Welch slope can be somewhat liberal.
dose_issues <- function(dx) {
  if (is.null(dx)) return(list())
  out <- list()
  for (i in seq_len(nrow(dx$slopes))) {
    s <- dx$slopes[i, ]
    if (identical(s$Status, "too_few")) {
      out <- c(out, list(issue("warning", "val_dose_too_few", var = s$Parameter,
                               n = DOSE_MIN_LEVELS)))
      next
    }
    # A dose without a variance of its own: the least-squares slope with HC3
    # errors (NB-7), one message for each cause
    if (identical(s$Method, "hc3")) {
      if (nzchar(s$Dose_flat %||% "")) {
        out <- c(out, list(issue("warning", "val_dose_hc3_flat", var = s$Parameter,
                                 doses = s$Dose_flat)))
      }
      if (nzchar(s$Dose_single %||% "")) {
        out <- c(out, list(issue("warning", "val_dose_hc3_single", var = s$Parameter,
                                 doses = s$Dose_single)))
      }
    }
    if (isTRUE(s$LOF_p < 0.05)) {
      out <- c(out, list(issue("warning", "val_dose_lof", var = s$Parameter,
                               p = format(signif(s$LOF_p, 2)))))
    }
    if (isTRUE(s$SD_ratio > DOSE_SD_RATIO_WARN) && isTRUE(s$n_max <= 3)) {
      out <- c(out, list(issue("info", "val_dose_heteroscedastic", var = s$Parameter,
                               ratio = format(round(s$SD_ratio, 1)))))
    }
  }
  out
}

## ---------------------------------------------------------------------------
## Correlation between responses
## ---------------------------------------------------------------------------

#' Fewest units a correlation needs for an interval.
COR_MIN_N <- 5L

#' Every pair of responses: Spearman with the Fisher z interval and Fieller's
#' variance 1.06 / (n - 3) (Fieller et al., 1957; Bonett & Wright, 2000), Pearson with the Fisher z interval, one row per
#' unit. Phase C (fase_c_ronda1.txt, 5000 replicates, n = 5 to 20): Spearman
#' covered 0.95 from 8 units, normal or lognormal (0.92 with 5); Pearson
#' covered 0.95 with normal data but only 0.84 with lognormal ones, so
#' Spearman leads and Pearson is reported beside it. The p-values of the pairs
#' are corrected with Holm.
correlation_analysis <- function(data, responses, alpha = 0.05) {
  if (length(responses) < 2) return(NULL)
  cb <- utils::combn(responses, 2)
  q <- stats::qnorm(1 - alpha / 2)
  rows <- lapply(seq_len(ncol(cb)), function(j) {
    a <- as_numeric_response(data[[cb[1, j]]]); b <- as_numeric_response(data[[cb[2, j]]])
    ok <- !is.na(a) & !is.na(b); n <- sum(ok)
    if (n < COR_MIN_N) {
      return(data.frame(Var1 = cb[1, j], Var2 = cb[2, j], n = n,
                        Spearman = NA_real_, S_low = NA_real_, S_high = NA_real_, S_p = NA_real_,
                        Pearson = NA_real_, P_low = NA_real_, P_high = NA_real_, P_p = NA_real_))
    }
    a <- a[ok]; b <- b[ok]
    rs <- stats::cor(a, b, method = "spearman"); rp <- stats::cor(a, b)
    zs <- atanh(min(max(rs, -0.9999), 0.9999)); zp <- atanh(min(max(rp, -0.9999), 0.9999))
    data.frame(Var1 = cb[1, j], Var2 = cb[2, j], n = n,
               Spearman = rs,
               S_low = tanh(zs - q * sqrt(1.06 / (n - 3))), S_high = tanh(zs + q * sqrt(1.06 / (n - 3))),
               S_p = suppressWarnings(stats::cor.test(a, b, method = "spearman",
                                                      exact = n < 10 && !anyDuplicated(a) && !anyDuplicated(b))$p.value),
               Pearson = rp, P_low = tanh(zp - q / sqrt(n - 3)), P_high = tanh(zp + q / sqrt(n - 3)),
               P_p = stats::cor.test(a, b)$p.value)
  })
  out <- do.call(rbind, rows)
  out$S_p_adj <- stats::p.adjust(out$S_p, "holm")
  out
}

#' Every pair of responses within the groups (26-10-2026, decision 8): each
#' unit minus the mean of its group, then Pearson. It is partial_correlation()
#' with the group as control (one dummy per group but the first), so its t
#' has n - groups - 1 degrees of freedom and the pair needs 3 of them (the
#' minimum of partial_correlation()). Only Pearson: with 3 units per group,
#' the ranks within a group keep almost nothing. Measured (4000 replicates, 4
#' groups of 3 and of 5): normal data, the interval covers 0.94-0.96 and p <
#' 0.05 without a relation 4.5-4.9 %; lognormal ones, 0.82-0.86 and 5.3-6.2 %,
#' as the Pearson of correlation_analysis(). The p-values of the pairs are
#' corrected with Holm, apart from those of correlation_analysis().
#'
#' @param group the column of the groups.
#' @param strata NULL or one value per row (the experiment of a BioTracker
#'   file of several, with its column in attribute "column"): the mean
#'   subtracted is that of the group in its stratum.
#' @return data.frame(Var1, Var2, n, Groups, Pearson, P_low, P_high, P_p,
#'   P_p_adj, Strata: the column of the strata, "" without them), or NULL
#'   with fewer than 2 groups.
correlation_within <- function(data, responses, group, strata = NULL, alpha = 0.05) {
  if (length(responses) < 2 || is.null(group) || !group %in% names(data)) return(NULL)
  key <- as.character(data[[group]])
  by_strata <- !is.null(strata) && length(unique(stats::na.omit(as.character(strata)))) >= 2
  if (by_strata) key <- ifelse(is.na(key) | is.na(strata), NA_character_, paste(strata, key, sep = "\r"))
  if (length(unique(stats::na.omit(key))) < 2) return(NULL)
  cb <- utils::combn(responses, 2)
  rows <- lapply(seq_len(ncol(cb)), function(j) {
    a <- as_numeric_response(data[[cb[1, j]]]); b <- as_numeric_response(data[[cb[2, j]]])
    ok <- !is.na(a) & !is.na(b) & !is.na(key)
    g <- factor(key[ok]); k <- nlevels(g)
    pc <- if (k >= 2) {
      dm <- stats::model.matrix(~ g)[, -1, drop = FALSE]
      colnames(dm) <- paste0(".g", seq_len(ncol(dm)))
      partial_correlation(cbind(data.frame(a = a[ok], b = b[ok]), dm), c("a", "b"), colnames(dm), alpha)
    }
    data.frame(Var1 = cb[1, j], Var2 = cb[2, j], n = sum(ok), Groups = k,
               Pearson = pc$Pearson %||% NA_real_, P_low = pc$P_low %||% NA_real_,
               P_high = pc$P_high %||% NA_real_, P_p = pc$P_p %||% NA_real_,
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  out$P_p_adj <- stats::p.adjust(out$P_p, "holm")
  out$Strata <- if (by_strata) attr(strata, "column") %||% "strata" else ""
  out
}

#' The experiment of each row of `adata` in a BioTracker file of several
#' (data_bt_excel.R), for correlation_within(): read from the units of `data`
#' when the rows were averaged by unit. NULL with one experiment, when the
#' experiment is the factor itself, or in any other file.
cor_strata <- function(adata, data, v, src) {
  ec <- src$experiment_col
  if (is.null(ec) || identical(ec, v$group)) return(NULL)
  s <- if (ec %in% names(adata)) adata[[ec]]
       else if (length(v$id_col) && all(c(ec, v$id_col) %in% names(data)) && v$id_col %in% names(adata)) {
         data[[ec]][match(adata[[v$id_col]], data[[v$id_col]])]
       }
  if (is.null(s) || length(unique(stats::na.omit(as.character(s)))) < 2) return(NULL)
  structure(as.character(s), column = ec)
}

## ---------------------------------------------------------------------------
## Sources (references.R). DOIs checked against Crossref on 01-10-2026.
## ---------------------------------------------------------------------------
register_refs(
  fieller1957 = list(apa = "Fieller, E. C., Hartley, H. O., & Pearson, E. S. (1957). Tests for rank correlation coefficients. I. Biometrika, 44(3–4), 470–481.",
                     doi = "10.1093/biomet/44.3-4.470"),
  bonett2000 = list(apa = "Bonett, D. G., & Wright, T. A. (2000). Sample size requirements for estimating Pearson, Kendall and Spearman correlations. Psychometrika, 65(1), 23–28.",
                    doi = "10.1007/BF02294183")
)

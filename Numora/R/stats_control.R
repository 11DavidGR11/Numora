## ---------------------------------------------------------------------------
## stats_control.R -- every treatment against a control, and the next trial.
##
## Many laboratory designs have a CONTROL -- a blank, a reference material, an
## untreated group -- and ask one question per treatment: how different is it
## from the control? Comparing every pair answers a larger question nobody
## asked, and pays for it with a larger family. This file holds:
##
##   * the choice of the reference level: the one declared in the manifest,
##     otherwise the first level whose name looks like a control, otherwise the
##     first level;
##   * the treatment-versus-control family: Welch's t for each treatment,
##     with the single-step maximum-|t| adjustment of Dunnett (1955) in its
##     heteroscedastic version (Hasler & Hothorn, 2008), balanced (each |t| on
##     the scale of its own Welch t: the minimum p), the null
##     obtained by a seeded parametric bootstrap (posthoc_welch_maxt(),
##     stats_posthoc.R), so that the p-values and the simultaneous intervals
##     come from the same critical level and always agree (Numora 2.0.0,
##     NA-14; up to 1.2.1, Holm p-values with Bonferroni intervals, which could
##     disagree);
##   * the percentage change relative to the control, with a Fieller interval
##     for the ratio of the two means (Fieller, 1954; Bonferroni-adjusted for
##     the family, as in Dilba et al., 2006); when that interval is unbounded
##     it is said ("unbounded"), not replaced by another estimand;
##   * an optional equivalence test -- two one-sided tests (Schuirmann, 1987;
##     Lakens, 2017) -- with a margin expressed as a percentage of the control
##     mean;
##   * the minimum detectable difference for PLANNING the next trial from the
##     observed variability (Lakens, 2022). It is never an "observed power":
##     it says what the next trial could detect, not whether this one could.
##
## Sign convention of the whole application: treatment minus control.
## ---------------------------------------------------------------------------

#' How the comparisons of more than two groups are organised: every pair, or
#' each treatment against the reference level.
COMPARISON_MODES <- c("all", "control")

#' Default equivalence margin, in percent of the control mean.
TOST_MARGIN_DEFAULT <- 10

#' A usable equivalence margin: a percentage strictly between 0 and 100, or
#' the default when the value typed is empty or out of range.
tost_margin_value <- function(x) {
  x <- suppressWarnings(as.numeric(x)[1])
  if (length(x) != 1 || !is.finite(x) || x <= 0 || x >= 100) {
    return(TOST_MARGIN_DEFAULT)
  }
  x
}

#' Power used for the minimum detectable difference.
MDE_POWER <- 0.8

#' Group sizes of the planning table (the observed one is added).
MDE_N_GRID <- c(3L, 4L, 5L, 6L, 8L, 10L)

#' Level names that usually denote a control, matched as whole words after
#' folding case and accents; a number next to the word is allowed ("Control1",
#' "ctrl2"), another letter is not ("Uncontrolled").
CONTROL_WORDS <- c("control", "controls", "controles", "ctrl", "ctl",
                   "blanco", "blank", "testigo", "placebo", "vehicle",
                   "vehiculo", "untreated", "sin tratar", "no tratado", "mock",
                   "referencia", "reference")

#' Fold a label for matching: lower case, no accents, separators as spaces.
fold_label <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- chartr("áàäâéèëêíìïîóòöôúùüûñç",
              "aaaaeeeeiiiioooouuuunc", x)
  gsub("[[:space:]_.-]+", " ", x)
}

#' Whether each label looks like a control.
looks_like_control <- function(x) {
  pattern <- paste0("(^|[^[:alpha:]])(", paste(CONTROL_WORDS, collapse = "|"),
                    ")([^[:alpha:]]|$)")
  grepl(pattern, fold_label(x))
}

#' Whether each label names a positive control ("Control positivo",
#' "positive control", "Ctrl pos"): a control word next to "positive".
looks_like_positive_control <- function(x) {
  looks_like_control(x) &
    grepl("(^|[^[:alpha:]])(positivo|positiva|positive|pos)([^[:alpha:]]|$)",
          fold_label(x))
}

#' The levels that are positive controls: those an Excel for Numora lists as
#' such (manifest$numora$positive_controls, from their role) and those whose
#' name says so.
positive_control_levels <- function(levels, manifest = NULL) {
  levels <- as.character(levels)
  listed <- if (is.list(manifest) && is.list(manifest$numora)) {
    as.character(unlist(manifest$numora$positive_controls))
  }
  levels[fold_label(levels) %in% fold_label(listed) |
           looks_like_positive_control(levels)]
}

# A control without inoculum, by its name: nothing is active in it.
NO_INOCULUM_RX <- "sin inocul|no inocul|uninoculated|without inocul"

#' The negative controls an Excel for Numora lists from their role (only an
#' experiment of bottles has them; a BMP has blanks).
negative_control_levels <- function(levels, manifest = NULL) {
  levels <- as.character(levels)
  listed <- if (is.list(manifest) && is.list(manifest$numora)) {
    as.character(unlist(manifest$numora$negative_controls))
  }
  levels[fold_label(levels) %in% fold_label(listed)]
}

#' The controls of an experiment of bottles of BioTracker (RF-55 of the review
#' of 13-11-2026). There the "positive control" is the normal condition of the
#' culture and the question is what a treatment does to it; in a BMP it is the
#' cellulose, which only validates the assay. A file that lists a negative
#' control is of bottles.
#'
#' @return NULL when the levels have no negative control listed, or no
#'   positive one; otherwise list(reference = the first positive control, the
#'   same one BioTracker proposes (SC-503), out = the controls without
#'   inoculum, where nothing is active and everything differs).
bottle_controls <- function(levels, manifest = NULL) {
  positive <- positive_control_levels(levels, manifest)
  negative <- setdiff(negative_control_levels(levels, manifest), positive)
  if (!length(positive) || !length(negative)) return(NULL)
  list(reference = positive[1],
       out = negative[grepl(NO_INOCULUM_RX, fold_label(negative))])
}

#' The levels the analysis step proposes to set aside from the comparisons:
#' the positive controls and, in bottles, measured from the positive control,
#' the control without inoculum. The engine, given nothing, sets aside only the
#' positive controls: BioTracker, which calls it too, keeps the control
#' without inoculum in (SC-503).
default_validation <- function(levels, manifest = NULL, reference = NULL) {
  out <- positive_control_levels(levels, manifest)
  b <- bottle_controls(levels, manifest)
  if (!is.null(b) && length(reference) == 1 && reference %in% out) {
    out <- c(out, b$out)
  }
  out
}

## ---------------------------------------------------------------------------
## Validation controls (Numora 2.6.0, to-do N10)
##
## A positive control -- the cellulose of a BMP test -- shows that the assay
## works; it is not one of the treatments the question is about. Until 2.5.0 it
## stayed in the comparisons as one more group: the global test, every pair
## with it and the correction for multiplicity (Games-Howell, Holm) counted
## it. With the synthetic BMP of the tests (cellulose and two sludges, three
## bottles each) the interval of Lodo B - Lodo A for VS removal was then 28 %
## wider ([-13.09; -2.65], p = 0.0128 with Games-Howell) than without it
## ([-11.93; -3.80], p = 0.0059 with Welch), and the global F (134.8) was the
## cellulose's, so "pairs only after a significant global test" filtered
## nothing.
##
## A VALIDATION CONTROL is now set aside before the analysis: it does not
## enter the global test, the pairwise comparisons, the comparisons against the
## control or any correction for multiplicity, and it is described instead
## (n, mean, SD, 95 % interval, CV) as a check of the validity of the assay,
## to be read against the reference of its protocol (for a BMP, the
## cellulose against its theoretical BMP; Holliger et al., 2016). The app does
## not know that reference and gives no number for it.
##
## A REFERENCE CONTROL -- a blank, an untreated group, the level the
## treatments are measured from -- is a different thing and stays: the
## reference level is never set aside, even if it was marked as validation
## (the analyst chose it as the question's reference).
##
## By default the validation controls are the positive controls of the data
## (positive_control_levels(): the role column of an Excel for Numora, or a
## name such as "Control positivo"); the analysis step lets the analyst change
## them, or include them in the comparisons again.
## ---------------------------------------------------------------------------

#' Set the validation controls aside before the analysis.
#'
#' @param data the analysed rows (one per experimental unit).
#' @param group the grouping column.
#' @param validation the levels to set aside; NULL takes the positive controls
#'   of the data (positive_control_levels() with `manifest`).
#' @param reference the reference level, never set aside.
#' @param include TRUE keeps them in the comparisons (the analyst asked for
#'   it): nothing is removed, and the result says so.
#' @param manifest what positive_control_levels() reads when `validation` is
#'   NULL.
#' @return list with data (the rows that are analysed), removed (the rows set
#'   aside), levels (the levels set aside, or asked for), status ("none",
#'   "out", "in_family" or "too_few") and reference_kept (the reference level
#'   when it had been marked as validation, otherwise NULL).
validation_split <- function(data, group, validation = NULL, reference = NULL,
                             include = FALSE, manifest = NULL) {
  none <- list(data = data, removed = NULL, levels = character(0),
               status = "none", reference_kept = NULL)
  if (is.null(data) || is.null(group) || !group %in% names(data)) return(none)
  g <- as.character(data[[group]])
  present <- unique(g[!is.na(g)])
  if (is.null(validation)) {
    validation <- positive_control_levels(present, manifest)
  }
  validation <- intersect(as.character(validation), present)
  ref_kept <- NULL
  if (length(reference) == 1 && !is.na(reference) &&
      reference %in% validation) {
    validation <- setdiff(validation, reference)
    ref_kept <- reference
  }
  none$reference_kept <- ref_kept
  if (!length(validation)) return(none)
  out <- list(data = data, removed = NULL, levels = validation,
              reference_kept = ref_kept)
  if (isTRUE(include)) return(c(out, list(status = "in_family")))
  # With fewer than two groups left there is nothing to compare: they stay.
  if (length(setdiff(present, validation)) < 2) {
    return(c(out, list(status = "too_few")))
  }
  drop <- !is.na(g) & g %in% validation
  keep_attrs <- function(d) {
    attr(d, "bt_source") <- attr(data, "bt_source", exact = TRUE)
    d
  }
  out$data <- keep_attrs(data[!drop, , drop = FALSE])
  out$removed <- data[drop, , drop = FALSE]
  c(out, list(status = "out"))
}

#' The rows of a data frame outside the validation controls set aside.
drop_validation <- function(df, group, split) {
  if (is.null(df) || !identical(split$status, "out") ||
      !group %in% names(df)) {
    return(df)
  }
  keep <- !(as.character(df[[group]]) %in% split$levels)
  out <- df[keep, , drop = FALSE]
  attr(out, "bt_source") <- attr(df, "bt_source", exact = TRUE)
  out
}

#' What each validation control looks like, per response: n, mean, standard
#' deviation, 95 % interval of the mean (t, as the descriptive table) and
#' coefficient of variation. No test and no p-value: it is read against the
#' reference of the protocol, which the app does not know.
#'
#' @param rows the rows set aside (validation_split()$removed).
#' @return data frame with Parameter, Group, n, Mean, SD, CI_low, CI_high, CV;
#'   NULL without rows.
validation_summary <- function(rows, responses, group) {
  if (is.null(rows) || !nrow(rows) || !length(responses)) return(NULL)
  g <- as_ordered_factor(rows[[group]])
  out <- do.call(rbind, lapply(responses, function(r) {
    y <- as_numeric_response(rows[[r]])
    do.call(rbind, lapply(levels(droplevels(g)), function(l) {
      x <- y[as.character(g) == l]
      x <- x[is.finite(x)]
      n <- length(x)
      m <- if (n) mean(x) else NA_real_
      s <- if (n > 1) stats::sd(x) else NA_real_
      h <- if (n > 1) stats::qt(0.975, n - 1) * s / sqrt(n) else NA_real_
      data.frame(Parameter = r, Group = l, n = n, Mean = m, SD = s,
                 CI_low = m - h, CI_high = m + h,
                 CV = if (n > 1 && is.finite(m) && m != 0) 100 * s / abs(m)
                      else NA_real_,
                 stringsAsFactors = FALSE)
    }))
  }))
  rownames(out) <- NULL
  out
}

#' The reference (control) level of a factor.
#'
#' The first level whose name looks like a control; otherwise the first level.
#' The analyst can always change it.
#'
#' A positive control is never proposed: it shows that the assay works (the
#' cellulose of a BMP test) and is not what the treatments are measured
#' against. It is skipped, and named in `positive` so that the hint under the
#' selector can say why. The exception is an experiment of bottles of
#' BioTracker with a negative control: its positive control is the normal
#' condition of the culture, and it is the one proposed (bottle_controls()).
#'
#' @param levels character vector of levels, in display order.
#' @param manifest rv$manifest or NULL; only the controls of manifest$numora
#'   are read.
#' @return list with level (NULL when there are no levels) and source:
#'   "culture", "name", "first" or "none"; plus `positive`, the positive
#'   controls that are not proposed, when there are any, and `validation`,
#'   the levels proposed to be set aside.
default_reference <- function(levels, manifest = NULL) {
  levels <- as.character(levels)
  if (!length(levels)) return(list(level = NULL, source = "none"))
  positive <- positive_control_levels(levels, manifest)
  b <- bottle_controls(levels, manifest)
  if (!is.null(b)) {
    out <- list(level = b$reference, source = "culture", no_inoculum = b$out,
                validation = setdiff(default_validation(levels, manifest, b$reference),
                                     b$reference))
    if (length(positive) > 1) out$positive <- positive[-1]
    return(out)
  }
  found <- function(level, source) {
    out <- list(level = level, source = source)
    if (length(positive)) out$positive <- out$validation <- positive
    out
  }
  # Only when every level is a positive control is one of them proposed.
  candidates <- setdiff(levels, positive)
  if (!length(candidates)) candidates <- levels
  named <- candidates[looks_like_control(candidates)]
  if (length(named)) return(found(named[1], "name"))
  found(candidates[1], "first")
}

#' The pairs of the treatment-versus-control family: the reference (first
#' level) against each of the others, reference first, so every estimate reads
#' treatment minus control.
control_pairs <- function(lv) {
  if (length(lv) < 2) return(matrix(character(0), nrow = 2))
  rbind(lv[1], lv[-1])
}

#' Welch-Satterthwaite degrees of freedom of a - theta * b, for two
#' independent means with squared standard errors va and vb.
ratio_df <- function(theta, va, vb, na, nb) {
  den <- va^2 / (na - 1) + theta^4 * vb^2 / (nb - 1)
  if (!is.finite(den) || den <= 0) return(na + nb - 2)
  (va + theta^2 * vb)^2 / den
}

#' Fieller interval for the ratio of two independent means, a / b.
#'
#' The interval is the set of ratios theta for which (a - theta b) /
#' sqrt(va + theta^2 vb) stays within the t quantiles (Fieller, 1954), with
#' Welch-Satterthwaite degrees of freedom evaluated at the estimated ratio
#' (Satterthwaite, 1946). It is bounded only when the denominator mean is
#' itself clearly different from zero (b^2 > q^2 vb); otherwise the data are
#' compatible with a ratio of any size and c(-Inf, Inf) is returned.
fieller_ratio_ci <- function(a, b, va, vb, na, nb, conf = 0.95) {
  if (!all(is.finite(c(a, b, va, vb))) || b == 0) return(c(NA_real_, NA_real_))
  df <- ratio_df(a / b, va, vb, na, nb)
  q  <- stats::qt(1 - (1 - conf) / 2, df)
  A  <- b^2 - q^2 * vb
  if (A <= 0) return(c(-Inf, Inf))
  B  <- a * b
  C  <- a^2 - q^2 * va
  disc <- B^2 - A * C
  if (disc < 0) disc <- 0   # only by rounding: disc >= 0 whenever A > 0
  (B + c(-1, 1) * sqrt(disc)) / A
}

#' Percentage change of a treatment relative to the control, with its interval.
#'
#' 100 * (mean(xt) / mean(xc) - 1), with the Fieller interval of the ratio.
#' When that interval is unbounded (the control mean is too imprecise) the
#' estimate is kept and the interval is reported as unbounded (status
#' "unbounded", ci NA): that IS the information. Until 2.3.0 the ratio of
#' GEOMETRIC means took over, a different estimand under the same heading --
#' with control (2, 10, 30) and treatment (20, 25, 30) +192 % [-89; +7711]
#' where the arithmetic change is +79 % (to-do N8).
#'
#' @return list with estimate, ci (both in percent), method ("fieller" or NA)
#'   and status ("ok", "unbounded", "control_nonpositive", "too_few").
pct_change_ci <- function(xc, xt, conf = 0.95) {
  out <- list(estimate = NA_real_, ci = c(NA_real_, NA_real_),
              method = NA_character_, status = "ok")
  xc <- xc[!is.na(xc)]; xt <- xt[!is.na(xt)]
  nc <- length(xc); nt <- length(xt)
  if (nc < 2 || nt < 2) { out$status <- "too_few"; return(out) }
  b <- mean(xc); a <- mean(xt)
  # A percentage of a mean that is zero or negative has no meaning.
  if (!(b > 0)) { out$status <- "control_nonpositive"; return(out) }
  ci <- fieller_ratio_ci(a, b, stats::var(xt) / nt, stats::var(xc) / nc,
                         nt, nc, conf)
  if (all(is.finite(ci))) {
    out$estimate <- 100 * (a / b - 1)
    out$ci <- 100 * (ci - 1)
    out$method <- "fieller"
    return(out)
  }
  out$estimate <- 100 * (a / b - 1)
  out$method <- "fieller"
  out$status <- "unbounded"
  out
}

#' Equivalence of a treatment and the control: two one-sided tests on the
#' ratio of means.
#'
#' Equivalence is declared when the ratio mean(xt) / mean(xc) is shown to lie
#' within (1 - margin, 1 + margin): both one-sided nulls, theta <= 1 - margin
#' and theta >= 1 + margin, are rejected (Schuirmann, 1987; Lakens, 2017). Each
#' side is the Fieller-type statistic (a - theta b) / sqrt(va + theta^2 vb),
#' so the uncertainty of the control mean -- which defines the margin -- is
#' part of the test. It almost always agrees with checking that the
#' (1 - 2 alpha) Fieller interval lies inside the margin; the two can differ
#' at the edge because here the Welch degrees of freedom are evaluated at the
#' margin, and in the interval at the estimated ratio.
#'
#' @param margin equivalence margin, in percent of the control mean.
#' @return list with p (the larger of the two one-sided p-values), p_lower,
#'   p_upper and bounds (the margin in the units of the response).
tost_ratio <- function(xc, xt, margin = TOST_MARGIN_DEFAULT) {
  bad <- list(p = NA_real_, p_lower = NA_real_, p_upper = NA_real_,
              bounds = c(NA_real_, NA_real_))
  xc <- xc[!is.na(xc)]; xt <- xt[!is.na(xt)]
  nc <- length(xc); nt <- length(xt)
  if (nc < 2 || nt < 2 || !is.finite(margin) || margin <= 0) return(bad)
  b <- mean(xc); a <- mean(xt)
  if (!(b > 0)) return(bad)
  va <- stats::var(xt) / nt; vb <- stats::var(xc) / nc
  delta <- margin / 100
  # One-sided p-value against the null "ratio = theta": the upper tail for
  # the lower margin (evidence that the ratio is above it), the lower tail for
  # the upper margin.
  side <- function(theta, lower_tail) {
    se <- sqrt(va + theta^2 * vb)
    if (!is.finite(se) || se == 0) return(NA_real_)
    t <- (a - theta * b) / se
    stats::pt(t, ratio_df(theta, va, vb, nt, nc), lower.tail = lower_tail)
  }
  p_lower <- side(1 - delta, lower_tail = FALSE)
  p_upper <- side(1 + delta, lower_tail = TRUE)
  list(p = max(p_lower, p_upper), p_lower = p_lower, p_upper = p_upper,
       bounds = b * c(-delta, delta))
}

#' Power of the two-sided Welch t-test with two groups of n units and the same
#' standard deviation (Numora 2.4.0, to-do N7).
#'
#' Welch's degrees of freedom are estimated from the two sample variances, so
#' they are random and never above 2 (n - 1): with 3 + 3 they go from 2 to 4.
#' Plugging in the expected ones (as the power of Student's t does) overstates
#' the power of Welch's test with few units: at the difference Student's
#' formula gives for 80 %, Welch's t reaches 0.70 with 3 + 3 and 0.62 with
#' 3 + 3 at alpha / 3 (Developer/Numora/tests/simulation/n7/).
#'
#' The power is exact. With s_i^2 = sd^2 W_i, W_i ~ chi^2_nu / nu (nu = n - 1),
#' the statistic is a noncentral t with 2 nu degrees of freedom and
#' noncentrality delta / (sd sqrt(2 / n)), and the degrees of freedom of the
#' test depend only on B = W1 / (W1 + W2) ~ Beta(nu / 2, nu / 2), which is
#' independent of W1 + W2: df = nu / (B^2 + (1 - B)^2). The power is the mean
#' over B of the power of that noncentral t at the Welch critical value.
welch_power_equal <- function(delta, n, sd = 1, alpha = 0.05) {
  if (!all(is.finite(c(delta, n, sd, alpha))) || n < 2 || sd <= 0) {
    return(NA_real_)
  }
  nu <- n - 1
  ncp <- abs(delta) / (sd * sqrt(2 / n))
  f <- function(b) {
    df <- nu / (b^2 + (1 - b)^2)
    q <- stats::qt(1 - alpha / 2, df)
    (stats::pt(q, 2 * nu, ncp, lower.tail = FALSE) +
       stats::pt(-q, 2 * nu, ncp)) * stats::dbeta(b, nu / 2, nu / 2)
  }
  # Symmetric in B around 1/2.
  tryCatch(min(1, 2 * stats::integrate(f, 0, 0.5, rel.tol = 1e-9,
                                       subdivisions = 200L)$value),
           error = function(e) NA_real_)
}

#' Smallest difference a two-sided t-test would detect.
#'
#' The difference at which the test with groups of n1 and n2 units, standard
#' deviations sd1 and sd2 and level alpha reaches the requested power.
#'
#' method = "welch" (the test the app uses): with equal sizes and standard
#' deviations -- the planning table -- the exact power of Welch's test,
#' welch_power_equal(); otherwise the noncentral t with the expected Welch
#' degrees of freedom, an approximation that overstates the power with few
#' units. method = "student": the noncentral t with n1 + n2 - 2 degrees of
#' freedom, as power.t.test(strict = TRUE) (kept for comparison).
min_detectable_diff <- function(n1, n2, sd1, sd2, alpha = 0.05,
                                power = MDE_POWER,
                                method = c("welch", "student")) {
  method <- match.arg(method)
  if (!all(is.finite(c(n1, n2, sd1, sd2))) || n1 < 2 || n2 < 2 ||
      sd1 < 0 || sd2 < 0 || (sd1 == 0 && sd2 == 0)) {
    return(NA_real_)
  }
  v1 <- sd1^2 / n1; v2 <- sd2^2 / n2
  se <- sqrt(v1 + v2)
  solve <- function(pw, tol) {
    tryCatch(stats::uniroot(function(x) pw(x) - power, c(0, 10 * se),
                            extendInt = "upX", tol = tol)$root,
             error = function(e) NA_real_)
  }
  if (method == "welch" && n1 == n2 && isTRUE(all.equal(sd1, sd2))) {
    return(solve(function(delta) welch_power_equal(delta, n1, sd1, alpha),
                 1e-8))
  }
  df <- if (method == "student") n1 + n2 - 2 else
    (v1 + v2)^2 / (v1^2 / (n1 - 1) + v2^2 / (n2 - 1))
  if (method == "student") {
    sp <- sqrt(((n1 - 1) * sd1^2 + (n2 - 1) * sd2^2) / (n1 + n2 - 2))
    se <- sp * sqrt(1 / n1 + 1 / n2)
  }
  q  <- stats::qt(1 - alpha / 2, df)
  pw <- function(delta) {
    ncp <- delta / se
    stats::pt(q, df, ncp, lower.tail = FALSE) + stats::pt(-q, df, ncp)
  }
  solve(pw, 1e-10)
}

#' Minimum detectable difference for the next trial, at several group sizes.
#'
#' The variability is the observed one, pooled as the average of the group
#' variances (the same average that standardises d_av). The level is divided
#' by the size of the family of comparisons (Bonferroni), which is slightly
#' conservative next to Holm.
#'
#' @param d data frame with y and g; the first level is the reference.
#' @param m number of comparisons of the family.
#' @return data frame with one row per group size, or NULL.
mde_planning <- function(d, alpha = 0.05, m = 1, power = MDE_POWER,
                         n_grid = MDE_N_GRID) {
  parts <- split(d$y, d$g)
  parts <- parts[lengths(parts) >= 2]
  if (length(parts) < 2) return(NULL)
  s <- sqrt(mean(vapply(parts, stats::var, numeric(1))))
  if (!is.finite(s) || s == 0) return(NULL)
  n_obs <- min(lengths(parts))
  ref_mean <- mean(parts[[1]])
  ns <- sort(unique(c(n_obs, n_grid)))
  a_m <- alpha / max(1, m)
  mde <- vapply(ns, function(n) min_detectable_diff(n, n, s, s, a_m, power),
                numeric(1))
  data.frame(
    n = ns, Observed = ns == n_obs, SD = s, Ref_mean = ref_mean,
    CV = if (ref_mean > 0) 100 * s / ref_mean else NA_real_,
    Alpha = alpha, m = max(1, m), Power = power, MDE = mde,
    MDE_pct = if (ref_mean > 0) 100 * mde / ref_mean else NA_real_,
    stringsAsFactors = FALSE
  )
}

#' Each treatment against the control, for the mean estimand.
#'
#' The difference (Welch, maximum-|t| adjusted p and simultaneous interval,
#' d_av at the individual level 1 - c of its critical level c; NA-14), the percentage
#' change with its Fieller interval at that same level and, when asked, the
#' equivalence test, Holm-adjusted across the family. The TOST gives a
#' decision and a p, no interval, so it cannot disagree with one: it keeps
#' Holm.
#'
#' @param d data frame with y and g; the first level is the control.
#' @param conf confidence level of the family (1 - alpha).
#' @param tost whether to run the equivalence test.
#' @param margin equivalence margin, in percent of the control mean.
#' @return data frame, one row per treatment, or NULL.
control_comparisons <- function(d, conf = 0.95, tost = FALSE,
                                margin = TOST_MARGIN_DEFAULT, seed = 1234) {
  lv <- levels(d$g)
  if (length(lv) < 2) return(NULL)
  pairs <- control_pairs(lv)
  m <- ncol(pairs)
  ph <- posthoc_welch_maxt(d, conf, pairs, seed)
  if (is.null(ph)) return(NULL)
  # the level of each interval: with one treatment, conf itself; with more,
  # the individual level of the critical value of the family (NA-14), so the
  # percentage change and d_av exclude their null together with the difference
  maxt <- identical(ph$Method[1], "Welch (Dunnett)")
  conf_b <- if (maxt) ph$ES_conf else rep(conf, m)
  parts <- split(d$y, d$g)
  xc <- parts[[lv[1]]]
  trt <- lv[-1]
  pc <- lapply(seq_along(trt), function(i) {
    pct_change_ci(xc, parts[[trt[i]]],
                  if (is.finite(conf_b[i])) conf_b[i] else conf)
  })
  tost <- isTRUE(tost)
  tt <- if (tost) lapply(trt, function(t) tost_ratio(xc, parts[[t]], margin))
  from_tost <- function(f) if (tost) vapply(tt, f, numeric(1)) else NA_real_

  out <- data.frame(
    Control = lv[1], Group = trt, Contrast = ph$Contrast,
    n_control = length(xc), n_group = as.integer(lengths(parts[trt])),
    Mean_control = mean(xc),
    Mean_group = vapply(parts[trt], mean, numeric(1)),
    Est_type = "mean_diff", Estimate = ph$Estimate,
    CI_low = ph$CI_low, CI_high = ph$CI_high, Conf_level = conf,
    CI_type = if (maxt) "simultaneous" else NA_character_,
    Ind_conf = conf_b, Method = ph$Method,
    Adjust_method = if (maxt) "maxt" else "none",
    Statistic = ph$Statistic, df = ph$df,
    P_value = 2 * stats::pt(-abs(ph$Statistic), ph$df),
    P_adjusted = ph$P_adjusted, m = m,
    ES_type = ph$ES_type, Effect_size = ph$Effect_size,
    ES_low = ph$ES_low, ES_high = ph$ES_high,
    Pct = vapply(pc, `[[`, numeric(1), "estimate"),
    Pct_low = vapply(pc, function(x) x$ci[1], numeric(1)),
    Pct_high = vapply(pc, function(x) x$ci[2], numeric(1)),
    Pct_method = vapply(pc, `[[`, character(1), "method"),
    Pct_status = vapply(pc, `[[`, character(1), "status"),
    Tost_margin = if (tost) margin else NA_real_,
    Tost_low_abs = from_tost(function(x) x$bounds[1]),
    Tost_high_abs = from_tost(function(x) x$bounds[2]),
    P_tost = from_tost(function(x) x$p),
    row.names = NULL, stringsAsFactors = FALSE
  )
  out$P_tost_adj <- if (tost) stats::p.adjust(out$P_tost, method = "holm")
                    else NA_real_
  out$Equivalent <- if (tost) out$P_tost_adj < (1 - conf) else NA
  out
}

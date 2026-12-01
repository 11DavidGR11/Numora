## ---------------------------------------------------------------------------
## stats_categorical.R -- categorical and count responses (tanda 2a, N17).
## (UTF-8)
##
## Not every response of a laboratory is a measurement. A bottle grows or does
## not (a category), a plate holds 37 colonies (a count), 14 of 20 seeds
## germinate (a proportion of trials). Averaging those as if they were
## continuous gives intervals below zero, variances that grow with the mean
## and a p-value that answers the wrong question. The type of the response is
## declared in step 2 (vars$response_type):
##
##   categorical  a text column with the outcome of each unit: a table of
##                conditions × categories. Independence with Pearson's χ²
##                (Pearson, 1900; no continuity correction) while every
##                expected count is at least 5 (Cochran, 1954), and Fisher's
##                exact test otherwise (Fisher, 1922; r × c with the network
##                algorithm of Mehta & Patel, 1983, as stats::fisher.test()).
##                With two categories, each pair of conditions is described by
##                the difference of proportions with Newcombe's hybrid score
##                interval (Newcombe, 1998; Wilson, 1927), the odds ratio
##                (conditional, exact, when Fisher ran; Woolf, 1955, with χ²)
##                and the risk ratio (MOVER-Wilson; Zou & Donner, 2008),
##                which is ∞ or 0 when one condition has no event.
##   binomial     successes out of n trials per unit (or 0/1 without a column
##                of trials): glm binomial (Nelder & Wedderburn, 1972), odds
##                ratios between conditions.
##   count        counts per unit, optionally per unit of exposure (volume,
##                area, time; an offset): glm Poisson, rate ratios.
##
## Replicate units scatter more than the binomial or the Poisson allow
## (overdispersion), and ignoring it makes every p-value too small. The
## dispersion is estimated with the Pearson statistic and the model becomes
## quasi-likelihood (Wedderburn, 1974; Ver Hoef & Boveng, 2007) with
## the rule chosen by simulation (Developer/Numora/tests/simulation/tanda2a/,
## GLM_DISPERSION_RULE). The p-values are corrected within the families of
## Numora (Holm or BH, adjust_by_family()) and the intervals take the level of
## their family (family_ci_level()), as in every other analysis.
##
## Each row is one experimental unit: technical replicates cannot be averaged
## into a count (the mean of three counts is not a count), so a design whose
## rows are not units is refused with a reason (validate_categorical()).
## ---------------------------------------------------------------------------

#' The types of response a user can declare in step 2.
RESPONSE_TYPES <- c("continuous", "count", "binomial", "categorical")

#' The declared type of the responses ("continuous" when none was declared).
response_type_of <- function(v) {
  t <- v$response_type %||% "continuous"
  if (length(t) == 1 && !is.na(t) && t %in% RESPONSE_TYPES) t else "continuous"
}

#' TRUE when the responses are categorical, binomial or counts.
is_categorical_mode <- function(v) !identical(response_type_of(v), "continuous")

#' Below this expected count a cell makes the χ² approximation unreliable
#' (Cochran, 1954): Fisher's exact test answers instead.
CAT_MIN_EXPECTED <- 5

#' Monte Carlo replicates of Fisher's test when the exact r × c computation
#' does not fit in memory.
CAT_FISHER_B <- 100000L

#' Most categories a categorical response may have.
CAT_MAX_LEVELS <- 15L

#' How the dispersion of a binomial or Poisson model is handled:
#'   "floor" quasi-likelihood with the Pearson dispersion floored at 1, t and F
#'           with the residual degrees of freedom, whenever there are some;
#'   "test"  quasi-likelihood only when the Pearson test of overdispersion
#'           gives p < 0.05 (a pre-test that changes the method);
#'   "none"  the plain binomial or Poisson model.
#' Chosen by simulation (tanda2a/sim_glm.R): see the comment of glm_dispersion().
GLM_DISPERSION_RULE <- "floor"

#' Words that name the event of a two-category response, in either language.
CAT_EVENT_WORDS <- c("si", "sí", "yes", "y", "1", "true", "verdadero",
                     "positivo", "positiva", "positive", "pos", "+", "presente",
                     "present", "crecimiento", "growth", "crece", "grows",
                     "detectado", "detectada", "detected", "éxito", "exito",
                     "success", "muerto", "muerta", "dead", "germinada",
                     "germinated", "inhibido", "inhibited")

#' The category counted as the event of a two-category response: the one
#' named like an event ("sí", "positivo", "crecimiento"), otherwise the second
#' level in the order of as_ordered_factor().
cat_event_level <- function(levels, chosen = NULL) {
  levels <- as.character(levels)
  if (length(chosen) == 1 && chosen %in% levels) return(chosen)
  hit <- levels[tolower(trimws(levels)) %in% CAT_EVENT_WORDS]
  if (length(hit) == 1) return(hit)
  levels[min(2L, length(levels))]
}

#' The outcome of a categorical response: trimmed text, "" as missing.
cat_outcome <- function(x) {
  x <- trimws(as.character(x))
  x[!is.na(x) & !nzchar(x)] <- NA_character_
  x
}

## ---------------------------------------------------------------------------
## Validation
## ---------------------------------------------------------------------------

#' Whether a numeric vector holds whole numbers (within rounding).
is_whole <- function(x) {
  x <- x[!is.na(x)]
  !length(x) || all(abs(x - round(x)) < 1e-8)
}

#' Checks of a categorical, binomial or count analysis.
#'
#' @param df the rows (raw or analysed).
#' @param v the variables of step 2 (response_type, responses, group, factor2,
#'   block, trials_col, exposure_col, dose).
#' @param action the decision on the experimental unit (unit_decision()): the
#'   rows have to be units ("none", "declared", "warn").
#' @return a list of issues.
validate_categorical <- function(df, v, action = "none") {
  type <- response_type_of(v)
  out <- list()
  resp <- v$responses %||% character(0)
  if (!length(resp)) out <- c(out, list(issue("error", "val_no_response_selected")))
  if (is.null(v$group) || !nzchar(v$group %||% "")) {
    out <- c(out, list(issue("error", "val_no_group_selected")))
  }
  if (has_errors(out)) return(out)
  if (!is.null(action) && !action %in% c("none", "declared", "warn")) {
    return(list(issue("error", "val_cat_unit")))
  }
  miss <- setdiff(c(resp, v$group), names(df))
  if (length(miss)) {
    return(list(issue("error", "val_missing_columns", cols = paste(miss, collapse = ", "))))
  }
  if (v$group %in% resp) return(list(issue("error", "val_group_is_response", col = v$group)))
  if (!is.null(v$factor2) && nzchar(v$factor2 %||% "")) {
    return(list(issue("error", "val_cat_factor2", f2 = v$factor2)))
  }
  if (identical(type, "categorical") && !is.null(v$block) && nzchar(v$block %||% "")) {
    return(list(issue("error", "val_cat_block", block = v$block)))
  }
  g <- as.character(df[[v$group]])
  if (length(unique(stats::na.omit(g))) < 2) {
    return(list(issue("error", "val_group_one_level", col = v$group)))
  }
  if (isTRUE(v$dose)) out <- c(out, list(issue("info", "val_cat_dose_ignored")))
  trials <- v$trials_col
  if (identical(type, "binomial") && length(trials) && nzchar(trials)) {
    if (!trials %in% names(df)) {
      return(list(issue("error", "val_missing_columns", cols = trials)))
    }
    n <- as_numeric_response(df[[trials]])
    if (any(!is.na(n) & (n <= 0 | abs(n - round(n)) > 1e-8))) {
      out <- c(out, list(issue("error", "val_cat_bad_trials", col = trials)))
    }
  }
  expo <- v$exposure_col
  if (identical(type, "count") && length(expo) && nzchar(expo)) {
    if (!expo %in% names(df)) {
      return(list(issue("error", "val_missing_columns", cols = expo)))
    }
    e <- as_numeric_response(df[[expo]])
    if (any(!is.na(e) & e <= 0)) {
      out <- c(out, list(issue("error", "val_cat_bad_exposure", col = expo)))
    }
  }
  for (r in resp) {
    if (identical(type, "categorical")) {
      y <- cat_outcome(df[[r]])
      k <- length(unique(stats::na.omit(y)))
      if (k < 2) {
        out <- c(out, list(issue("error", "val_cat_one_category", col = r)))
      } else if (k > CAT_MAX_LEVELS) {
        out <- c(out, list(issue("error", "val_cat_many_categories", col = r, n = k,
                                 max = CAT_MAX_LEVELS)))
      }
      next
    }
    y <- as_numeric_response(df[[r]])
    txt <- !is.na(df[[r]]) & is.na(y)
    if (all(is.na(y))) {
      out <- c(out, list(issue("error", "val_response_not_numeric", col = r)))
      next
    }
    if (any(txt)) {
      out <- c(out, list(issue("warning", "val_response_text_na", col = r, n = sum(txt),
                               examples = quote_examples(utils::head(unique(as.character(df[[r]][txt])), 3)))))
    }
    if (any(y < 0, na.rm = TRUE) || !is_whole(y)) {
      out <- c(out, list(issue("error", "val_cat_not_counts", col = r)))
      next
    }
    if (identical(type, "binomial")) {
      if (length(trials) && nzchar(trials)) {
        n <- as_numeric_response(df[[trials]])
        if (any(!is.na(y) & !is.na(n) & y > n)) {
          out <- c(out, list(issue("error", "val_cat_above_trials", col = r, trials = trials)))
        }
      } else if (any(y > 1, na.rm = TRUE)) {
        out <- c(out, list(issue("error", "val_cat_need_trials", col = r)))
      }
    }
  }
  out
}

## ---------------------------------------------------------------------------
## Intervals for proportions and their comparisons
## ---------------------------------------------------------------------------

#' Wilson's score interval of a proportion x / n (Wilson, 1927); x and n may
#' be "effective" (not whole) when the dispersion widens the interval.
wilson_ci <- function(x, n, conf = 0.95) {
  if (!is.finite(n) || n <= 0) return(c(NA_real_, NA_real_))
  z <- stats::qnorm(1 - (1 - conf) / 2)
  p <- x / n
  den <- 1 + z^2 / n
  centre <- (p + z^2 / (2 * n)) / den
  half <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / den
  c(max(0, centre - half), min(1, centre + half))
}

#' Newcombe's hybrid score interval of the difference p_b - p_a (Newcombe,
#' 1998, method 10): built from the Wilson interval of each proportion.
newcombe_diff_ci <- function(xa, na, xb, nb, conf = 0.95) {
  pa <- xa / na; pb <- xb / nb
  wa <- wilson_ci(xa, na, conf); wb <- wilson_ci(xb, nb, conf)
  d <- pb - pa
  c(d - sqrt((pb - wb[1])^2 + (wa[2] - pa)^2),
    d + sqrt((wb[2] - pb)^2 + (pa - wa[1])^2))
}

#' The risk ratio p_b / p_a with the MOVER-Wilson interval (Zou & Donner,
#' 2008; recommended by Fagerland et al., 2015): the method of variance
#' estimates recovery applied to the ratio, from the Wilson interval of each
#' proportion, as Newcombe's interval of the difference does (Numora 1.2.1,
#' NB-11).
#'
#' Up to 1.2.0 it was Katz's log interval with 0.5 added to the events when
#' one group had none: 100 % against 100 % gave [1; 1], and 0/4 against 4/4
#' an interval with 1 inside next to a Fisher p of 0.029. Now, with no event
#' in the reference group (0/n) the ratio is infinite and only its lower
#' bound is finite (upper bound Inf); with none in the other group it is 0,
#' with a finite upper bound; with none in either it does not exist (NA). The
#' difference of proportions, reported next to it, has a closed interval in
#' every case.
#'
#' @return c(RR, lower, upper); upper is Inf when p_a = 0.
risk_ratio_ci <- function(xa, na, xb, nb, conf = 0.95) {
  if (!is.finite(na) || !is.finite(nb) || na <= 0 || nb <= 0 || (xa == 0 && xb == 0)) {
    return(c(NA_real_, NA_real_, NA_real_))
  }
  pa <- xa / na; pb <- xb / nb
  wa <- wilson_ci(xa, na, conf); wb <- wilson_ci(xb, nb, conf)
  # numerator p_b with (l1, u1), denominator p_a with (l2, u2)
  l1 <- wb[1]; u1 <- wb[2]; l2 <- wa[1]; u2 <- wa[2]
  ab <- pb * pa
  den_lo <- u2 * (2 * pa - u2); k_lo <- l1 * (2 * pb - l1)
  lo <- if (abs(den_lo) < 1e-12) {
    # the limit of the formula when its denominator vanishes
    if (ab > 0) k_lo / (2 * ab) else 0
  } else (ab - sqrt(max(0, ab^2 - k_lo * den_lo))) / den_lo
  den_hi <- l2 * (2 * pa - l2); k_hi <- u1 * (2 * pb - u1)
  hi <- if (den_hi <= 0) Inf else (ab + sqrt(max(0, ab^2 - k_hi * den_hi))) / den_hi
  c(if (xa == 0) Inf else pb / pa, max(0, lo), hi)
}

#' The odds ratio of b against a with Woolf's logit interval (Woolf, 1955);
#' 0.5 is added to every cell when one is empty (Haldane).
woolf_or_ci <- function(xa, na, xb, nb, conf = 0.95) {
  cells <- c(xb, nb - xb, xa, na - xa)
  if (any(cells == 0)) cells <- cells + 0.5
  or <- (cells[1] * cells[4]) / (cells[2] * cells[3])
  se <- sqrt(sum(1 / cells))
  z <- stats::qnorm(1 - (1 - conf) / 2)
  c(or, or * exp(-z * se), or * exp(z * se))
}

#' Fisher's exact test of a table (Monte Carlo when the exact r × c
#' computation does not fit).
cat_fisher <- function(tab, seed = 1234, conf = 0.95) {
  r <- tryCatch({
    f <- stats::fisher.test(tab, workspace = 2e7, conf.level = conf)
    list(p = f$p.value, method = "fisher", or = unname(f$estimate %||% NA_real_),
         or_ci = as.numeric(f$conf.int %||% c(NA_real_, NA_real_)))
  }, error = function(e) NULL)
  if (!is.null(r)) return(r)
  old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv())
  on.exit(if (!is.null(old)) assign(".Random.seed", old, envir = globalenv()), add = TRUE)
  set.seed(seed)
  f <- stats::fisher.test(tab, simulate.p.value = TRUE, B = CAT_FISHER_B)
  list(p = f$p.value, method = "fisher_mc", or = NA_real_, or_ci = c(NA_real_, NA_real_))
}

#' Independence of the rows and columns of a table: Pearson's χ² without
#' continuity correction while every expected count is at least
#' CAT_MIN_EXPECTED, Fisher's exact test otherwise; Cramér's V as the size.
cat_independence <- function(tab, seed = 1234, conf = 0.95) {
  tab <- tab[rowSums(tab) > 0, colSums(tab) > 0, drop = FALSE]
  if (nrow(tab) < 2 || ncol(tab) < 2) return(NULL)
  N <- sum(tab)
  E <- outer(rowSums(tab), colSums(tab)) / N
  chi <- sum((tab - E)^2 / E)
  df <- (nrow(tab) - 1) * (ncol(tab) - 1)
  p_chi <- stats::pchisq(chi, df, lower.tail = FALSE)
  min_e <- min(E)
  small <- min_e < CAT_MIN_EXPECTED
  fi <- if (small) cat_fisher(tab, seed, conf) else NULL
  list(test = if (small) fi$method else "chisq", stat = chi, df = df,
       p_chisq = p_chi, p_fisher = fi$p %||% NA_real_,
       p = if (small) fi$p else p_chi, min_expected = min_e,
       n_small = sum(E < CAT_MIN_EXPECTED), n_cells = length(E),
       cramer_v = sqrt(chi / (N * (min(dim(tab)) - 1))), N = N,
       or = fi$or %||% NA_real_, or_ci = fi$or_ci %||% c(NA_real_, NA_real_))
}

## ---------------------------------------------------------------------------
## Conditions and their pairs
## ---------------------------------------------------------------------------

#' The levels of the factor, the reference first, and the pairs to compare
#' ("all" pairs or each condition against the reference); `b - a` reads
#' condition minus reference.
cat_design <- function(g, reference = NULL, comparisons = "all") {
  lv <- levels(droplevels(as_ordered_factor(g)))
  ref <- if (!is.null(reference) && reference %in% lv) reference else default_reference(lv)$level
  lv <- c(ref, setdiff(lv, ref))
  pairs <- if (identical(comparisons, "control")) {
    data.frame(a = ref, b = setdiff(lv, ref), stringsAsFactors = FALSE)
  } else {
    cb <- utils::combn(seq_along(lv), 2)
    data.frame(a = lv[cb[1, ]], b = lv[cb[2, ]], stringsAsFactors = FALSE)
  }
  list(levels = lv, reference = ref, pairs = pairs)
}

## ---------------------------------------------------------------------------
## Categorical outcomes: tables
## ---------------------------------------------------------------------------

#' One categorical response: the table, the test of independence, the
#' proportions of each condition and the comparisons of each pair.
cat_table_response <- function(y, g, design, event = NULL, seed = 1234) {
  ok <- !is.na(y) & !is.na(g) & g %in% design$levels
  y <- y[ok]; g <- factor(g[ok], levels = design$levels)
  g <- droplevels(g)
  cats <- levels(as_ordered_factor(y))
  tab <- table(g, factor(y, levels = cats))
  binary <- length(cats) == 2
  ev <- if (binary) cat_event_level(cats, event) else NA_character_
  ind <- cat_independence(tab, seed)
  desc <- do.call(rbind, lapply(rownames(tab), function(l) {
    n <- sum(tab[l, ])
    if (binary) {
      x <- tab[l, ev]; ci <- wilson_ci(x, n, 0.95)
      data.frame(Group = l, Category = ev, n = n, Count = x, Prop = x / n,
                 Low = ci[1], High = ci[2], stringsAsFactors = FALSE)
    } else {
      data.frame(Group = l, Category = cats, n = n, Count = as.integer(tab[l, ]),
                 Prop = as.numeric(tab[l, ]) / n, Low = NA_real_, High = NA_real_,
                 stringsAsFactors = FALSE)
    }
  }))
  list(tab = tab, binary = binary, event = ev, categories = cats, global = ind,
       desc = desc)
}

#' One pair of conditions of a categorical response, at the level `conf`.
cat_table_pair <- function(tab, a, b, binary, event, conf = 0.95, seed = 1234) {
  if (!all(c(a, b) %in% rownames(tab))) return(NULL)
  sub <- tab[c(a, b), , drop = FALSE]
  ind <- cat_independence(sub, seed, conf)
  na <- sum(tab[a, ]); nb <- sum(tab[b, ])
  # both conditions in one single category: nothing to tell them apart, and
  # Fisher's p is 1 (the pair still counts in the m of its family)
  same <- is.null(ind) && na > 0 && nb > 0 && sum(colSums(sub) > 0) == 1
  base <- list(n_a = na, n_b = nb, Test = ind$test %||% if (same) "fisher" else NA_character_,
               P_value = ind$p %||% if (same) 1 else NA_real_,
               Min_expected = ind$min_expected %||% NA_real_)
  if (!binary) {
    return(c(base, list(Measure = "cramer_v", Estimate = ind$cramer_v %||% NA_real_,
                        CI_low = NA_real_, CI_high = NA_real_,
                        OR = NA_real_, OR_low = NA_real_, OR_high = NA_real_,
                        RR = NA_real_, RR_low = NA_real_, RR_high = NA_real_)))
  }
  xa <- tab[a, event]; xb <- tab[b, event]
  dci <- newcombe_diff_ci(xa, na, xb, nb, conf)
  or <- if (identical(ind$test, "fisher")) {
    # the conditional estimate and exact interval of fisher.test(), rows b, a
    f <- stats::fisher.test(matrix(c(xb, nb - xb, xa, na - xa), 2, byrow = TRUE),
                            conf.level = conf)
    c(unname(f$estimate), f$conf.int)
  } else woolf_or_ci(xa, na, xb, nb, conf)
  rr <- risk_ratio_ci(xa, na, xb, nb, conf)
  c(base, list(Measure = "diff", Estimate = xb / nb - xa / na,
               CI_low = dci[1], CI_high = dci[2],
               OR = or[1], OR_low = or[2], OR_high = or[3],
               RR = rr[1], RR_low = rr[2], RR_high = rr[3]))
}

## ---------------------------------------------------------------------------
## Binomial and Poisson models
## ---------------------------------------------------------------------------

#' The dispersion of a fitted binomial or Poisson model and what is done
#' with it (GLM_DISPERSION_RULE).
#'
#' Simulation (tanda2a/sim_glm.R, 3000 replicates per scenario, three
#' conditions with 3, 4 or 6 units each; Monte Carlo error 0.004): with units
#' that vary like a beta-binomial (intra-class correlation 0.05 or 0.2) or a
#' negative binomial (size 20 or 5), the plain model ("none") rejected a true
#' null 13-55 % of the time and its 95 % intervals covered 61-88 %; deciding
#' by the Pearson pre-test ("test") still gave up to 15 % (and coverage down
#' to 90 %), because with few units the pre-test misses moderate
#' overdispersion. Flooring the Pearson dispersion at 1 and using F and t with
#' the residual degrees of freedom ("floor") kept the global error at
#' 0.004-0.055, the FWER of the pairs (Holm) at or below 0.035 and the
#' coverage at 0.948-0.991 in all 18 scenarios. Its price: it is conservative
#' when the data really are binomial or Poisson with 3-4 units per condition
#' (global error 0.004-0.017).
#'
#' @return list(phi, phi_hat, p_disp, quasi, df).
glm_dispersion <- function(fit, rule = GLM_DISPERSION_RULE) {
  dfr <- fit$df.residual
  pear <- sum(stats::residuals(fit, type = "pearson")^2)
  phi_hat <- if (dfr > 0) pear / dfr else NA_real_
  p_disp <- if (dfr > 0) stats::pchisq(pear, dfr, lower.tail = FALSE) else NA_real_
  quasi <- dfr > 0 && switch(rule, floor = TRUE, test = isTRUE(p_disp < 0.05), FALSE)
  phi <- if (!quasi) 1 else if (identical(rule, "floor")) max(1, phi_hat) else phi_hat
  list(phi = phi, phi_hat = phi_hat, p_disp = p_disp, quasi = quasi, df = dfr)
}

#' One binomial or Poisson response: the model of the conditions (plus the
#' block, when there is one), its dispersion and the test of the conditions.
glm_response <- function(y, g, levels, family = c("binomial", "poisson"),
                         trials = NULL, exposure = NULL, block = NULL,
                         rule = GLM_DISPERSION_RULE) {
  family <- match.arg(family)
  d <- data.frame(y = y, g = factor(g, levels = levels))
  d$n <- if (is.null(trials)) 1 else trials
  d$e <- if (is.null(exposure)) 1 else exposure
  d$b <- if (is.null(block)) "1" else as.character(block)
  d <- d[stats::complete.cases(d), , drop = FALSE]
  d$g <- droplevels(d$g)
  if (nlevels(d$g) < 2) return(NULL)
  has_block <- length(unique(d$b)) >= 2
  d$b <- factor(d$b)
  rhs <- if (has_block) "g + b" else "g"
  fam <- if (family == "binomial") stats::binomial() else stats::poisson()
  lhs <- if (family == "binomial") "cbind(y, n - y)" else "y"
  off <- if (family == "poisson") " + offset(log(e))" else ""
  fit_of <- function(r, data) suppressWarnings(stats::glm(
    stats::as.formula(paste(lhs, "~", r, off)), family = fam, data = data))
  fit <- fit_of(rhs, d)
  fit0 <- fit_of(if (has_block) "b" else "1", d)
  disp <- glm_dispersion(fit, rule)
  dev <- max(0, stats::deviance(fit0) - stats::deviance(fit))
  df1 <- fit0$df.residual - fit$df.residual
  if (disp$quasi) {
    stat <- dev / df1 / disp$phi
    p <- stats::pf(stat, df1, disp$df, lower.tail = FALSE)
    test <- "f"
  } else {
    stat <- dev
    p <- stats::pchisq(stat, df1, lower.tail = FALSE)
    test <- "lr"
  }
  tot <- tapply(d$y, d$g, sum); tn <- tapply(if (family == "binomial") d$n else d$e, d$g, sum)
  sep <- names(tot)[tot == 0 | (family == "binomial" & tot == tn)]
  list(fit = fit, data = d, family = family, has_block = has_block, rhs = rhs,
       lhs = lhs, off = off, fam = fam, disp = disp,
       global = list(test = test, stat = stat, df1 = df1, df2 = disp$df, p = p,
                     deviance = dev),
       separated = sep, levels = levels(d$g))
}

#' One pair of conditions of a binomial or Poisson model: the ratio b / a
#' (odds ratio or rate ratio) with its Wald interval at `conf` (t with the
#' residual degrees of freedom under quasi-likelihood). When a condition of the
#' pair has no events (or only events) the coefficient runs away and the Wald
#' test says nothing: the p-value then comes from the likelihood ratio of the
#' model with the two conditions merged, and the interval is left open.
glm_pair <- function(gr, a, b, conf = 0.95) {
  na_out <- list(Estimate = NA_real_, CI_low = NA_real_, CI_high = NA_real_,
                 P_value = NA_real_, Test = NA_character_, Status = "missing")
  if (is.null(gr) || !all(c(a, b) %in% gr$levels)) return(na_out)
  fit <- gr$fit; phi <- gr$disp$phi; quasi <- gr$disp$quasi; dfr <- gr$disp$df
  if (any(c(a, b) %in% gr$separated)) {
    d2 <- gr$data
    m <- as.character(d2$g); m[m %in% c(a, b)] <- paste(a, b, sep = "\u001f")
    d2$g <- factor(m)
    # two conditions only: merged, the model has no conditions left
    rhs2 <- if (nlevels(d2$g) < 2) (if (gr$has_block) "b" else "1") else gr$rhs
    fit2 <- suppressWarnings(stats::glm(
      stats::as.formula(paste(gr$lhs, "~", rhs2, gr$off)), family = gr$fam, data = d2))
    dev <- max(0, stats::deviance(fit2) - stats::deviance(fit))
    p <- if (quasi) stats::pf(dev / phi, 1, dfr, lower.tail = FALSE) else
      stats::pchisq(dev, 1, lower.tail = FALSE)
    return(list(Estimate = NA_real_, CI_low = NA_real_, CI_high = NA_real_,
                P_value = p, Test = if (quasi) "f" else "lr", Status = "separated"))
  }
  cf <- stats::coef(fit)
  V <- stats::vcov(fit) / summary(fit)$dispersion * phi
  nm <- function(l) paste0("g", l)
  k <- stats::setNames(numeric(length(cf)), names(cf))
  if (nm(b) %in% names(k)) k[nm(b)] <- 1
  if (nm(a) %in% names(k)) k[nm(a)] <- -1
  ok <- !is.na(cf)
  est <- sum(k[ok] * cf[ok])
  se <- sqrt(drop(t(k[ok]) %*% V[ok, ok, drop = FALSE] %*% k[ok]))
  if (!is.finite(se) || se <= 0) return(na_out)
  q <- if (quasi) stats::qt(1 - (1 - conf) / 2, dfr) else stats::qnorm(1 - (1 - conf) / 2)
  stat <- est / se
  p <- if (quasi) 2 * stats::pt(-abs(stat), dfr) else 2 * stats::pnorm(-abs(stat))
  list(Estimate = exp(est), CI_low = exp(est - q * se), CI_high = exp(est + q * se),
       P_value = p, Test = if (quasi) "t" else "z", Status = "ok")
}

#' Exact Poisson interval of a count x (Garwood, by the χ² quantiles).
poisson_ci <- function(x, conf = 0.95) {
  a <- 1 - conf
  c(if (x <= 0) 0 else stats::qchisq(a / 2, 2 * x) / 2,
    stats::qchisq(1 - a / 2, 2 * x + 2) / 2)
}

#' What each condition holds under a binomial or Poisson model: its units,
#' events and trials (or exposure), the pooled proportion or rate and a 95 %
#' interval widened by the dispersion (Wilson or Garwood on the effective
#' counts x / phi).
glm_desc <- function(gr) {
  d <- gr$data; phi <- gr$disp$phi
  do.call(rbind, lapply(gr$levels, function(l) {
    x <- d[d$g == l, , drop = FALSE]
    s <- sum(x$y)
    if (gr$family == "binomial") {
      n <- sum(x$n); ci <- wilson_ci(s / phi, n / phi, 0.95)
      data.frame(Group = l, Units = nrow(x), Events = s, Total = n, Rate = s / n,
                 Low = ci[1], High = ci[2], stringsAsFactors = FALSE)
    } else {
      e <- sum(x$e); ci <- poisson_ci(s / phi, 0.95) * phi / e
      data.frame(Group = l, Units = nrow(x), Events = s, Total = e, Rate = s / e,
                 Low = ci[1], High = ci[2], stringsAsFactors = FALSE)
    }
  }))
}

## ---------------------------------------------------------------------------
## Every response
## ---------------------------------------------------------------------------

#' Categorical, binomial or count responses, compared between the conditions
#' of one factor.
#'
#' @param data one row per experimental unit.
#' @param type "categorical", "binomial" or "count".
#' @param trials,exposure the columns of trials (binomial) and of exposure
#'   (count), or NULL.
#' @param block an optional block (binomial and count only), an additive term.
#' @param event the category counted as the event of two-category responses
#'   (NULL: cat_event_level()).
#' @param rule how the dispersion is handled (GLM_DISPERSION_RULE).
#' @return list(kind = "categorical", type, global, desc, contrasts, ...).
categorical_analysis <- function(data, responses, group, type = "categorical",
                                 trials = NULL, exposure = NULL, block = NULL,
                                 alpha = 0.05, roles = NULL,
                                 adjust = c(confirmatory = "holm", exploratory = "BH"),
                                 comparisons = "all", reference = NULL,
                                 seed = 1234, event = NULL,
                                 rule = GLM_DISPERSION_RULE) {
  des <- cat_design(data[[group]], reference, comparisons)
  role_of <- stats::setNames(rep("primary", length(responses)), responses)
  if (length(roles)) {
    hit <- intersect(names(roles), responses)
    role_of[hit] <- roles[hit]
  }
  g <- as.character(data[[group]])
  num <- function(col) if (length(col) && nzchar(col) && col %in% names(data)) as_numeric_response(data[[col]])
  ntr <- num(trials); expo <- num(exposure)
  blk <- if (length(block) && nzchar(block) && block %in% names(data)) data[[block]]
  glob <- list(); desc <- list(); store <- list(); tables <- list(); events <- c()
  for (r in responses) {
    if (identical(type, "categorical")) {
      cr <- cat_table_response(cat_outcome(data[[r]]), g, des, event, seed)
      store[[r]] <- cr; tables[[r]] <- cr$tab
      events[r] <- cr$event
      gi <- cr$global
      glob[[r]] <- data.frame(
        Parameter = r, Model = if (cr$binary) "table_2" else "table_k",
        Test = gi$test %||% NA_character_, Statistic = gi$stat %||% NA_real_,
        df1 = gi$df %||% NA_real_, df2 = NA_real_, P_value = gi$p %||% NA_real_,
        P_chisq = gi$p_chisq %||% NA_real_, P_fisher = gi$p_fisher %||% NA_real_,
        Min_expected = gi$min_expected %||% NA_real_,
        N_small = gi$n_small %||% NA_integer_, N_cells = gi$n_cells %||% NA_integer_,
        Effect = gi$cramer_v %||% NA_real_, N = gi$N %||% 0,
        Dispersion = NA_real_, Dispersion_p = NA_real_, Quasi = NA,
        Event = cr$event, Family = unname(role_of[r]), stringsAsFactors = FALSE)
      desc[[r]] <- cbind(Parameter = r, cr$desc, stringsAsFactors = FALSE)
    } else {
      y <- as_numeric_response(data[[r]])
      fam <- if (identical(type, "binomial")) "binomial" else "poisson"
      gr <- glm_response(y, g, des$levels, fam, trials = ntr, exposure = expo,
                         block = blk, rule = rule)
      store[[r]] <- gr
      gl <- gr$global
      glob[[r]] <- data.frame(
        Parameter = r, Model = paste0(if (isTRUE(gr$disp$quasi)) "quasi", fam),
        Test = gl$test %||% NA_character_, Statistic = gl$stat %||% NA_real_,
        df1 = gl$df1 %||% NA_real_, df2 = if (isTRUE(gr$disp$quasi)) gl$df2 else NA_real_,
        P_value = gl$p %||% NA_real_, P_chisq = NA_real_, P_fisher = NA_real_,
        Min_expected = NA_real_, N_small = NA_integer_, N_cells = NA_integer_,
        Effect = NA_real_, N = if (is.null(gr)) 0 else nrow(gr$data),
        Dispersion = gr$disp$phi_hat %||% NA_real_,
        Dispersion_p = gr$disp$p_disp %||% NA_real_, Quasi = isTRUE(gr$disp$quasi),
        Event = NA_character_, Family = unname(role_of[r]), stringsAsFactors = FALSE)
      if (!is.null(gr)) desc[[r]] <- cbind(Parameter = r, glm_desc(gr), stringsAsFactors = FALSE)
    }
  }
  gt <- do.call(rbind, glob)
  adj <- adjust_by_family(gt$P_value, gt$Family, adjust)
  gt$P_adj <- adj$p_adj; gt$P_adjust_method <- adj$method; gt$m <- adj$m
  rownames(gt) <- NULL

  ## the pairs of conditions, corrected within the family across responses
  one_pair <- function(r, a, b, conf) {
    s <- store[[r]]
    if (identical(type, "categorical")) {
      cat_table_pair(s$tab, a, b, s$binary, s$event, conf, seed)
    } else {
      out <- glm_pair(s, a, b, conf)
      d <- s$data
      c(out, list(n_a = sum(d$g == a), n_b = sum(d$g == b),
                  Measure = if (identical(type, "binomial")) "or" else "rr",
                  Min_expected = NA_real_, OR = NA_real_, OR_low = NA_real_,
                  OR_high = NA_real_, RR = NA_real_, RR_low = NA_real_, RR_high = NA_real_))
    }
  }
  rows <- list()
  for (r in responses) for (j in seq_len(nrow(des$pairs))) {
    a <- des$pairs$a[j]; b <- des$pairs$b[j]
    x <- one_pair(r, a, b, 1 - alpha)
    if (is.null(x)) next
    rows[[length(rows) + 1]] <- data.frame(
      Parameter = r, Contrast = paste(b, "−", a), Group_a = a, Group_b = b,
      n_a = x$n_a, n_b = x$n_b, Measure = x$Measure, Estimate = x$Estimate,
      CI_low = x$CI_low, CI_high = x$CI_high, P_value = x$P_value,
      Test = x$Test %||% NA_character_, Status = x$Status %||% "ok",
      Min_expected = x$Min_expected %||% NA_real_,
      OR = x$OR, OR_low = x$OR_low, OR_high = x$OR_high,
      RR = x$RR, RR_low = x$RR_low, RR_high = x$RR_high,
      Family = unname(role_of[r]), stringsAsFactors = FALSE)
  }
  ct <- if (length(rows)) do.call(rbind, rows)
  if (!is.null(ct)) {
    adj <- adjust_by_family(ct$P_value, ct$Family, adjust)
    ct$P_adj <- adj$p_adj; ct$P_adjust_method <- adj$method; ct$m <- adj$m
    ct$Conf_level <- 1 - alpha; ct$CI_type <- NA_character_
    for (fam in unique(ct$Family)) {
      i <- which(ct$Family == fam & !is.na(ct$P_value))
      if (!length(i)) next
      lvl <- family_ci_level(alpha, ct$P_adjust_method[i[1]], ct$m[i[1]],
                             sum(ct$P_adj[i] < alpha))
      ct$Conf_level[i] <- lvl$conf; ct$CI_type[i] <- lvl$type
      if (is.na(lvl$type)) next
      for (k in i) {
        x <- one_pair(ct$Parameter[k], ct$Group_a[k], ct$Group_b[k], lvl$conf)
        for (col in c("CI_low", "CI_high", "OR_low", "OR_high", "RR_low", "RR_high")) {
          ct[[col]][k] <- x[[col]]
        }
      }
    }
    rownames(ct) <- NULL
  }
  bind <- function(x) { x <- do.call(rbind, x); if (!is.null(x)) rownames(x) <- NULL; x }
  list(kind = "categorical", type = type, responses = responses, group = group,
       trials = trials, exposure = exposure, block = block,
       levels = des$levels, reference = des$reference, comparisons = comparisons,
       alpha = alpha, roles = role_of, rule = rule, global = gt, desc = bind(desc),
       contrasts = ct, tables = tables, events = events)
}

#' What travels with categorical results: Fisher in place of χ² (small
#' expected counts), overdispersion and the quasi-likelihood, no replicate
#' units to estimate it, and conditions without events.
categorical_issues <- function(cx) {
  if (is.null(cx)) return(list())
  out <- list()
  g <- cx$global
  for (i in seq_len(nrow(g))) {
    x <- g[i, ]
    if (identical(cx$type, "categorical")) {
      if (isTRUE(x$Test %in% c("fisher", "fisher_mc"))) {
        out <- c(out, list(issue("warning", "val_cat_fisher", var = x$Parameter,
                                 n = x$N_small, cells = x$N_cells,
                                 min = format(round(x$Min_expected, 2)))))
      }
      if (identical(x$Test, "fisher_mc")) {
        out <- c(out, list(issue("info", "val_cat_fisher_mc", var = x$Parameter,
                                 b = CAT_FISHER_B)))
      }
      next
    }
    if (is.na(x$Dispersion)) {
      out <- c(out, list(issue("warning", "val_cat_no_dispersion", var = x$Parameter)))
    } else if (isTRUE(x$Dispersion_p < 0.05)) {
      out <- c(out, list(issue("info", "val_cat_overdispersed", var = x$Parameter,
                               phi = format(signif(x$Dispersion, 3)))))
    }
  }
  ct <- cx$contrasts
  # a risk ratio of ∞ or 0 (no event in one condition, NB-11): its interval
  # has a single finite bound; the difference of proportions is closed
  open_rr <- if (!is.null(ct)) {
    ct[ct$Measure %in% "diff" & !is.na(ct$RR) & (is.infinite(ct$RR) | ct$RR == 0), ,
       drop = FALSE]
  }
  if (!is.null(open_rr) && nrow(open_rr)) {
    out <- c(out, list(issue("info", "val_cat_rr_open",
                             pairs = paste(unique(paste0(open_rr$Parameter, ": ",
                                                         open_rr$Contrast)),
                                           collapse = "; "))))
  }
  sep <- if (!is.null(ct)) ct[ct$Status == "separated", , drop = FALSE]
  if (!is.null(sep) && nrow(sep)) {
    out <- c(out, list(issue("info", "val_cat_separated",
                             pairs = paste(unique(sep$Contrast), collapse = "; "))))
  }
  out
}

## ---------------------------------------------------------------------------
## Sources (references.R). DOIs checked against Crossref on 02-10-2026.
## ---------------------------------------------------------------------------
register_refs(
  pearson1900 = list(apa = "Pearson, K. (1900). On the criterion that a given system of deviations from the probable in the case of a correlated system of variables is such that it can be reasonably supposed to have arisen from random sampling. The London, Edinburgh, and Dublin Philosophical Magazine and Journal of Science, 50(302), 157–175.",
                     doi = "10.1080/14786440009463897"),
  cochran1954 = list(apa = "Cochran, W. G. (1954). Some methods for strengthening the common χ² tests. Biometrics, 10(4), 417–451.",
                     doi = "10.2307/3001616"),
  fisher1922 = list(apa = "Fisher, R. A. (1922). On the interpretation of χ² from contingency tables, and the calculation of P. Journal of the Royal Statistical Society, 85(1), 87–94.",
                    doi = "10.2307/2340521"),
  mehta1983 = list(apa = "Mehta, C. R., & Patel, N. R. (1983). A network algorithm for performing Fisher's exact test in r × c contingency tables. Journal of the American Statistical Association, 78(382), 427–434.",
                   doi = "10.1080/01621459.1983.10477989"),
  wilson1927 = list(apa = "Wilson, E. B. (1927). Probable inference, the law of succession, and statistical inference. Journal of the American Statistical Association, 22(158), 209–212.",
                    doi = "10.1080/01621459.1927.10502953"),
  newcombe1998 = list(apa = "Newcombe, R. G. (1998). Interval estimation for the difference between independent proportions: Comparison of eleven methods. Statistics in Medicine, 17(8), 873–890.",
                      doi = "10.1002/(SICI)1097-0258(19980430)17:8<873::AID-SIM779>3.0.CO;2-I"),
  woolf1955 = list(apa = "Woolf, B. (1955). On estimating the relation between blood group and disease. Annals of Human Genetics, 19(4), 251–253.",
                   doi = "10.1111/j.1469-1809.1955.tb01348.x"),
  zou2008 = list(apa = "Zou, G. Y., & Donner, A. (2008). Construction of confidence limits about effect measures: A general approach. Statistics in Medicine, 27(10), 1693–1702.",
                 doi = "10.1002/sim.3095"),
  fagerland2015 = list(apa = "Fagerland, M. W., Lydersen, S., & Laake, P. (2015). Recommended confidence intervals for two independent binomial proportions. Statistical Methods in Medical Research, 24(2), 224–254.",
                       doi = "10.1177/0962280211415469"),
  nelder1972 = list(apa = "Nelder, J. A., & Wedderburn, R. W. M. (1972). Generalized linear models. Journal of the Royal Statistical Society. Series A (General), 135(3), 370–384.",
                    doi = "10.2307/2344614"),
  wedderburn1974 = list(apa = "Wedderburn, R. W. M. (1974). Quasi-likelihood functions, generalized linear models, and the Gauss–Newton method. Biometrika, 61(3), 439–447.",
                        doi = "10.1093/biomet/61.3.439"),
  verhoef2007 = list(apa = "Ver Hoef, J. M., & Boveng, P. L. (2007). Quasi-Poisson vs. negative binomial regression: How should we model overdispersed count data? Ecology, 88(11), 2766–2772.",
                     doi = "10.1890/07-0043.1"),
  warton2011 = list(apa = "Warton, D. I., & Hui, F. K. C. (2011). The arcsine is asinine: The analysis of proportions in ecology. Ecology, 92(1), 3–10.",
                    doi = "10.1890/10-0340.1")
)

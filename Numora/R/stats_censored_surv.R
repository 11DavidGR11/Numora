## ---------------------------------------------------------------------------
## stats_censored_surv.R -- values below one or several detection limits,
## with the methods of survival analysis (Numora tanda 3, to-do N20).
## (UTF-8)
##
## Until now a censored value ("<0,5", "< LD", "n.d.") could be declared
## missing, or ranked as a tie below every measured value when the whole
## column had ONE limit (stats_censored.R). With different limits (two
## laboratories, two dilutions) the column stayed blocked.
##
## Here the censored values keep what is known about them -- "below this
## limit" -- and nothing else (Helsel, 2012):
##
##   * The distribution of each group is estimated without substituting any
##     value. With one limit, Kaplan-Meier on the flipped scale (a value below
##     a limit is a right-censored "time" once every value is subtracted from a
##     constant; Kaplan & Meier, 1958). With different limits, the
##     nonparametric maximum-likelihood estimator of Turnbull (1976) with
##     interval censoring (survival::survfit with Surv(type = "interval2"):
##     a censored value is the interval (-Inf, LD), a measured one is exact).
##     For data censored only from the left (the only kind Numora reads) the
##     Turnbull estimator has a closed form, which is the flipped Kaplan-Meier:
##     that closed form gives the numbers, and the EM of survfit is run as a
##     check (column Check; it stops at a tolerance of about 1e-4, which
##     could move a percentile that falls exactly on a step).
##   * From that distribution: the median and the quartiles (unknown, and
##     reported as "below the smallest measured value", when the censored
##     values reach that percentile) and the Kaplan-Meier mean with Helsel's
##     convention (the probability left below the smallest measured value is
##     placed on it, so the mean is an upper bound when the smallest value is
##     censored) and its standard error (the formula of NADA::cenfit).
##   * The groups are compared with the Peto-Peto test (generalised Wilcoxon;
##     Peto & Peto, 1972; Harrington & Fleming, 1982, rho = 1) on the flipped
##     scale (survival::survdiff), as Helsel (2012, ch. 9) and NADA::cendiff
##     do: the global test with k - 1 df and every pair (or each group against
##     the reference) with Holm within the response. The global p-values are
##     corrected within each family of responses, like those of the one-way
##     comparison.
##
## Nothing is computed from a substituted value. A value censored from above
## (">"), a mixture of written and unwritten limits, or a column without any
## measured value is an error, said in words. With unwritten limits ("< LD",
## "n.d." everywhere) the limit is taken as common and below the smallest
## measured value, as the rank method does, and a warning says so.
##
## The column is then left out of the comparison of means/trimmed means/ranks
## of the other responses: its results are their own section. The old method
## (tie below one limit, stats_censored.R) is still there, unchanged, so a
## saved analysis that used it gives the same numbers as before.
##
## Checked against NADA (cenfit, cendiff) in
## Developer/Numora/tests/testthat/test-censura-supervivencia.R, and calibrated by
## simulation in Developer/Numora/tests/simulation/tanda3/.
## ---------------------------------------------------------------------------

#' Fewest values per group the comparison needs.
CENS_SURV_MIN_N <- 2L

#' The response columns analysed with the survival methods: those the user
#' chose, among the responses, and not declared missing.
censored_surv_cols <- function(vars) {
  setdiff(intersect(vars$censored_surv %||% character(0),
                    vars$responses %||% character(0)),
          vars$censored_na %||% character(0))
}

#' Read a column as values and censoring indicators.
#'
#' @param x the column as read (text cells included).
#' @return list(ok, reason (NA or "no_detected", "above", "mixed", "comma",
#'   "text"), value (the measured value, or the limit of a censored cell),
#'   cens (TRUE for a censored cell), keep (cells that are values or
#'   censored; the missing ones are FALSE), n (censored cells), lds (the
#'   distinct limits), nold (TRUE when the limit was not written)).
censored_surv_parse <- function(x) {
  k <- cell_kinds(x)
  s <- trimws(as.character(x))
  n <- length(s)
  out <- list(ok = FALSE, reason = NA_character_, value = rep(NA_real_, n),
              cens = rep(FALSE, n), keep = rep(FALSE, n),
              n = sum(k == "censored"), lds = numeric(0), nold = FALSE)
  if (any(k == "comma")) { out$reason <- "comma"; return(out) }
  num <- as_numeric_response(x)
  det <- k == "number" & is.finite(num)
  if (!any(det)) { out$reason <- "no_detected"; return(out) }
  out$value[det] <- num[det]
  idx <- which(k == "censored")
  if (length(idx)) {
    cs <- s[idx]
    if (any(grepl("^(>|≥)", cs))) { out$reason <- "above"; return(out) }
    below <- grepl("^(<|≤)", cs)
    body <- sub("^(<|≤)\\s*", "", cs)
    lim <- rep(NA_real_, length(cs))
    lim[below] <- suppressWarnings(as.numeric(gsub(",", ".", body[below],
                                                   fixed = TRUE)))
    known <- !is.na(lim)
    if (any(known) && any(!known)) { out$reason <- "mixed"; return(out) }
    if (!any(known)) {
      # one unwritten limit, taken as common and below every measured value
      lim[] <- min(num[det])
      out$nold <- TRUE
    }
    out$value[idx] <- lim
    out$cens[idx] <- TRUE
  }
  out$keep <- det | k == "censored"
  out$lds <- sort(unique(out$value[out$cens]))
  out$ok <- TRUE
  out
}

#' The issues of the columns analysed with the survival methods: whether
#' their values can be read, and what was assumed.
censored_surv_issues <- function(df, cols, group = NULL) {
  out <- list()
  for (col in intersect(cols %||% character(0), names(df))) {
    p <- censored_surv_parse(df[[col]])
    if (!p$ok) {
      out <- c(out, list(issue("error", paste0("val_censored_surv_", p$reason),
                               col = col, n = p$n)))
      next
    }
    out <- c(out, list(
      if (p$nold) issue("warning", "val_censored_surv_nold", col = col, n = p$n)
      else if (length(p$lds) > 1) {
        issue("info", "val_censored_surv_turnbull", col = col, n = p$n,
              lds = p$lds)
      } else if (p$n > 0) {
        issue("info", "val_censored_surv_km", col = col, n = p$n,
              ld = p$lds[1])
      },
      # RF-33 of the review of 13-11-2026: NADA's convention, kept, and said
      if (any(p$value[p$keep & !p$cens] < 0)) {
        issue("warning", "val_censored_surv_negative", col = col)
      }))
    if (!is.null(group) && group %in% names(df)) {
      g <- as.character(df[[group]])
      ok <- p$keep & !is.na(g)
      ng <- table(g[ok])
      if (sum(ng >= CENS_SURV_MIN_N) < 2) {
        out <- c(out, list(issue("error", "val_censored_surv_groups", col = col,
                                 n = CENS_SURV_MIN_N)))
      }
    }
  }
  Filter(Negate(is.null), out)
}

#' The designs in which the survival methods can run: independent groups,
#' one value per unit, no second-factor model, no dose, blocks, pairs or
#' curves (they all read the values).
#'
#' @param kind what the analysis would be: "oneway", "twoway", "dose",
#'   "block", "paired", "curves", "single_unit" or "aggregate".
censored_surv_context_issues <- function(cols, kind = "oneway") {
  cols <- cols %||% character(0)
  if (!length(cols)) return(list())
  bad <- setdiff(kind, "oneway")
  if (!length(bad)) return(list())
  lapply(bad, function(b) {
    issue("error", paste0("val_censored_surv_ctx_", b),
          cols = paste(cols, collapse = ", "))
  })
}

#' What kind of analysis a selection would run, for the context check.
censored_surv_kind <- function(vars, action, modules = character(0), data = NULL) {
  out <- character(0)
  if (action %in% c("paired", "curves", "single_unit", "aggregate")) out <- c(out, action)
  if (isTRUE(vars$dose)) out <- c(out, "dose")
  if (!is.null(vars$block) && !is.null(data) && vars$block %in% names(data) &&
      length(unique(stats::na.omit(as.character(data[[vars$block]])))) >= 2) {
    out <- c(out, "block")
  }
  if ("twoway" %in% modules && !is.null(vars$factor2)) out <- c(out, "twoway")
  if (!length(out)) "oneway" else out
}

## ---------------------------------------------------------------------------
## The distribution of one group
## ---------------------------------------------------------------------------

#' Kaplan-Meier on the flipped scale: the survfit object, with its times put
#' back on the original scale (decreasing), as NADA::cenfit does.
cens_km_fit <- function(value, cens) {
  ff <- max(value) + diff(range(value)) / 2 + 1
  sf <- survival::survfit(survival::Surv(ff - value, !cens) ~ 1,
                          conf.type = "plain")
  sf$flip_time <- sf$time
  sf$flip_factor <- ff
  sf$time <- ff - sf$time
  sf
}

#' The Kaplan-Meier mean with Helsel's convention and its standard error,
#' as NADA:::.mean.cenfit computes them (the same formula, ported). The origin
#' is 0, or the smallest measured value when it is below 0: then the mean is
#' the distance to that value (val_censored_surv_negative warns about it).
cens_km_mean <- function(sf) {
  det <- which(sf$n.event > 0)
  if (!length(det)) return(c(mean = NA_real_, se = NA_real_))
  stime <- sf$time[det]; surv <- sf$surv[det]
  nr <- sf$n.risk[det]; ne <- sf$n.event[det]
  n <- length(stime)
  min_time <- min(0, min(stime))
  hh <- c(ifelse((nr[-n] - ne[-n]) == 0, 0, ne[-n] / (nr[-n] * (nr[-n] - ne[-n]))), 0)
  dif <- c(diff(c(min_time, stime)), 0)
  m <- dif * c(1, surv)
  varmean <- sum(rev(cumsum(rev(m))^2)[-1] * hh)
  nd <- sum(ne)
  c(mean = sum(m), se = if (nd > 1) sqrt(varmean * nd / (nd - 1)) else NA_real_)
}

#' The distribution function of a group at its measured values: the
#' probability of each one and the probability left below the smallest.
#'
#' @param method "km" (one limit) or "turnbull" (different limits).
#' @return list(x (measured values, increasing), F (P(X <= x)), below
#'   (P(X < smallest measured)), check (largest difference between the two
#'   estimators, Turnbull only)).
cens_distribution <- function(value, cens, method = "km") {
  x <- sort(unique(value[!cens]))
  if (!length(x)) return(list(x = numeric(0), F = numeric(0), below = 1, check = NA_real_))
  sf <- cens_km_fit(value, cens)
  ff <- sf$flip_factor
  # On the flipped scale T = ff - X: P(X < x) = P(T > ff - x), the survival
  # at ff - x (right-continuous), and P(X <= x) = P(T >= ff - x), the
  # survival just before it (left-continuous).
  S_right <- stats::stepfun(sf$flip_time, c(1, sf$surv))
  S_left <- stats::stepfun(sf$flip_time, c(1, sf$surv), right = TRUE)
  F_km <- S_left(ff - x)
  below_km <- S_right(ff - min(x))
  out <- list(x = x, F = F_km, below = below_km, check = NA_real_)
  if (identical(method, "turnbull")) {
    scale <- max(abs(value), 1)
    lo <- ifelse(cens, NA_real_, value)
    hi <- ifelse(cens, value - 1e-7 * scale, value)
    tb <- survival::survfit(survival::Surv(lo, hi, type = "interval2") ~ 1,
                            timefix = FALSE)
    S <- stats::stepfun(tb$time, c(1, tb$surv))
    F_tb <- 1 - S(x)
    below_tb <- 1 - S(min(x) - 1e-6 * scale)
    # The EM of survfit stops at a tolerance (differences of 1e-4 are
    # common): the closed form is kept and the EM is the check, so that a
    # percentile that falls exactly on a step is not moved by the rounding.
    out$check <- max(abs(c(F_tb - F_km, below_tb - below_km)))
  }
  out
}

#' Percentile p of a censored distribution: the smallest measured value whose
#' P(X <= x) reaches p; NA when the censored values reach it (it lies below
#' the smallest measured value).
cens_quantile <- function(dist, p) {
  if (!length(dist$x) || p <= dist$below + 1e-10) return(NA_real_)
  # the smallest value that reaches p, also when it reaches it exactly (the
  # rule of NADA::quantile for cenfit, so that the two agree)
  i <- which(dist$F >= p - 1e-10)
  if (!length(i)) return(NA_real_)
  dist$x[i[1]]
}

#' Peto-Peto test (generalised Wilcoxon) between the groups, on the flipped
#' scale: survival::survdiff(rho = 1), as NADA::cendiff.
cens_peto <- function(value, cens, g) {
  g <- droplevels(as.factor(g))
  if (nlevels(g) < 2) return(c(chisq = NA_real_, df = NA_real_, p = NA_real_))
  ff <- max(value) + diff(range(value)) / 2 + 1
  sd <- tryCatch(survival::survdiff(survival::Surv(ff - value, !cens) ~ g, rho = 1),
                 error = function(e) NULL)
  if (is.null(sd)) return(c(chisq = NA_real_, df = NA_real_, p = NA_real_))
  df <- nlevels(g) - 1
  c(chisq = unname(sd$chisq), df = df,
    p = stats::pchisq(unname(sd$chisq), df, lower.tail = FALSE))
}

## ---------------------------------------------------------------------------
## Peto-Peto by permutation, for small groups (Numora 2.0.0)
##
## The chi-square of survdiff is asymptotic: with three groups of 5 to 8
## units it rejected 6.1 to 6.6 % of the data sets without any difference
## (Developer/Numora/tests/simulation/tanda3/). With fewer than
## CENS_PERM_N_MAX units in the smallest group compared, the p is now that of
## the permutation of the labels: the Peto-Peto score of every unit (Peto &
## Peto, 1972; the weights are the pooled Kaplan-Meier just before each
## time, as survdiff(rho = 1)) does not depend on the labels, so each group's
## sum of scores is recomputed for every permutation and the statistic is
## its quadratic form with the permutation variance. Exact (every split) with
## two groups up to CENS_PERM_EXACT_MAX splits; otherwise Monte Carlo with
## CENS_PERM_B permutations and the seed of the analysis.
## Developer/Numora/tests/simulation/peto/LEEME.md.
## ---------------------------------------------------------------------------

#' Below this number of units in the smallest group compared, the Peto-Peto p
#' is the permutation one.
CENS_PERM_N_MAX <- 15L
#' Most splits of two groups enumerated for the exact permutation p.
CENS_PERM_EXACT_MAX <- 200000
#' Permutations of the Monte Carlo p.
CENS_PERM_B <- 9999L

#' The Peto-Peto score of every unit, on the flipped scale (a detected value
#' is an event, a censored one a censoring): its weight at its own time if it
#' is an event, minus the weighted hazard accumulated up to its time, with the
#' weights of survdiff(rho = 1), the pooled Kaplan-Meier just before each time.
#' The scores add up to zero, and the sum over a group is survdiff's weighted
#' observed minus expected for it.
cens_peto_scores <- function(value, cens) {
  ff <- max(value) + diff(range(value)) / 2 + 1
  tt <- ff - value
  ev <- !cens
  ut <- sort(unique(tt[ev]))
  if (!length(ut)) return(rep(0, length(tt)))
  d <- as.numeric(table(factor(tt[ev], levels = ut)))
  n <- vapply(ut, function(t) sum(tt >= t), numeric(1))
  w <- c(1, cumprod(1 - d / n))[seq_along(ut)]
  h <- c(0, cumsum(w * d / n))
  wi <- w[match(tt, ut)]
  ifelse(ev, wi, 0) - h[findInterval(tt, ut) + 1]
}

#' Peto-Peto between the groups with the permutation p.
#'
#' The statistic is (N - 1) sum_g U_g^2 / n_g / sum_i a_i^2, with U_g the sum
#' of the scores a_i of group g: the chi-square of the scores with their
#' permutation variance (k - 1 df). Its p is the share of the permutations of
#' the labels with a statistic at least as large: every split with two groups
#' while there are at most CENS_PERM_EXACT_MAX, otherwise (1 + b) / (B + 1)
#' with B = CENS_PERM_B permutations drawn with the seed.
#'
#' @return c(chisq, df, p) and the attribute "method" ("exact" or
#'   "monte_carlo").
cens_peto_perm <- function(value, cens, g, seed = 1234) {
  g <- droplevels(as.factor(g))
  k <- nlevels(g)
  bad <- c(chisq = NA_real_, df = NA_real_, p = NA_real_)
  if (k < 2) return(bad)
  a <- cens_peto_scores(value, cens)
  s2 <- sum(a^2)
  N <- length(a)
  if (!(s2 > 0)) return(structure(c(chisq = 0, df = k - 1, p = 1), method = "exact"))
  gi <- as.integer(g)
  ng <- tabulate(gi, k)
  stat <- function(u) (N - 1) * sum(u^2 / ng) / s2
  q_obs <- stat(as.numeric(rowsum(a, gi, reorder = TRUE)))
  tol <- 1e-9 * max(1, q_obs)
  if (k == 2 && choose(N, ng[1]) <= CENS_PERM_EXACT_MAX) {
    cb <- utils::combn(N, ng[1])
    u1 <- colSums(matrix(a[cb], nrow = ng[1]))
    q <- (N - 1) * u1^2 * (1 / ng[1] + 1 / ng[2]) / s2
    p <- mean(q >= q_obs - tol)
    meth <- "exact"
  } else {
    ends <- cumsum(ng)
    q <- with_seed(seed, vapply(seq_len(CENS_PERM_B), function(b) {
      cs <- cumsum(a[sample.int(N)])[ends]
      stat(diff(c(0, cs)))
    }, numeric(1)))
    p <- (1 + sum(q >= q_obs - tol)) / (CENS_PERM_B + 1)
    meth <- "monte_carlo"
  }
  structure(c(chisq = q_obs, df = k - 1, p = min(1, p)), method = meth)
}

#' The Peto-Peto test the analysis uses: by permutation when the smallest
#' group has fewer than CENS_PERM_N_MAX units, survdiff's chi-square
#' otherwise.
#'
#' @return c(chisq, df, p) and the attribute "method": "asymptotic", "exact"
#'   or "monte_carlo".
cens_peto_test <- function(value, cens, g, seed = 1234) {
  g <- droplevels(as.factor(g))
  if (nlevels(g) >= 2 && min(table(g)) < CENS_PERM_N_MAX) {
    return(cens_peto_perm(value, cens, g, seed))
  }
  structure(cens_peto(value, cens, g), method = "asymptotic")
}

## ---------------------------------------------------------------------------
## Every response
## ---------------------------------------------------------------------------

#' The censored responses, group by group and compared.
#'
#' @param data the analysed rows (one per unit).
#' @param cols the responses analysed with these methods.
#' @param comparisons "all" (every pair) or "control" (each group against the
#'   reference).
#' @param seed the seed of the Monte Carlo permutation p (cens_peto_test()).
#' @return list(kind = "censored_surv", desc, global, pairs, ...) or NULL
#'   without columns. The global and pairs tables say how each p was
#'   obtained (P_method: "exact", "monte_carlo" or "asymptotic").
censored_surv_analysis <- function(data, cols, group, alpha = 0.05, roles = NULL,
                                   adjust = c(confirmatory = "holm", exploratory = "BH"),
                                   comparisons = "all", reference = NULL,
                                   seed = 1234) {
  cols <- intersect(cols %||% character(0), names(data))
  if (!length(cols)) return(NULL)
  lv <- levels(droplevels(as_ordered_factor(data[[group]])))
  ref <- if (!is.null(reference) && reference %in% lv) reference
         else default_reference(lv)$level
  role_of <- stats::setNames(rep("primary", length(cols)), cols)
  if (length(roles)) {
    hit <- intersect(names(roles), cols)
    role_of[hit] <- roles[hit]
  }
  desc <- list(); glob <- list(); pairs <- list()
  for (r in cols) {
    p <- censored_surv_parse(data[[r]])
    if (!p$ok) next
    gg <- as.character(data[[group]])
    ok <- p$keep & !is.na(gg)
    v <- p$value[ok]; cn <- p$cens[ok]; g <- factor(gg[ok], levels = lv)
    method <- if (length(p$lds) > 1) "turnbull" else "km"
    used <- lv[lv %in% as.character(g)]
    desc[[r]] <- do.call(rbind, lapply(used, function(l) {
      i <- g == l
      dist <- cens_distribution(v[i], cn[i], method)
      mm <- if (any(!cn[i])) cens_km_mean(cens_km_fit(v[i], cn[i])) else c(mean = NA, se = NA)
      q <- stats::qnorm(0.975)
      data.frame(Parameter = r, Group = l, n = sum(i), n_cens = sum(cn[i]),
                 Pct_cens = 100 * mean(cn[i]),
                 LD = if (any(cn[i])) paste(format(sort(unique(v[i][cn[i]]))), collapse = ", ") else "",
                 Method = method,
                 Mean = unname(mm["mean"]), SE = unname(mm["se"]),
                 Mean_low = unname(mm["mean"] - q * mm["se"]),
                 Mean_high = unname(mm["mean"] + q * mm["se"]),
                 Mean_upper_bound = isTRUE(dist$below > 0),
                 Q1 = cens_quantile(dist, 0.25), Median = cens_quantile(dist, 0.5),
                 Q3 = cens_quantile(dist, 0.75),
                 Min_detected = if (length(dist$x)) min(dist$x) else NA_real_,
                 P_below = dist$below, Check = dist$check,
                 stringsAsFactors = FALSE)
    }))
    keep_g <- used[vapply(used, function(l) sum(g == l) >= CENS_SURV_MIN_N, logical(1))]
    sel <- g %in% keep_g
    # by permutation with small groups (Numora 2.0.0; cens_peto_test())
    pt <- cens_peto_test(v[sel], cn[sel], droplevels(g[sel]), seed)
    glob[[r]] <- data.frame(Parameter = r, Method = method, k = length(keep_g),
                            n = sum(sel), n_cens = sum(cn[sel]),
                            Chisq = pt[["chisq"]], df = pt[["df"]], P_value = pt[["p"]],
                            P_method = attr(pt, "method") %||% NA_character_,
                            Family = unname(role_of[r]), stringsAsFactors = FALSE)
    if (length(keep_g) >= 2) {
      pr <- if (identical(comparisons, "control") && ref %in% keep_g) {
        data.frame(a = ref, b = setdiff(keep_g, ref), stringsAsFactors = FALSE)
      } else {
        cb <- utils::combn(keep_g, 2)
        data.frame(a = cb[1, ], b = cb[2, ], stringsAsFactors = FALSE)
      }
      dd <- desc[[r]]
      rows <- lapply(seq_len(nrow(pr)), function(j) {
        a <- pr$a[j]; b <- pr$b[j]
        i <- g %in% c(a, b)
        tt <- cens_peto_test(v[i], cn[i],
                             droplevels(factor(as.character(g[i]), levels = c(a, b))),
                             seed)
        ma <- dd$Median[dd$Group == a]; mb <- dd$Median[dd$Group == b]
        data.frame(Parameter = r, Group_1 = a, Group_2 = b,
                   Median_1 = ma, Median_2 = mb, Median_diff = mb - ma,
                   Chisq = tt[["chisq"]], P_value = tt[["p"]],
                   P_method = attr(tt, "method") %||% NA_character_,
                   stringsAsFactors = FALSE)
      })
      ph <- do.call(rbind, rows)
      ph$P_adj <- if (nrow(ph) > 1) stats::p.adjust(ph$P_value, "holm") else ph$P_value
      ph$P_adjust_method <- if (nrow(ph) > 1) "holm" else "none"
      pairs[[r]] <- ph
    }
  }
  gl <- if (length(glob)) do.call(rbind, glob)
  if (!is.null(gl)) {
    adj <- adjust_by_family(gl$P_value, gl$Family, adjust)
    gl$P_adj <- adj$p_adj; gl$P_adjust_method <- adj$method; gl$m <- adj$m
    rownames(gl) <- NULL
  }
  ds <- if (length(desc)) do.call(rbind, desc)
  if (!is.null(ds)) rownames(ds) <- NULL
  ph <- if (length(pairs)) do.call(rbind, pairs)
  if (!is.null(ph)) rownames(ph) <- NULL
  list(kind = "censored_surv", responses = cols, group = group, levels = lv,
       reference = ref, comparisons = comparisons, alpha = alpha,
       roles = role_of, desc = ds, global = gl, pairs = ph)
}

#' The hypotheses of the censored responses for analyse_family(extra = ):
#' their global p and how many pairs each brings to its family (F-3 of the
#' audit of 18-10-2026). NULL without censored results.
censored_surv_extra <- function(cs) {
  gl <- cs$global
  if (is.null(gl) || !nrow(gl)) return(NULL)
  np <- vapply(gl$Parameter, function(r) {
    if (is.null(cs$pairs)) 0L else sum(cs$pairs$Parameter == r)
  }, integer(1))
  data.frame(Parameter = gl$Parameter, Family = gl$Family, P_value = gl$P_value,
             n_pairs = unname(np), stringsAsFactors = FALSE)
}

#' The censored responses corrected in one family with the others (F-3 of the
#' audit of 18-10-2026). Until then the family was split in two: the global p
#' of the censored responses were corrected among themselves and those of the
#' others apart (three primary responses gave a family of one and one of two),
#' and their pairs only within each response, as up to Numora 1.1.0 (NA-3).
#'
#'   global p  the correction over every response of the family, done by
#'             analyse_family() (its `extra_adj`); without other responses,
#'             the one censored_surv_analysis() already made
#'   pairs     like those of the other responses (family_pairs_pool()), in a
#'             family of more than one response with Holm or Bonferroni:
#'             with means, each response at alpha / m (Holm within the
#'             response, times m); with the other estimands, the correction
#'             over the M pairs of the family. With two groups, the single
#'             contrast keeps the correction of its global p
#'
#' @param cs the result of censored_surv_analysis().
#' @param oneway the result of analyse_family(), or NULL.
#' @param estimand the estimand of the other responses.
censored_surv_family <- function(cs, oneway = NULL, estimand = "mean") {
  gl <- cs$global
  if (is.null(gl) || !nrow(gl)) return(cs)
  ea <- oneway$extra_adj
  if (!is.null(ea) && nrow(ea)) {
    i <- match(gl$Parameter, ea$Parameter)
    hit <- !is.na(i)
    gl$P_adj[hit] <- ea$P_adj[i[hit]]
    gl$P_adjust_method[hit] <- ea$P_adjust_method[i[hit]]
    gl$m[hit] <- ea$m[i[hit]]
  }
  ph <- cs$pairs
  if (!is.null(ph) && nrow(ph)) {
    ph$Family_m <- NA_integer_
    ph$Family_pairs <- NA_integer_
    og <- oneway$global
    for (f in unique(gl$Family[!is.na(gl$Family)])) {
      rows <- gl[gl$Family %in% f, , drop = FALSE]
      m <- rows$m[1]
      meth <- rows$P_adjust_method[1]
      if (!isTRUE(m > 1) || !isTRUE(meth %in% c("holm", "bonferroni"))) next
      sel <- ph$Parameter %in% rows$Parameter
      # the pairs of the other responses of the family (family_pairs_pool())
      M_o <- if (!is.null(og) && nrow(og)) {
        oi <- which(og$Family %in% f)
        oi <- oi[vapply(oi, function(i) pairs_in_family(og[i, , drop = FALSE]), logical(1))]
        sum(vapply(oi, function(i) {
          cmp <- oneway$results[[og$Parameter[i]]]$comparisons %||% oneway$comparisons %||% "all"
          as.integer(family_pairs_count(og$k[i], cmp))
        }, integer(1)))
      } else 0L
      M <- M_o + sum(sel)
      if (identical(estimand, "mean")) {
        ph$P_adj[sel] <- pmin(1, m * ph$P_adj[sel])
      } else {
        ok <- sel & !is.na(ph$P_value)
        if (any(ok)) ph$P_adj[ok] <- stats::p.adjust(ph$P_value[ok], meth, n = max(M, sum(ok)))
      }
      ph$P_adjust_method[sel] <- meth
      ph$Family_m[sel] <- m
      ph$Family_pairs[sel] <- M
      # two groups: the single contrast is the global test
      for (r in rows$Parameter[rows$k == 2]) {
        j <- which(ph$Parameter == r)
        if (length(j) == 1) ph$P_adj[j] <- rows$P_adj[rows$Parameter == r]
      }
    }
  }
  cs$global <- gl
  cs$pairs <- ph
  cs
}

#' What travels with the censored results: the groups whose median is below
#' the smallest measured value, and the means that are only an upper bound.
censored_surv_result_issues <- function(cs) {
  if (is.null(cs) || is.null(cs$desc)) return(list())
  out <- list()
  d <- cs$desc
  for (r in unique(d$Parameter)) {
    x <- d[d$Parameter == r, ]
    nm <- x$Group[is.na(x$Median)]
    if (length(nm)) {
      out <- c(out, list(issue("info", "val_censored_surv_median_below", col = r,
                               groups = paste(nm, collapse = ", "))))
    }
    ub <- x$Group[x$Mean_upper_bound & !is.na(x$Mean)]
    if (length(ub)) {
      out <- c(out, list(issue("info", "val_censored_surv_mean_bound", col = r,
                               groups = paste(ub, collapse = ", "))))
    }
  }
  out
}

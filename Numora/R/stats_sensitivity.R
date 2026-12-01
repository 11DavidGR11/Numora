## ---------------------------------------------------------------------------
## stats_sensitivity.R -- does the ESTIMATE survive the analyst's choices?
##
## The old question -- does "significant" stay "significant"? -- is the wrong
## one. A result can be scientifically stable while p moves from 0.04 to 0.07,
## and a p-value can stay below 0.05 while the estimated effect halves. So every
## scenario is reported with the numbers that describe an effect:
##
##   estimate, confidence interval, p-value, n retained, % excluded,
##   effect size with its interval
##
## and robustness is judged on the estimate itself:
##
##   reversed    the sign changes and at least one of the two intervals
##               excludes zero -- the direction of the effect is not stable
##   shifted     same sign, but the estimate falls outside the primary interval
##               -- the magnitude depends on the choice -- or the conclusion
##               changes: one interval excludes zero and the other does not,
##               or p is on the other side of alpha (since 2.4.0)
##   consistent  otherwise
##
## plus a retention flag whenever a scenario excludes more than 20% of the
## observations, because a stable estimate on a fraction of the data is a
## different claim.
##
## Scenarios, each added only when it exists:
##
##   primary            the primary analysis, all committed data
##   robust             the robust alternative estimand on the same data --
##                      left out for a response whose smallest group has
##                      n <= 4, where 20% trimming removes nothing and the
##                      "alternative" would repeat the primary analysis
##   extremes_excluded  primary estimand without observations with a modified
##                      z-score above 3.5 in their group -- the statistical
##                      extremes that were deliberately KEPT in the primary
##   full_data          no QC exclusion at all, when some were applied
##   filter             the stability filter, when configured for sensitivity
## ---------------------------------------------------------------------------

#' Order of the scenarios in every table.
SENS_SCENARIOS <- c("primary", "robust", "extremes_excluded", "full_data",
                    "filter")

#' Share of excluded observations above which a scenario is flagged.
SENS_RETENTION_LIMIT <- 20

#' Set to missing the observations of one response that are extreme in their
#' group, leaving every other response of those rows untouched.
drop_extremes <- function(data, responses, group) {
  g <- as.character(data[[group]])
  n_removed <- 0L
  for (r in responses) {
    y <- as_numeric_response(data[[r]])
    ok <- !is.na(y) & !is.na(g)
    for (lv in unique(g[ok])) {
      i <- which(ok & g == lv)
      if (length(i) < DIAG_MIN_N) next
      out <- abs(modified_z(y[i])) > EXTREME_Z
      if (any(out)) {
        y[i[out]] <- NA_real_
        n_removed <- n_removed + sum(out)
      }
    }
    data[[r]] <- y
  }
  attr(data, "n_removed") <- n_removed
  data
}

#' Robustness status of one scenario contrast against the primary one.
#'
#' Since 2.4.0 (to-do N8) "shifted" is what the explanation always said:
#' the estimate falls outside the primary interval, OR the conclusion changes
#' -- one interval excludes zero and the other does not, or the p-value is on
#' the other side of alpha. Until then only the first counted, so 1.5 [-1; 4]
#' against 2 [0.5; 3.5] was "consistent" although the effect was no longer
#' distinguishable from zero.
#'
#' @param p,p_p the (adjusted) p-values of the scenario and of the primary
#'   contrast, and alpha; optional (NA skips that criterion).
sens_status <- function(est, lo, hi, p_est, p_lo, p_hi,
                        p = NA_real_, p_p = NA_real_, alpha = NA_real_) {
  if (!is.finite(est) || !is.finite(p_est)) return("sens_not_evaluable")
  ci_ok  <- is.finite(lo) && is.finite(hi)
  p_ci_ok <- is.finite(p_lo) && is.finite(p_hi)
  excl  <- ci_ok && (lo > 0 || hi < 0)
  p_excl <- p_ci_ok && (p_lo > 0 || p_hi < 0)
  if (sign(est) != 0 && sign(p_est) != 0 && sign(est) != sign(p_est) &&
      (excl || p_excl)) {
    return("sens_reversed")
  }
  if (p_ci_ok && (est < p_lo || est > p_hi)) {
    return("sens_shifted")
  }
  if (ci_ok && p_ci_ok && excl != p_excl) return("sens_shifted")
  if (isTRUE(is.finite(p) && is.finite(p_p) && is.finite(alpha)) &&
      (p < alpha) != (p_p < alpha)) {
    return("sens_shifted")
  }
  "sens_consistent"
}

#' Repeat the comparison under every scenario and compare the estimates.
#'
#' @param fam the primary analysis (analyse_family()).
#' @param primary_data the data of the primary analysis.
#' @param full_data the data before any QC exclusion, or NULL when nothing was
#'   excluded.
#' @param filter_data the data under the sensitivity filter, or NULL.
#' @return list with long (one row per scenario x response x contrast),
#'   summary (one row per response), scenarios and notes.
sensitivity_analysis <- function(fam, primary_data,
                                 full_data   = NULL,
                                 filter_data = NULL,
                                 seed        = 1234,
                                 progress    = NULL) {

  responses <- fam$responses
  group <- fam$group
  # Every scenario compares the same contrasts as the primary analysis: the
  # same reference level and the same family of comparisons.
  base_args <- list(responses = responses, group = group, alpha = fam$alpha,
                    n_perm = 0, seed = seed, pairwise = "always",
                    roles = fam$roles, adjust = fam$adjust,
                    reference = fam$reference,
                    comparisons = fam$comparisons %||% "all")

  scen <- list(primary = fam)
  # The bootstrap intervals of the effect sizes, normal with BOOT_SE_B[["min"]]
  # resamples (boot_ci(), NB-6): shown, but no part of the classification.
  run <- function(data, estimand) {
    old <- options(numora.bootstrap_light = TRUE)
    on.exit(options(old), add = TRUE)
    do.call(analyse_family, c(list(data = data, estimand = estimand), base_args))
  }

  trims <- stats::setNames(vapply(fam$global$n_min, trim_applicable,
                                  logical(1)), fam$global$Parameter)
  todo <- c(if (any(trims)) "robust",
            if (any(fam$global$N_extreme > 0, na.rm = TRUE)) "extremes_excluded",
            if (!is.null(full_data)) "full_data",
            if (!is.null(filter_data)) "filter")
  n_removed_extremes <- 0L
  # A scenario that fails is said with its reason, instead of vanishing from
  # the table (NB-8 of the audit of 16-10-2026).
  failed_notes <- list()
  for (i in seq_along(todo)) {
    s <- todo[i]
    if (!is.null(progress)) progress(i / length(todo), s)
    res <- tryCatch(switch(s,
      robust = run(primary_data, ROBUST_ALTERNATIVE[[fam$estimand]]),
      extremes_excluded = {
        dx <- drop_extremes(primary_data, responses, group)
        n_removed_extremes <- attr(dx, "n_removed")
        run(dx, fam$estimand)
      },
      full_data = run(full_data, fam$estimand),
      filter = run(filter_data, fam$estimand)
    ), error = function(e) e)
    if (inherits(res, "error")) {
      failed_notes <- c(failed_notes, list(note(paste0("note_sens_failed_", s),
                                                msg = error_brief(res))))
    } else if (!is.null(res)) {
      scen[[s]] <- res
    }
  }
  scen <- scen[!vapply(scen, is.null, logical(1))]

  # The reference for "% excluded" is the largest data set analysed: the full
  # data when QC exclusions were applied, the primary data otherwise.
  n_ref <- stats::setNames(vapply(responses, function(r) {
    ns <- vapply(scen, function(f) {
      v <- f$global$N[f$global$Parameter == r]
      if (length(v)) as.numeric(v) else NA_real_
    }, numeric(1))
    max(ns, na.rm = TRUE)
  }, numeric(1)), responses)

  has_extremes <- stats::setNames(fam$global$N_extreme > 0, fam$global$Parameter)
  rows <- list()
  for (s in names(scen)) {
    for (r in responses) {
      # A response without extremes would only repeat its primary row.
      if (s == "extremes_excluded" && !isTRUE(has_extremes[[r]])) next
      # Nor would a trimmed mean that trims nothing.
      if (s == "robust" && !isTRUE(trims[[r]])) next
      ct <- response_contrasts(scen[[s]], r)
      if (is.null(ct)) next
      ct$Scenario <- s
      rows[[length(rows) + 1L]] <- ct
    }
  }
  no_trim <- names(trims)[!trims & fam$global$Test != "not_applicable"]
  trim_note <- if (length(no_trim)) {
    list(note("note_sens_robust_na", vars = paste(no_trim, collapse = ", ")))
  }
  # Only the primary rows (every group of 4 units or fewer and nothing else to
  # vary): there is nothing to compare them with.
  scen_of_rows <- vapply(rows, function(x) x$Scenario[1], character(1))
  if (!any(scen_of_rows != "primary")) {
    return(list(long = NULL, summary = NULL, scenarios = names(scen),
                notes = c(list(note("note_sensitivity_empty")), trim_note,
                          failed_notes)))
  }
  long <- do.call(rbind, rows)
  long$Pct_excluded <- round(100 * (1 - long$N / n_ref[long$Parameter]), 1)
  long$Retention_flag <- long$Pct_excluded > SENS_RETENTION_LIMIT

  prim <- long[long$Scenario == "primary", , drop = FALSE]
  key  <- paste(long$Parameter, long$Contrast, sep = "\x1f")
  pkey <- paste(prim$Parameter, prim$Contrast, sep = "\x1f")
  m <- match(key, pkey)
  long$Status <- vapply(seq_len(nrow(long)), function(i) {
    if (long$Scenario[i] == "primary") return("sens_reference")
    j <- m[i]
    if (is.na(j)) return("sens_not_evaluable")
    sens_status(long$Estimate[i], long$CI_low[i], long$CI_high[i],
                prim$Estimate[j], prim$CI_low[j], prim$CI_high[j],
                p = long$P[i], p_p = prim$P[j], alpha = fam$alpha)
  }, character(1))
  long$Width_ratio <- (long$CI_high - long$CI_low) /
    (prim$CI_high[m] - prim$CI_low[m])

  long$Scenario <- factor(long$Scenario, levels = SENS_SCENARIOS)
  long <- long[order(match(long$Parameter, responses), long$Contrast,
                     long$Scenario), , drop = FALSE]
  long$Scenario <- as.character(long$Scenario)
  rownames(long) <- NULL

  worst <- c("sens_reversed", "sens_shifted", "sens_consistent",
             "sens_not_evaluable")
  summary_tab <- do.call(rbind, lapply(responses, function(r) {
    x <- long[long$Parameter == r & long$Scenario != "primary", , drop = FALSE]
    if (!nrow(x)) return(NULL)
    st <- worst[min(match(x$Status, worst))]
    data.frame(
      Parameter = r,
      Scenarios = length(unique(x$Scenario)),
      Status = st,
      N_reversed = sum(x$Status == "sens_reversed"),
      N_shifted = sum(x$Status == "sens_shifted"),
      Max_excluded = max(c(0, long$Pct_excluded[long$Parameter == r]),
                         na.rm = TRUE),
      Retention_flag = any(long$Retention_flag[long$Parameter == r],
                           na.rm = TRUE),
      stringsAsFactors = FALSE
    )
  }))

  notes <- c(trim_note %||% list(), failed_notes)
  if (!is.null(summary_tab)) {
    if (any(summary_tab$Status == "sens_reversed")) {
      notes <- c(notes, list(note("note_sens_reversed",
                                  n = sum(summary_tab$Status == "sens_reversed"))))
    }
    if (any(summary_tab$Status == "sens_shifted")) {
      notes <- c(notes, list(note("note_sens_shifted",
                                  n = sum(summary_tab$Status == "sens_shifted"))))
    }
    if (any(summary_tab$Retention_flag)) {
      notes <- c(notes, list(note("note_sens_retention",
                                  pct = SENS_RETENTION_LIMIT)))
    }
  }

  list(long = long, summary = summary_tab, scenarios = names(scen),
       n_extremes = n_removed_extremes, notes = notes)
}

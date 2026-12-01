## ---------------------------------------------------------------------------
## stats_oneway.R -- the engine: one response variable against one factor.
##
## The engine does not choose a test because an assumption test passed or
## failed. It follows the design of the question instead:
##
##   1. Design        the rows are independent units (checked before this file)
##   2. Estimand      mean (default), 20% trimmed mean, or rank-based
##   3. Information   n per group, the size tier and the imbalance
##   4. Diagnostics   Shapiro-Wilk, Levene, variance ratio, skewness, extreme
##                    observations, influence -- reported, never a switch
##   5. Primary model chosen by the estimand alone:
##                      mean     Welch t          / Welch's ANOVA + Games-Howell
##                      trimmed  Yuen             / trimmed Welch + pairwise Yuen
##                      rank     Mann-Whitney     / Kruskal-Wallis + pairwise MW
##   6. Effect        estimate + CI + p, effect size + CI; with a control, each
##                    treatment against it (stats_control.R)
##   7. Multiplicity  within each hypothesis family (analyse_family)
##   8. Sensitivity   a robust alternative and a studentized permutation
##                    analysis, always computed and always labelled as such
##   9. Explanation   the reasons for every choice, as translatable keys
##
## Sample size changes the warnings, the diagnostics and the confidence grade;
## it never changes the test. What it does change is what can honestly be
## shown: with n <= 4 per group the 20% trimmed mean trims nothing (so no
## robust alternative exists), a Hodges-Lehmann interval may not exist at the
## requested level, and a permutation test has so few allocations that its
## smallest attainable p is reported. Each case is said, not hidden.
##
## Everything returned is language-neutral: test names, effect-size types,
## notes and reasons are KEYS, translated by the table layer.
## ---------------------------------------------------------------------------

#' Build a note (a language-neutral message key plus its arguments).
note <- function(key, ...) list(key = key, args = list(...))

#' The message of an error, on one line and short enough for a note (NB-8 of
#' the audit of 16-10-2026): the pairs, the comparisons with the control and
#' the scenarios that fail are said with it instead of vanishing.
error_brief <- function(e, max = 160) {
  msg <- gsub("[[:space:]]+", " ", trimws(conditionMessage(e)))
  if (!nzchar(msg)) msg <- class(e)[1]
  if (nchar(msg) > max) msg <- paste0(substr(msg, 1, max - 3), "...")
  msg
}

#' Target estimands the engine can analyse.
ESTIMANDS <- c("mean", "trimmed", "rank")

#' When pairwise comparisons are shown (k > 2).
PAIRWISE_MODES <- c("always", "omnibus", "never")

#' Roles a response can take in a hypothesis family.
FAMILY_ROLES <- c("primary", "secondary", "exploratory")

#' Display names of the p-value corrections: proper names, the same in every
#' language.
ADJUST_NAMES <- list(holm = "Holm", BH = "Benjamini-Hochberg",
                     bonferroni = "Bonferroni", none = "-")

#' The estimand of the robust alternative reported next to each primary one.
ROBUST_ALTERNATIVE <- c(mean = "trimmed", trimmed = "mean", rank = "trimmed")

#' Largest group size at which the interval, not the p-value, leads the
#' reading of a result (Wasserstein et al., 2019).
SMALL_N_MAX <- 4L

#' Whether any tested response of a family has a group of SMALL_N_MAX units or
#' fewer.
small_n_results <- function(fam) {
  g <- fam$global
  if (is.null(g) || !nrow(g)) return(FALSE)
  any(g$n_min[g$Test != "not_applicable"] <= SMALL_N_MAX, na.rm = TRUE)
}

#' One-row global table used when nothing can be tested.
empty_global <- function(label, k = 0L, N = 0L, n_min = 0L, n_max = n_min,
                         estimand = "mean") {
  data.frame(
    Parameter = label, k = k, N = N, n_min = n_min, n_max = n_max,
    Balanced = NA, Imbalance = NA_real_, Size_tier = size_tier(n_min),
    Estimand = estimand, Test = "not_applicable", Statistic = NA_real_,
    df1 = NA_real_, df2 = NA_real_, P_value = NA_real_,
    Contrast = NA_character_, Est_type = NA_character_,
    Estimate = NA_real_, CI_low = NA_real_, CI_high = NA_real_,
    Conf_level = NA_real_, CI_low_open = FALSE, CI_high_open = FALSE,
    Effect_size = NA_real_, ES_low = NA_real_, ES_high = NA_real_,
    ES_type = NA_character_, ES_magnitude = NA_character_,
    Shapiro_p = NA_real_, Shapiro_status = NA_character_, Levene_p = NA_real_,
    Var_ratio = NA_real_, Max_skew = NA_real_,
    Min_value = NA_real_, Max_cv = NA_real_, N_extreme = NA_integer_,
    Influence = NA_real_, Sens_flag = NA,
    Robust_test = NA_character_, Robust_est = NA_real_,
    Robust_low = NA_real_, Robust_high = NA_real_, Robust_p = NA_real_,
    P_perm = NA_real_, Perm_stat = NA_character_, N_perm = NA_integer_,
    Perm_exact = NA, P_perm_min = NA_real_, HL_method = NA_character_,
    Small_noisier = NA,
    stringsAsFactors = FALSE
  )
}

#' Two-group analysis for one estimand.
#'
#' @return list with test, statistic, df1, df2, p, est_type, estimate, ci,
#'   es_type, es, es_ci.
two_group_inference <- function(x1, x2, estimand, conf = 0.95, seed = 1234) {
  switch(estimand,
    mean = {
      tt <- stats::t.test(x2, x1, var.equal = FALSE, conf.level = conf)
      # d with the average SD: standardised like Welch, so its interval
      # excludes zero exactly when the interval of the difference does.
      es <- d_av_ci(x1, x2, conf)
      list(test = "welch_t", statistic = as.numeric(tt$statistic),
           df1 = as.numeric(tt$parameter), df2 = NA_real_, p = tt$p.value,
           est_type = "mean_diff", estimate = mean(x2) - mean(x1),
           ci = as.numeric(tt$conf.int), es_type = "d_av",
           es = es$estimate, es_ci = es$ci)
    },
    trimmed = {
      yt <- yuen_test(x1, x2, conf = conf)
      es <- akp_d_ci(x1, x2, conf = conf, seed = seed)
      list(test = "yuen", statistic = yt$statistic, df1 = yt$df,
           df2 = NA_real_, p = yt$p.value, est_type = "trimmed_diff",
           estimate = yt$estimate, ci = yt$ci, es_type = "akp_d",
           es = es$estimate, es_ci = es$ci)
    },
    rank = {
      hl <- hodges_lehmann(x1, x2, conf)
      ps <- prob_superiority(x1, x2, conf)
      list(test = "mann_whitney", statistic = hl$statistic, df1 = NA_real_,
           df2 = NA_real_, p = hl$p.value, est_type = "hl_shift",
           estimate = hl$estimate, ci = hl$ci, ci_open = hl$ci_open,
           es_type = "prob_superiority",
           es = ps$estimate, es_ci = ps$ci, ci_status = hl$ci_status,
           conf_achieved = hl$conf_achieved, ties = hl$ties,
           es_widened = isTRUE(ps$widened),
           ci_method = hl$method)
    }
  )
}

#' Omnibus analysis of more than two groups for one estimand.
k_group_inference <- function(y, g, estimand, conf = 0.95, seed = 1234) {
  N <- length(y)
  switch(estimand,
    mean = {
      ow <- stats::oneway.test(y ~ g, var.equal = FALSE)
      f <- as.numeric(ow$statistic)
      df1 <- as.numeric(ow$parameter[1]); df2 <- as.numeric(ow$parameter[2])
      es <- omega2_ci(f, df1, df2, N, conf)
      list(test = "welch_anova", statistic = f, df1 = df1, df2 = df2,
           p = ow$p.value, es_type = "omega2_welch", es = es$estimate,
           es_ci = es$ci)
    },
    trimmed = {
      tw <- trimmed_welch_anova(y, g)
      # No omnibus standardised effect is defined for trimmed means; the
      # effects are the pairwise differences, each with its interval.
      list(test = "trimmed_anova", statistic = tw$statistic, df1 = tw$df1,
           df2 = tw$df2, p = tw$p.value, es_type = NA_character_,
           es = NA_real_, es_ci = c(NA_real_, NA_real_))
    },
    rank = {
      kw <- stats::kruskal.test(y ~ g)
      es <- epsilon2_rank_ci(y, g, conf, seed)
      list(test = "kruskal", statistic = as.numeric(kw$statistic),
           df1 = as.numeric(kw$parameter), df2 = NA_real_, p = kw$p.value,
           es_type = "epsilon2_rank", es = es$estimate, es_ci = es$ci)
    }
  )
}

#' Analyse one response variable against one grouping factor.
#'
#' @param data data frame in long format, one row per experimental unit.
#' @param response name of the numeric response column.
#' @param group name of the grouping column.
#' @param label label used in the tables (defaults to the column name).
#' @param estimand "mean", "trimmed" or "rank".
#' @param alpha significance level; the intervals have level 1 - alpha.
#' @param n_perm permutations of the sensitivity analysis (0 skips it).
#' @param seed seed of every random step (permutations, bootstrap intervals).
#' @param progress optional progress callback, forwarded to the permutation.
#' @param reference the reference (control) level. It becomes the first level,
#'   so every contrast with it reads treatment minus control. NULL keeps the
#'   order of the data.
#' @param comparisons "all" pairs, or each treatment against the reference
#'   ("control"; see stats_control.R).
#' @param tost,tost_margin equivalence test against the control (mean
#'   estimand, comparisons = "control") and its margin in percent of the
#'   control mean.
#' @return a list with: global (one row), posthoc (all pairs, k > 2), desc,
#'   data, diagnostics, label, group, notes, rationale, control (each
#'   treatment against the control, or NULL) and planning (minimum detectable
#'   differences for the next trial, or NULL).
analyse_response <- function(data, response, group,
                             label       = response,
                             estimand    = "mean",
                             alpha       = 0.05,
                             n_perm      = 4999,
                             seed        = 1234,
                             progress    = NULL,
                             reference   = NULL,
                             comparisons = "all",
                             tost        = FALSE,
                             tost_margin = TOST_MARGIN_DEFAULT) {

  estimand <- match.arg(estimand, ESTIMANDS)
  comparisons <- match.arg(comparisons, COMPARISON_MODES)
  conf <- 1 - alpha

  ## --- cleaning ------------------------------------------------------------
  d <- data.frame(
    y = as_numeric_response(data[[response]]),
    g = data[[group]],
    stringsAsFactors = FALSE
  )
  # the groups of the data, before the rows without a value of this response
  # leave: a group with none would vanish without a word (NB-4, 16-10)
  all_levels <- levels(as_ordered_factor(d$g[!is.na(d$g)]))
  d <- d[stats::complete.cases(d), , drop = FALSE]
  d$g <- as_ordered_factor(d$g)
  # A label is never lost on the way to a level (as_ordered_factor(), NB-2);
  # if one were, its rows would leave N and the groups together.
  d <- d[!is.na(d$g), , drop = FALSE]

  notes <- list()
  empty <- setdiff(all_levels, as.character(d$g))
  if (length(empty)) {
    notes <- c(notes, list(note("note_levels_no_values",
                                levels = paste(empty, collapse = ", "))))
  }

  counts <- table(d$g)
  small <- names(counts)[counts > 0 & counts < 2]
  if (length(small)) {
    d <- d[!(as.character(d$g) %in% small), , drop = FALSE]
    notes <- c(notes, list(note("note_levels_removed",
                                levels = paste(small, collapse = ", "))))
  }
  d$g <- droplevels(d$g)

  ## --- reference level: every contrast with it reads treatment - control --
  has_reference <- FALSE
  control_lost <- FALSE
  if (length(reference) == 1 && !is.na(reference) && nzchar(reference)) {
    if (reference %in% levels(d$g)) {
      d$g <- factor(d$g, levels = c(reference, setdiff(levels(d$g), reference)))
      has_reference <- TRUE
    } else if (comparisons == "control") {
      # The control is not in this response's data (no values, or fewer than
      # two units). Comparing "each treatment against the control" would then
      # take whichever level comes first as the control, so every pair is
      # compared instead, and the reason is given.
      comparisons <- "all"
      control_lost <- TRUE
      notes <- c(notes, list(note("note_control_missing", level = reference)))
    } else {
      notes <- c(notes, list(note("note_reference_missing", level = reference)))
    }
  }

  k <- nlevels(d$g)
  N <- nrow(d)
  n_by_group <- as.integer(table(d$g))
  n_min <- if (k) min(n_by_group) else 0L
  n_max <- if (k) max(n_by_group) else 0L

  blank <- function(msg_key, ...) {
    list(global = empty_global(label, k, N, n_min, n_max, estimand),
         posthoc = NULL, desc = NULL, data = d, diagnostics = NULL,
         label = label, group = group, rationale = list(),
         notes = c(notes, list(note(msg_key, ...))), control = NULL,
         planning = NULL)
  }

  if (k < 2 || N < 3)      return(blank("note_too_few_levels"))
  if (stats::sd(d$y) == 0) return(blank("note_constant_response"))
  # Every group constant, with different values (Numora 1.2.0, NA-5): there
  # is no variance within the groups for Welch or Yuen to work with. Up to
  # 1.1.0 t.test() stopped with «data are essentially constant», and that
  # error stopped the analysis of EVERY response; now this one is «not
  # applicable», with its reason, and the others are analysed.
  var_g <- tapply(d$y, d$g, stats::var)
  if (estimand != "rank" && all(is.finite(var_g) & var_g == 0)) {
    return(blank("note_within_constant"))
  }

  ## --- information content -------------------------------------------------
  tier  <- size_tier(n_min)
  ratio <- n_max / n_min
  imb   <- imbalance_level(ratio)
  balanced <- length(unique(n_by_group)) == 1

  if (tier == "insufficient") {
    notes <- c(notes, list(note("note_n_below_3", n = n_min)))
  } else if (tier == "very_small") {
    notes <- c(notes, list(note("note_small_sample", n = n_min)))
  }
  if (identical(imb, "high")) {
    notes <- c(notes, list(note("note_imbalance_high", nmin = n_min,
                                nmax = n_max)))
  }
  # With so few units the interval is the information; the p-value can hardly
  # discriminate (Wasserstein et al., 2019).
  if (n_min <= SMALL_N_MAX) {
    notes <- c(notes, list(note("note_small_n_ci_first")))
  }
  trim_ok <- trim_applicable(n_min)
  if (estimand == "trimmed" && !trim_ok) {
    notes <- c(notes, list(note("note_trim_equals_mean", n = n_min)))
  }
  # trimmed, but on so few values that Yuen and the trimmed ANOVA are
  # approximate (Numora 1.2.1, NA-9)
  if (estimand == "trimmed" && trim_few(n_min)) {
    notes <- c(notes, list(note("note_trim_few", n = n_min,
                                h = n_min - 2L * floor(TRIM_DEFAULT * n_min))))
  }

  ## --- diagnostics (information, not decisions) ---------------------------
  dg <- distribution_diagnostics(d$y, d$g)
  if (identical(dg$shapiro_status, "too_large")) {
    notes <- c(notes, list(note("note_shapiro_large")))
  }
  sens_flag <- estimand == "mean" && length(dg$sens_reasons) > 0
  if (sens_flag) {
    notes <- c(notes, list(if (trim_ok) note("note_robust_added")
                           else note("note_robust_na", n = n_min)))
  }
  if (rank_spread_risk(estimand, ratio, dg$var_ratio)) {
    notes <- c(notes, list(note("note_rank_spread")))
  }

  ## --- primary inference ---------------------------------------------------
  lv <- levels(d$g)
  parts <- split(d$y, d$g)
  contrast <- NA_character_
  est_type <- NA_character_
  est <- NA_real_
  ci  <- c(NA_real_, NA_real_)

  # A test that cannot run on these data leaves this response «not
  # applicable», with R's reason, and never stops the others (NA-5).
  pr <- tryCatch(
    if (k == 2) two_group_inference(parts[[1]], parts[[2]], estimand, conf, seed)
    else k_group_inference(d$y, d$g, estimand, conf, seed),
    error = function(e) e)
  if (inherits(pr, "error")) {
    return(blank("note_not_testable", msg = conditionMessage(pr)))
  }
  if (k == 2) {
    contrast <- contrast_label(lv[1], lv[2])
    est_type <- pr$est_type
    est <- pr$estimate
    ci  <- pr$ci
  }
  # A group with no spread (NA-6): Welch's ANOVA and the trimmed one are not
  # defined with it, and their p is missing (NaN). Said, and the response
  # still counts in its family (analyse_family()); its letters are NA.
  flat <- names(var_g)[is.finite(var_g) & var_g == 0]
  if (length(flat) && !is.finite(pr$p)) {
    notes <- c(notes, list(note("note_group_no_variance_p",
                                levels = paste(flat, collapse = ", "))))
  }

  ## --- robust alternative (sensitivity) -----------------------------------
  # Not applicable when trimming removes nothing: the "alternative" would be
  # the primary analysis again.
  alt <- ROBUST_ALTERNATIVE[[estimand]]
  rb_na <- list(test = NA_character_, estimate = NA_real_,
                ci = c(NA_real_, NA_real_), p = NA_real_)
  rb <- if (!trim_ok) {
    list(test = "trim_na", estimate = NA_real_, ci = c(NA_real_, NA_real_),
         p = NA_real_)
  } else if (k == 2) {
    tryCatch(two_group_inference(parts[[1]], parts[[2]], alt, conf, seed),
             error = function(e) rb_na)
  } else {
    tryCatch(k_group_inference(d$y, d$g, alt, conf, seed),
             error = function(e) rb_na)
  }

  ## --- permutation-based sensitivity analysis -----------------------------
  perm <- tryCatch(
    permutation_test(d$y, d$g, statistic = estimand, n_perm = n_perm,
                     seed = seed, progress = progress),
    error = function(e) list(p = NA_real_, statistic = NA_character_,
                             exact = FALSE, p_min = NA_real_,
                             n_valid = NA_integer_, n_total = NA_integer_))
  if (isTRUE(perm$exact) && isTRUE(perm$p_min > alpha)) {
    notes <- c(notes, list(note("note_perm_min_p", n = perm$n_total,
                                pmin = signif(perm$p_min, 3), alpha = alpha)))
  }
  # Welch / Games-Howell with a group of three or fewer among clearly larger
  # ones: the p can be somewhat liberal (N13; welch_small_group_risk()). With
  # two groups, also when the small one is the noisier (NA-10).
  sd_g <- tapply(d$y, d$g, stats::sd)
  small_noisier <- k == 2 && n_min < n_max &&
    isTRUE(sd_g[[which.min(n_by_group)]] >= 2 * sd_g[[which.max(n_by_group)]])
  if (welch_small_group_risk(estimand, k, n_min, n_max, small_noisier)) {
    notes <- c(notes, list(note("note_welch_small_group", n = n_min,
                                nmax = n_max)))
  }

  ## --- pairwise comparisons (k > 2) ---------------------------------------
  ph <- NULL
  rank_dunn <- FALSE
  dunn_pmin <- NULL
  ph_hl_empty <- FALSE
  ph_hl_methods <- character(0)
  # Why the pairs could not be computed, said by analyse_family() when they
  # would be shown (NB-8)
  ph_error <- NULL
  if (k > 2) {
    ph <- tryCatch(posthoc_for(estimand, d, conf, seed, comparisons),
                   error = function(e) e)
    if (inherits(ph, "error")) {
      ph_error <- error_brief(ph)
      ph <- NULL
    }
    # Mann-Whitney pairs that no data could make significant after Holm go
    # to Dunn with its exact permutation p (NA-4; rank_pairs_use_dunn())
    if (estimand == "rank" && !is.null(ph) && nrow(ph)) {
      pm_mw <- mw_pairs_min_p(ph$Group_1, ph$Group_2, table(d$g), nrow(ph))
      if (rank_pairs_use_dunn(pm_mw, alpha)) {
        ph_dunn <- tryCatch(rank_pairs_to_dunn(ph, d, seed, adjust = TRUE),
                            error = function(e) e)
        # Dunn failed: the Mann-Whitney pairs stay, and it is said (NB-8)
        if (inherits(ph_dunn, "error")) {
          notes <- c(notes, list(note("note_dunn_failed", msg = error_brief(ph_dunn))))
        } else ph <- ph_dunn
        if (identical(ph$Method[1], "Dunn (Holm)")) {
          rank_dunn <- TRUE
          dunn_pmin <- min(1, nrow(ph) * min(attr(ph, "dunn_min_p")))
          notes <- c(notes, list(note("note_rank_pairs_dunn",
                                      pmw = signif(pm_mw, 3), alpha = alpha)))
        }
      }
    }
    # read before data.frame() below, which does not keep them
    ph_hl_empty <- isTRUE(attr(ph, "hl_empty"))
    ph_hl_methods <- attr(ph, "hl_methods") %||% character(0)
    if (!is.null(ph) && nrow(ph)) {
      ph <- data.frame(Parameter = label, ph, stringsAsFactors = FALSE)
    } else ph <- NULL
  }

  ## --- intervals that do not exist at this n (Hodges-Lehmann) --------------
  if (estimand == "rank") {
    ns <- sort(n_by_group)[1:2]
    # With ties the test may reject every shift (N8): no interval, and not
    # because of the sample size.
    hl_empty <- if (k == 2) identical(pr$ci_status, "empty") else
      ph_hl_empty
    hl_missing <- if (k == 2) identical(pr$ci_status, "not_estimable") else
      !hl_empty && !is.null(ph) &&
        any(is.finite(ph$Estimate) & is.na(ph$CI_low))
    if (hl_empty) {
      notes <- c(notes, list(note("note_hl_ties_empty",
                                  conf = round(100 * conf, 1))))
    }
    if (hl_missing) {
      # The smallest p-value of the method used with these sizes: exact while
      # n1 n2 <= HL_EXACT_MN_MAX, the normal approximation above it.
      notes <- c(notes, list(note("note_hl_not_estimable", n1 = ns[1],
                                  n2 = ns[2],
                                  pmin = signif(hl_min_p(ns[1], ns[2]), 3))))
    } else if (k == 2 && is.finite(pr$conf_achieved %||% NA_real_) &&
               abs(pr$conf_achieved - conf) > 1e-6) {
      notes <- c(notes, list(note("note_hl_conf_achieved",
                                  achieved = round(100 * pr$conf_achieved, 1),
                                  conf = round(100 * conf, 1))))
    }
    # With ties the interval inverts the test with ties (N8): it excludes zero
    # exactly when p < alpha, and a limit may be open.
    if (k == 2 && isTRUE(pr$ties) &&
        is.finite(pr$conf_achieved %||% NA_real_)) {
      notes <- c(notes, list(note(if (any(pr$ci_open %||% FALSE))
                                    "note_hl_ties_open" else "note_hl_ties",
                                  conf = round(100 * pr$conf_achieved, 1))))
    }
    # A probability of superiority whose interval reaches 0.5 only because
    # the test does not reject (N8).
    if (k == 2 && isTRUE(pr$es_widened)) {
      notes <- c(notes, list(note("note_ps_widened")))
    }
  }
  # The level the interval of the estimate really has: the exact
  # Hodges-Lehmann interval reaches its own (hodges_lehmann()).
  conf_est <- if (k == 2 && estimand == "rank" &&
                  is.finite(pr$conf_achieved %||% NA_real_)) {
    pr$conf_achieved
  } else conf

  ## --- each treatment against the control, and the next trial -------------
  control <- NULL
  if (comparisons == "control" && estimand == "mean") {
    control <- tryCatch(control_comparisons(d, conf, tost = tost, margin = tost_margin,
                                            seed = seed),
                        error = function(e) e)
    # The table against the control would be empty without a word (NB-8)
    if (inherits(control, "error")) {
      notes <- c(notes, list(note("note_control_failed", msg = error_brief(control))))
      control <- NULL
    }
    if (!is.null(control)) {
      control <- data.frame(Parameter = label, control, stringsAsFactors = FALSE)
    }
  } else if (isTRUE(tost) && !control_lost) {
    notes <- c(notes, list(note("note_tost_needs_control")))
  }
  planning <- NULL
  if (estimand == "mean") {
    m_family <- if (comparisons == "control") k - 1 else choose(k, 2)
    planning <- mde_planning(d, alpha = alpha, m = m_family)
    if (!is.null(planning)) {
      planning <- data.frame(Parameter = label, Reference = lv[1], planning,
                             stringsAsFactors = FALSE)
    }
  }

  ## --- how the Hodges-Lehmann intervals were computed (N11b) ---------------
  hl_method <- NA_character_
  if (estimand == "rank") {
    hm <- if (k == 2) pr$ci_method[!is.na(pr$ci_method %||% NA)] else ph_hl_methods
    hl_method <- if (length(unique(hm)) > 1) "mixed" else
      if (length(hm)) hm[1] else NA_character_
  }

  ## --- descriptive table ---------------------------------------------------
  desc <- describe_groups(d$y, d$g)
  desc <- data.frame(Parameter = label, desc, stringsAsFactors = FALSE)

  global <- data.frame(
    Parameter = label, k = k, N = N, n_min = n_min, n_max = n_max,
    Balanced = balanced, Imbalance = ratio, Size_tier = tier,
    Estimand = estimand, Test = pr$test, Statistic = pr$statistic,
    df1 = pr$df1, df2 = pr$df2, P_value = pr$p,
    Contrast = contrast, Est_type = est_type,
    Estimate = est, CI_low = ci[1], CI_high = ci[2], Conf_level = conf_est,
    # A limit of the Hodges-Lehmann interval that is excluded (ties; N8).
    CI_low_open = k == 2 && isTRUE(pr$ci_open[1]),
    CI_high_open = k == 2 && isTRUE(pr$ci_open[2]),
    Effect_size = pr$es, ES_low = pr$es_ci[1], ES_high = pr$es_ci[2],
    ES_type = pr$es_type, ES_magnitude = effect_magnitude(pr$es, pr$es_type),
    Shapiro_p = dg$shapiro_p, Shapiro_status = dg$shapiro_status,
    Levene_p = dg$levene_p, Var_ratio = dg$var_ratio,
    Max_skew = dg$max_skew,
    # for the confidence of the means (NA-3; skew_spread_risk())
    Min_value = dg$min_value, Max_cv = dg$max_cv,
    N_extreme = dg$n_extreme,
    Influence = dg$influence, Sens_flag = sens_flag,
    Robust_test = rb$test,
    Robust_est = if (k == 2) rb$estimate else NA_real_,
    Robust_low = if (k == 2) rb$ci[1] else NA_real_,
    Robust_high = if (k == 2) rb$ci[2] else NA_real_,
    Robust_p = rb$p,
    P_perm = perm$p, Perm_stat = perm$statistic,
    N_perm = if (n_perm > 0) perm$n_valid else NA_integer_,
    Perm_exact = if (n_perm > 0) isTRUE(perm$exact) else NA,
    P_perm_min = if (n_perm > 0) perm$p_min else NA_real_,
    # How the Hodges-Lehmann intervals were computed (N11b): "exact",
    # "asymptotic" or, over the pairs of k > 2, "mixed".
    HL_method = hl_method,
    # two groups, the smaller one at least twice as variable (NA-10)
    Small_noisier = small_noisier,
    stringsAsFactors = FALSE
  )

  rationale <- selection_rationale(global, dg, n_perm, seed)
  if (has_reference) {
    rationale <- c(rationale, list(note("rat_reference", level = lv[1])))
  }
  if (comparisons == "control" && k > 2) {
    # means: the maximum |t| (NA-14)
    rationale <- c(rationale, list(note(paste0("rat_control_", estimand,
                                               if (estimand == "mean") "_maxt"),
                                        level = lv[1], m = k - 1)))
  }
  # (the interval against the control is that of the maximum |t|, NA-14)
  if (estimand == "mean") rationale <- c(rationale, list(note("rat_es_d_av_maxt")))
  # which Hodges-Lehmann computation was used, and why (N11b)
  if (!is.na(hl_method)) {
    rationale <- c(rationale, list(note(paste0("rat_hl_", hl_method),
                                        max = HL_EXACT_MN_MAX)))
  }

  list(global = global, posthoc = ph, desc = desc, data = d, diagnostics = dg,
       label = label, group = group, notes = notes, rationale = rationale,
       control = control, planning = planning, comparisons = comparisons,
       # Dunn instead of Mann-Whitney (NA-4), and the smallest adjusted p
       # its pairs can reach
       rank_dunn = rank_dunn, pairs_min_p = dunn_pmin,
       # why the pairs failed (NB-8), or NULL
       failed_pairs = ph_error)
}

#' "Why was this analysis selected?" -- the reasons, as translatable notes.
#'
#' Written from the result itself, so the explanation can never describe a
#' method the engine did not use.
selection_rationale <- function(row, dg, n_perm, seed) {
  out <- list(note(paste0("rat_method_", row$Test)))

  imb <- imbalance_level(row$Imbalance)
  out <- c(out, list(note(paste0("rat_imb_", imb), nmin = row$n_min,
                          nmax = row$n_max)))
  if (!identical(imb, "balanced") && row$Estimand != "rank") {
    out <- c(out, list(note("rat_imb_welch")))
  }
  if (rank_spread_risk(row$Estimand, row$Imbalance, row$Var_ratio)) {
    out <- c(out, list(note("rat_rank_spread", x = round(row$Var_ratio, 1))))
  }

  out <- c(out, list(note(paste0("rat_size_", row$Size_tier), n = row$n_min)))

  out <- c(out, list(note(if (identical(dg$shapiro_status, "too_large")) {
    "rat_diag_large"
  } else "rat_diag_not_gates")))

  if (identical(row$Robust_test, "trim_na")) {
    out <- c(out, list(note("rat_robust_na", n = row$n_min)))
  } else if (isTRUE(row$Sens_flag)) {
    reasons <- list()
    if ("extremes" %in% dg$sens_reasons) {
      reasons <- c(reasons, list(note("rat_reason_extremes", n = dg$n_extreme)))
    }
    if ("influence" %in% dg$sens_reasons) {
      reasons <- c(reasons, list(note("rat_reason_influence",
                                      x = round(dg$influence, 2))))
    }
    if ("skew" %in% dg$sens_reasons) {
      reasons <- c(reasons, list(note("rat_reason_skew",
                                      x = round(dg$max_skew, 2))))
    }
    out <- c(out, list(note("rat_robust_added")), reasons,
             list(note("rat_robust_retained")))
  } else {
    out <- c(out, list(note(paste0("rat_alt_", ROBUST_ALTERNATIVE[[row$Estimand]]))))
  }

  if (n_perm > 0 && isTRUE(row$Perm_exact)) {
    out <- c(out, list(note("rat_perm_exact", n = row$N_perm,
                            pmin = signif(row$P_perm_min, 3))))
  } else if (n_perm > 0 && !is.na(row$Perm_stat)) {
    out <- c(out, list(note(paste0("rat_", row$Perm_stat), n = n_perm,
                            seed = seed)))
  }
  out
}

#' Adjust p-values within each hypothesis family.
#'
#' @param p p-values, one per response.
#' @param roles role of each response ("primary", "secondary", "exploratory").
#' @param adjust named vector: the method for confirmatory families (primary,
#'   secondary) and for the exploratory one.
#' @param tested which hypotheses count in the size of their family: by
#'   default those with a p-value. analyse_family() also counts a test that
#'   ran without giving one (a NaN of Welch's ANOVA with a group without
#'   spread, NA-6), so that the family keeps the m of its design.
#' @return list with p_adj, method and m (the size of each family).
adjust_by_family <- function(p, roles, adjust = c(confirmatory = "holm",
                                                  exploratory = "BH"),
                             tested = !is.na(p)) {
  p_adj <- p
  method <- character(length(p))
  m <- integer(length(p))
  for (r in unique(roles)) {
    i <- which(roles == r)
    meth <- if (r == "exploratory") adjust[["exploratory"]] else adjust[["confirmatory"]]
    ok <- i[!is.na(p[i])]
    m_r <- sum(tested[i] | !is.na(p[i]))
    m[i] <- m_r
    method[i] <- if (m_r > 1) meth else "none"
    if (length(ok) && m_r > 1 && meth != "none") {
      p_adj[ok] <- stats::p.adjust(p[ok], method = meth, n = m_r)
    }
  }
  list(p_adj = p_adj, method = method, m = m)
}

#' The level of the interval that goes with an adjusted p-value (Numora 2.4.0,
#' to-do N5).
#'
#' With two groups the contrast is the answer that the family corrects, so its
#' interval has to carry the same correction as its p:
#'   Bonferroni   1 - alpha / m: excludes zero exactly when the adjusted p of
#'                an interval that inverts the test (Welch, Yuen) is < alpha
#'   Holm         the same Bonferroni level. Holm has no interval of its own
#'                (Strassburger & Bretz, 2008): an interval without zero implies
#'                a Holm p below alpha, but a Holm p below alpha can come with
#'                zero inside the interval
#'   BH           the FCR-adjusted level of Benjamini & Yekutieli (2005),
#'                1 - R alpha / m with R the number of responses the family
#'                selects (Bonferroni when it selects none): every selected
#'                response has p <= R alpha / m and every other one p above it,
#'                so the interval excludes zero exactly when the BH p is < alpha
#'
#' @param method,m the correction and the size of the family (adjust_by_family()).
#' @param n_selected the responses of the family with an adjusted p below alpha
#'   (used by BH only).
#' @return list(conf, type): type is NA when nothing is adjusted (a family of
#'   one, or the correction "none").
family_ci_level <- function(alpha, method, m, n_selected = 0L) {
  if (!isTRUE(m > 1) || is.na(method) || method %in% c("none", "")) {
    return(list(conf = 1 - alpha, type = NA_character_))
  }
  if (identical(method, "BH")) {
    return(list(conf = 1 - max(1L, n_selected) * alpha / m, type = "fcr"))
  }
  list(conf = 1 - alpha / m, type = "bonferroni")
}

#' Recompute the interval of a two-group contrast (and of its effect size) at
#' the level of its family, in place in the global row and the control block.
#'
#' @param r one element of the results of analyse_family().
#' @param lvl family_ci_level().
#' @return list(global = the updated row, control, notes).
adjust_two_group_ci <- function(r, row, lvl, seed, alpha = 0.05) {
  d <- r$data
  parts <- split(d$y, d$g)
  pr <- two_group_inference(parts[[1]], parts[[2]], row$Estimand, lvl$conf, seed)
  ci <- pr$ci %||% c(NA_real_, NA_real_)
  row$CI_low <- ci[1]
  row$CI_high <- ci[2]
  op <- pr$ci_open %||% c(FALSE, FALSE)
  row$CI_low_open <- isTRUE(op[1])
  row$CI_high_open <- isTRUE(op[2])
  # The exact Hodges-Lehmann interval reaches its own level.
  row$Conf_level <- if (identical(row$Estimand, "rank") &&
                        is.finite(pr$conf_achieved %||% NA_real_)) {
    pr$conf_achieved
  } else lvl$conf
  row$CI_type <- lvl$type
  es_ci <- pr$es_ci %||% c(NA_real_, NA_real_)
  row$ES_low <- es_ci[1]
  row$ES_high <- es_ci[2]
  row$ES_CI_type <- lvl$type
  row$ES_conf <- lvl$conf

  notes <- r$notes
  if (identical(row$Estimand, "rank") &&
      identical(pr$ci_status, "not_estimable") && is.finite(row$Estimate)) {
    notes <- c(notes, list(note("note_hl_family_not_estimable",
                                conf = round(100 * lvl$conf, 1))))
  }
  if (identical(row$Estimand, "rank") && identical(pr$ci_status, "empty")) {
    keep <- !vapply(notes, function(n) identical(n$key, "note_hl_ties_empty"),
                    logical(1))
    notes <- c(notes[keep], list(note("note_hl_ties_empty",
                                      conf = round(100 * lvl$conf, 1))))
  }

  # Each treatment against the control, with two groups: the same contrast,
  # the same level, and the p-value of the family.
  ct <- r$control
  if (!is.null(ct) && nrow(ct) == 1) {
    cc <- control_comparisons(d, lvl$conf, tost = FALSE)
    if (!is.null(cc) && nrow(cc) == 1) {
      for (f in c("CI_low", "CI_high", "Conf_level", "ES_low", "ES_high", "Pct",
                  "Pct_low", "Pct_high", "Pct_method", "Pct_status")) {
        ct[[f]] <- cc[[f]]
      }
    }
    ct$P_adjusted <- row$P_adj
    ct$m <- row$Family_size
    ct$Adjust_method <- row$P_adjust_method
    # the equivalence test is corrected in the family by family_pairs_mean()
    # (NA-17), at alpha / m
  }
  list(global = row, control = ct, notes = notes)
}

#' Are the pairs of this response corrected together with those of the other
#' responses of its family? Yes in a family of several responses whose
#' correction controls the familywise error (Holm or Bonferroni); a family
#' corrected with BH controls the false discovery rate of its global tests,
#' and its pairs keep the correction within the response (the methods say
#' so). A response that was tested but has no global p (a group without
#' spread, NA-6) is in the family too, with its pairs.
pairs_in_family <- function(row) {
  isTRUE(row$Family_size > 1) && !is.na(row$Test) &&
    !identical(row$Test, "not_applicable") &&
    isTRUE(row$P_adjust_method %in% c("holm", "bonferroni"))
}

#' The number of pairs of one response in its family: those of its
#' comparisons with three groups or more, its single contrast with two.
family_pairs_count <- function(k, comparisons) {
  if (!isTRUE(k > 2)) return(1L)
  as.integer(if (identical(comparisons, "control")) k - 1 else choose(k, 2))
}

#' The pairs of every response of a family, corrected across the responses
#' (Numora 1.2.1, NA-3).
#'
#' Games-Howell, and Yuen or Mann-Whitney with Holm, control the familywise
#' error over the pairs of ONE response. Up to 1.1.0 nothing more was done
#' with three groups or more, while the methods said that the error of the
#' family was controlled (with three primary responses, four groups and five
#' units, a pair came out significant under the null hypothesis in 16 % of
#' the data sets). Numora 1.2.0 compared each response at alpha / m
#' (Bonferroni over the m responses). Since 1.2.1 it depends on the estimand:
#'
#'   mean      each response at alpha / m, as in 1.2.0 (family_pairs_mean()):
#'             Games-Howell at alpha / m is more powerful than Holm over the
#'             pairs with Welch's t, because it uses the correlation among
#'             the pairs of one response
#'   trimmed,  the pairs of all the responses of the family form a single
#'   rank      family of M hypotheses: each pair is tested on its own (Yuen,
#'             Mann-Whitney) and the family's correction (Holm, or
#'             Bonferroni when that is the one chosen) is applied to its
#'             unadjusted p over the M pairs at once. Holm, step by step,
#'             controls the familywise error in the strong sense whatever the
#'             dependence and is never less powerful than Bonferroni over the
#'             same M pairs; here, as powerful as alpha / m per response
#'
#' In the pooled family a response with two groups brings its single contrast
#' (its global p) into the count, so that the pairs of the others are
#' corrected for it too; its own p keeps the correction of the global tests.
#' Holm has no compatible intervals of its own (Strassburger & Bretz, 2008):
#' the interval of each pair (and of its effect size) is the Bonferroni one,
#' at 1 - alpha / M, so an interval without zero implies an adjusted p below
#' alpha, and an adjusted p below alpha may come with zero inside its
#' interval, never the other way round.
#'
#' @param results the results of analyse_family(), one per response.
#' @param global the global table, with the family columns.
#' @return results, with posthoc, control, planning and notes updated.
family_pairs_pool <- function(results, global, alpha, seed, estimand,
                              comparisons, tost, tost_margin, extra = NULL) {
  for (fam_name in unique(global$Family)) {
    idx <- which(global$Family == fam_name)
    idx <- idx[vapply(idx, function(i) pairs_in_family(global[i, , drop = FALSE]),
                      logical(1))]
    if (!length(idx)) next
    if (identical(estimand, "mean")) {
      results <- family_pairs_mean(results, global, idx, alpha, seed, comparisons,
                                   tost, tost_margin)
      next
    }
    meth <- global$P_adjust_method[idx[1]]
    fm <- global$Family_size[idx[1]]
    nms <- global$Parameter[idx]
    cmp <- vapply(nms, function(nm) results[[nm]]$comparisons %||% comparisons,
                  character(1))
    n_pairs <- mapply(family_pairs_count, global$k[idx], cmp)
    # and the pairs of the censored responses of the family (F-3)
    M <- sum(n_pairs) + sum(extra$n_pairs[extra$Family %in% fam_name])
    conf_pair <- 1 - alpha / M

    ## --- the pairs, each on its own, and the correction over all of them -----
    raw_ph <- vector("list", length(idx))
    raw_p <- vector("list", length(idx))
    pmin_j <- vector("list", length(idx))
    # why the pairs of a response could not join the family, or Dunn (NB-8)
    fail_pairs <- rep(NA_character_, length(idx))
    fail_dunn <- rep(NA_character_, length(idx))
    for (j in seq_along(idx)) {
      i <- idx[j]
      d <- results[[nms[j]]]$data
      if (global$k[i] > 2) {
        ph <- if (!is.null(d)) {
          tryCatch(posthoc_for(estimand, d, conf_pair, seed, cmp[[j]], adjust = FALSE),
                   error = function(e) e)
        }
        if (inherits(ph, "error")) {
          fail_pairs[j] <- error_brief(ph)
          ph <- NULL
        }
        if (!is.null(ph) && nrow(ph) != n_pairs[j]) {
          fail_pairs[j] <- paste(nrow(ph), "/", n_pairs[j])
          ph <- NULL
        }
        raw_ph[j] <- list(ph)
        raw_p[[j]] <- if (is.null(ph)) rep(NA_real_, n_pairs[j]) else ph$P_adjusted
      } else {
        raw_p[[j]] <- global$P_value[i]
      }
      if (identical(estimand, "rank") && !is.null(d)) {
        nn <- table(d$g)
        lv <- names(nn)[nn > 0]
        pr <- if (length(lv) > 2) {
          if (identical(cmp[[j]], "control")) control_pairs(lv) else level_pairs(lv)
        } else level_pairs(lv)
        pmin_j[[j]] <- apply(pr, 2, function(p) hl_min_p(nn[[p[1]]], nn[[p[2]]]))
      }
    }
    # Dunn instead of Mann-Whitney (NA-4) when no Mann-Whitney pair of the
    # whole family can pass the first step of the correction (M times its
    # smallest attainable p not below alpha): then the correction could
    # reject none of them, whatever the data. The pairs of every response
    # with more than two groups go to Dunn, each with its unadjusted exact
    # permutation p, and the correction over the M pairs is the same.
    pmin_all <- unlist(pmin_j)
    pm_mw <- if (length(pmin_all)) min(1, M * min(pmin_all)) else NA_real_
    fam_dunn <- identical(estimand, "rank") && rank_pairs_use_dunn(pm_mw, alpha)
    if (fam_dunn) {
      for (j in seq_along(idx)) {
        if (global$k[idx[j]] <= 2 || is.null(raw_ph[[j]])) next
        ph <- tryCatch(rank_pairs_to_dunn(raw_ph[[j]], results[[nms[j]]]$data,
                                          seed, adjust = FALSE),
                       error = function(e) e)
        if (inherits(ph, "error")) {
          fail_dunn[j] <- error_brief(ph)
          next
        }
        raw_ph[j] <- list(ph)
        raw_p[[j]] <- ph$P_adjusted
        pmin_j[[j]] <- attr(ph, "dunn_min_p")
      }
      pmin_all <- unlist(pmin_j)
    }
    p_all <- unlist(raw_p)
    n_test <- sum(!is.na(p_all))
    adj <- if (n_test) {
      stats::p.adjust(p_all, method = meth, n = max(M, n_test))
    } else p_all
    # the smallest adjusted p that any pair of the family can reach with
    # ranks (NA-4): the correction multiplies the smallest p by M
    min_p <- if (length(pmin_all)) min(1, M * min(pmin_all)) else NA_real_

    pos <- 0
    for (j in seq_along(idx)) {
      n_j <- length(raw_p[[j]])
      adj_j <- adj[pos + seq_len(n_j)]
      pos <- pos + n_j
      ph <- raw_ph[[j]]
      # The pairs of this response keep the correction within the response
      # only, and it is said (NB-8); without pairs at all, analyse_family()
      # says so (note_pairs_failed).
      if (global$k[idx[j]] > 2 && is.null(ph) && !is.na(fail_pairs[j]) &&
          !is.null(results[[nms[j]]]$posthoc)) {
        results[[nms[j]]]$notes <- c(results[[nms[j]]]$notes,
          list(note("note_pairs_family_failed", msg = fail_pairs[j])))
      }
      if (global$k[idx[j]] <= 2 || is.null(ph)) next
      nm <- nms[j]
      r <- results[[nm]]
      d <- r$data
      ph$P_adjusted <- adj_j
      ph$Family_m <- fm
      ph$Family_pairs <- M
      ph$Family_adjust <- meth
      r$posthoc <- data.frame(Parameter = r$label, ph, stringsAsFactors = FALSE)
      r$pairs_min_p <- min_p
      # the choice of Dunn is the family's (NA-4), not the response's
      r$rank_dunn <- identical(ph$Method[1], "Dunn (Holm)")
      r$notes <- Filter(function(n) !identical(n$key, "note_rank_pairs_dunn"), r$notes)
      if (r$rank_dunn) {
        r$notes <- c(r$notes, list(note("note_rank_pairs_dunn_family",
                                        pmw = signif(pm_mw, 3), alpha = alpha,
                                        n = M)))
      } else if (!is.na(fail_dunn[j])) {
        r$notes <- c(r$notes, list(note("note_dunn_failed", msg = fail_dunn[j])))
      }
      if (identical(estimand, "rank") && any(is.finite(ph$Estimate) & is.na(ph$CI_low))) {
        r$notes <- c(r$notes, list(note("note_hl_family_not_estimable",
                                        conf = round(100 * conf_pair, 1))))
      }
      # (no control block and no planning here: both belong to the means,
      # which family_pairs_mean() corrects)
      r$notes <- c(r$notes, list(note("note_pairs_family", m = fm, n = M,
                                      method = ADJUST_NAMES[[meth]] %||% meth,
                                      conf = round(100 * conf_pair, 1))))
      results[[nm]] <- r
    }
  }
  results
}

#' The pairs of means of the responses of a family, each response at
#' alpha / m (Numora 1.2.0 and, by decision of 05-10-2026, 1.2.1; NA-3).
#'
#' Holm over every pair with Welch's t per pair (what family_pairs_pool()
#' does with the other estimands) controlled the error but was less powerful
#' than Games-Howell at alpha / m, which uses the correlation among the pairs
#' of one response (the studentized range): in simulation, with three
#' primary responses, four groups of 5 and a shift of 2 SD between two of
#' them, 0.206 against 0.252
#' (Developer/Numora/tests/simulation/na3/LEEME.md). So with means each
#' response keeps its own method -- Games-Howell for every pair, Welch's t
#' with the maximum-|t| adjustment against a control (NA-14) -- and is
#' compared at alpha / m (Bonferroni over the m responses of the family): its
#' adjusted p-values are multiplied by m and its intervals are built at
#' 1 - alpha / m, the simultaneous ones of Games-Howell or of the maximum |t|,
#' so they agree with the p-values. The error over every pair of every
#' response is at most alpha whatever their dependence. The equivalence tests
#' (TOST) of the family go to alpha / m too (NA-17), and the planning of the
#' next trial uses the same level.
#'
#' @param idx the rows of the global table of the responses of one family
#'   whose pairs are corrected across it (pairs_in_family()).
#' @return results, with posthoc, control, planning and notes updated.
family_pairs_mean <- function(results, global, idx, alpha, seed, comparisons,
                              tost, tost_margin) {
  fm <- global$Family_size[idx[1]]
  conf_f <- 1 - alpha / fm
  for (i in idx) {
    nm <- global$Parameter[i]
    r <- results[[nm]]
    d <- r$data
    if (is.null(d)) next
    if (global$k[i] <= 2) {
      # two groups: the contrast is corrected with the global tests; its
      # equivalence test, by the m responses of the family
      ct <- r$control
      if (isTRUE(tost) && !is.null(ct) && nrow(ct) && any(is.finite(ct$P_tost))) {
        ct$P_tost_adj <- pmin(1, fm * ct$P_tost)
        ct$Equivalent <- ct$P_tost_adj < alpha
        results[[nm]]$control <- ct
      }
      next
    }
    if (is.null(r$posthoc)) next
    cmp <- r$comparisons %||% comparisons
    ph <- posthoc_for("mean", d, conf_f, seed, cmp)
    if (is.null(ph) || !nrow(ph)) next
    ph$P_adjusted <- pmin(1, fm * ph$P_adjusted)
    ph$Family_m <- fm
    r$posthoc <- data.frame(Parameter = r$label, ph, stringsAsFactors = FALSE)
    if (!is.null(r$control)) {
      cc <- control_comparisons(d, conf_f, tost = tost, margin = tost_margin,
                                seed = seed)
      if (!is.null(cc)) {
        cc$P_adjusted <- pmin(1, fm * cc$P_adjusted)
        if (isTRUE(tost)) {
          cc$P_tost_adj <- pmin(1, fm * cc$P_tost_adj)
          cc$Equivalent <- cc$P_tost_adj < alpha
        }
        cc$Family_m <- fm
        r$control <- data.frame(Parameter = r$label, cc, stringsAsFactors = FALSE)
      }
    }
    if (!is.null(r$planning)) {
      k <- nlevels(d$g)
      m_pairs <- if (identical(cmp, "control")) k - 1 else choose(k, 2)
      pl <- mde_planning(d, alpha = alpha, m = m_pairs * fm)
      if (!is.null(pl)) {
        r$planning <- data.frame(r$planning[, c("Parameter", "Reference")], pl,
                                 stringsAsFactors = FALSE)
      }
    }
    r$notes <- c(r$notes, list(note("note_pairs_family_mean", m = fm,
                                    conf = round(100 * conf_f, 1))))
    results[[nm]] <- r
  }
  results
}

#' The smallest adjusted p that the Mann-Whitney pairs of a response can
#' reach with its group sizes (Numora 1.2.0, NA-4): Holm multiplies the
#' smallest p of the m pairs by m, and each pair cannot go below the exact
#' 2 / choose(n1 + n2, n1) (hl_min_p()). With four groups of four, 6 x 2/70 =
#' 0.17: no pair can be significant, whatever the data. With the pairs
#' corrected together with those of the other responses of the family
#' (family_pairs_pool(), NA-3), by the M pairs of the family.
#'
#' @param r one element of the results of analyse_family().
#' @return the smallest attainable adjusted p, or NA (not rank, or two groups).
rank_pairs_min_p <- function(r, estimand) {
  ph <- r$posthoc_all %||% r$posthoc
  if (!identical(estimand, "rank") || is.null(ph) || !nrow(ph) || is.null(r$data)) {
    return(NA_real_)
  }
  if (!is.null(r$pairs_min_p)) return(r$pairs_min_p)
  n <- table(r$data$g)
  pmin_pair <- mapply(function(a, b) hl_min_p(n[[a]], n[[b]]), ph$Group_1, ph$Group_2)
  min(1, nrow(ph) * min(pmin_pair))
}

#' Analyse a family of response variables against the same factor.
#'
#' Responses are grouped into HYPOTHESIS FAMILIES -- primary, secondary,
#' exploratory -- and the p-values are adjusted within each family, not across
#' everything at once: a confirmatory claim should not be diluted by the
#' exploratory responses measured next to it. Holm controls the familywise
#' error and is the default for the confirmatory families; Benjamini-Hochberg
#' controls the false discovery rate and is the default for the exploratory one.
#'
#' @param roles named character vector: the role of each response. Responses
#'   without one are primary.
#' @param adjust methods for the confirmatory and exploratory families.
#' @param pairwise when pairwise comparisons are shown for k > 2: "always",
#'   "omnibus" (only after an omnibus adjusted p below alpha) or "never". They
#'   are always computed, because the sensitivity analysis needs them.
#' @param unit the decision on the experimental unit (unit_decision()), used
#'   for the explanation of each analysis.
#' @param reference,comparisons,tost,tost_margin the reference (control)
#'   level and how the groups are compared; see analyse_response().
#' @param extra the hypotheses of the same families tested elsewhere (the
#'   censored responses analysed with survival methods): data frame with
#'   Parameter, Family, P_value and n_pairs. They count in the correction of
#'   their family, global p and pairs, as one family (F-3 of the audit of
#'   18-10-2026); `extra_adj` in the result gives their adjusted p.
#' @return list with global, desc, posthoc, results, notes, rationale, control
#'   (each treatment against the control), planning and extra_adj.
analyse_family <- function(data, responses, group,
                           estimand    = "mean",
                           alpha       = 0.05,
                           n_perm      = 4999,
                           seed        = 1234,
                           pairwise    = "always",
                           roles       = NULL,
                           adjust      = c(confirmatory = "holm",
                                           exploratory = "BH"),
                           unit        = NULL,
                           progress    = NULL,
                           reference   = NULL,
                           comparisons = "all",
                           tost        = FALSE,
                           tost_margin = TOST_MARGIN_DEFAULT,
                           extra       = NULL) {

  stopifnot(all(c(responses, group) %in% names(data)))
  responses <- unique(responses)
  n_resp <- length(responses)
  pairwise <- match.arg(pairwise, PAIRWISE_MODES)
  comparisons <- match.arg(comparisons, COMPARISON_MODES)

  role_of <- stats::setNames(rep("primary", n_resp), responses)
  if (length(roles)) {
    hit <- intersect(names(roles), responses)
    role_of[hit] <- roles[hit]
  }

  results <- lapply(seq_along(responses), function(i) {
    p <- responses[i]
    sub_progress <- if (is.null(progress)) NULL else function(frac) {
      progress((i - 1 + frac) / n_resp, p)
    }
    analyse_response(data, response = p, group = group, label = p,
                     estimand = estimand, alpha = alpha, n_perm = n_perm,
                     seed = seed, progress = sub_progress,
                     reference = reference, comparisons = comparisons,
                     tost = tost, tost_margin = tost_margin)
  })
  names(results) <- responses

  global <- do.call(rbind, lapply(results, function(r) r$global))
  rownames(global) <- NULL

  global$Family <- unname(role_of[global$Parameter])
  # with the hypotheses of the same families tested elsewhere: the censored
  # responses (F-3, 18-10-2026). Until then each part was corrected on its
  # own, and a family of three came out as one of one and one of two.
  ex <- if (!is.null(extra) && nrow(extra)) extra
  gi <- seq_len(nrow(global))
  adj <- adjust_by_family(c(global$P_value, ex$P_value), c(global$Family, ex$Family),
                          adjust,
                          tested = c(!is.na(global$Test) &
                                       global$Test != "not_applicable",
                                     !is.na(ex$P_value)))
  global$P_adj <- adj$p_adj[gi]
  global$P_adjust_method <- adj$method[gi]
  global$Family_size <- adj$m[gi]
  extra_adj <- if (!is.null(ex)) {
    data.frame(Parameter = ex$Parameter, Family = ex$Family,
               P_adj = adj$p_adj[-gi], P_adjust_method = adj$method[-gi],
               m = adj$m[-gi], stringsAsFactors = FALSE)
  }

  ## --- the interval of a two-group contrast, at the level of its p ---------
  # (Numora 2.4.0, to-do N5.) Until then the p-value of a two-group
  # response was corrected within its family and its interval was the
  # unadjusted 95 % one. With three groups or more the family corrects the
  # global test, and the pairs are corrected within the response and, in a
  # family of several responses with Holm or Bonferroni, across them: means
  # at alpha / m, the other estimands with Holm over every pair of the family
  # (family_pairs_pool(), Numora 1.2.1, NA-3).
  global$CI_type <- NA_character_
  global$ES_CI_type <- NA_character_
  global$ES_conf <- ifelse(is.finite(global$ES_low), 1 - alpha, NA_real_)
  n_sel <- tapply(c(global$P_adj, extra_adj$P_adj) < alpha,
                  c(global$Family, extra_adj$Family), sum, na.rm = TRUE)
  for (nm in names(results)) {
    r <- results[[nm]]
    # r$control keeps the correction control_comparisons() gave it (maxt, NA-14)
    i <- which(global$Parameter == nm)
    row <- global[i, , drop = FALSE]
    lvl <- family_ci_level(alpha, row$P_adjust_method, row$Family_size,
                           n_sel[[row$Family]])
    if (row$k == 2 && !is.na(row$Test) && row$Test != "not_applicable" &&
        !is.na(lvl$type) && !is.null(r$data)) {
      upd <- adjust_two_group_ci(r, row, lvl, seed, alpha)
      global[i, ] <- upd$global
      r$control <- upd$control
      r$notes <- upd$notes
    }
    # The planning of a two-group response uses the level of its family too
    # (Numora 2.4.0, to-do N7): Bonferroni, 1 - alpha / m, for Holm and
    # also for BH, whose per-test level in the next trial is not known in
    # advance but is never below alpha / m, so the difference is still
    # reached whatever the family selects.
    if (row$k == 2 && !is.null(r$planning) && isTRUE(row$Family_size > 1) &&
        !is.na(row$P_adjust_method) &&
        !(row$P_adjust_method %in% c("none", "")) && !is.null(r$data)) {
      pl <- mde_planning(r$data, alpha = alpha, m = row$Family_size)
      if (!is.null(pl)) {
        r$planning <- data.frame(r$planning[, c("Parameter", "Reference")], pl,
                                 stringsAsFactors = FALSE)
      }
    }
    r$global <- global[i, , drop = FALSE]
    results[[nm]] <- r
  }
  # the pairs of every response of a family corrected with Holm or
  # Bonferroni, across its responses (NA-3), and its equivalence tests (NA-17)
  results <- family_pairs_pool(results, global, alpha, seed, estimand,
                               comparisons, tost, tost_margin, extra = ex)

  ## --- pairwise display and compact letters ------------------------------
  for (nm in names(results)) {
    r <- results[[nm]]
    row <- global[global$Parameter == nm, , drop = FALSE]
    r$posthoc_all <- r$posthoc
    shown <- !is.null(r$posthoc) && (
      pairwise == "always" ||
      (pairwise == "omnibus" && isTRUE(row$P_adj < alpha))
    )
    if (!shown) r$posthoc <- NULL
    # Pairs that would be shown and could not be computed (NB-8): said, and
    # no letters below («a» for all would read as «no difference»)
    if (!is.null(r$failed_pairs) && is.null(r$posthoc) && (
      pairwise == "always" ||
      (pairwise == "omnibus" && isTRUE(row$P_adj < alpha)))) {
      r$notes <- c(r$notes, list(note("note_pairs_failed", msg = r$failed_pairs)))
    }

    # Mann-Whitney pairs with so few units that none can reach alpha after
    # Holm (NA-4): said with the smallest p they can reach, and no letters
    # («a» for all would read as «no difference» when nothing could differ).
    # With Dunn (NA-4) the same, when even its pairs cannot reach alpha.
    pm <- rank_pairs_min_p(r, estimand)
    powerless <- isTRUE(pm >= alpha)
    if (powerless) {
      r$notes <- c(r$notes, list(note(if (isTRUE(r$rank_dunn))
                                        "note_rank_pairs_min_p_dunn"
                                      else "note_rank_pairs_min_p",
                                      pmin = signif(pm, 3), alpha = alpha)))
    }

    if (!is.null(r$desc)) {
      means <- stats::setNames(r$desc$Mean, r$desc$Group)
      lv <- r$desc$Group
      letters_v <- if (row$k == 2) {
        if (isTRUE(row$P_adj < alpha)) {
          stats::setNames(c("a", "b")[rank(-means, ties.method = "first")], lv)
        } else stats::setNames(rep("a", 2), lv)
      } else if (identical(r$comparisons %||% comparisons, "control")) {
        # Letters summarise ALL pairs; against a control only k - 1 of them
        # were tested, so no letter display is defined. (A response whose
        # control was missing fell back to every pair: r$comparisons.)
        stats::setNames(rep(NA_character_, length(lv)), lv)
      } else if (powerless) {
        stats::setNames(rep(NA_character_, length(lv)), lv)
      } else if (!is.null(r$posthoc)) {
        cl <- compact_letters(lv, r$posthoc$Group_1, r$posthoc$Group_2,
                              r$posthoc$P_adjusted, means = means, alpha = alpha)
        # No letters rather than letters that claim something (NA-2, NA-6)
        if (!is.null(attr(cl, "letters_na"))) {
          r$notes <- c(r$notes, list(note(paste0("note_letters_na_",
                                                 attr(cl, "letters_na")))))
        }
        cl
      } else if (pairwise == "never" || !is.null(r$failed_pairs)) {
        stats::setNames(rep(NA_character_, length(lv)), lv)
      } else {
        stats::setNames(rep("a", length(lv)), lv)
      }
      r$desc$Letter <- as.character(letters_v[r$desc$Group])
    }

    r$rationale <- c(
      if (!is.null(unit$rationale)) {
        list(do.call(note, c(list(unit$rationale), unit$args %||% list())))
      },
      r$rationale
    )
    if (row$Family_size > 1 && !is.na(row$P_value)) {
      r$rationale <- c(r$rationale, list(note(
        paste0("rat_family_", row$Family), m = row$Family_size,
        # A proper name, the same in every language: notes carry their
        # arguments untranslated.
        method = ADJUST_NAMES[[row$P_adjust_method]] %||% row$P_adjust_method
      )))
      if (!is.na(row$CI_type %||% NA_character_)) {
        r$rationale <- c(r$rationale, list(note(
          paste0("rat_family_ci_", row$CI_type),
          conf = round(100 * row$Conf_level, 1))))
      }
    }
    results[[nm]] <- r
  }

  desc <- do.call(rbind, lapply(results, function(r) r$desc))
  if (!is.null(desc)) rownames(desc) <- NULL

  bind_pairs <- function(field) {
    ph_list <- lapply(results, function(r) r[[field]])
    ph_list <- ph_list[!vapply(ph_list, is.null, logical(1))]
    if (!length(ph_list)) return(NULL)
    # the pairs corrected in their family carry Family_m, Family_pairs and
    # Family_adjust (NA-3); the others take them as NA
    cols <- unique(unlist(lapply(ph_list, names)))
    ph_list <- lapply(ph_list, function(x) {
      for (cc in setdiff(cols, names(x))) x[[cc]] <- NA
      x[cols]
    })
    out <- do.call(rbind, ph_list)
    rownames(out) <- NULL
    out
  }

  notes <- unlist(lapply(names(results), function(nm) {
    lapply(results[[nm]]$notes, function(x) c(list(parameter = nm), x))
  }), recursive = FALSE)

  list(results = results, global = global, desc = desc,
       posthoc = bind_pairs("posthoc"), posthoc_all = bind_pairs("posthoc_all"),
       control = bind_pairs("control"), planning = bind_pairs("planning"),
       notes = notes, alpha = alpha, group = group, responses = responses,
       estimand = estimand, pairwise = pairwise, roles = role_of,
       adjust = adjust, reference = reference, comparisons = comparisons,
       tost = isTRUE(tost), tost_margin = tost_margin, extra_adj = extra_adj)
}

#' The contrasts of one response, in a common layout: the single contrast of a
#' two-group comparison, or every pair when there are more groups.
#'
#' Used by the sensitivity analysis and the verdict cards, so both read the
#' same numbers the tables show.
response_contrasts <- function(fam, response) {
  r <- fam$results[[response]]
  g <- fam$global[fam$global$Parameter == response, , drop = FALSE]
  if (!nrow(g) || is.na(g$Test) || g$Test == "not_applicable") return(NULL)
  if (g$k == 2) {
    # The p-value corrected within the family of responses, like its interval
    # (N5); the pairs below carry the correction of their method.
    return(data.frame(
      Parameter = response, Contrast = g$Contrast, Est_type = g$Est_type,
      Estimate = g$Estimate, CI_low = g$CI_low, CI_high = g$CI_high,
      P = if (is.null(g$P_adj)) g$P_value else g$P_adj, ES_type = g$ES_type, Effect_size = g$Effect_size,
      ES_low = g$ES_low, ES_high = g$ES_high, N = g$N,
      CI_low_open = isTRUE(g$CI_low_open), CI_high_open = isTRUE(g$CI_high_open),
      stringsAsFactors = FALSE
    ))
  }
  ph <- r$posthoc_all %||% r$posthoc
  if (is.null(ph) || !nrow(ph)) return(NULL)
  data.frame(
    Parameter = response, Contrast = ph$Contrast, Est_type = ph$Est_type,
    Estimate = ph$Estimate, CI_low = ph$CI_low, CI_high = ph$CI_high,
    P = ph$P_adjusted, ES_type = ph$ES_type, Effect_size = ph$Effect_size,
    ES_low = ph$ES_low, ES_high = ph$ES_high, N = g$N,
    CI_low_open = ph$CI_low_open %||% FALSE,
    CI_high_open = ph$CI_high_open %||% FALSE,
    stringsAsFactors = FALSE
  )
}

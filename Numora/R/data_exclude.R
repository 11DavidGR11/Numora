## ---------------------------------------------------------------------------
## data_exclude.R -- removing rows from the analysis. (UTF-8)
##
## Three independent mechanisms, applied in this order:
##
##   1. manual   rows the user picked one by one
##   2. rules    "remove every row where <column> <operator> <value>"
##   3. filter   the intra-group stability criterion (see data_filter.R)
##
## Nothing here modifies the file on disk: the raw table stays untouched in
## memory and every exclusion is a decision recorded alongside the results, so
## the report and the methods paragraph can declare exactly what was removed.
##
## A rule is a plain list: list(column = , op = , value = , reason = ). Keeping
## it as data rather than as a function means the set of rules can be shown,
## undone, exported and described in words.
##
## EVERY EXCLUSION CARRIES A REASON. The primary analysis uses all observations
## unless there is a documented scientific or quality-control reason to drop
## one; being statistically extreme is not such a reason. Extreme values stay
## in the primary analysis and are examined in the sensitivity analysis
## instead. The reason is recorded with the exclusion and written into the
## report and the methods paragraph.
##
## NA policy: a comparison that cannot be evaluated NEVER removes a row. Only
## the explicit "is_na" operator targets missing values.
## ---------------------------------------------------------------------------

#' Documented reasons for which an observation may be excluded from the
#' primary analysis (quality control, not statistics).
QC_REASONS <- c("instrument_failure", "outside_range", "contamination",
                "protocol_failure", "below_lod", "startup_artefact",
                "other_documented")

#' Is a reason one of the documented ones?
valid_reason <- function(reason) {
  length(reason) == 1 && !is.na(reason) && reason %in% QC_REASONS
}

#' «Below the limit of detection» as the reason of an exclusion (Numora 1.2.0,
#' NB-14): a value < LOD was measured, it is not a value that failed. Leaving
#' it out raises the mean of its group and weakens, or reverses, the
#' differences; the warning points to the methods for censored values.
#'
#' @param exclusions rv$exclusions: rules (each with a reason) and manual
#'   rows with manual_reason.
exclusion_issues <- function(exclusions) {
  lod_rule <- any(vapply(exclusions$rules %||% list(), function(r) {
    identical(r$reason, "below_lod")
  }, logical(1)))
  lod_manual <- length(exclusions$manual %||% integer(0)) > 0 &&
    identical(exclusions$manual_reason, "below_lod")
  if (lod_rule || lod_manual) list(issue("warning", "val_exclusion_below_lod")) else list()
}

# Operators offered for a numeric column, for a categorical one, and for any.
RULE_OPS_NUMERIC     <- c("lt", "le", "gt", "ge", "eq", "ne", "between",
                          "outside")
RULE_OPS_CATEGORICAL <- c("in", "not_in")
RULE_OPS_ANY         <- c("is_na", "not_na")

#' Which operators make sense for a column.
rule_ops_for <- function(x) {
  if (is.numeric(x) || numeric_share(x) == 1) {
    c(RULE_OPS_NUMERIC, RULE_OPS_ANY)
  } else {
    c(RULE_OPS_CATEGORICAL, RULE_OPS_ANY)
  }
}

#' Does an operator need one value, two, or none?
rule_arity <- function(op) {
  if (op %in% c("between", "outside")) 2L
  else if (op %in% RULE_OPS_ANY) 0L
  else 1L
}

#' Rows matching one rule, i.e. the rows the rule would remove.
#'
#' @return a logical vector, never containing NA.
rule_mask <- function(data, rule) {
  n <- nrow(data)
  if (is.null(rule$column) || !rule$column %in% names(data)) {
    return(rep(FALSE, n))
  }
  raw <- data[[rule$column]]

  if (rule$op == "is_na")  return(is.na(raw))
  if (rule$op == "not_na") return(!is.na(raw))

  if (rule$op %in% RULE_OPS_CATEGORICAL) {
    v <- as.character(raw)
    hit <- !is.na(v) & v %in% as.character(rule$value)
    return(if (rule$op == "in") hit else !is.na(v) & !hit)
  }

  x <- as_numeric_response(raw)
  value <- suppressWarnings(as.numeric(rule$value))
  if (!length(value) || anyNA(value)) return(rep(FALSE, n))

  hit <- switch(
    rule$op,
    lt      = x <  value[1],
    le      = x <= value[1],
    gt      = x >  value[1],
    ge      = x >= value[1],
    eq      = x == value[1],
    ne      = x != value[1],
    between = x >= min(value[1:2]) & x <= max(value[1:2]),
    outside = x <  min(value[1:2]) | x >  max(value[1:2]),
    rep(NA, n)
  )
  # An unevaluable comparison must not silently delete an observation.
  ifelse(is.na(hit), FALSE, hit)
}

#' Apply a list of rules.
#'
#' A row is removed when it matches ANY rule, which is how "remove the rows
#' where ..." reads in plain language.
#'
#' @return list with `remove` (logical, rows to drop) and `per_rule` (how many
#'   rows each rule accounts for on its own).
apply_rules <- function(data, rules) {
  n <- nrow(data)
  if (!length(rules)) {
    return(list(remove = rep(FALSE, n), per_rule = integer(0)))
  }
  masks <- lapply(rules, function(r) rule_mask(data, r))
  list(
    remove = Reduce(`|`, masks),
    per_rule = vapply(masks, sum, integer(1))
  )
}

#' Describe a rule in words, in the selected language.
rule_text <- function(rule, lang = DEFAULT_LANG) {
  op <- tr(paste0("op_", rule$op), lang)
  value <- if (rule$op %in% RULE_OPS_ANY) {
    ""
  } else if (rule$op %in% c("between", "outside")) {
    paste(num_fmt(as.numeric(rule$value[1]), 3, lang), "-",
          num_fmt(as.numeric(rule$value[2]), 3, lang))
  } else {
    paste(rule$value, collapse = ", ")
  }
  text <- trimws(paste(rule$column, op, value))
  if (valid_reason(rule$reason)) {
    text <- paste0(text, " (", tr(paste0("qc_", rule$reason), lang), ")")
  }
  text
}

#' Which rows survive every exclusion mechanism except the stability filter.
#'
#' @param manual integer row numbers the user excluded by hand.
#' @return a logical vector over the rows of `data`.
surviving_rows <- function(data, manual = integer(0), rules = list()) {
  keep <- rep(TRUE, nrow(data))
  if (length(manual)) {
    manual <- manual[manual >= 1 & manual <= nrow(data)]
    keep[manual] <- FALSE
  }
  keep & !apply_rules(data, rules)$remove
}

#' Observations before and after every exclusion, per experimental condition.
#'
#' Shaped exactly like the summary returned by filter_stable(), so the existing
#' validation and table code works on it unchanged.
#'
#' @param by grouping columns; when empty the whole table is one row.
exclusion_summary <- function(raw, kept, by = character(0)) {
  if (!length(by)) {
    out <- data.frame(n_before = nrow(raw), n_after = nrow(kept),
                      stringsAsFactors = FALSE)
    out$n_removed <- out$n_before - out$n_after
    return(out)
  }

  key <- function(d) {
    do.call(paste, c(lapply(by, function(b) as.character(d[[b]])),
                     list(sep = " | ")))
  }
  k_raw <- key(raw)
  levels_in_order <- unique(k_raw)
  k_kept <- if (nrow(kept)) key(kept) else character(0)

  first_row <- match(levels_in_order, k_raw)
  out <- data.frame(raw[first_row, by, drop = FALSE], row.names = NULL,
                    stringsAsFactors = FALSE)
  out$n_before <- as.integer(table(factor(k_raw, levels = levels_in_order)))
  out$n_after  <- as.integer(table(factor(k_kept, levels = levels_in_order)))
  out$n_removed <- out$n_before - out$n_after
  out
}

#' A one-line, human description of everything that was excluded.
#'
#' Used by the methods paragraph and by the report, because a manual exclusion
#' that is not declared is not reproducible.
exclusion_sentence <- function(excl, lang = DEFAULT_LANG) {
  if (is.null(excl)) return(NULL)
  parts <- character(0)

  n_manual <- length(excl$manual %||% integer(0))
  if (n_manual > 0) {
    reason <- if (valid_reason(excl$manual_reason)) {
      tr(paste0("qc_", excl$manual_reason), lang)
    } else tr("qc_none", lang)
    parts <- c(parts, tr("excl_sentence_manual", lang, n = n_manual,
                         reason = reason))
  }
  if (length(excl$rules %||% list())) {
    described <- paste(vapply(excl$rules, rule_text, character(1), lang = lang),
                       collapse = "; ")
    parts <- c(parts, tr("excl_sentence_rules", lang, rules = described))
  }
  if (!length(parts)) return(NULL)
  paste(parts, collapse = " ")
}

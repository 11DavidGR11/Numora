## ---------------------------------------------------------------------------
## data_validation.R -- detect statistical problems BEFORE running anything.
##
## The application never fails silently and never hides a statistical problem.
## Every check returns an "issue": a level, a language-neutral message key and
## its arguments. The interface renders them as readable alerts; the report
## carries them next to the results.
##
##   error    the analysis cannot run, or its result would be meaningless
##   warning  the analysis runs, but the result must be read with care
##   info     worth knowing, changes nothing
##
## Keeping the messages as keys (instead of finished sentences) is what makes
## the bilingual interface possible without duplicating the logic.
## ---------------------------------------------------------------------------

#' Build one issue.
issue <- function(level, key, ...) {
  list(level = level, key = key, args = list(...))
}

#' Does this list of issues contain a blocking error?
has_errors <- function(issues) {
  any(vapply(issues, function(i) identical(i$level, "error"), logical(1)))
}

#' Keep only the issues of a given level.
issues_of <- function(issues, level) {
  Filter(function(i) identical(i$level, level), issues)
}

#' Append issues that are not already in a list (same level, key and
#' arguments), so that a check run twice is reported once.
add_issues <- function(issues, new) {
  for (i in new) {
    if (!any(vapply(issues, identical, logical(1), i))) {
      issues <- c(issues, list(i))
    }
  }
  issues
}

#' Checks that concern the file as a whole, independently of any selection.
validate_dataset <- function(df) {
  out <- list()

  if (is.null(df) || !is.data.frame(df)) {
    return(list(issue("error", "val_no_data")))
  }
  if (!nrow(df)) return(list(issue("error", "val_empty_file")))
  if (nrow(df) < 3) {
    out <- c(out, list(issue("error", "val_too_few_rows", n = nrow(df))))
  }
  if (!length(response_candidates(df))) {
    out <- c(out, list(issue("error", "val_no_numeric_column")))
  }
  if (!length(group_candidates(df))) {
    out <- c(out, list(issue("error", "val_no_group_column")))
  }

  dup <- names(df)[duplicated(names(df))]
  if (length(dup)) {
    out <- c(out, list(issue("warning", "val_duplicate_names",
                             cols = paste(unique(dup), collapse = ", "))))
  }

  # A text column holding only numbers is worth flagging when it is meant to be
  # a measurement. A factor whose levels happen to be numbers (a dose, a flow
  # rate) is the normal way of coding a design, so it is left alone: warning
  # about it would train the user to ignore this message.
  text_numeric <- names(df)[vapply(df, function(x) {
    identical(column_type(x), "type_text_numeric") &&
      length(unique(x[!is.na(x)])) > 15
  }, logical(1))]
  if (length(text_numeric)) {
    out <- c(out, list(issue("warning", "val_text_numeric",
                             cols = paste(text_numeric, collapse = ", "))))
  }

  all_missing <- names(df)[vapply(df, function(x) all(is.na(x)), logical(1))]
  if (length(all_missing)) {
    out <- c(out, list(issue("info", "val_empty_columns",
                             cols = paste(all_missing, collapse = ", "))))
  }

  # Cells of a numeric column that are not numbers, column by column and with
  # their count: nothing is replaced, and nothing turns into a missing value
  # without the user being told how many cells it affects.
  prob <- cell_problems(df)
  for (i in seq_len(nrow(prob))) {
    p <- prob[i, ]
    if (p$n_censored > 0) {
      out <- c(out, list(issue("warning", "val_censored_cells", col = p$column,
                               n = p$n_censored, examples = p$ex_censored)))
    }
    if (p$n_comma > 0) {
      out <- c(out, list(issue("warning", "val_decimal_comma_cells",
                               col = p$column, n = p$n_comma,
                               examples = p$ex_comma)))
    }
    if (p$n_text > 0) {
      out <- c(out, list(issue("warning", "val_text_cells_na", col = p$column,
                               n = p$n_text, examples = p$ex_text)))
    }
  }
  # «Inf», «-Inf» and «NaN», which R reads as numbers (NB-5, 16-10): missing,
  # and said, column by column.
  for (nm in names(df)) {
    x <- df[[nm]]
    if (!is.numeric(x) && !numeric_like(x)) next
    nf <- nonfinite_cells(x)
    if (nf$n > 0) {
      out <- c(out, list(issue("warning", "val_nonfinite_cells", col = nm,
                               n = nf$n, examples = nf$examples)))
    }
  }

  # Columns that place the rows in time: the first sign that the rows may be
  # the same units measured again rather than independent units.
  times <- names(time_columns(df))
  if (length(times)) {
    out <- c(out, list(issue("info", "val_time_columns",
                             cols = paste(times, collapse = ", "))))
  }

  # Labels of a possible factor that are very likely the same condition
  # written in two ways ("Control" and "control", "1" and "1.0").
  out <- c(out, label_variant_issues(df, group_candidates(df)))

  out
}

#' One warning per column whose labels hold variants of the same condition
#' (label_variants(); Numora 1.2.0, NA-7 and NB-2).
label_variant_issues <- function(df, cols) {
  out <- list()
  for (nm in intersect(cols, names(df))) {
    v <- label_variants(df[[nm]])
    if (!length(v)) next
    sets <- paste(vapply(v, function(s) paste0("\"", s, "\"", collapse = " / "),
                         character(1)), collapse = "; ")
    out <- c(out, list(issue("warning", "val_label_variants", col = nm,
                             sets = sets)))
  }
  out
}

#' Censored values, decimal commas and other text in the response columns.
#'
#' A censored value or a decimal comma BLOCKS the analysis of its column: the
#' first is not a number and must be resolved at the source, the second is a
#' number read with the wrong decimal mark. The user may explicitly declare the
#' censored values of a column missing (`censored_na`); the column is then
#' analysed without them, with a warning that goes into the report. Other text
#' is read as missing and counted.
#'
#' @param censored_na the response columns whose censored values the user has
#'   declared missing.
#' @param censored_rank the response columns whose censored values the user
#'   asked to treat as a tie below a common limit (stats_censored.R): their
#'   issues come from censored_rank_issues().
#' @return a list of issues.
response_cell_issues <- function(df, responses, censored_na = character(0),
                                 censored_rank = character(0)) {
  out <- list()
  for (r in intersect(responses, names(df))) {
    x <- df[[r]]
    # «Inf», «-Inf», «NaN»: read as missing, and said (NB-5 of the audit of
    # 16-10-2026); they used to stop the analysis with an error of R
    nf <- nonfinite_cells(x)
    if (nf$n > 0) {
      out <- c(out, list(issue("warning", "val_response_nonfinite_na", col = r,
                               n = nf$n, examples = nf$examples)))
    }
    if (is.numeric(x)) next
    a <- numeric_audit(x)
    if (a$n_comma > 0) {
      out <- c(out, list(issue("error", "val_response_decimal_comma", col = r,
                               n = a$n_comma,
                               examples = quote_examples(a$ex_comma))))
    }
    if (a$n_censored > 0 && !(r %in% censored_rank)) {
      out <- c(out, list(if (r %in% censored_na) {
        issue("warning", "val_response_censored_na", col = r,
              n = a$n_censored, examples = quote_examples(a$ex_censored))
      } else {
        issue("error", "val_response_censored", col = r, n = a$n_censored,
              examples = quote_examples(a$ex_censored))
      }))
    }
    if (a$n_number + a$n_comma + a$n_censored == 0) {
      out <- c(out, list(issue("error", "val_response_not_numeric", col = r)))
    } else if (a$n_text > 0) {
      out <- c(out, list(issue("warning", "val_response_text_na", col = r,
                               n = a$n_text,
                               examples = quote_examples(a$ex_text))))
    }
  }
  out
}

#' Checks that concern one response / factor combination.
#'
#' @param df data frame (already filtered, if a filter is active).
#' @param responses selected response columns.
#' @param group selected grouping factor.
#' @param order_col optional sampling-order column.
#' @param max_levels above this, a column is probably not a factor.
#' @param censored_na response columns whose censored values the user has
#'   explicitly declared missing (see response_cell_issues()).
#' @param censored_rank response columns whose censored values are treated
#'   as a tie below a common limit (stats_censored.R).
validate_selection <- function(df, responses, group, order_col = NULL,
                               max_levels = 15, censored_na = character(0),
                               censored_rank = character(0)) {
  out <- list()

  if (!length(responses)) {
    out <- c(out, list(issue("error", "val_no_response_selected")))
  }
  if (is.null(group) || !nzchar(group %||% "")) {
    out <- c(out, list(issue("error", "val_no_group_selected")))
  }
  if (has_errors(out)) return(out)

  missing_cols <- setdiff(c(responses, group), names(df))
  if (length(missing_cols)) {
    return(list(issue("error", "val_missing_columns",
                      cols = paste(missing_cols, collapse = ", "))))
  }
  if (group %in% responses) {
    out <- c(out, list(issue("error", "val_group_is_response", col = group)))
    return(out)
  }

  ## --- the grouping factor -------------------------------------------------
  g <- as_ordered_factor(df[[group]])
  n_levels <- nlevels(droplevels(g[!is.na(g)]))
  if (n_levels < 2) {
    out <- c(out, list(issue("error", "val_group_one_level", col = group)))
    return(out)
  }
  if (n_levels > max_levels) {
    out <- c(out, list(issue("warning", "val_group_many_levels",
                             col = group, n = n_levels)))
  }
  out <- c(out, label_variant_issues(df, group))
  # Rows with a value but no condition, which merged cells of Excel leave
  # behind (NB-13): they cannot enter any group, and are counted.
  has_value <- Reduce(`|`, lapply(intersect(responses, names(df)), function(r) {
    !is.na(as_numeric_response(df[[r]]))
  }), rep(FALSE, nrow(df)))
  no_cond <- sum(is.na(g) & has_value)
  if (no_cond > 0) {
    out <- c(out, list(issue("warning", "val_group_missing_rows", col = group,
                             n = no_cond)))
  }

  ## --- censored values ranked as a tie below the limit ---------------------
  censored_rank <- setdiff(intersect(censored_rank, responses), censored_na)
  if (length(censored_rank)) {
    out <- c(out, censored_rank_issues(df, censored_rank))
    df <- apply_censored_rank(df, censored_rank)$data
  }

  ## --- each response variable ----------------------------------------------
  for (r in responses) {
    x <- df[[r]]
    cells <- response_cell_issues(df, r, censored_na, censored_rank)
    out <- c(out, cells)
    if (has_errors(cells)) next

    y <- as_numeric_response(x)
    ok <- !is.na(y) & !is.na(g)
    if (!any(ok)) {
      out <- c(out, list(issue("error", "val_response_all_missing", col = r)))
      next
    }
    pct_na <- round(100 * mean(is.na(y)), 1)
    if (pct_na > 20) {
      out <- c(out, list(issue("warning", "val_response_missing",
                               col = r, pct = pct_na)))
    }
    # A single value has no SD (NA): not "constant", the level check below
    # reports the groups left with fewer than 2 values.
    if (isTRUE(stats::sd(y[ok]) == 0)) {
      out <- c(out, list(issue("error", "val_response_constant", col = r)))
      next
    }

    counts <- table(droplevels(g[ok]))
    thin <- names(counts)[counts < 2]
    if (length(thin)) {
      out <- c(out, list(issue("warning", "val_levels_dropped", col = r,
                               levels = paste(thin, collapse = ", "))))
    }
    usable <- counts[counts >= 2]
    if (length(usable) < 2) {
      out <- c(out, list(issue("error", "val_not_enough_levels", col = r)))
      next
    }

    # The size of the smallest group is reported as the information it carries,
    # not as a power statement: power depends on an effect size nobody has
    # supplied, and a "low power" label after the fact says nothing the
    # confidence interval does not say better.
    n_min <- min(usable)
    n_max <- max(usable)
    tier <- size_tier(n_min)
    if (n_min < 3) {
      out <- c(out, list(issue("warning", "val_n_below_3", col = r, n = n_min)))
    } else if (tier == "very_small") {
      out <- c(out, list(issue("warning", "val_very_small", col = r, n = n_min)))
    } else if (tier == "small") {
      out <- c(out, list(issue("info", "val_small_sample", col = r, n = n_min)))
    }
    if (imbalance_level(n_max / n_min) == "high") {
      out <- c(out, list(issue("warning", "val_imbalance_high", col = r,
                               nmin = n_min, nmax = n_max)))
    } else if (n_max > n_min) {
      out <- c(out, list(issue("info", "val_unbalanced", col = r,
                               nmin = n_min, nmax = n_max)))
    }

    # A group whose observations are all identical makes Levene's test and the
    # post-hoc confidence intervals degenerate.
    sd_by_group <- tapply(y[ok], droplevels(g[ok]), stats::sd)
    flat <- names(sd_by_group)[!is.na(sd_by_group) & sd_by_group == 0]
    if (length(flat)) {
      out <- c(out, list(issue("warning", "val_constant_group", col = r,
                               levels = paste(flat, collapse = ", "))))
    }
  }

  ## --- the sampling-order column -------------------------------------------
  if (!is.null(order_col) && nzchar(order_col %||% "")) {
    if (!order_col %in% names(df)) {
      out <- c(out, list(issue("warning", "val_order_missing", col = order_col)))
    } else if (numeric_share(df[[order_col]]) < 1 &&
               !inherits(df[[order_col]], c("Date", "POSIXt"))) {
      out <- c(out, list(issue("warning", "val_order_not_sortable",
                               col = order_col)))
    }
  } else {
    out <- c(out, list(issue("info", "val_no_order_column")))
  }

  out
}

#' Checks specific to the factorial (two-way) module.
validate_twoway <- function(df, responses, factor1, factor2) {
  out <- list()

  if (is.null(factor2) || !nzchar(factor2 %||% "")) {
    return(list(issue("error", "val_twoway_needs_second_factor")))
  }
  if (identical(factor1, factor2)) {
    return(list(issue("error", "val_twoway_same_factor")))
  }
  if (!all(c(factor1, factor2) %in% names(df))) {
    return(list(issue("error", "val_missing_columns",
                      cols = paste(setdiff(c(factor1, factor2), names(df)),
                                   collapse = ", "))))
  }

  A <- as_ordered_factor(df[[factor1]])
  B <- as_ordered_factor(df[[factor2]])

  for (r in responses) {
    y <- as_numeric_response(df[[r]])
    ok <- !is.na(y) & !is.na(A) & !is.na(B)
    if (sum(ok) < 4) {
      out <- c(out, list(issue("error", "val_twoway_too_few", col = r)))
      next
    }
    cells <- table(droplevels(A[ok]), droplevels(B[ok]))
    if (nrow(cells) < 2 || ncol(cells) < 2) {
      out <- c(out, list(issue("error", "val_twoway_one_level", col = r)))
      next
    }
    if (any(cells == 0)) {
      out <- c(out, list(issue("error", "val_twoway_empty_cell", col = r,
                               n = sum(cells == 0))))
      next
    }
    if (sum(ok) <= length(cells)) {
      out <- c(out, list(issue("error", "val_twoway_no_residual_df", col = r)))
      next
    }
    if (any(cells == 1)) {
      out <- c(out, list(issue("warning", "val_twoway_thin_cell", col = r,
                               n = sum(cells == 1))))
    }
    if (length(unique(as.vector(cells))) > 1) {
      out <- c(out, list(issue("info", "val_twoway_unbalanced", col = r)))
    }
  }
  out
}

#' Checks on the consequences of the stability filter, before applying it.
#'
#' @param summary_tab the summary returned by filter_stable().
validate_filter <- function(summary_tab, min_n = 3) {
  out <- list()
  if (is.null(summary_tab) || !nrow(summary_tab)) {
    return(list(issue("error", "val_filter_empty")))
  }

  # Removing every observation is the only genuine error. Removing a whole
  # condition is a legitimate decision -- "analyse only this level" -- and the
  # engine already drops levels it cannot use; it is reported as a warning so
  # that a level never disappears from the design unnoticed.
  if (sum(summary_tab$n_after) == 0) {
    return(c(out, list(issue("error", "val_filter_removes_all"))))
  }

  lost_all <- sum(summary_tab$n_after == 0)
  if (lost_all) {
    out <- c(out, list(issue("warning", "val_filter_drops_conditions",
                             n = lost_all)))
  }
  thin <- sum(summary_tab$n_after > 0 & summary_tab$n_after < min_n)
  if (thin) {
    out <- c(out, list(issue("warning", "val_filter_thin_groups",
                             n = thin, min = min_n)))
  }
  removed <- sum(summary_tab$n_removed)
  total <- sum(summary_tab$n_before)
  if (total > 0 && removed / total > 0.5) {
    out <- c(out, list(issue("warning", "val_filter_aggressive",
                             pct = round(100 * removed / total, 1))))
  }
  if (removed > 0) {
    out <- c(out, list(issue("info", "val_filter_variance_caveat")))
  }
  out
}

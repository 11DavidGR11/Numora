## ---------------------------------------------------------------------------
## stats_censored.R -- values below a common detection limit, as ties below
## every measured value in the analysis of ranks (Numora 2.4.0, to-do N8).
##
## A censored value ("<0,5", "< LD", "n.d.") is not a number, and Numora never
## replaces it by the limit, half of it or zero. Until 2.3 the analysis of its
## column was blocked unless the user declared those cells missing, which
## biases the comparison (they are the lowest values). There was no method for
## them.
##
## With ONE limit common to the whole column, and every measured value at or
## above it, a censored value is known to be below every measured one, and all
## censored values are tied with each other: that is all a rank test needs.
## Treating them as a tie below the smallest value is then exact for the
## Mann-Whitney and Kruskal-Wallis tests, the probability of superiority,
## epsilon squared and the permutation test on ranks (Helsel, 2012, ch. 9).
## What they do NOT give is anything that needs the value itself: the
## Hodges-Lehmann shift and its interval between groups with censored values,
## means, standard deviations, trimmed means, the median of a group where half
## or more are censored, and the diagnostics of the distribution. Those are
## left blank (NA) with a note, never computed from a substituted value.
##
## With different limits (two laboratories, two dilutions) the order between
## censored and measured values is not known; that needs survival-type methods
## (Kaplan-Meier, regression on order statistics: Helsel, 2012), which are
## outside the scope of Numora: the column stays blocked and the message says
## so.
##
## How it works: the censored cells get a number just below the limit (or
## below the smallest measured value when the limit is not written, "< LD"),
## so that every rank-based computation sees the tie; everything that would
## read that number is blanked afterwards (censored_rank_blank()). The
## analysis must use the estimand of ranks, one value per unit (no averaging
## of replicates, where a censored value would be mixed with measured ones)
## and no two-way model.
## ---------------------------------------------------------------------------

#' Whether the censored cells of a column can be treated as a tie below a
#' common limit, and the number that stands for them.
#'
#' @param x the column as read (text cells included).
#' @return list with ok, reason (NA or one of "no_detected", "above",
#'   "mixed", "different_ld", "detected_below_ld"), n (censored cells), ld
#'   (the common limit, NA when not written), sub (the number used for them)
#'   and idx (their positions).
censored_rank_plan <- function(x) {
  k <- cell_kinds(x)
  s <- trimws(as.character(x))
  idx <- which(k == "censored")
  out <- list(ok = FALSE, reason = NA_character_, n = length(idx),
              ld = NA_real_, sub = NA_real_, idx = idx)
  if (!length(idx)) { out$ok <- TRUE; return(out) }
  num <- as_numeric_response(x)
  det <- num[k == "number" & is.finite(num)]
  if (!length(det)) { out$reason <- "no_detected"; return(out) }
  cs <- s[idx]
  if (any(grepl("^(>|≥)", cs))) { out$reason <- "above"; return(out) }
  below <- grepl("^(<|≤)", cs)
  body <- sub("^(<|≤)\\s*", "", cs)
  lim <- rep(NA_real_, length(cs))
  lim[below] <- suppressWarnings(as.numeric(gsub(",", ".", body[below],
                                                 fixed = TRUE)))
  known <- !is.na(lim)
  if (any(known) && any(!known)) { out$reason <- "mixed"; return(out) }
  scale <- max(abs(c(det, lim)), na.rm = TRUE)
  tiny <- 1e-6 * (if (scale > 0) scale else 1)
  if (all(known)) {
    if (diff(range(lim)) > 1e-9 * max(abs(lim), 1e-300)) {
      out$reason <- "different_ld"
      return(out)
    }
    out$ld <- lim[1]
    if (any(det < out$ld)) { out$reason <- "detected_below_ld"; return(out) }
    out$sub <- out$ld - tiny
  } else {
    # "< LD", "n.d.": one limit, not written, assumed common to the column
    out$sub <- min(det) - tiny
  }
  out$ok <- TRUE
  out
}

#' The issues of the columns whose censored values the user asked to treat as
#' ties below the limit: whether the method applies to each column.
#'
#' @param df the data as read; @param cols the columns.
#' @return a list of issues (errors block the analysis).
censored_rank_issues <- function(df, cols) {
  out <- list()
  for (col in intersect(cols %||% character(0), names(df))) {
    p <- censored_rank_plan(df[[col]])
    if (!p$n) next
    out <- c(out, list(if (p$ok) {
      if (is.na(p$ld)) {
        issue("warning", "val_censored_rank_nold", col = col, n = p$n)
      } else {
        issue("warning", "val_censored_rank", col = col, n = p$n,
              ld = format(p$ld))
      }
    } else {
      issue("error", paste0("val_censored_rank_", p$reason), col = col,
            n = p$n)
    }))
  }
  out
}

#' The conditions of the analysis under which censored values can be ranked:
#' the estimand of ranks, no two-way model (it reads the values) and one value
#' per unit (averaging replicates would mix a censored value with measured
#' ones).
#'
#' @param estimand,mods the estimand and the modules of the analysis;
#' @param action the decision on the experimental unit.
censored_rank_context_issues <- function(df, cols, estimand = "mean",
                                         mods = character(0), action = NULL) {
  cols <- intersect(cols %||% character(0), names(df))
  cens <- cols[vapply(cols, function(col) {
    any(cell_kinds(df[[col]]) == "censored")
  }, logical(1))]
  if (!length(cens)) return(list())
  cl <- paste(cens, collapse = ", ")
  out <- list()
  if (!identical(estimand %||% "mean", "rank")) {
    out <- c(out, list(issue("error", "val_censored_rank_estimand", cols = cl)))
  }
  if ("twoway" %in% (mods %||% character(0))) {
    out <- c(out, list(issue("error", "val_censored_rank_twoway", cols = cl)))
  }
  if (identical(action, "paired")) {
    out <- c(out, list(issue("error", "val_censored_rank_paired", cols = cl)))
  }
  if (identical(action, "aggregate")) {
    out <- c(out, list(issue("error", "val_censored_rank_aggregate", cols = cl)))
  }
  out
}

#' Replace the censored cells of the chosen columns by the number that stands
#' for the tie below the limit (censored_rank_plan()).
#'
#' @return list(data, info): info is a named list of the plans of the columns
#'   actually changed.
apply_censored_rank <- function(df, cols) {
  info <- list()
  for (col in intersect(cols %||% character(0), names(df))) {
    p <- censored_rank_plan(df[[col]])
    if (!p$ok || !p$n) next
    # Only the censored cells change, written as a number that reads back
    # exactly: any other problem of the column (a decimal comma, text) is
    # still found by response_cell_issues().
    y <- as.character(df[[col]])
    y[p$idx] <- sprintf("%.17g", p$sub)
    df[[col]] <- y
    info[[col]] <- list(n = p$n, ld = p$ld, sub = as.numeric(sprintf("%.17g", p$sub)))
  }
  list(data = df, info = info)
}

#' Blank everything that would read the number standing for a censored value.
#'
#' In the family result of analyse_family(), for each response in `info`:
#' the Hodges-Lehmann shift and its interval of every contrast whose groups
#' hold a censored value (and the robust analysis, on trimmed means), the
#' mean, SD, SE, trimmed mean, CV and minimum of every group that holds one
#' (and its median when half or more are censored), and the diagnostics of
#' the distribution. The rank tests, the probability of superiority and
#' epsilon squared are kept: they only use the order. A note says it.
censored_rank_blank <- function(fam, info) {
  if (is.null(fam) || !length(info)) return(fam)
  for (p in intersect(names(info), names(fam$results))) {
    r <- fam$results[[p]]
    sub_val <- info[[p]]$sub
    d <- r$data
    if (is.null(d)) next
    is_c <- !is.na(d$y) &
      abs(d$y - sub_val) <= 1e-12 * max(1, abs(sub_val))
    cens_g <- unique(as.character(d$g[is_c]))
    if (!length(cens_g)) next
    n_cens <- tapply(is_c, as.character(d$g), sum)
    n_all <- tapply(d$y, as.character(d$g), length)

    blank_global <- function(g) {
      i <- g$Parameter == p
      if (!any(i)) return(g)
      for (f in intersect(c("Estimate", "CI_low", "CI_high", "Robust_est",
                            "Robust_low", "Robust_high", "Robust_p",
                            "Shapiro_p", "Levene_p", "Var_ratio", "Max_skew",
                            "Min_value", "Max_cv",
                            "Influence"), names(g))) g[[f]][i] <- NA
      if ("N_extreme" %in% names(g)) g$N_extreme[i] <- NA_integer_
      if ("Shapiro_status" %in% names(g)) g$Shapiro_status[i] <- "censored"
      for (f in intersect(c("CI_low_open", "CI_high_open"), names(g))) {
        g[[f]][i] <- FALSE
      }
      g
    }
    blank_pairs <- function(ph) {
      if (is.null(ph) || !nrow(ph)) return(ph)
      i <- (ph$Parameter %||% p) == p &
        (ph$Group_1 %in% cens_g | ph$Group_2 %in% cens_g)
      for (f in intersect(c("Estimate", "CI_low", "CI_high"), names(ph))) {
        ph[[f]][i] <- NA
      }
      for (f in intersect(c("CI_low_open", "CI_high_open"), names(ph))) {
        ph[[f]][i] <- FALSE
      }
      ph
    }
    blank_desc <- function(ds) {
      if (is.null(ds) || !nrow(ds)) return(ds)
      i <- (ds$Parameter %||% p) == p & ds$Group %in% cens_g
      for (f in intersect(c("Mean", "SD", "SE", "CI95", "Trimmed_mean", "CV",
                            "Min"), names(ds))) ds[[f]][i] <- NA
      # the median is known while fewer than half of the values are censored
      nc <- n_cens[as.character(ds$Group)]; na <- n_all[as.character(ds$Group)]
      bad_med <- i & !is.na(nc) & nc > floor((na - 1) / 2)
      if ("Median" %in% names(ds)) ds$Median[bad_med] <- NA
      ds
    }

    r$global <- blank_global(r$global)
    r$posthoc <- blank_pairs(r$posthoc)
    r$posthoc_all <- blank_pairs(r$posthoc_all)
    r$desc <- blank_desc(r$desc)
    r$planning <- NULL
    r$notes <- c(r$notes, list(note(
      if (is.na(info[[p]]$ld)) "note_censored_rank_nold" else "note_censored_rank",
      n = info[[p]]$n, ld = if (is.na(info[[p]]$ld)) "" else format(info[[p]]$ld),
      groups = paste(cens_g, collapse = ", "))))
    fam$results[[p]] <- r

    fam$global <- blank_global(fam$global)
    fam$posthoc <- blank_pairs(fam$posthoc)
    fam$posthoc_all <- blank_pairs(fam$posthoc_all)
    fam$desc <- blank_desc(fam$desc)
    if (!is.null(fam$planning) && "Parameter" %in% names(fam$planning)) {
      fam$planning <- fam$planning[fam$planning$Parameter != p, , drop = FALSE]
      if (!nrow(fam$planning)) fam$planning <- NULL
    }
    fam$notes <- c(fam$notes, list(c(list(parameter = p),
                                     utils::tail(r$notes, 1)[[1]])))
  }
  fam
}

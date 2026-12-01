## ---------------------------------------------------------------------------
## data_filter.R -- optional intra-group stability filter.
##
## Some designs produce a start-up transient before the process settles: the
## first observations of a run are not comparable with the rest. Keeping them
## inflates the within-group variance; removing them by hand is not
## reproducible. This module implements the removal as an explicit, declared
## criterion, applied WITHIN each experimental condition.
##
## Applying the criterion to the whole concatenated table would compare the
## first observation of one condition with the last of the previous one, which
## is meaningless. The grouping is therefore mandatory.
##
## IMPORTANT CAVEAT, surfaced to the user in the interface: any filter of this
## type reduces the within-group variance and therefore FAVOURS the rejection of
## the null hypothesis. By default it is therefore NOT applied to the primary
## analysis at all: it runs as a sensitivity analysis next to it. It can remove
## rows from the primary analysis only as a declared QC exclusion, with a
## documented reason such as a known start-up artefact.
##
## Criteria
##   "none"  keep everything (reference for the sensitivity analysis)
##   "tail"  keep the last n_tail observations of each group -- a rule about
##           the PROCESS (the run has settled), blind to the values themselves;
##           with a unit identifier, of each unit ("diff" too: see `unit`)
##   "diff"  keep an observation when |y_i - y_(i-1)| < threshold, with a
##           threshold that must come from the instrument or the assay: the
##           application never proposes one
##   "mad"   keep an observation when |y_i - median| <= k * MAD. This one is
##           OUTCOME-BASED: it removes values because they are extreme, which
##           is not a reason to exclude anything from a primary analysis. It is
##           offered as a sensitivity analysis only.
##   "periods" steady periods with the criterion of BioTracker (SC-123): runs
##           of n_min or more consecutive observations of a unit in which no
##           value differs from another of the run by more than `threshold`
##           (in % of the smallest absolute value, or in the unit of the
##           variable) and whose trend (slope against the order column, in %
##           of the mean per unit of time) does not exceed `max_trend`. A unit
##           can have several periods; `which` keeps the last, all, or the
##           n-th of each unit (of each unit and stage, with a stage column).
##   "bt"    the steady state marked in BioTracker: the rows with «Steady
##           state» = yes of an Excel for Numora, grouped in the periods of
##           its «Steady-state period» column (SS 1, SS 2...), with the same
##           choice of period. Not outcome-based: the marks come from the lab.
##   "top"   the n_top largest (or, with top_dir = "min", smallest) values of
##           each unit (and stage, with a stage column). OUTCOME-BASED, like
##           "mad": it chooses values by their size, so the value of each unit
##           goes up (a sustained maximum), never a QC exclusion; as the value
##           of each unit it is declared with a warning (Numora 2.0.0, with
##           BioTracker's «la media de los n mayores», boceto of 03-11-2026).
##   With `reduce` (the default of step 3 for these three), each unit (and
##   stage) then enters with the mean of each response over its steady
##   samplings: one value per unit, the steady state as its endpoint. "tail"
##   can be reduced too when asked (BioTracker: the mean of the last n).
## ---------------------------------------------------------------------------

FILTER_METHODS <- c("none", "diff", "tail", "mad", "periods", "bt", "top")

#' Steady periods of one series with the criterion of BioTracker
#' (ss_segments(), BioTracker/R/calc_v2.R; the same rule, copied here as the
#' SHA-256 function is: the two applications share no package). `t`: time or
#' order; `v`: values. Returns a list of position vectors (in the input
#' order), sorted by time.
stable_periods <- function(t, v, threshold, unit = "pct", n_min = 3, max_trend = 2) {
  o <- order(t); t <- t[o]; v <- v[o]
  m <- length(v)
  if (m < n_min || !(is.numeric(threshold) && isTRUE(threshold >= 0))) return(list())
  rng <- function(i, j) {
    x <- v[i:j]; x <- x[is.finite(x)]
    if (length(x) < 2) return(0)
    d <- max(x) - min(x)
    if (identical(unit, "abs")) return(d)
    a <- min(abs(x)); if (a > 0) d / a * 100 else if (d == 0) 0 else Inf
  }
  trend <- function(i, j) {
    tt <- t[i:j]; x <- v[i:j]; ok <- is.finite(tt) & is.finite(x); tt <- tt[ok]; x <- x[ok]
    if (length(x) < 3 || diff(range(tt)) <= 0) return(0)
    b <- sum((tt - mean(tt)) * (x - mean(x))) / sum((tt - mean(tt))^2)
    if (abs(mean(x)) > 0) abs(b) / abs(mean(x)) * 100 else if (b == 0) 0 else Inf
  }
  cand <- list()
  for (i in seq_len(m - n_min + 1)) {
    j <- i
    while (j < m && rng(i, j + 1) <= threshold) j <- j + 1
    if (j - i + 1 < n_min) next
    if (is.numeric(max_trend) && is.finite(max_trend))
      while (j - i + 1 >= n_min && trend(i, j) > max_trend) j <- j - 1
    if (j - i + 1 >= n_min) cand[[length(cand) + 1]] <- c(i, j)
  }
  if (!length(cand)) return(list())
  cand <- do.call(rbind, cand)
  cand <- cand[order(-(cand[, 2] - cand[, 1]), cand[, 1]), , drop = FALSE]
  used <- logical(m); keep <- list()
  for (r in seq_len(nrow(cand))) {
    s <- cand[r, 1]:cand[r, 2]
    if (any(used[s])) next
    used[s] <- TRUE; keep[[length(keep) + 1]] <- s
  }
  keep <- keep[order(vapply(keep, `[`, 1L, 1L))]
  lapply(keep, function(s) o[s])
}

#' The order column as a number of days (Numora 1.2.0, NB-8), as
#' reactor_time() reads it: a date-time in days (it counts seconds), a date
#' in days, a duration in days, and anything else as the number it holds.
order_in_days <- function(x) {
  if (inherits(x, "POSIXt")) return(as.numeric(x) / 86400)
  if (inherits(x, "difftime")) return(as.numeric(x, units = "days"))
  suppressWarnings(as.numeric(x))
}

#' Which periods to keep: the last, all, or the n-th (a list of position
#' vectors in time order). Returns the positions kept.
pick_periods <- function(periods, which = "last", which_n = 1) {
  if (!length(periods)) return(integer(0))
  switch(which,
    all = unlist(periods),
    n = if (which_n >= 1 && which_n <= length(periods)) periods[[which_n]] else integer(0),
    periods[[length(periods)]])
}

#' Is a value of the «Steady state» column of an Excel for Numora a yes?
bt_yes <- function(x) {
  u <- tolower(trimws(as.character(x))); u[is.na(u)] <- ""
  u %in% c("sí", "si", "yes", "true", "1", "ee", "ss")
}

#' Apply an intra-group stability filter.
#'
#' @param data data frame in long format.
#' @param ref_var name of the numeric column the criterion is evaluated on.
#' @param by character vector of grouping columns (the experimental condition).
#' @param method one of FILTER_METHODS.
#' @param threshold "diff": maximum absolute change between consecutive values.
#'   There is no default: it must be supplied by the analyst.
#' @param k "mad": maximum deviation from the median, in MAD units.
#' @param n_tail "tail": number of final observations kept per group.
#' @param order_col optional column giving the sampling order inside a group.
#'   When absent, the order of the rows is used.
#' @param keep_first "diff": whether the first observation of a group, which has
#'   no predecessor, is kept.
#' @param unit optional column identifying the experimental unit. "tail" and
#'   "diff" follow a unit through its samplings, so they run inside every unit
#'   of every group: with 3 bottles x 6 samplings and n_tail = 2, the last 2
#'   samplings of EACH bottle are kept, not the last 2 rows of the condition
#'   (which were those of a single bottle). "mad" compares the values of a
#'   condition and stays per group. The summary is per group either way.
#' @return list with:
#'   data    the filtered data frame (original columns, original row order)
#'   summary one row per group: n_before, n_after, n_removed
#'   method  the criterion actually applied
filter_stable <- function(data, ref_var, by,
                          method     = "tail",
                          threshold  = NA_real_,
                          k          = 2.5,
                          n_tail     = 5,
                          order_col  = NULL,
                          keep_first = FALSE,
                          unit       = NULL,
                          thr_unit   = "pct",
                          n_min      = 3,
                          max_trend  = 2,
                          which      = "last",
                          which_n    = 1,
                          steady_col = NULL,
                          period_col = NULL,
                          stage_col  = NULL,
                          reduce     = FALSE,
                          reduce_cols = NULL,
                          n_top      = 3,
                          top_dir    = "max") {

  method <- match.arg(method, FILTER_METHODS)
  stopifnot(is.data.frame(data), ref_var %in% names(data))
  # As issues, so that the page says them in its language (NC-11).
  if (method == "diff" && !(is.numeric(threshold) && isTRUE(threshold > 0))) {
    stop_issue(issue("error", "val_filter_diff_threshold"))
  }
  if (method == "periods" && !(is.numeric(threshold) && isTRUE(threshold > 0))) {
    stop_issue(issue("error", "val_filter_periods_threshold"))
  }
  if (method == "bt" && !(length(steady_col) == 1 && steady_col %in% names(data))) {
    stop_issue(issue("error", "val_filter_bt_column"))
  }
  which <- if (length(which) == 1 && which %in% c("last", "all", "n")) which else "last"
  stopifnot(length(by) >= 1, all(by %in% names(data)))

  # Group key, built so that groups appear in the order of the file.
  group_key <- function(cols) {
    key <- do.call(paste, c(lapply(cols, function(b) as.character(data[[b]])),
                            list(sep = " | ")))
    factor(key, levels = unique(key))
  }
  key_f <- group_key(by)

  ref <- as_numeric_response(data[[ref_var]])
  ord <- if (is.null(order_col)) seq_len(nrow(data)) else data[[order_col]]

  idx_by_group <- split(seq_len(nrow(data)), key_f)
  run_cols <- if (method %in% c("tail", "diff", "periods", "bt", "top")) {
    unique(c(by, intersect(unit, names(data))))
  } else by
  idx_by_run <- if (identical(run_cols, by)) idx_by_group else {
    split(seq_len(nrow(data)), group_key(run_cols))
  }

  keep_idx <- unlist(lapply(idx_by_run, function(idx) {
    # Sort inside the group; ties keep their original relative order.
    idx <- idx[order(ord[idx], seq_along(idx))]
    v <- ref[idx]

    if (method == "none") return(idx)

    # Periods (BioTracker's criterion, or its marks): chosen per unit and, with a
    # stage column, per stage too (the last period of each stage).
    if (method %in% c("periods", "bt")) {
      sub <- if (length(stage_col) == 1 && stage_col %in% names(data)) split(seq_along(idx), ifelse(is.na(data[[stage_col]][idx]), "", as.character(data[[stage_col]][idx]))) else list(seq_along(idx))
      return(unlist(lapply(sub, function(p) {
        ii <- idx[p]
        if (method == "periods") {
          # The trend is per DAY (NB-8): a date-time of readxl (POSIXct) is
          # in seconds, and the limit of 2 %/day became 86 400 times laxer.
          tv <- order_in_days(ord[ii]); if (!any(is.finite(tv))) tv <- seq_along(ii)
          ok <- is.finite(ref[ii])
          per <- stable_periods(tv[ok], ref[ii][ok], threshold, thr_unit, n_min, max_trend)
          per <- lapply(per, function(q) which(ok)[q])
        } else {
          on <- bt_yes(data[[steady_col]][ii])
          lab <- if (length(period_col) == 1 && period_col %in% names(data)) as.character(data[[period_col]][ii]) else rep("", length(ii))
          lab[is.na(lab)] <- ""
          # Consecutive marked rows with the same label form a period.
          r <- rle(ifelse(on, paste0("1\r", lab), "0"))
          end <- cumsum(r$lengths); start <- end - r$lengths + 1
          k <- which(startsWith(r$values, "1"))
          per <- lapply(k, function(z) start[z]:end[z])
        }
        ii[pick_periods(per, which, which_n)]
      }), use.names = FALSE))
    }

    # The n largest (or smallest) of each unit and, with a stage column, of
    # each stage; ties keep the earlier observation.
    if (method == "top") {
      sub <- if (length(stage_col) == 1 && stage_col %in% names(data)) split(seq_along(idx), ifelse(is.na(data[[stage_col]][idx]), "", as.character(data[[stage_col]][idx]))) else list(seq_along(idx))
      nt <- max(1L, as.integer(n_top %||% 3))
      return(unlist(lapply(sub, function(p) {
        ii <- idx[p]; x <- ref[ii]; f <- which(is.finite(x))
        if (!length(f)) return(integer(0))
        o <- f[order(if (identical(top_dir, "min")) x[f] else -x[f], f)]
        ii[sort(utils::head(o, nt))]
      }), use.names = FALSE))
    }

    # Rows whose reference value is missing cannot be judged by any criterion
    # and are dropped whenever a filter is active. This is stated in the UI,
    # because it also removes the other responses measured on that row.
    ok <- !is.na(v)

    keep <- switch(
      method,
      diff = {
        delta <- c(NA_real_, abs(diff(v)))
        # The criterion must use the ABSOLUTE change: a signed difference would
        # accept every decrease, however abrupt, i.e. exactly the transients the
        # filter is supposed to remove.
        res <- delta < threshold
        res[1] <- keep_first
        ok & !is.na(res) & res
      },
      tail = {
        pos <- seq_along(v)
        ok & pos > (length(v) - n_tail)
      },
      mad = {
        med <- stats::median(v, na.rm = TRUE)
        m   <- stats::mad(v, na.rm = TRUE)
        # A zero MAD means the group is already constant: nothing to remove.
        if (is.na(m) || m == 0) ok else ok & (abs(v - med) <= k * m)
      }
    )
    idx[keep]
  }), use.names = FALSE)

  keep_idx <- sort(keep_idx)

  n_before <- vapply(idx_by_group, length, integer(1))
  n_after  <- vapply(idx_by_group, function(idx) sum(idx %in% keep_idx),
                     integer(1))

  # Rebuild the grouping columns for a readable summary table.
  first_row <- vapply(idx_by_group, function(idx) idx[1], integer(1))
  summary_tab <- data.frame(
    data[first_row, by, drop = FALSE],
    n_before = as.integer(n_before),
    n_after  = as.integer(n_after),
    row.names = NULL, stringsAsFactors = FALSE
  )
  summary_tab$n_removed <- summary_tab$n_before - summary_tab$n_after

  out <- data[keep_idx, , drop = FALSE]

  # The steady state as the endpoint of each unit: its samplings in the
  # period(s) kept are one curve of one unit, not replicates, so each unit (and
  # stage) enters with the mean of each response over them, on the row of its
  # last sampling. A value that is not a number (a censored "< LOD") leaves the
  # mean of its unit empty rather than silently dropped.
  if (isTRUE(reduce) && method %in% c("periods", "bt", "tail", "top") && nrow(out)) {
    gcols <- unique(c(run_cols, if (length(stage_col) == 1 && stage_col %in% names(data)) stage_col))
    key <- do.call(paste, c(lapply(gcols, function(b) as.character(out[[b]])),
                            list(sep = "\r")))
    for (cc in intersect(setdiff(reduce_cols, gcols), names(out))) {
      raw <- out[[cc]]
      v <- as_numeric_response(raw)
      bad <- is.na(v) & !is.na(raw) & nzchar(trimws(as.character(raw)))
      m <- vapply(split(seq_along(v), key), function(i) {
        if (any(bad[i]) || all(is.na(v[i]))) NA_real_ else mean(v[i], na.rm = TRUE)
      }, numeric(1))
      out[[cc]] <- unname(m[key])
    }
    out <- out[!duplicated(key, fromLast = TRUE), , drop = FALSE]
  }

  list(data = out,
       summary = summary_tab,
       method = method)
}

#' Compare how many observations survive under each criterion.
#'
#' Used by the interface to show the consequences of the filter BEFORE it is
#' applied, so that nobody ends up with n = 1 per condition without noticing.
compare_filters <- function(data, ref_var, by, threshold = NA_real_, k = 2.5,
                            n_tail = 5, order_col = NULL, keep_first = FALSE,
                            unit = NULL, periods = NULL, n_top = 3, top_dir = "max") {

  base <- filter_stable(data, ref_var, by, method = "none",
                        order_col = order_col)$summary
  out <- base[, c(by, "n_before"), drop = FALSE]
  names(out)[names(out) == "n_before"] <- "n_none"
  key <- function(d) do.call(paste, c(d[, by, drop = FALSE], list(sep = "|")))

  # A period criterion ("periods" or "bt", with its settings as a list of
  # arguments of filter_stable()) goes first, next to the data without filter.
  if (!is.null(periods)) {
    s <- do.call(filter_stable, c(list(data, ref_var, by, order_col = order_col,
                                       unit = unit), periods))$summary
    out[[paste0("n_", periods$method)]] <- s$n_after[match(key(out), key(s))]
  }

  for (m in c("diff", "tail", "mad", "top")) {
    # Without a threshold the "diff" criterion is not defined, and a column of
    # zeros would read as "it removes everything".
    if (m == "diff" && !(is.numeric(threshold) && isTRUE(threshold > 0))) {
      out[[paste0("n_", m)]] <- rep(NA_integer_, nrow(out))   # also with 0 rows
      next
    }
    s <- filter_stable(data, ref_var, by, method = m, threshold = threshold,
                       k = k, n_tail = n_tail, order_col = order_col,
                       keep_first = keep_first, unit = unit,
                       n_top = n_top, top_dir = top_dir)$summary
    out[[paste0("n_", m)]] <- s$n_after[match(
      do.call(paste, c(out[, by, drop = FALSE], list(sep = "|"))),
      do.call(paste, c(s[, by, drop = FALSE], list(sep = "|")))
    )]
  }
  out
}

## ---------------------------------------------------------------------------
## stats_design.R -- the experimental unit, the information content of the
## sample, and the diagnostic confidence grade.
##
## These are the first and the last questions of the engine. Before any test:
## are the rows independent experimental units, and how much information does
## the smallest group carry? After all of them: taking everything that was seen
## into account, how much should this result be trusted?
##
## The structure of an experiment is mostly not in its columns, but one part of
## it is: an identifier that repeats. A sample measured three times, an animal
## seen at four time points, a well read in triplicate -- all of them leave the
## same trace, an ID on more than one row. The application cannot tell those
## situations apart, and they call for different analyses, so it detects the
## pattern and asks the analyst to classify it. An unclassified repetition
## BLOCKS the analysis: running an independent-groups test on it would produce a
## p-value that is too small without looking wrong.
##
## A column of times, dates or sampling orders leaves a trace too. Without an
## identifier, or with one that never repeats, nothing says whether the rows
## taken at different times come from different units or from the same ones
## sampled again: without their bottle column, six bottles sampled five times
## look exactly like thirty bottles. Independence is never assumed there
## either: the analysis is blocked until the analyst declares that every row
## is an independent unit. When a column does follow the same units through
## time (the bottle column, still in the file but not chosen as identifier),
## the data contradict that declaration: it is not offered, and the analyst is
## pointed to that column instead.
##
## The column chosen as identifier NAMES the experimental unit. Whatever the
## rows that share it are, the sample size is the number of units, never the
## number of rows: rows of one unit are averaged into one value when that is a
## meaningful reduction (replicates of a unit measured at one time), and the
## analysis is blocked, saying what to do, when it is not (a time course, the
## same unit under several conditions). No classification turns the rows of
## one unit into several units.
## ---------------------------------------------------------------------------

## How repeated rows of one identifier can be classified (unit_classes_for()
## says which of them each pattern allows):
##
##   technical    the same unit measured several times: averaged per unit
##   repeated     the same unit at several times or conditions: blocked, it
##                needs a repeated-measures / mixed model
##   biological   several biological units inside one identified unit (the
##                animals of a litter, the plants of a pot): the identifier is
##                the experimental unit, so its rows are averaged per unit
##   independent  the identifier is only a label reused under different
##                conditions (the numbering restarts in every treatment): each
##                identifier-condition pair is a unit, analysed with a
##                warning. Blocked when such a pair still holds several rows.
##   rows_independent  there is no repeated identifier, but a time column: the
##                analyst declares that every row is an independent unit
##                (destructive sampling, one bottle per time): analysed, with a
##                warning and the declaration in the report
##   paired       the same units under every condition (before and after, each
##                reactor under each of its conditions): the conditions are
##                compared within units, on the differences (stats_paired.R,
##                Numora 3.0.0). Rows of one unit and condition are averaged;
##                a time course inside a condition is blocked
##   curves       several units per condition, each sampled over time: every
##                unit is one curve, and the conditions are compared in the
##                level and the trend of their curves with a mixed model
##                (stats_curves.R, Numora 1.0.1). Needs CURVES_MIN_UNITS units
##                per condition
##   single_unit  every row is a sampling of ONE unit (one reactor) over time,
##                and the conditions are its successive stages: the stages are
##                described with a model of the serial correlation
##                (stats_reactor.R, Numora 2.7.0), never as independent groups

#' Which classifications make sense for each detected pattern.
#'
#' When one identifier appears under several conditions, averaging it would mix
#' conditions and calling it a biological replicate describes a blocked design;
#' only "paired" (the conditions compared within units, Numora 3.0.0) and
#' "independent" (an override) remain.
#'
#' When an identifier repeats within one condition only, it cannot be "only a
#' label": the rows sharing it are the same unit or come from it, and if they
#' really are independent units that column does not identify the unit, so
#' another one (or none) has to be chosen. "independent" is not offered.
#'
#' When a time changes within an identifier, its rows are one curve of one
#' unit. Averaging them builds an endpoint (the mean over whatever times happen
#' to be in the file) that nobody chose, and counting them as units is
#' pseudoreplication. Only "curves" is offered (Numora 1.0.1): the curves of
#' the units compared with a mixed model; otherwise the analysis is blocked
#' until the endpoint -- final value, maximum, rate, area -- is built in
#' BioTracker or by hand.
#'
#' When a column follows the same units through time ("units_over_time"),
#' nothing is offered: the analyst has to choose that column as identifier.
#'
#' One reactor sampled through its stages (Numora 2.7.0): rows placed in time
#' with no identifier, or with one that never repeats, or one identifier that
#' runs through every condition with a time that changes within it. Then
#' "single_unit" is offered (first when the identifier names that one unit):
#' the stages of that unit are compared with a model of the serial
#' correlation, and the result describes that unit only.
#'
#' @param structure the result of detect_unit_structure(), needed to tell one
#'   identifier across the conditions from several.
unit_classes_for <- function(status, structure = NULL) {
  base <- unit_classes_base(status)
  one_id <- identical(status, "crossed") &&
    identical(as.integer(structure$n_ids %||% 0L), 1L) &&
    length(structure$time_cols %||% character(0)) > 0
  # one unit cannot be paired with anything
  if (one_id) return(c("single_unit", setdiff(base, "paired")))
  if (status %in% c("no_id_time", "unique_time")) return(c(base, "single_unit"))
  base
}

unit_classes_base <- function(status) {
  switch(status,
    nested      = c("technical", "repeated", "biological"),
    nested_time = "curves",
    crossed     = c("paired", "independent"),
    no_id_time  = ,
    unique_time = "rows_independent",
    character(0)
  )
}

#' Columns that look like the identifier of the unit (id_columns(): Botella,
#' Réplica, Muestra...) and repeat within a condition: the rows sharing a
#' label are readings of one unit, and taking each row as a unit is
#' pseudoreplication (NA-1 of the audit of 16-10-2026).
#'
#' @param df the data.
#' @param conditions the condition columns.
#' @return the names of those columns (character(0) when there are none).
repeated_id_candidates <- function(df, conditions) {
  conditions <- intersect(conditions, names(df))
  cand <- setdiff(id_columns(df), conditions)
  if (!length(cand)) return(character(0))
  cond <- if (length(conditions)) {
    do.call(paste, c(lapply(conditions, function(c) as.character(df[[c]])),
                     list(sep = " | ")))
  } else rep("-", nrow(df))
  Filter(function(nm) {
    x <- trimws(as.character(df[[nm]]))
    ok <- !is.na(x) & nzchar(x)
    any(duplicated(paste(cond[ok], x[ok], sep = "\r")))
  }, cand)
}

#' The columns of a selection that are measured or already have a role: none
#' of them is the identifier left unchosen.
taken_columns <- function(vars) {
  unique(as.character(unlist(vars[c("responses", "covariates", "block", "factor3")])))
}

#' Columns that follow the same units inside a condition, by their content and
#' whatever they are called (RF-24 of the review of 13-11-2026).
#'
#' Six bottles sampled five times under "nombre" and "incubación (d)", names
#' that say nothing, were thirty units: p = 0.43 instead of 0.0228, with high
#' confidence and no warning. A column labels units when every label belongs
#' to one condition, is written on two rows or more and has another label
#' beside it in its condition, and besides
#'
#'   * another column (a time, a replicate number) takes the same values again
#'     under every label, never twice under one, or
#'   * its labels are text ("B1", "B2"...).
#'
#' @param skip the responses and the columns that already have a role.
#' @return the names of those columns, the first with the most labels.
content_id_candidates <- function(df, conditions, skip = character(0)) {
  conditions <- intersect(conditions, names(df))
  if (!length(conditions)) return(character(0))
  keep <- !Reduce(`|`, lapply(conditions, function(c) is.na(df[[c]])))
  df <- df[keep, , drop = FALSE]
  if (nrow(df) < 6) return(character(0))
  cond <- do.call(paste, c(lapply(conditions, function(c) as.character(df[[c]])),
                           list(sep = " | ")))
  cols <- setdiff(names(df), c(conditions, skip))
  text <- function(x) (is.character(x) || is.factor(x)) && !numeric_like(as.character(x))
  # the same values under every label, none of them twice under one
  repeats <- function(x, t) {
    ok <- !is.na(x) & !is.na(t)
    per <- split(as.character(t)[ok], x[ok])
    u <- unique(as.character(t)[ok])
    length(u) >= 2 && !any(vapply(per, anyDuplicated, 1L) > 0) &&
      mean(lengths(per)) >= 0.8 * length(u)
  }
  hit <- Filter(function(nm) {
    x <- df[[nm]]
    if (is.logical(x) || any(name_tokens(nm) %in% NOT_ID_NAME_WORDS)) return(FALSE)
    num <- if (is.numeric(x)) x else if (!text(x)) suppressWarnings(as.numeric(as.character(x)))
    if (!is.null(num) && any(abs(num - round(num)) > 1e-9, na.rm = TRUE)) return(FALSE)
    x <- trimws(as.character(x)); x[!is.na(x) & !nzchar(x)] <- NA
    ok <- !is.na(x)
    if (mean(ok) < 0.8) return(FALSE)
    per <- table(x[ok])
    if (length(per) < 2 || mean(per >= 2) < 0.8) return(FALSE)
    if (any(tapply(cond[ok], x[ok], function(v) length(unique(v))) > 1)) return(FALSE)
    if (max(tapply(x[ok], cond[ok], function(v) length(unique(v)))) < 2) return(FALSE)
    is.null(num) || any(vapply(setdiff(cols, nm), function(t) repeats(x, df[[t]]), NA))
  }, cols)
  hit[order(-vapply(hit, function(nm) length(unique(df[[nm]])), 1L))]
}

#' How many rows a candidate identifier column covers and how many units it
#' would give (its distinct values within each condition): «27 rows, 9
#' units» in the warning and the methods (F-1 of the audit of 18-10-2026).
id_candidate_counts <- function(df, conditions, col) {
  conditions <- intersect(conditions, names(df))
  cond_na <- Reduce(`|`, lapply(conditions, function(c) is.na(df[[c]])),
                    rep(FALSE, nrow(df)))
  cond <- if (length(conditions)) {
    do.call(paste, c(lapply(conditions, function(c) as.character(df[[c]])),
                     list(sep = " | ")))
  } else rep("-", nrow(df))
  x <- trimws(as.character(df[[col]]))
  ok <- !cond_na & !is.na(x) & nzchar(x)
  list(cand_rows = sum(!cond_na),
       cand_units = length(unique(paste(cond[ok], x[ok], sep = "
"))))
}

#' Is there no identifier, but a column that looks like one and repeats within
#' a condition (NA-1)? The rows are then analysed as units with a warning that
#' reaches the result, the methods and the confidence (F-1, 18-10-2026).
unit_id_candidate <- function(u) {
  identical(u$structure$status %||% "no_id", "no_id") &&
    length(u$structure$candidates %||% character(0)) > 0
}

#' Detect repeated identifiers and how they are laid out over the conditions.
#'
#' @param df the data that will be analysed.
#' @param id_col the identifier column, or NULL.
#' @param conditions the columns that define a condition (the factor, and the
#'   second factor when there is one).
#' @param order_col the sampling-order column chosen by the user, if any: it is
#'   a time column whatever its name.
#' @param skip the responses and the columns that already have a role
#'   (taken_columns()): not candidates to be the identifier by their content.
#' @return list with status and the counts behind it. The status is "no_id",
#'   "unique", "nested" (IDs repeat inside one condition) or "crossed" (an ID
#'   appears under more than one condition); "no_id_time" and "unique_time"
#'   when, in the first two cases, a time, date or order column takes more
#'   than one value; "units_over_time" when, besides, another column follows
#'   the same units through that time (unit_columns_over_time()); and
#'   "nested_time" when a time changes within a repeated ID. `time_cols` names
#'   the time columns behind these statuses, `unit_cols` the columns that
#'   follow units over time. With an identifier, `n_units` counts the
#'   identifier-condition pairs, `max_per_unit` the most rows one of them
#'   holds and `unit_examples` a few identifiers that repeat within one
#'   condition.
detect_unit_structure <- function(df, id_col, conditions, order_col = NULL,
                                  skip = character(0)) {
  conditions <- intersect(conditions, names(df))
  cond_na <- Reduce(`|`, lapply(conditions, function(c) is.na(df[[c]])),
                    rep(FALSE, nrow(df)))
  has_id_col <- !is.null(id_col) && nzchar(id_col %||% "") &&
    id_col %in% names(df)
  times <- setdiff(names(time_columns(df, extra = order_col)),
                   if (has_id_col) id_col)
  varies <- function(x) length(unique(x[!is.na(x)])) > 1
  # Rows placed in time are declared independent units only when no column
  # contradicts it by following the same units through that time.
  over_time <- function(rows, tcols) {
    units <- unit_columns_over_time(df[rows, , drop = FALSE], tcols,
                                    exclude = c(conditions, times,
                                                if (has_id_col) id_col))
    if (!length(units)) return(NULL)
    labels <- df[[units[1]]][rows]
    list(status = "units_over_time", unit_cols = units,
         examples = utils::head(unique(as.character(labels[!is.na(labels)])),
                                3))
  }

  if (!has_id_col) {
    tcols <- Filter(function(t) varies(df[[t]][!cond_na]), times)
    if (length(tcols)) {
      found <- over_time(!cond_na, tcols)
      return(c(found %||% list(status = "no_id_time"),
               list(time_cols = tcols, n_rows = sum(!cond_na))))
    }
    cand <- repeated_id_candidates(df, conditions)
    if (!length(cand)) cand <- content_id_candidates(df, conditions, skip)
    return(c(list(status = "no_id", candidates = cand),
             if (length(cand)) id_candidate_counts(df, conditions, cand[1])))
  }
  ids <- trimws(as.character(df[[id_col]]))
  has_id <- !is.na(ids) & nzchar(ids)
  cond <- if (length(conditions)) {
    do.call(paste, c(lapply(conditions, function(c) as.character(df[[c]])),
                     list(sep = " | ")))
  } else rep("-", nrow(df))
  ok <- has_id & !cond_na

  # Rows of a condition that carry no identifier cannot be assigned to any
  # unit: they are left out of the analysis (prepare_analysis_data()) and
  # unit_decision() says how many and which. `n_filled` counts the rows that
  # received the identifier of the row above (fill_down_ids()), at the user's
  # request.
  miss <- !has_id & !cond_na
  base <- list(n_missing_id = sum(miss),
               missing_rows = utils::head(row_labels(df)[miss], 10),
               n_filled = as.integer(attr(df, "id_filled") %||% 0L),
               n_rows = sum(ok))
  if (!any(ok)) return(c(list(status = "unique", n_ids = 0L), base))

  tab <- table(ids[ok])
  repeated <- names(tab)[tab > 1]
  n_cond <- tapply(cond[ok], ids[ok], function(x) length(unique(x)))
  crossing <- names(n_cond)[n_cond > 1]

  status <- if (!length(repeated)) "unique" else if (length(crossing)) "crossed"
            else "nested"

  # The time columns that matter: for unique IDs, one that differs between
  # rows; for repeated IDs, one that changes within an identifier.
  tcols <- if (status == "unique") {
    Filter(function(t) varies(df[[t]][ok]), times)
  } else {
    Filter(function(t) {
      any(tapply(df[[t]][ok], ids[ok], varies))
    }, times)
  }
  found <- if (length(tcols) && status == "unique") over_time(ok, tcols)
  if (length(tcols) && status %in% c("unique", "nested")) {
    status <- paste0(status, "_time")
  }
  # The units an identifier can name at most: one per identifier and
  # condition. Rows beyond one per pair are always the same unit again.
  per_unit <- table(paste(ids[ok], cond[ok], sep = "\x1f"))
  within <- unique(ids[ok][paste(ids[ok], cond[ok], sep = "\x1f") %in%
                             names(per_unit)[per_unit > 1]])
  # a time that changes within one identifier and condition: a time course
  # inside a condition, which no pairing turns into one value
  pair_key <- paste(ids[ok], cond[ok], sep = "\x1f")
  unit_tcols <- Filter(function(t) any(tapply(df[[t]][ok], pair_key, varies)),
                       times)
  c(list(status = found$status %||% status,
         n_ids = length(tab),
         n_repeated = length(repeated),
         max_per_id = as.integer(max(tab)),
         n_crossing = length(crossing),
         examples = found$examples %||%
           utils::head(if (length(crossing)) crossing else repeated, 3),
         time_cols = tcols,
         unit_cols = found$unit_cols %||% character(0),
         n_units = length(per_unit),
         n_repeated_units = sum(per_unit > 1),
         max_per_unit = as.integer(max(per_unit)),
         unit_examples = utils::head(sort(within), 3),
         unit_time_cols = unit_tcols,
         # the fewest identifiers of one condition (the units of the curves)
         min_ids_per_cond = as.integer(min(tapply(ids[ok], cond[ok],
                                                  function(x) length(unique(x)))))),
    base)
}

#' The units of the design that an identifier gives: how many, the fewest of
#' one condition, the rows they take and how many rows each one has (0 when
#' not all have the same). One unit per identifier; the same identifier under
#' several conditions counts in each. NULL without an identifier.
design_units <- function(df, vars) {
  id <- vars$id_col
  if (is.null(df) || is.null(id) || !nzchar(id) || !id %in% names(df)) return(NULL)
  conditions <- intersect(c(vars$group, vars$factor2), names(df))
  if (!length(conditions)) return(NULL)
  ids <- trimws(as.character(with_id_fill(df, vars)[[id]]))
  ok <- !is.na(ids) & nzchar(ids) &
    !Reduce(`|`, lapply(conditions, function(c) is.na(df[[c]])))
  if (!any(ok)) return(NULL)
  cond <- do.call(paste, c(lapply(conditions, function(c) as.character(df[[c]])[ok]),
                           list(sep = " | ")))
  per <- table(ids[ok])
  list(n = length(per), rows = sum(ok),
       each = if (length(unique(as.integer(per))) == 1) as.integer(per[[1]]) else 0L,
       min = min(tapply(ids[ok], cond, function(x) length(unique(x)))))
}

#' The labels of the rows of a table: their row names, which keep the row
#' numbers of the loaded file through every exclusion (a subset of a data
#' frame keeps them).
row_labels <- function(df) {
  rn <- rownames(df)
  if (is.null(rn) || length(rn) != nrow(df)) as.character(seq_len(nrow(df)))
  else rn
}

#' Rows without an identifier: an empty cell or one holding only spaces.
missing_id <- function(df, id_col) {
  ids <- trimws(as.character(df[[id_col]]))
  is.na(ids) | !nzchar(ids)
}

#' Fill an empty identifier with the one of the row above ("fill down").
#'
#' In a spreadsheet with merged cells the identifier of a unit is written only
#' in the first of its rows, and the file read by Numora has it there alone.
#' Filling it down is the user's explicit choice (the "fill down" box of step
#' 2), recorded in the provenance and the methods paragraph; by default those
#' rows are left out. A row takes the identifier of the nearest row above that
#' has one only when both belong to the same condition: an empty cell after a
#' change of condition is not the continuation of a merged cell, and it breaks
#' the chain. A row without a condition is left as it is (it is not analysed)
#' and does not break it.
#'
#' The fill follows the order of the loaded file. When `raw` (the loaded
#' table) is given and `df` is a subset of it -- the rows kept after the
#' cleaning step, which keep the row names of the file --, the identifiers are
#' filled in `raw` and carried over, so that a row excluded in cleaning still
#' passes its identifier on to the rows below it that were kept.
#'
#' @param conditions the columns that define a condition.
#' @return `df` with the identifier filled in, and the number of rows filled
#'   as the attribute "id_filled".
fill_down_ids <- function(df, id_col, conditions = character(0), raw = NULL) {
  if (is.null(df) || is.null(id_col) || !id_col %in% names(df)) return(df)
  conditions <- intersect(conditions, names(df))
  fill <- function(d) {
    blank <- missing_id(d, id_col)
    cond <- if (length(conditions)) {
      na <- Reduce(`|`, lapply(conditions, function(c) is.na(d[[c]])))
      k <- do.call(paste, c(lapply(conditions, function(c) as.character(d[[c]])),
                            list(sep = "\x1f")))
      k[na] <- NA_character_
      k
    } else rep("-", nrow(d))
    src <- rep(NA_integer_, nrow(d))
    last <- NA_integer_
    for (i in seq_len(nrow(d))) {
      if (!blank[i]) {
        last <- i
      } else if (!is.na(last) && !is.na(cond[i]) &&
                 identical(cond[i], cond[last])) {
        src[i] <- last
      } else if (!is.na(cond[i])) {
        last <- NA_integer_
      }
    }
    list(src = src)
  }
  mapped <- FALSE
  if (!is.null(raw) && id_col %in% names(raw) &&
      all(conditions %in% names(raw))) {
    pos <- match(row_labels(df), row_labels(raw))
    same <- function(a, b) identical(as.character(a), as.character(b))
    mapped <- !anyNA(pos) && same(df[[id_col]], raw[[id_col]][pos]) &&
      all(vapply(conditions, function(c) same(df[[c]], raw[[c]][pos]),
                 logical(1)))
  }
  if (mapped) {
    src <- fill(raw)$src
    from <- src[pos]
    done <- !is.na(from)
    df[[id_col]][done] <- raw[[id_col]][from[done]]
  } else {
    src <- fill(df)$src
    done <- !is.na(src)
    df[[id_col]][done] <- df[[id_col]][src[done]]
  }
  attr(df, "id_filled") <- sum(done)
  df
}

#' The data with the identifier filled down when the user asked for it
#' (vars$id_fill), as they are before the experimental unit is decided.
with_id_fill <- function(df, vars, raw = NULL) {
  if (is.null(df) || !isTRUE(vars$id_fill)) return(df)
  fill_down_ids(df, vars$id_col, c(vars$group, vars$factor2), raw)
}

#' What the engine does with a detected structure and its classification.
#'
#' Rows of a condition without an identifier are never counted as units of
#' their own: they are left out of the analysis with a warning that says how
#' many and which, whatever the pattern of the other rows (with a merged cell,
#' each of them would be one more replicate of the unit above, and counting it
#' as a unit brought back the pseudoreplication). The rows filled down at the
#' user's request are stated as information.
#'
#' @return list with action -- "none", "aggregate", "block", "warn",
#'   "declared" --, the issues to show before the analysis, and the key of the
#'   sentence that explains the decision in "Why was this analysis selected?".
unit_decision <- function(structure, classification = NULL) {
  # An identifier column with no identifier in any row leaves nothing to
  # analyse: the column is not the unit, or it has still to be filled in.
  if (isTRUE((structure$n_missing_id %||% 0L) > 0) &&
      identical(structure$n_rows, 0L)) {
    return(list(action = "block", rationale = NULL,
                issues = list(issue("error", "val_unit_all_missing_id",
                                    n = structure$n_missing_id))))
  }
  d <- unit_decision_core(structure, classification)
  if (!identical(structure$status %||% "no_id", "no_id")) {
    d$issues <- c(d$issues, missing_id_issues(structure))
  }
  d
}

#' The warning on the rows without an identifier and the note on the rows
#' filled down (list() when there are none).
missing_id_issues <- function(structure) {
  n_miss <- structure$n_missing_id %||% 0L
  n_fill <- structure$n_filled %||% 0L
  rows <- structure$missing_rows %||% character(0)
  c(if (n_fill > 0) list(issue("info", "val_unit_id_filled", n = n_fill)),
    if (n_miss > 0) list(issue("warning", "val_unit_missing_id", n = n_miss,
                               rows = paste0(paste(rows, collapse = ", "),
                                             if (n_miss > length(rows)) "…"))))
}

unit_decision_core <- function(structure, classification = NULL) {
  status <- structure$status %||% "no_id"
  if (status == "no_id") {
    # A column that looks like the identifier (Botella, Réplica...) and repeats
    # within a condition: technical replicates taken as units. A note was not
    # enough: with 3 bottles of 3 readings each, the type I error was 0.32
    # instead of 0.05 (NA-1 of the audit of 16-10-2026).
    cand <- structure$candidates %||% character(0)
    return(list(action = "none", rationale = "rat_unit_no_id",
                issues = list(if (length(cand)) {
                  issue("warning", "val_unit_no_id_candidate",
                        cols = paste(cand, collapse = ", "), col = cand[1],
                        n_rows = structure$cand_rows %||% "-",
                        n_units = structure$cand_units %||% "-")
                } else issue("info", "val_unit_no_id"))))
  }
  if (status == "unique") {
    return(list(action = "none", rationale = "rat_unit_unique", issues = list()))
  }

  cls <- classification %||% ""
  # before 3.0.0 the crossed identifiers were classified as "repeated"
  if (status == "crossed" && identical(cls, "repeated")) cls <- "paired"
  cols <- paste(structure$time_cols %||% character(0), collapse = ", ")
  args <- list(n = structure$n_repeated %||% 0,
               max = structure$max_per_id %||% 0,
               cross = structure$n_crossing %||% 0,
               ids = paste(structure$examples %||% character(0),
                           collapse = ", "),
               cols = cols,
               units = paste(structure$unit_cols %||% character(0),
                             collapse = ", "))
  # A time course is the same unit sampled again, whatever it is called: its
  # rows are never units, and averaging them is not a chosen endpoint.
  if (status == "nested_time" && identical(cls, "curves")) {
    k <- structure$min_ids_per_cond %||% 0L
    if (k < CURVES_MIN_UNITS) {
      return(list(action = "block", rationale = NULL,
                  issues = list(issue("error", "val_curves_too_few_units",
                                      have = k, min = CURVES_MIN_UNITS))))
    }
    return(list(action = "curves", rationale = "rat_unit_curves",
                args = list(cols = cols),
                issues = list(issue("info", "val_unit_curves",
                                    n = structure$n_ids %||% 0L, cols = cols))))
  }
  if (status == "nested_time") {
    return(list(action = "block", rationale = NULL,
                issues = list(do.call(issue, c(list("error",
                                                    "val_unit_time_course"),
                                               args)))))
  }
  if (!cls %in% unit_classes_for(status, structure)) {
    key <- switch(status,
      crossed     = "val_unit_crossed_unclassified",
      no_id_time  = "val_unit_no_id_time",
      unique_time = "val_unit_unique_time",
      units_over_time = "val_unit_units_over_time",
      "val_unit_nested_unclassified")
    return(list(action = "block", rationale = NULL,
                issues = list(do.call(issue, c(list("error", key), args)))))
  }
  # A label reused under several conditions makes each identifier-condition
  # pair a unit; a pair that still holds several rows is one unit, not several.
  if (cls == "independent" && isTRUE((structure$max_per_unit %||% 1L) > 1L)) {
    return(list(action = "block", rationale = NULL,
                issues = list(issue("error", "val_unit_override_repeats",
                                    n = structure$n_repeated_units %||% 0,
                                    max = structure$max_per_unit,
                                    ids = paste(structure$unit_examples %||%
                                                  character(0),
                                                collapse = ", ")))))
  }
  if (cls == "paired") {
    tc <- structure$unit_time_cols %||% character(0)
    if (isTRUE((structure$max_per_unit %||% 1L) > 1L) && length(tc)) {
      return(list(action = "block", rationale = NULL,
                  issues = list(issue("error", "val_paired_time_course",
                                      cols = paste(tc, collapse = ", "),
                                      ids = paste(structure$unit_examples %||%
                                                    character(0),
                                                  collapse = ", ")))))
    }
    n_rep <- structure$n_repeated_units %||% 0L
    return(list(action = "paired", rationale = "rat_unit_paired",
                issues = c(list(issue("info", "val_unit_paired",
                                      n = structure$n_ids %||% 0L)),
                           if (n_rep > 0) list(issue("warning", "val_paired_aggregated",
                                                     n = n_rep,
                                                     max = structure$max_per_unit)))))
  }
  switch(cls,
    repeated = list(action = "block", rationale = NULL,
                    issues = list(issue("error", "val_unit_repeated"))),
    single_unit = list(action = "single_unit",
                       rationale = "rat_unit_single",
                       args = list(cols = cols),
                       issues = list(issue("info", "val_unit_single",
                                           cols = cols))),
    rows_independent = list(action = "declared",
                            rationale = "rat_unit_rows_declared",
                            args = list(cols = cols),
                            issues = list(issue("warning",
                                                "val_unit_rows_declared",
                                                cols = cols))),
    technical = list(action = "aggregate", rationale = "rat_unit_technical",
                     issues = list(issue("info", "val_unit_aggregated",
                                         n = structure$n_repeated))),
    # The identifier is the experimental unit: its biological replicates are
    # averaged exactly like technical ones, and the sample size is the number
    # of identifiers (the analysis of unit means of a nested design).
    biological = list(action = "aggregate", rationale = "rat_unit_biological",
                      issues = list(issue("info", "val_unit_biological",
                                          n = structure$n_repeated))),
    independent = list(action = "warn", rationale = "rat_unit_override",
                       issues = list(issue("warning", "val_unit_override")))
  )
}

#' Average technical replicates so that each row is one experimental unit.
#'
#' Rows with the same identifier under the same condition are collapsed to
#' their mean, response by response (missing values are ignored inside a unit).
#' The first row of each unit supplies the other columns. Rows without an
#' identifier never reach this point in an analysis (prepare_analysis_data()
#' leaves them out); called directly, each of them stays on its own.
#'
#' @return the aggregated data frame, with a `.n_rows` column recording how many
#'   rows each unit summarises.
aggregate_units <- function(df, id_col, conditions, responses) {
  conditions <- intersect(conditions, names(df))
  ids <- trimws(as.character(df[[id_col]]))
  lone <- is.na(ids) | !nzchar(ids)
  ids[lone] <- paste0("·row", which(lone))
  key <- do.call(paste, c(list(ids),
                          lapply(conditions, function(c) as.character(df[[c]])),
                          list(sep = "\x1f")))
  idx <- split(seq_len(nrow(df)), factor(key, levels = unique(key)))
  first <- vapply(idx, `[`, integer(1), 1)
  out <- df[first, , drop = FALSE]
  for (r in intersect(responses, names(df))) {
    y <- as_numeric_response(df[[r]])
    out[[r]] <- vapply(idx, function(i) {
      v <- y[i]
      v <- v[!is.na(v)]
      if (length(v)) mean(v) else NA_real_
    }, numeric(1))
  }
  out$.n_rows <- lengths(idx)
  rownames(out) <- NULL
  out
}

#' The data the engine analyses: the rows as committed in the cleaning step,
#' turned into experimental units when they were classified as technical
#' replicates.
#'
#' The same is asked of the data behind a sensitivity scenario, and there the
#' answer can differ: after keeping only the last sampling of every bottle the
#' analysed rows are units, but the full data still hold the time courses.
#' Data whose own rows cannot be analysed as units give NULL, and the scenario
#' is left out instead of being analysed as if the rows were independent.
#'
#' With an identifier column, the rows without an identifier are left out:
#' they belong to no unit, and each of them counted as one would inflate the N
#' (unit_decision() warns about them). Filling them down is done before, at
#' the user's request (with_id_fill()).
prepare_analysis_data <- function(df, vars, decision) {
  if (is.null(df)) return(NULL)
  own <- unit_decision(
    detect_unit_structure(df, vars$id_col, c(vars$group, vars$factor2),
                          vars$order_col),
    vars$unit_class)
  if (identical(own$action, "block")) return(NULL)
  id <- vars$id_col
  if (!is.null(id) && nzchar(id) && id %in% names(df)) {
    df <- df[!missing_id(df, id), , drop = FALSE]
  }
  if (!decision$action %in% c("aggregate", "paired")) return(df)
  # Tanda 2b (N19): a third factor is a condition of the unit, and the
  # covariates are averaged per unit as the responses are (both NULL
  # otherwise, which leaves every other analysis as it was).
  aggregate_units(df, vars$id_col, c(vars$group, vars$factor2, vars$factor3),
                  c(vars$responses, vars$covariates))
}

## ---------------------------------------------------------------------------
## Information content
## ---------------------------------------------------------------------------

#' The information tier of the smallest group.
#'
#' The tier changes the warnings, the weight given to each diagnostic and the
#' confidence grade. It never changes the test: that is chosen by the design
#' and the estimand.
size_tier <- function(n_min) {
  if (!is.finite(n_min) || n_min < 3) "insufficient"
  else if (n_min <= 5) "very_small"
  else if (n_min < 15) "small"
  else if (n_min < 50) "moderate"
  else "large"
}

#' Rank tests with unequal spreads and unequal sizes.
#'
#' Mann-Whitney and Kruskal-Wallis test that the distributions are identical,
#' not only their location. When the spreads differ and the groups have
#' different sizes their type I error drifts away from the nominal level: the
#' validation study (tests/simulation/validate_engine.R) found 0.10-0.12 instead of
#' 0.05 with 8 vs 24 observations and a threefold SD. The trimmed-mean
#' estimand does not assume equal spreads.
rank_spread_risk <- function(estimand, imbalance, var_ratio) {
  identical(estimand, "rank") && isTRUE(imbalance >= 1.5) &&
    isTRUE(var_ratio >= 4)
}

#' The ratio of variances and the coefficient of variation from which positive
#' data read as skewed with a spread that grows with the level (NA-3).
SKEW_SPREAD_VAR_RATIO <- 4
SKEW_SPREAD_CV <- 0.5

#' Means of positive, skewed data whose spread grows with the level (NA-3 of
#' the audit of 16-10-2026, decision of 17-10-2026).
#'
#' With equal means, lognormal groups whose SD grows with the level gave
#' Welch's test 12 % of p < 0.05 instead of 5 % in the validation (scenario
#' S56 of tests/simulation/validate_engine.R), and the confidence stayed
#' «moderada»: the skewness is not computed below 8 per group. The sign that
#' can be read with 5 per group: every value above 0, a ratio of variances of
#' 4 or more and a group with a coefficient of variation (SD / mean) above
#' 50 %. On the log scale (geometric means) the spreads level out.
#'
#' @param min_value the smallest value of the response.
#' @param var_ratio the largest group variance over the smallest.
#' @param max_cv the largest coefficient of variation of a group.
skew_spread_risk <- function(estimand, min_value, var_ratio, max_cv) {
  identical(estimand, "mean") && isTRUE(min_value > 0) &&
    isTRUE(var_ratio >= SKEW_SPREAD_VAR_RATIO) && isTRUE(max_cv > SKEW_SPREAD_CV)
}

#' Largest group that counts as "very small" for the warning on Welch's ANOVA
#' and Games-Howell (N13).
WELCH_SMALL_N <- 3L

#' Welch's ANOVA and Games-Howell with a very small group among clearly larger
#' ones (Numora 2.6.0, to-do N13).
#'
#' A group of WELCH_SMALL_N units or fewer contributes a variance estimated
#' from two degrees of freedom, and when the other groups are much larger (so
#' much more precise) that variance drives the Welch-Satterthwaite statistic:
#' the type I error drifts above the nominal level. The validation simulation
#' found 0.07-0.08 instead of 0.05 with 3/5/8/12 (S21, S22);
#' tests/simulation/n13/ (20000 replicates per design, normal data, no effect)
#' maps where it happens:
#'
#'   * three groups or more, the smallest of 3 and the largest at least twice
#'     its size: Welch's ANOVA 0.055-0.075 and Games-Howell 0.056-0.088 with
#'     equal SD (3/6/6 to 3/3/12/12), 0.066-0.090 when the small group is also
#'     the noisier; 2/6/6 0.086. Three groups of three (0.040), 3/4/4 and 3/5/5
#'     (<= 0.051) and a smallest group of 4 or 5 (<= 0.061) keep it closer;
#'   * two groups (Welch's t): 3 against 6 keeps it (0.053; S07 0.055), 3
#'     against 12 does not (0.068).
#'
#' Hence the trigger: the means estimand, a group of WELCH_SMALL_N units or
#' fewer and the largest group at least twice its size with three groups or
#' more, four times with two. The warning does not change the test: it asks
#' for caution and points to the permutation test and the robust alternative.
#'
#' Two groups, widened in Numora 1.2.0 (NA-10; 20000 replicates per design,
#' normal data, no effect): 3 against 9 gives 0.062 with equal SD and 0.070
#' to 0.073 with the small group two or three times as variable, and with the
#' small group the noisier 3 against 5 or 6 already gives 0.063 to 0.067 (3
#' against 4: 0.056 to 0.060). So with two groups the trigger is the largest
#' at least three times the smallest, or at least 5 units when the small
#' group's SD is at least twice the other's (`small_noisier`).
welch_small_group_risk <- function(estimand, k, n_min, n_max, small_noisier = FALSE) {
  identical(estimand, "mean") && isTRUE(k >= 2) &&
    isTRUE(n_min >= 2) && isTRUE(n_min <= WELCH_SMALL_N) &&
    (isTRUE(n_max >= (if (k >= 3) 2 else 3) * n_min) ||
       (isTRUE(k == 2) && isTRUE(small_noisier) && isTRUE(n_max >= 5)))
}

#' How unbalanced the groups are, from the ratio of the largest to the smallest.
imbalance_level <- function(ratio) {
  if (!is.finite(ratio)) NA_character_
  else if (ratio >= 4) "high"
  else if (ratio >= 2) "moderate"
  else if (ratio > 1) "mild"
  else "balanced"
}

## ---------------------------------------------------------------------------
## Diagnostic confidence
## ---------------------------------------------------------------------------

#' Diagnostic confidence of one result: high, moderate or low.
#'
#' It is NOT statistical significance and says nothing about the size of the
#' effect. It grades how much the result depends on things the p-value does not
#' show: how small and how unbalanced the groups are, whether the unit of
#' analysis is clear, whether single observations drive the estimate, and
#' whether the estimate survives the sensitivity analyses. The thresholds are
#' deliberately simple and are listed next to the grade, so the reader can
#' disagree with them.
#'
#' @param row one row of the global table.
#' @param unit_action the action taken on the experimental unit.
#' @param sens_status the worst sensitivity status for this response, or NA.
#' @param retention_flag TRUE when a sensitivity scenario excluded more than 20%.
#' @param acf_flag TRUE when appreciable serial correlation was found.
#' @return list with level and reasons (translatable keys).
grade_confidence <- function(row, unit_action = "none", sens_status = NA,
                             retention_flag = FALSE, acf_flag = FALSE) {
  low <- character(0)
  mod <- character(0)

  if (is.na(row$Test) || row$Test == "not_applicable") {
    return(list(level = NA_character_, reasons = character(0)))
  }
  n_min <- row$n_min
  ratio <- row$Imbalance

  if (n_min < 5) low <- c(low, "conf_tiny_group")
  else if (n_min < 15) mod <- c(mod, "conf_limited_n")

  if (isTRUE(ratio >= 4)) low <- c(low, "conf_severe_imbalance")
  else if (isTRUE(ratio >= 2)) mod <- c(mod, "conf_moderate_imbalance")

  if (identical(unit_action, "warn")) low <- c(low, "conf_pseudoreplication")
  # Every row was declared an independent unit although the data place them in
  # time: the result is only as good as that declaration, which the data
  # cannot confirm.
  if (identical(unit_action, "declared")) low <- c(low, "conf_rows_declared")

  if (rank_spread_risk(row$Estimand, ratio, row$Var_ratio)) {
    mod <- c(mod, "conf_rank_spread")
  }

  if (welch_small_group_risk(row$Estimand, row$k, n_min, row$n_max,
                             isTRUE(row$Small_noisier))) {
    mod <- c(mod, "conf_welch_small_group")
  }

  if (identical(row$Estimand, "mean")) {
    if (isTRUE(row$Influence > 1)) low <- c(low, "conf_influence")
    # positive data whose spread grows between groups: Welch rejects too often
    # with equal means (NA-3)
    if (skew_spread_risk(row$Estimand, row$Min_value, row$Var_ratio, row$Max_cv)) {
      low <- c(low, "conf_skew_spread")
    }
    if (isTRUE(row$Max_skew > 1)) mod <- c(mod, "conf_skew")
    if (isTRUE(row$N_extreme > 0)) mod <- c(mod, "conf_extremes")
  }

  if (isTRUE(sens_status %in% c("sens_reversed", "sens_shifted"))) {
    low <- c(low, "conf_unstable")
  }
  if (isTRUE(retention_flag)) mod <- c(mod, "conf_retention")
  if (isTRUE(acf_flag)) mod <- c(mod, "conf_autocorrelation")

  level <- if (length(low)) "low" else if (length(mod)) "moderate" else "high"
  list(level = level, reasons = c(low, mod))
}

#' Add the confidence grade to every row of a one-way result.
#'
#' @param fam result of analyse_family().
#' @param unit_action the action taken on the experimental unit.
#' @param sens result of sensitivity_analysis(), or NULL.
#' @param independence result of the lag-1 check (data frame with Variable
#'   and Status), or NULL.
apply_confidence <- function(fam, unit_action = "none", sens = NULL,
                             independence = NULL) {
  g <- fam$global
  if (is.null(g) || !nrow(g)) return(fam)
  grades <- lapply(seq_len(nrow(g)), function(i) {
    p <- g$Parameter[i]
    st <- NA
    ret <- FALSE
    if (!is.null(sens$summary)) {
      s <- sens$summary[sens$summary$Parameter == p, , drop = FALSE]
      if (nrow(s)) {
        st <- s$Status[1]
        ret <- isTRUE(s$Retention_flag[1])
      }
    }
    acf <- FALSE
    if (!is.null(independence) && nrow(independence)) {
      who <- independence$Variable %||% independence$Parameter
      acf <- any(who == p &
                   independence$Status == "acf_appreciable")
    }
    grade_confidence(g[i, , drop = FALSE], unit_action, st, ret, acf)
  })
  fam$global$Confidence <- vapply(grades, function(x) x$level %||% NA_character_,
                                  character(1))
  fam$global$Confidence_reasons <- vapply(grades, function(x) {
    paste(x$reasons, collapse = ";")
  }, character(1))
  fam
}

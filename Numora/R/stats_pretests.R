## ---------------------------------------------------------------------------
## stats_pretests.R -- pre-tests that choose the method, declared as a
## two-stage procedure, and the history of the analyses run (Numora tanda 3,
## to-do N21). (UTF-8)
##
## Two analyses look at the data before choosing how to answer:
##
##   * Curves (stats_curves.R): the curvature of the units (a quadratic term
##     per unit, tested against zero with a t across units). With p <
##     CURVES_BEND_P the straight line of the mixed model is dropped and the
##     value of each unit answers. The mixed model itself is tried with a
##     continuous-time AR(1), then without it, then not at all (no
##     convergence): that is also a change of method.
##   * Dose (stats_dose.R): the lack of fit of the line (Welch-James test of
##     the dose means orthogonal to it). The slope is still reported; with p <
##     0.05 the app says that the line is not enough and that the comparison
##     by groups describes the data better.
##
## Changing the estimand after looking at the data is a two-stage procedure,
## and its operating characteristics are those of the whole procedure, not of
## the second stage alone (Rochon et al., 2012). The user decided (02-10-2026)
## to keep the automatic choice and to DECLARE it: which pre-test, its p, the
## threshold, the method chosen and why, in Results, in the report, in the
## methods paragraph and in the analysis record. Nothing here changes a
## number: everything is read from the state the engine already returns.
##
## The history of attempts records every run of the analysis in the session
## with the same data (options, methods, pre-tests), so that a reader can see
## whether the analysis reported was the first one or one of several.
## ---------------------------------------------------------------------------

#' Threshold of the lack-of-fit pre-test of the dose-response line.
DOSE_LOF_P <- 0.05

#' The pre-tests of an analysis and what they decided.
#'
#' @param state the result of run_analysis().
#' @return data.frame(Parameter, Analysis, Pretest, P_value, Threshold,
#'   Outcome ("rejected", "kept", "not_computed"), Tried (methods attempted,
#'   in order, separated by ">"), Chosen, Reason) or NULL when the analysis
#'   has no pre-test.
analysis_pretests <- function(state) {
  rows <- list()
  cx <- state$curves
  if (!is.null(cx) && !is.null(cx$fits) && nrow(cx$fits)) {
    for (i in seq_len(nrow(cx$fits))) {
      f <- cx$fits[i, ]
      bent <- isTRUE(f$Bent)
      outcome <- if (is.na(f$Bend_p)) "not_computed" else if (bent) "rejected" else "kept"
      tried <- if (bent) "lme_car1" else switch(f$Method,
        lme_car1 = "lme_car1", lme = "lme_car1>lme", units = "lme_car1>lme>units",
        f$Method)
      reason <- if (bent) "bent" else switch(f$Method,
        lme_car1 = "model", lme = "no_car1", units = "no_convergence", "model")
      rows[[length(rows) + 1]] <- data.frame(
        Parameter = f$Parameter, Analysis = "curves", Pretest = "curvature",
        P_value = f$Bend_p, Threshold = CURVES_BEND_P, Outcome = outcome,
        Tried = if (bent) "curvature>units" else tried,
        Chosen = if (bent) "units" else f$Method, Reason = reason,
        stringsAsFactors = FALSE)
    }
  }
  dx <- state$dose
  if (!is.null(dx) && !is.null(dx$slopes) && nrow(dx$slopes)) {
    for (i in seq_len(nrow(dx$slopes))) {
      s <- dx$slopes[i, ]
      if (identical(s$Status, "too_few")) next
      lof <- isTRUE(s$LOF_p < DOSE_LOF_P)
      rows[[length(rows) + 1]] <- data.frame(
        Parameter = s$Parameter, Analysis = "dose", Pretest = "lack_of_fit",
        P_value = s$LOF_p, Threshold = DOSE_LOF_P,
        Outcome = if (is.na(s$LOF_p)) "not_computed" else if (lof) "rejected" else "kept",
        Tried = "line", Chosen = "slope",
        Reason = if (lof) "lof_groups_advised" else if (is.na(s$LOF_p)) "lof_none" else "line_enough",
        stringsAsFactors = FALSE)
    }
  }
  if (!length(rows)) return(NULL)
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

## ---------------------------------------------------------------------------
## History of attempts
## ---------------------------------------------------------------------------

#' What kind of analysis a result is.
analysis_kind <- function(state) {
  k <- if (!is.null(state$reactor)) "reactor"
       else if (!is.null(state$paired)) "paired"
       else if (!is.null(state$curves)) "curves"
       else if (!is.null(state$dose)) "dose"
       else if (!is.null(state$block)) "block"
       else if (!is.null(state$twoway) && !is.null(state$oneway)) "twoway_oneway"
       else if (!is.null(state$twoway)) "twoway"
       else if (!is.null(state$oneway)) "oneway"
       else "none"
  if (!is.null(state$censored_surv)) k <- paste0(k, "+censored_surv")
  k
}

#' The methods a result used, as short codes.
analysis_methods <- function(state) {
  m <- character(0)
  g <- state$oneway$global
  if (!is.null(g) && nrow(g)) m <- c(m, unique(stats::na.omit(g$Test[g$Test != "not_applicable"])))
  if (!is.null(state$curves$fits)) m <- c(m, unique(state$curves$fits$Method))
  if (!is.null(state$dose)) m <- c(m, "welch_slope")
  if (!is.null(state$paired$contrasts)) m <- c(m, unique(state$paired$contrasts$Method))
  if (!is.null(state$block)) m <- c(m, "block_hc3")
  if (!is.null(state$reactor)) m <- c(m, "reactor_gls")
  if (!is.null(state$twoway)) m <- c(m, "twoway")
  if (!is.null(state$censored_surv$global)) {
    m <- c(m, paste0(unique(state$censored_surv$global$Method), "_peto"))
  }
  paste(unique(m), collapse = ", ")
}

#' One entry of the history: the options and what came out, in codes (the
#' record is the same whatever the language of the interface).
attempt_entry <- function(state, run = 1L, time = Sys.time()) {
  o <- state$options %||% list()
  v <- state$vars %||% list()
  pt <- analysis_pretests(state)
  pre <- if (is.null(pt)) "" else paste(sprintf(
    "%s:%s p=%s>%s", pt$Parameter, pt$Pretest,
    ifelse(is.na(pt$P_value), "NA", format(signif(pt$P_value, 3))), pt$Chosen),
    collapse = "; ")
  cens <- c(if (length(v$censored_surv)) paste0("surv=", paste(v$censored_surv, collapse = "|")),
            if (length(v$censored_rank)) paste0("rank=", paste(v$censored_rank, collapse = "|")),
            if (length(v$censored_na)) paste0("na=", paste(v$censored_na, collapse = "|")))
  adj <- unlist(o$adjust %||% list())
  data.frame(
    Run = as.integer(run), Time = format(time, "%Y-%m-%d %H:%M:%S"),
    Source = state$source_name %||% NA_character_,
    Kind = analysis_kind(state),
    Responses = paste(c(v$responses, setdiff(v$censored_surv, v$responses)), collapse = ", "),
    Estimand = o$estimand %||% NA_character_,
    Alpha = o$alpha %||% NA_real_,
    Comparisons = o$comparisons %||% NA_character_,
    Reference = o$reference_level %||% NA_character_,
    Adjust = if (length(adj)) paste(adj, collapse = "/") else NA_character_,
    N_perm = o$n_perm %||% 0,
    Modules = paste(o$modules %||% character(0), collapse = ", "),
    Censored = paste(cens, collapse = "; "),
    Pretests = pre,
    Methods = analysis_methods(state),
    stringsAsFactors = FALSE)
}

#' The options of an entry compared with the previous one: the names of the
#' columns that changed ("" for the first run).
attempt_changes <- function(prev, cur) {
  if (is.null(prev)) return("")
  cols <- c("Kind", "Responses", "Estimand", "Alpha", "Comparisons", "Reference",
            "Adjust", "N_perm", "Modules", "Censored")
  ch <- cols[!vapply(cols, function(k) identical(prev[[k]], cur[[k]]), logical(1))]
  paste(ch, collapse = ", ")
}

#' Add a run to the history of the session and attach it to the result.
#'
#' The history keeps only the runs on the same data (same file and checksum):
#' loading another file starts a new one.
#'
#' @param state the result of run_analysis().
#' @param history the previous history (NULL at the start of the session).
#' @return list(state, history): the state carries $attempts and the
#'   provenance $attempts and $pretests (so they reach the JSON record).
record_attempt <- function(state, history = NULL, time = Sys.time()) {
  key <- paste(state$source_name %||% "", state$provenance$input$md5 %||% "")
  if (!is.null(history) && !identical(attr(history, "data_key"), key)) history <- NULL
  run <- if (is.null(history)) 1L else max(history$Run) + 1L
  e <- attempt_entry(state, run, time)
  e$Changed <- attempt_changes(if (!is.null(history)) history[nrow(history), ], e)
  history <- if (is.null(history)) e else rbind(history[, names(e)], e)
  rownames(history) <- NULL
  attr(history, "data_key") <- key
  state$attempts <- history
  if (!is.null(state$provenance)) {
    h <- history; attr(h, "data_key") <- NULL
    state$provenance$attempts <- h
    state$provenance$pretests <- analysis_pretests(state)
  }
  list(state = state, history = history)
}

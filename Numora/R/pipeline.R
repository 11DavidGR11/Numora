## ---------------------------------------------------------------------------
## pipeline.R -- the whole analysis, as one function of its inputs. (UTF-8)
##
## The engine runs in a fixed order:
##
##   design -> experimental unit -> estimand -> sample size and balance ->
##   diagnostics -> primary model -> effect + CI + p -> multiplicity ->
##   sensitivity -> interpretation
##
## The Shiny module only collects the inputs and draws the output; everything in
## between happens here. That is what lets the automated tests and the
## simulation study exercise exactly the code the interface runs, instead of a
## copy of it.
## ---------------------------------------------------------------------------

#' Stop the analysis with an issue (data_validation.R). The message of the
#' condition is the English text, what R prints and the tests read; the issue
#' travels with it, so that the interface says it in its own language
#' (Numora 1.2.0, NC-11: up to 1.1.0 the Spanish interface showed it in
#' English).
stop_issue <- function(iss) {
  stop(structure(class = c("numora_issue", "error", "condition"),
                 list(message = issue_text(iss, "en"), call = NULL, issue = iss)))
}

#' The message of an error of the analysis, in the language of the interface
#' when it is an issue of Numora (stop_issue()), and R's otherwise. A text
#' (an error already turned into one) is returned as it is.
error_text <- function(e, lang = DEFAULT_LANG) {
  if (is.character(e)) return(e)
  if (inherits(e, "numora_issue") && !is.null(e$issue)) return(issue_text(e$issue, lang))
  conditionMessage(e)
}

#' Default options of an analysis, completed with whatever the caller supplies.
#'
#' `reference_level` is the reference (control) level of the grouping factor
#' (NULL: the order of the data), `comparisons` is "all" pairs or each treatment
#' against that "control", and `tost` / `tost_margin` ask for the equivalence
#' test against the control, with a margin in percent of its mean.
#'
#' `validation` names the validation controls set aside from the comparisons
#' (Numora 2.6.0, N10; validation_split()): NULL takes the positive controls
#' of the data, character(0) sets none aside; `validation_in_family = TRUE`
#' keeps them in the comparisons.
#'
#' `unit_noun` names what each unit is when the caller knows it ("bottle",
#' from BioTracker): the texts about the units in the report that have that
#' variant say it (unit_noun_key()); the results do not change.
analysis_options <- function(...) {
  o <- list(alpha = 0.05, estimand = "mean", n_perm = 0, seed = 1234,
            adjust = list(confirmatory = "holm", exploratory = "BH"),
            roles = list(), pairwise = "always", show_magnitude = FALSE,
            modules = c("desc", "diag", "oneway"), trim = TRIM_DEFAULT,
            comparisons = "all", tost = FALSE,
            tost_margin = TOST_MARGIN_DEFAULT, validation = NULL,
            validation_in_family = FALSE, paired_scale = "diff")
  o <- utils::modifyList(o, list(...))
  o$conf_level <- 1 - o$alpha
  o
}

#' Whether the two-way model can be fitted to these data: NA without a second
#' factor, otherwise TRUE when validate_twoway() finds no error.
twoway_feasible <- function(data, vars) {
  if (is.null(data) || is.null(vars$factor2) || is.null(vars$group) ||
      !length(vars$responses)) {
    return(NA)
  }
  !has_errors(validate_twoway(data, vars$responses, vars$group, vars$factor2))
}

#' The analyses run unless the analyst chooses others.
#'
#' With a second factor, the two-way model: it estimates the effect of each
#' factor adjusted for the other, and their interaction. The one-way
#' comparison of the main factor would pool the levels of the second one, and
#' it is the default only when the data do not allow the two-way model (empty
#' cells, no residual degrees of freedom); factor2_pooling_issues() then says
#' so.
default_modules <- function(data, vars) {
  if (isTRUE(twoway_feasible(data, vars))) c("desc", "diag", "twoway")
  else c("desc", "diag", "oneway")
}

#' The one-way comparison with a second factor chosen pools its levels, and
#' the analysis says so; when the two-way model cannot be fitted to these
#' data, the reasons go with the warning, as information (list() when there
#' is no second factor or no one-way comparison).
factor2_pooling_issues <- function(data, vars, modules) {
  f2 <- vars$factor2
  if (is.null(f2) || is.null(vars$group) || !"oneway" %in% modules) {
    return(list())
  }
  args <- list(g = vars$group, f2 = f2)
  why <- if (!is.null(data) && !"twoway" %in% modules) {
    issues_of(validate_twoway(data, vars$responses, vars$group, f2), "error")
  }
  if (!length(why)) {
    return(list(do.call(issue, c(list("warning", "val_oneway_pools_factor2"),
                                 args))))
  }
  c(list(do.call(issue, c(list("warning", "val_oneway_pools_factor2_forced"),
                          args))),
    lapply(why, function(i) { i$level <- "info"; i }))
}

#' The experimental unit of a dataset: its structure, the user's
#' classification and what the engine does about it.
analysis_unit <- function(data, vars) {
  structure <- detect_unit_structure(data, vars$id_col,
                                     c(vars$group, vars$factor2),
                                     vars$order_col, taken_columns(vars))
  list(structure = structure, class = vars$unit_class,
       decision = unit_decision(structure, vars$unit_class))
}

#' What step 4 checks before running (BioTracker 2.0.0, Estadística ›
#' Análisis): the interface of Numora and BioTracker call it, so both stop or
#' warn on the same things. Moved out of mod_analysis.R without changes.
#'
#' @param data the rows kept in cleaning (rv$data).
#' @param vars the roles of the columns.
#' @param unit analysis_unit() of the rows with the identifier filled down.
#' @param d the data that will be analysed (one row per unit; `data` when the
#'   unit blocks). Evaluated only when needed.
#' @param modules,estimand,paired_log the choices of step 4.
#' @return a list of issues.
analysis_prerun_issues <- function(data, vars, unit, d,
                                   modules = character(0), estimand = "mean",
                                   paired_log = FALSE) {
  v <- vars
  out <- unit$decision$issues
  if (has_errors(out)) return(out)
  act <- unit$decision$action
  ## Tanda 3 (N20): responses sent to the survival methods; outside
  ## independent groups they stop here
  sel <- NULL
  if (length(censored_surv_cols(v))) {
    sel <- t3_selection_issues(d, v, censored_surv_kind(v, act, modules, d))
    if (has_errors(sel$issues)) return(c(out, sel$issues))
    v <- sel$vars
  }
  ## end of Tanda 3
  ## --- Tanda 2b (N19): ANCOVA, regression or three factors replace the
  ## comparison of independent groups, and have their own checks ------
  if (t2b_active(v)) {
    t2 <- t2b_design_issues(v, act)
    if (has_errors(t2)) return(c(out, t2))
    return(c(out, validate_selection(d, v$responses, v$group, v$order_col,
                                     censored_na = v$censored_na,
                                     censored_rank = v$censored_rank),
             validate_t2b(d, v, act)))
  }
  ## --- end of tanda 2b -------------------------------------------------
  # tanda 2a: categorical and count responses, a dose fitted with a curve
  t2 <- t2a_step4_issues(d, v, act, function() {
    validate_selection(d, v$responses, v$group, v$order_col,
                       censored_na = v$censored_na, censored_rank = v$censored_rank)
  })
  if (!is.null(t2)) return(c(out, t2))
  # One reactor (2.7.0): the response cells and the time axis; nothing of
  # the comparison of independent groups applies.
  if (identical(act, "single_unit")) {
    out <- c(out, response_cell_issues(d, v$responses, v$censored_na,
                                       v$censored_rank))
    if (is.null(reactor_time(d, vars$group, unit$structure$time_cols,
                             vars$order_col))) {
      out <- c(out, list(issue("error", "val_reactor_no_time")))
    }
    return(out)
  }
  # Several units per condition followed over time (1.0.1): the response
  # cells, the design and a column that places the samplings in time.
  if (identical(act, "curves")) {
    out <- c(out, response_cell_issues(d, v$responses, v$censored_na,
                                       v$censored_rank),
             validate_curves(d, v$group, v$id_col, v$factor2, v$block,
                             curves_time(d, vars$group, vars$id_col,
                                         unit$structure$time_cols,
                                         vars$order_col)))
    return(out)
  }
  # The same units under every condition (3.0.0): the response cells, the
  # design (no second factor or block yet), and censored values cannot be
  # ranked (a change needs both values).
  if (identical(act, "paired")) {
    out <- c(out, response_cell_issues(d, v$responses, v$censored_na,
                                       v$censored_rank),
             validate_paired(d, v$group, v$factor2, v$block,
                             responses = v$responses,
                             scale = if (isTRUE(paired_log)) "log" else "diff"),
             censored_rank_context_issues(
               data, v$censored_rank, estimand = estimand, action = "paired"))
    return(out)
  }
  out <- c(out, if (!is.null(sel)) sel$issues else  # Tanda 3 (N20)
           validate_selection(d, v$responses, v$group, v$order_col,
                              censored_na = v$censored_na,
                              censored_rank = v$censored_rank))
  # censored values ranked as a tie below the limit: only with the
  # estimand of ranks, one value per unit and no two-way model
  out <- c(out, censored_rank_context_issues(
    data, v$censored_rank, estimand = estimand, mods = modules, action = act))
  if ("twoway" %in% modules) {
    out <- c(out, validate_twoway(d, v$responses, v$group, v$factor2))
  }
  if (!is.null(v$block)) {
    out <- c(out, validate_block(d, v$group, v$block, v$factor2, v$id_col))
  }
  c(out, factor2_pooling_issues(d, v, modules))
}

#' The rows a stored stability filter keeps, run exactly as step 3 runs it.
#'
#' Step 3 calls filter_stable() with the condition (`by`) and the experimental
#' unit apart (`unit`): "tail" and "diff" follow each unit, "mad" compares the
#' values of a condition. The filter it stores has always carried the unit at
#' the end of `by` too (mod_filter.R, pending_filter()), and until 2.4.0 the
#' sensitivity run here read only `by` (to-do N8): it worked for "tail"
#' and "diff" because the unit was there, and for "mad" it compared the values
#' of each unit instead of each condition. Now the unit is taken from
#' `filter$unit` and removed from `by`; a filter without `unit` (saved before)
#' is run with its `by` as it is.
#'
#' @param data rows to filter (identifiers already filled and present).
#' @param filter the stored filter: ref, by, unit, method, threshold, k, n_tail.
#' @return the rows kept.
filter_as_applied <- function(data, filter, order_col = NULL) {
  unit <- filter$unit
  unit <- if (length(unit) == 1 && !is.na(unit) && nzchar(unit) &&
              unit %in% names(data)) unit
  by <- filter$by
  if (!is.null(unit) && length(setdiff(by, unit))) by <- setdiff(by, unit)
  filter_stable(data, filter$ref, by,
                method = filter$method,
                threshold = filter$threshold %||% NA_real_,
                k = filter$k %||% 2.5,
                n_tail = filter$n_tail %||% 5,
                order_col = order_col,
                unit = unit,
                thr_unit = filter$thr_unit %||% "pct",
                n_min = filter$n_min %||% 3,
                max_trend = filter$max_trend %||% 2,
                which = filter$which %||% "last",
                which_n = filter$which_n %||% 1,
                steady_col = filter$steady_col,
                period_col = filter$period_col,
                stage_col = filter$stage_col,
                reduce = isTRUE(filter$reduce),
                reduce_cols = filter$reduce_cols,
                n_top = filter$n_top %||% 3,
                top_dir = filter$top_dir %||% "max")$data
}

#' The issues that say what was done with the validation controls: set aside
#' (info), kept in the comparisons at the analyst's request (info), kept
#' because fewer than two groups would remain (warning), and a reference level
#' that had been marked as validation (warning).
validation_issues <- function(validation, group, curves = FALSE) {
  lv <- paste(validation$levels, collapse = ", ")
  c(switch(validation$status %||% "none",
      out = list(issue("info", if (curves) "val_validation_out_curves" else "val_validation_out", levels = lv)),
      in_family = list(issue("info", "val_validation_in_family", levels = lv)),
      too_few = list(issue("warning", "val_validation_too_few", levels = lv)),
      list()),
    if (length(validation$reference_kept)) {
      list(issue("warning", "val_validation_reference",
                 ref = validation$reference_kept))
    })
}

#' Run the analysis.
#'
#' @param data the rows retained for the analysis (after QC exclusions).
#' @param vars list with responses, group, factor2, id_col, order_col and
#'   unit_class.
#' @param options from analysis_options().
#' @param raw the data as loaded, before any exclusion. When it has more rows
#'   than `data`, the full data become a sensitivity scenario.
#' @param filter the stability filter settings; a filter with role
#'   "sensitivity" is evaluated as a scenario, never as the primary analysis.
#' @param exclusions,filter_summary,source_name,source_hash,issues carried into
#'   the result for the report and the provenance record.
#' @param progress optional callback (fraction, label key).
#' @return the result state read by the tables, the cards and the reports.
## --- Tanda 5 (02-10-2026): the complementary analyses ----------------------
## run_analysis() runs the analysis of the design (run_analysis_core(), below)
## and then adds the complementary analyses asked for in step 4 and the cells
## edited in step 1 (t5_attach(), stats_tanda5.R). Without them, the result is
## exactly the one of run_analysis_core().
run_analysis <- function(data, vars, options = analysis_options(),
                         raw = data, ...) {
  force(raw)
  state <- run_analysis_core(data, vars, options, raw = raw, ...)
  t5_attach(state, data, vars, options, raw)
}
## --- end of Tanda 5 ----------------------------------------------------------

run_analysis_core <- function(data, vars, options = analysis_options(),
                         raw = data, filter = NULL, exclusions = NULL,
                         filter_summary = NULL, source_name = NULL,
                         source_hash = NULL, issues = list(),
                         progress = NULL) {

  step <- function(frac, key) if (is.function(progress)) progress(frac, key)
  v <- vars
  ## identifiers filled down at the user's request (merged cells), following
  ## the order of the loaded file
  force(raw)
  if (isTRUE(v$id_fill)) {
    loaded <- raw
    data <- with_id_fill(data, v, loaded)
    raw <- with_id_fill(raw, v, loaded)
  }
  mods <- options$modules %||% character(0)
  # values < LOD excluded as if they had failed (NB-14)
  issues <- add_issues(issues, exclusion_issues(exclusions))
  adjust <- unlist(options$adjust %||% list(confirmatory = "holm",
                                            exploratory = "BH"))
  role_of <- unlist(options$roles %||% list())
  ## Tanda 3 (N20, stats_censored_surv.R): the responses with censored values
  ## that the user sent to the survival methods leave the numeric pipeline
  ## (their values are not numbers); they are analysed by groups at the end.
  cs_cols <- censored_surv_cols(v)
  if (length(cs_cols)) v$responses <- setdiff(v$responses, cs_cols)
  ## end of Tanda 3

  ## design and experimental unit
  u <- analysis_unit(data, v)
  if (identical(u$decision$action, "block")) {
    stop_issue(u$decision$issues[[1]])
  }
  ## Tanda 3 (N20): their values and the design they can run in
  if (length(cs_cols)) {
    cs_issues <- c(censored_surv_issues(data, cs_cols, v$group),
                   censored_surv_context_issues(
                     cs_cols, censored_surv_kind(v, u$decision$action, mods, data)))
    if (has_errors(cs_issues)) {
      stop_issue(issues_of(cs_issues, "error")[[1]])
    }
    issues <- add_issues(issues, cs_issues)
  }
  ## end of Tanda 3
  ## --- Tanda 2b (N19): a covariate or a third factor does not combine with
  ## one reactor, the paired or the curves analyses, a block or a dose
  ## (stats_tanda2b.R) -------------------------------------------------------
  t2b_e <- issues_of(t2b_design_issues(v, u$decision$action), "error")
  if (length(t2b_e)) stop_issue(t2b_e[[1]])
  ## --- end of tanda 2b ------------------------------------------------------
  ## --- tanda 2a (N17): categorical, binomial and count responses -------------
  ## (stats_categorical.R, ui_tanda2a.R): one row per unit, before the checks
  ## of numeric responses, which a column of outcomes would fail.
  if (is_categorical_mode(v)) {
    step(0.1, "an_oneway")
    no_id <- if (!identical(u$structure$status, "no_id")) missing_id_issues(u$structure)
    adata <- prepare_analysis_data(data, v, u$decision)
    return(t2a_run("categorical", list(
      v = v, options = options, u = u, adata = adata, raw = raw,
      issues = add_issues(issues, c(if (identical(u$decision$action, "declared") || unit_id_candidate(u)) u$decision$issues, no_id)),
      role_of = role_of, adjust = adjust, filter_summary = filter_summary, filter = filter,
      exclusions = exclusions, source_name = source_name, source_hash = source_hash)))
  }
  ## --- end tanda 2a --------------------------------------------------------------
  ## censored values and decimal commas are never read as numbers; values
  ## declared missing by the user, and rows declared independent units, are
  ## reported with the results
  ## censored values ranked as a tie below a common limit, when the user asked
  ## for it (Numora 2.4.0, to-do N8; stats_censored.R)
  cr <- setdiff(intersect(v$censored_rank %||% character(0), v$responses),
                v$censored_na %||% character(0))
  cr_info <- NULL
  if (length(cr)) {
    cr_issues <- c(censored_rank_issues(data, cr),
                   censored_rank_context_issues(data, cr, options$estimand,
                                                mods, u$decision$action))
    if (has_errors(cr_issues)) {
      stop_issue(issues_of(cr_issues, "error")[[1]])
    }
    ap <- apply_censored_rank(data, cr)
    data <- ap$data
    cr_info <- ap$info
    if (!is.null(raw)) raw <- apply_censored_rank(raw, cr)$data
    issues <- add_issues(issues, cr_issues)
  }
  cells <- response_cell_issues(data, v$responses, v$censored_na, cr)
  if (has_errors(cells)) {
    stop_issue(issues_of(cells, "error")[[1]])
  }
  # the rows declared units, and (F-1, 18-10) the identifier left unchosen
  declared <- if (identical(u$decision$action, "declared") || unit_id_candidate(u)) {
    u$decision$issues
  }
  # rows left out for lack of an identifier, and rows filled down
  no_id <- if (!identical(u$structure$status, "no_id")) {
    missing_id_issues(u$structure)
  }
  issues <- add_issues(issues, c(declared, no_id, cells))
  to_units <- function(df) {
    if (is.null(df)) NULL else prepare_analysis_data(df, v, u$decision)
  }
  adata <- to_units(data)
  ## one reactor through its stages (Numora 2.7.0, stats_reactor.R): the
  ## stages are described with a model of the serial correlation, and nothing
  ## of the comparison of independent groups runs
  if (identical(u$decision$action, "single_unit")) {
    step(0.1, "an_reactor")
    tm <- reactor_time(adata, v$group, u$structure$time_cols, v$order_col)
    if (is.null(tm)) {
      stop_issue(issue("error", "val_reactor_no_time"))
    }
    state <- list(
      reactor = reactor_analysis(
        adata, v$responses, v$group, tm, alpha = options$alpha,
        roles = role_of, adjust = adjust,
        comparisons = options$comparisons %||% "all",
        reference = options$reference_level),
      oneway = NULL, independence = NULL, twoway = NULL, sensitivity = NULL,
      filter_summary = filter_summary, filter = filter, exclusions = exclusions,
      unit = u, vars = v, source_name = source_name, validation = NULL,
      data = adata, options = options, issues = issues)
    state$issues <- add_issues(issues, reactor_issues(state$reactor))
    state$provenance <- build_provenance(source_name, source_hash, raw, adata,
                                         options, v, u, exclusions, filter)
    step(1, "an_running")
    return(state)
  }
  ## the same units under every condition (Numora 3.0.0, stats_paired.R): the
  ## conditions are compared within units, on the differences; nothing of the
  ## comparison of independent groups runs
  if (identical(u$decision$action, "paired")) {
    pv <- validate_paired(adata, v$group, v$factor2, v$block,
                          responses = v$responses,
                          scale = options$paired_scale %||% "diff")
    if (has_errors(pv)) stop_issue(issues_of(pv, "error")[[1]])
    step(0.1, "an_paired")
    state <- list(
      paired = paired_analysis(
        adata, v$responses, v$group, v$id_col,
        estimand = options$estimand %||% "mean", alpha = options$alpha,
        roles = role_of, adjust = adjust,
        comparisons = options$comparisons %||% "all",
        reference = options$reference_level,
        scale = options$paired_scale %||% "diff"),
      oneway = NULL, independence = NULL, twoway = NULL, sensitivity = NULL,
      filter_summary = filter_summary, filter = filter, exclusions = exclusions,
      unit = u, vars = v, source_name = source_name, validation = NULL,
      data = adata, options = options, issues = issues)
    state$issues <- add_issues(issues, c(pv, paired_issues(state$paired)))
    state$provenance <- build_provenance(source_name, source_hash, raw, adata,
                                         options, v, u, exclusions, filter)
    step(1, "an_running")
    return(state)
  }
  ## validation controls (a positive control) set aside from the curves too,
  ## unless one is the reference, as in the comparison of groups (27-10-2026,
  ## BioTracker decision 9 b); said in an issue, without the summary table,
  ## which over time would mix the days
  if (identical(u$decision$action, "curves")) {
    csrc <- bt_source_of(raw) %||% bt_source_of(data)
    cs <- validation_split(
      adata, v$group, validation = options$validation,
      reference = options$reference_level,
      include = isTRUE(options$validation_in_family),
      manifest = list(numora = list(positive_controls = csrc$positive_controls)))
    adata <- cs$data
    issues <- add_issues(issues, validation_issues(
      list(levels = cs$levels, status = cs$status, reference_kept = cs$reference_kept),
      v$group, curves = TRUE))
  }
  ## --- tanda 2a (N18): the curves over time fitted with the modified Gompertz
  ## of each unit (stats_nonlinear.R), when step 4 asked for it -------------------
  if (identical(u$decision$action, "curves") && is_gompertz_mode(options)) {
    step(0.1, "an_curves")
    return(t2a_run("gompertz", list(
      v = v, options = options, u = u, adata = adata, raw = raw, issues = issues,
      role_of = role_of, adjust = adjust, filter_summary = filter_summary, filter = filter,
      exclusions = exclusions, source_name = source_name, source_hash = source_hash)))
  }
  ## --- end tanda 2a --------------------------------------------------------------
  ## several units per condition followed over time (Numora 1.0.1,
  ## stats_curves.R): their curves are compared in level and trend with a
  ## mixed model; nothing of the comparison of independent groups runs
  if (identical(u$decision$action, "curves")) {
    tm <- curves_time(adata, v$group, v$id_col, u$structure$time_cols, v$order_col)
    cv <- validate_curves(adata, v$group, v$id_col, v$factor2, v$block, tm)
    if (has_errors(cv)) stop_issue(issues_of(cv, "error")[[1]])
    step(0.1, "an_curves")
    state <- list(
      curves = curves_analysis(
        adata, v$responses, v$group, v$id_col, tm, alpha = options$alpha,
        roles = role_of, adjust = adjust,
        comparisons = options$comparisons %||% "all",
        reference = options$reference_level),
      oneway = NULL, independence = NULL, twoway = NULL, sensitivity = NULL,
      filter_summary = filter_summary, filter = filter, exclusions = exclusions,
      unit = u, vars = v, source_name = source_name, validation = NULL,
      data = adata, options = options, issues = issues)
    state$issues <- add_issues(issues, c(cv, curves_issues(state$curves)))
    state$provenance <- build_provenance(source_name, source_hash, raw, adata,
                                         options, v, u, exclusions, filter)
    step(1, "an_running")
    return(state)
  }
  if (identical(u$decision$action, "aggregate")) {
    # the rows with an identifier: those without one are left out and said
    u$decision$args <- list(n_before = u$structure$n_rows %||% nrow(data),
                            n_after = nrow(adata))
  }
  ## validation controls (the cellulose of a BMP test) set aside before any
  ## inference, and described instead (Numora 2.6.0, N10; stats_control.R)
  src <- bt_source_of(raw) %||% bt_source_of(data)
  vsplit <- validation_split(
    adata, v$group, validation = options$validation,
    reference = options$reference_level,
    include = isTRUE(options$validation_in_family),
    manifest = list(numora = list(positive_controls = src$positive_controls)))
  adata <- vsplit$data
  validation <- list(
    levels = vsplit$levels, status = vsplit$status,
    reference_kept = vsplit$reference_kept,
    table = if (identical(vsplit$status, "out")) {
      validation_summary(vsplit$removed, v$responses, v$group)
    })
  issues <- add_issues(issues, validation_issues(validation, v$group))
  ## the correlation within the groups (26-10-2026, decision 8), beside that
  ## of every unit; in a BioTracker file of several experiments, each unit
  ## minus the mean of its treatment in its experiment
  cor_within <- if ("cor" %in% mods && length(v$responses) >= 2) {
    correlation_within(adata, v$responses, v$group, strata = cor_strata(adata, data, v, src),
                       alpha = options$alpha)
  }

  ## --- Tanda 2b (N19): ANCOVA, multiple regression or three factors --------
  ## (stats_ancova.R, stats_regression.R, stats_multifactor.R): they replace
  ## the comparison of independent groups, as a block or a dose do.
  if (t2b_active(v)) {
    tv <- validate_t2b(adata, v)
    if (has_errors(tv)) stop_issue(issues_of(tv, "error")[[1]])
    step(0.1, "t2b_an_running")
    state <- list(
      t2b = t2b_analysis(adata, v, options, role_of, adjust),
      correlation = if ("cor" %in% mods && length(v$responses) >= 2) {
        correlation_analysis(adata, v$responses, alpha = options$alpha)
      },
      correlation_within = cor_within,
      oneway = NULL, independence = NULL, twoway = NULL, sensitivity = NULL,
      filter_summary = filter_summary, filter = filter, exclusions = exclusions,
      unit = u, vars = v, source_name = source_name, validation = validation,
      data = adata, options = options, issues = issues)
    state$issues <- add_issues(issues, c(tv, t2b_issues(state$t2b)))
    state$provenance <- build_provenance(source_name, source_hash, raw, adata,
                                         options, v, u, exclusions, filter,
                                         validation = validation)
    step(1, "an_running")
    return(state)
  }
  ## --- end of tanda 2b ------------------------------------------------------

  ## --- tanda 2a (N18): a numeric dose fitted with a 4PL or Monod curve, the
  ## second factor read as the conditions whose curves are compared
  ## (stats_nonlinear.R) ------------------------------------------------------------
  if (is_nonlinear_dose_mode(v)) {
    step(0.1, "an_dose")
    return(t2a_run("doses", list(
      v = v, options = options, u = u, adata = adata, raw = raw, issues = issues,
      validation = validation, role_of = role_of, adjust = adjust,
      filter_summary = filter_summary, filter = filter, exclusions = exclusions,
      source_name = source_name, source_hash = source_hash)))
  }
  ## --- end tanda 2a --------------------------------------------------------------
  ## a second factor that the one-way comparison pools is said, not hidden
  issues <- add_issues(issues, factor2_pooling_issues(adata, v, mods))

  ## treatments set up in blocks (Numora 2.8.0, stats_block.R): compared
  ## within blocks with the additive model and HC2 errors (Bell-McCaffrey df); the comparison of
  ## independent groups, which would leave the blocks in the error, does not
  ## run. A block column with a single level is ignored (validate_block()).
  ## correlation between the responses, one row per unit (Numora 2.9.0)
  correlation <- if ("cor" %in% mods && length(v$responses) >= 2) {
    correlation_analysis(adata, v$responses, alpha = options$alpha)
  }
  ## a numeric dose (Numora 2.9.0, stats_dose.R): the slope against the dose
  ## instead of the comparison of loose groups
  if (isTRUE(v$dose) && is.null(v$factor2) && is.null(v$block)) {
    vals <- dose_values(adata[[v$group]])
    if (is.null(vals) || length(unique(vals)) < DOSE_MIN_LEVELS) {
      stop_issue(issue("error", "val_dose_too_few", var = v$group,
                            n = DOSE_MIN_LEVELS))
    }
    step(0.1, "an_dose")
    state <- list(
      dose = dose_analysis(adata, v$responses, v$group, alpha = options$alpha,
                           roles = role_of, adjust = adjust),
      correlation = correlation, correlation_within = cor_within,
      oneway = NULL, independence = NULL, twoway = NULL, sensitivity = NULL,
      filter_summary = filter_summary, filter = filter, exclusions = exclusions,
      unit = u, vars = v, source_name = source_name, validation = validation,
      data = adata, options = options, issues = issues)
    state$issues <- add_issues(issues, dose_issues(state$dose))
    state$provenance <- build_provenance(source_name, source_hash, raw, adata,
                                         options, v, u, exclusions, filter,
                                         validation = validation)
    step(1, "an_running")
    return(state)
  }
  blocked <- !is.null(v$block) && v$block %in% names(adata) &&
    length(unique(stats::na.omit(as.character(adata[[v$block]])))) >= 2
  if (blocked) {
    bi <- validate_block(adata, v$group, v$block, v$factor2, v$id_col)
    if (has_errors(bi)) stop_issue(issues_of(bi, "error")[[1]])
    step(0.1, "an_block")
    state <- list(
      block = block_analysis(
        adata, v$responses, v$group, v$block, alpha = options$alpha,
        roles = role_of, adjust = adjust,
        comparisons = options$comparisons %||% "all",
        reference = options$reference_level),
      correlation = correlation, correlation_within = cor_within,
      oneway = NULL, independence = NULL, twoway = NULL, sensitivity = NULL,
      filter_summary = filter_summary, filter = filter, exclusions = exclusions,
      unit = u, vars = v, source_name = source_name, validation = validation,
      data = adata, options = options, issues = issues)
    state$issues <- add_issues(issues, c(bi, block_issues(state$block)))
    state$provenance <- build_provenance(source_name, source_hash, raw, adata,
                                         options, v, u, exclusions, filter,
                                         validation = validation)
    step(1, "an_running")
    return(state)
  }

  state <- list(
    correlation = correlation, correlation_within = cor_within,
    oneway = NULL, independence = NULL, twoway = NULL, sensitivity = NULL,
    filter_summary = filter_summary, filter = filter, exclusions = exclusions,
    unit = u, vars = v, source_name = source_name, validation = validation,
    # The analysed data travel with the results so that the report can redraw
    # every figure. They stay in this R session and in whatever the user
    # chooses to download.
    data = adata, options = options, issues = issues
  )

  ## diagnostics that do not depend on the model: serial dependence
  if (any(c("diag", "oneway") %in% mods)) {
    cond <- if (is.null(v$factor2)) {
      as.character(adata[[v$group]])
    } else {
      paste(adata[[v$group]], "/", adata[[v$factor2]])
    }
    ord <- if (is.null(v$order_col)) NULL else adata[[v$order_col]]
    state$independence <- do.call(rbind, lapply(v$responses, function(x) {
      cbind(Variable = x, lag1_autocorrelation(adata[[x]], cond, ord))
    }))
  }

  ## Tanda 3 (N20): the censored responses, by groups, with survival methods.
  ## Before the others: their p count in the correction of their family
  ## together with those of the other responses (F-3, 18-10-2026).
  if (length(cs_cols)) {
    step(0.04, "an_oneway")
    state$censored_surv <- censored_surv_analysis(
      adata, cs_cols, v$group, alpha = options$alpha, roles = role_of,
      adjust = adjust, comparisons = options$comparisons %||% "all",
      reference = options$reference_level, seed = options$seed %||% 1234)
    state$issues <- add_issues(state$issues,
                               censored_surv_result_issues(state$censored_surv))
  }
  ## end of Tanda 3

  ## primary model, effect, interval, p and multiplicity
  if (any(c("desc", "oneway") %in% mods) &&
      length(v$responses)) {  # Tanda 3: none left when all are censored (N20)
    step(0.05, "an_oneway")
    state$oneway <- analyse_family(
      adata, v$responses, v$group, estimand = options$estimand,
      alpha = options$alpha, n_perm = options$n_perm, seed = options$seed,
      pairwise = options$pairwise, roles = role_of, adjust = adjust,
      unit = u$decision,
      progress = if (is.function(progress)) function(frac, label) {
        progress(0.05 + 0.5 * frac, label)
      },
      reference = options$reference_level,
      comparisons = options$comparisons %||% "all",
      tost = isTRUE(options$tost),
      tost_margin = options$tost_margin %||% TOST_MARGIN_DEFAULT,
      extra = censored_surv_extra(state$censored_surv))
  }
  # the censored responses in their families with the others (F-3)
  if (!is.null(state$censored_surv)) {
    state$censored_surv <- censored_surv_family(state$censored_surv, state$oneway,
                                                options$estimand %||% "mean")
  }

  ## sensitivity: part of every comparison, never an option
  if ("oneway" %in% mods && !is.null(state$oneway)) {
    step(0.6, "an_sens")
    full <- if (!is.null(raw) && nrow(data) < nrow(raw)) {
      drop_validation(to_units(raw), v$group, vsplit)
    }
    filt <- if (isTRUE(filter$enabled) &&
                identical(filter$role, "sensitivity")) {
      # as in step 3: rows without an identifier are no unit's rows
      id_rows <- if (!is.null(v$id_col) && v$id_col %in% names(data)) {
        data[!missing_id(data, v$id_col), , drop = FALSE]
      } else data
      if (nrow(id_rows)) {
        drop_validation(to_units(filter_as_applied(id_rows, filter,
                                                   v$order_col)),
                        v$group, vsplit)
      }
    }
    state$sensitivity <- sensitivity_analysis(
      state$oneway, adata, full_data = full, filter_data = filt,
      seed = options$seed,
      progress = if (is.function(progress)) function(frac, label) {
        progress(0.6 + 0.2 * frac, paste0("scen_", label))
      })
    ## interpretation: how much the diagnostics allow the estimate to be trusted
    state$oneway <- apply_confidence(state$oneway,
                                     if (unit_id_candidate(u)) "warn" else u$decision$action,
                                     state$sensitivity, state$independence)
  }
  ## what would read the number standing for a censored value is left blank
  if (length(cr_info) && !is.null(state$oneway)) {
    state$oneway <- censored_rank_blank(state$oneway, cr_info)
  }
  if (!"diag" %in% mods) state$independence <- NULL

  if ("twoway" %in% mods && !is.null(v$factor2)) {
    step(0.85, "an_twoway")
    state$twoway <- two_way_anova(adata, v$responses, v$group, v$factor2,
                                  alpha = options$alpha, roles = role_of,
                                  adjust = adjust,
                                  reference = options$reference_level)
  }

  state$provenance <- build_provenance(source_name, source_hash, raw, adata,
                                       options, v, u, exclusions, filter,
                                       validation = validation)
  step(1, "an_running")
  state
}

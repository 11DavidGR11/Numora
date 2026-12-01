## ---------------------------------------------------------------------------
## step_state.R -- results that no longer match the steps before them. (UTF-8)
##
## A new file, "Apply" and "Reset" in the cleaning step already discard the
## results. Changing the variables (responses, factors, identifier, unit
## classification) or an option of the analysis after running it did not: the
## old cards stayed in Results and Export, with every step ticked, as if they
## answered the new selection. They are discarded the same way now, with a
## notification that says why, and the analysis, results and export steps
## keep a note until the analysis is run again.
##
## Discarding rather than keeping them with a warning: a stale result that
## stays can still be read, exported, pasted into a manuscript or linked from
## BioTracker's return record, and a warning on every card is easy to miss.
## Running the analysis again costs one click and a few seconds.
## ---------------------------------------------------------------------------

#' Discard the results when the selection they were computed for changes.
#'
#' The variables are compared with those of the run (rv$vars when the results
#' arrived), and the options with the inputs of the analysis step as they were
#' then: every input whose id starts with `prefix`, except the buttons. An
#' input that appears later (a selector drawn for a new response) or goes away
#' is not a change; one that takes another value is.
#'
#' @param input the input of the application (not of a module).
#' @param rv the shared state of app.R; rv$results_stale gets the key of the
#'   reason while the results are missing because of it.
#' @param prefix the namespace of the analysis module.
watch_stale_results <- function(input, rv, prefix = "analysis-",
                                session = shiny::getDefaultReactiveDomain()) {
  run_vars <- NULL
  run_options <- NULL

  # What a table reports about itself (the page, the sorting, the selection)
  # is not an option of the analysis.
  table_state <- "_(rows_(selected|current|all)|state|search(_columns)?|cells?_(clicked|selected|info)|columns_selected)$"
  # Nor which panels of the "more" accordion are open (only what is inside).
  layout_only <- paste0(prefix, c("run", "more"))
  options_now <- function() {
    ids <- names(input)
    ids <- ids[startsWith(ids, prefix) & !ids %in% layout_only &
                 !grepl(table_state, ids)]
    vals <- stats::setNames(lapply(ids, function(i) input[[i]]), ids)
    vals[!vapply(vals, inherits, logical(1), "shinyActionButtonValue")]
  }

  discard <- function(key) {
    rv$results <- NULL
    rv$results_stale <- key
    shiny::showNotification(
      paste(tr(key, shiny::isolate(rv$lang)),
            tr("dat_stale_rerun", shiny::isolate(rv$lang))),
      type = "warning", duration = 10, session = session)
  }

  # A new run: remember what it was computed for.
  run_for <- NULL   # Numora tanda 4: the run the options above belong to
  shiny::observeEvent(rv$results, {
    run_vars <<- shiny::isolate(rv$vars)
    run_options <<- shiny::isolate(options_now())
    run_for <<- rv$results$provenance$analysis_id
    rv$results_stale <- NULL
  })
  # A new file: nothing of the previous one is stale, it is gone.
  shiny::observeEvent(rv$raw, rv$results_stale <- NULL, ignoreNULL = FALSE)

  shiny::observeEvent(rv$vars, {
    if (is.null(rv$results)) return(NULL)
    # Numora tanda 4: a reopened analysis arrives with its variables (reopen.R)
    if (isTRUE(shiny::isolate(rv$results)$reopened) &&
        identical(rv$vars, shiny::isolate(rv$results)$vars)) return(NULL)
    if (!identical(rv$vars, run_vars)) discard("dat_stale_vars")
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  shiny::observe({
    now <- options_now()
    if (is.null(shiny::isolate(rv$results)) || is.null(run_options)) return(NULL)
    # Numora tanda 4: options remembered for another run are not compared (a
    # reopened analysis arrives without pressing Run; reopen.R)
    if (!identical(run_for, shiny::isolate(rv$results)$provenance$analysis_id)) return(NULL)
    common <- intersect(names(run_options), names(now))
    changed <- vapply(common, function(i) {
      !is.null(now[[i]]) && !is.null(run_options[[i]]) &&
        !identical(now[[i]], run_options[[i]])
    }, logical(1))
    # Numora tanda 4: in a reopened analysis, an option that now shows the
    # value the analysis used is that value arriving, not a change (reopen.R)
    if (any(changed) && isTRUE(shiny::isolate(rv$results)$reopened)) {
      rs <- shiny::isolate(rv$restore)
      arrived <- vapply(common[changed], function(i) {
        reopen_expected_input(rs, sub(prefix, "", i, fixed = TRUE), now[[i]])
      }, logical(1))
      run_options[common[changed][arrived]] <<- now[common[changed][arrived]]
      changed[changed][arrived] <- FALSE
    }
    if (any(changed)) discard("dat_stale_options")
  })
  invisible(NULL)
}

#' The notes above the analysis, results and export steps: changes in the
#' cleaning step that were not applied (pending_clean_note()) and results that
#' were discarded because the selection changed.
#'
#' @param current the step on screen.
step_state_notes <- function(clean_pending, results_stale, current,
                             lang = DEFAULT_LANG) {
  if (!isTRUE(current %in% c("analysis", "results", "export"))) return(NULL)
  stale <- if (!is.null(results_stale)) {
    htmltools::tags$div(
      class = "alert app-alert alert-warning", role = "status",
      htmltools::tags$span(paste(tr(results_stale, lang),
                                 tr("dat_stale_rerun", lang))),
      if (!identical(current, "analysis")) {
        htmltools::tagList(" ", htmltools::tags$button(
          type = "button", class = "btn btn-sm btn-outline-secondary ms-2",
          onclick = "Shiny.setInputValue('nav_goto', 'analysis', {priority: 'event'})",
          tr("dat_go_analysis", lang)))
      })
  }
  notes <- htmltools::tagList(pending_clean_note(clean_pending, lang), stale)
  if (is.null(clean_pending) && is.null(stale)) NULL else notes
}

## ---------------------------------------------------------------------------
## reopen.R -- reopen an analysis from its exported record (JSON). (UTF-8)
##
## Numora tanda 4. The analysis record of Export (analysis_record_json(),
## provenance.R) said what was done; with the block "reopen" it also carries
## what is needed to do it again: the loaded table, the rows kept in cleaning,
## the variables, the options, the exclusions and the filter. Loading that
## JSON in step 1 puts everything back, runs the analysis again with the same
## inputs and opens the results, which are the same numbers.
##
## The inputs are stored with jsonlite::serializeJSON(), which keeps the
## classes and attributes of an R object (factors, dates, the origin of an
## Excel for Numora) and the doubles to the last digit. Reading it back is
## the opposite, after a check that the file holds only data: no functions,
## environments or expressions, so a crafted file cannot run code.
##
## The controls of the stability filter in step 3 show the filter that was
## applied too (Numora 1.2.0, filter_control_values() in mod_filter.R); up to
## 1.1.0 they showed their defaults.
## ---------------------------------------------------------------------------

REOPEN_FORMAT <- "numora-reopen"
REOPEN_VERSION <- 1L

#' The types serializeJSON() writes for plain data; anything else (closure,
#' environment, language, symbol, S4, external pointer...) is refused.
REOPEN_TYPES <- c("NULL", "logical", "integer", "double", "complex",
                  "character", "list", "raw", "factor", "dataframe")

#' What a run needs to be redone, taken from the shared state when it runs.
#'
#' @param rv the shared state (or a list with the same fields).
#' @param options the options of the run (analysis_options()).
#' @param issues the issues of the analysis step passed to run_analysis().
reopen_inputs <- function(rv, options, issues = list()) {
  g <- function(k) rv[[k]]
  list(raw = g("raw"), data = g("data"), vars = g("vars"), options = options,
       exclusions = g("exclusions"), filter = g("filter"),
       filter_summary = g("filter_summary"), source_name = g("source_name"),
       source_hash = g("source_hash"), manifest = g("manifest"),
       issues = issues)
}

#' The record of a result, with the block that lets Numora reopen it.
#'
#' The record of analysis_record_json() is left as it is, key by key; the
#' block "reopen" is added at its end. A result without its inputs (computed
#' outside the application) gives the record alone.
analysis_record_json_reopen <- function(state) {
  rec <- as.character(analysis_record_json(state))
  inp <- state$reopen
  if (is.null(inp)) return(rec)
  payload <- as.character(jsonlite::serializeJSON(inp, digits = I(17)))
  block <- as.character(jsonlite::toJSON(
    list(format = REOPEN_FORMAT, version = REOPEN_VERSION,
         numora = APP_VERSION, payload = payload),
    auto_unbox = TRUE, pretty = TRUE))
  block <- gsub("\n", "\n  ", block, fixed = TRUE)
  rec <- sub("\\s*\\}\\s*$", "", rec)
  paste0(rec, ",\n  \"reopen\": ", block, "\n}")
}

#' Whether a serializeJSON() tree holds data only.
reopen_only_data <- function(x) {
  if (!is.list(x)) return(TRUE)
  if (!is.null(x$type) && is.character(x$type) && length(x$type) == 1 &&
      !x$type %in% REOPEN_TYPES) {
    return(FALSE)
  }
  all(vapply(x, reopen_only_data, logical(1)))
}

#' Read the inputs of an analysis from its exported record.
#'
#' @return the list of reopen_inputs(); an error with a message starting by
#'   "reopen_no_block", "reopen_bad" or "reopen_version" otherwise.
reopen_read <- function(path) {
  # As read_dataset(): a path too long for Windows, or a file that is gone.
  if (!file.exists(path)) {
    stop(if (long_windows_path(path)) "path_too_long" else "file_not_found",
         call. = FALSE)
  }
  txt <- paste(readLines(path, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  rec <- tryCatch(jsonlite::fromJSON(txt, simplifyVector = FALSE),
                  error = function(e) stop("reopen_bad: ", conditionMessage(e),
                                           call. = FALSE))
  blk <- if (is.list(rec)) rec$reopen
  if (is.null(blk) || !identical(blk$format, REOPEN_FORMAT) ||
      !is.character(blk$payload)) {
    stop("reopen_no_block", call. = FALSE)
  }
  if (!isTRUE(as.integer(blk$version) <= REOPEN_VERSION)) {
    stop("reopen_version", call. = FALSE)
  }
  tree <- tryCatch(jsonlite::fromJSON(blk$payload, simplifyVector = FALSE),
                   error = function(e) stop("reopen_bad: ", conditionMessage(e),
                                            call. = FALSE))
  if (!reopen_only_data(tree)) stop("reopen_bad: not data", call. = FALSE)
  inp <- tryCatch(jsonlite::unserializeJSON(blk$payload),
                  error = function(e) stop("reopen_bad: ", conditionMessage(e),
                                           call. = FALSE))
  if (!is.list(inp) || !is.data.frame(inp$raw) || !is.data.frame(inp$data) ||
      !is.list(inp$vars) || !is.list(inp$options)) {
    stop("reopen_bad: incomplete", call. = FALSE)
  }
  inp$record_id <- rec$analysis_id
  inp
}

#' Run again the analysis of a record: the same inputs, the same engine.
reopen_run <- function(inp, progress = NULL) {
  res <- run_analysis(inp$data, inp$vars, inp$options, raw = inp$raw,
                      filter = inp$filter, exclusions = inp$exclusions,
                      filter_summary = inp$filter_summary,
                      source_name = inp$source_name,
                      source_hash = inp$source_hash,
                      issues = inp$issues %||% list(), progress = progress)
  res$reopen <- inp[setdiff(names(inp), "record_id")]
  res$reopened <- TRUE
  res
}

#' The message of a record that cannot be reopened, for step 1.
reopen_failure <- function(e, name) {
  msg <- conditionMessage(e)
  key <- if (startsWith(msg, "reopen_no_block")) "dat_reopen_no_block"
         else if (startsWith(msg, "reopen_version")) "dat_reopen_version"
         else if (identical(msg, "path_too_long")) "dat_err_long_path"
         else if (identical(msg, "file_not_found")) "dat_err_not_found"
         else "dat_reopen_bad"
  issue("error", "dat_err_read_file", file = name, detail = list(key = key))
}

## --- the controls of steps 2 and 4 -----------------------------------------
#
# The restored results arrive at once; the selectors and options on screen
# follow a moment later, when the browser has drawn them. Until then the
# variables step must not publish the selection it still shows (that would
# discard the results as stale), and the controls drawn later take the
# restored value once.

#' The values the controls of the analysis step must show for these options,
#' by input id (without the namespace).
reopen_analysis_inputs <- function(options, vars) {
  o <- options %||% list()
  resp <- vars$responses %||% character(0)
  n_perm <- o$n_perm %||% 0
  roles <- unlist(o$roles %||% list())
  role_ids <- stats::setNames(
    lapply(resp, function(r) if (r %in% names(roles)) unname(roles[[r]]) else "primary"),
    paste0("role_", seq_along(resp)))
  c(list(estimand = o$estimand %||% "mean",
         comparisons = o$comparisons %||% "all",
         tost = isTRUE(o$tost),
         tost_margin = o$tost_margin %||% TOST_MARGIN_DEFAULT,
         modules = o$modules %||% character(0),
         alpha = o$alpha %||% 0.05,
         adjust_conf = o$adjust$confirmatory %||% "holm",
         adjust_expl = o$adjust$exploratory %||% "BH",
         pairwise = o$pairwise %||% "always",
         magnitude = isTRUE(o$show_magnitude),
         perm_on = n_perm > 0,
         n_perm = if (n_perm > 0) n_perm,
         seed = o$seed %||% 1234,
         reference = o$reference_level,
         validation = o$validation,
         validation_in_family = isTRUE(o$validation_in_family),
         paired_log = identical(o$paired_scale, "log"),
         # the Gompertz and its threshold of «does not produce» (NB-6)
         curve_model = o$curve_model,
         gz_zero_pct = o$gz_zero_pct),
    role_ids)
}

#' A restored value, given once per restore and per control.
#'
#' @param taker an environment from reopen_taker() (one per module).
#' @param restore rv$restore: list(at, vars, inputs), or NULL.
#' @param what "vars" or "inputs"; `name` the element.
#' @return the restored value, or NULL (nothing restored, or already given).
reopen_taker <- function() {
  e <- new.env(parent = emptyenv())
  e$at <- NULL
  e$taken <- character(0)
  e
}
reopen_take <- function(taker, restore, what, name) {
  if (is.null(restore)) return(NULL)
  if (!identical(taker$at, restore$at)) {
    taker$at <- restore$at
    taker$taken <- character(0)
  }
  if (name %in% taker$taken) return(NULL)
  taker$taken <- c(taker$taken, name)
  restore[[what]][[name]]
}

#' Whether the variables step must hold its selection back for now.
#'
#' Held while the selectors still show something other than the restored
#' variables: until they show the restored ones (then nothing is held any
#' more), or until the user changes a selector after they had shown them.
#' @param hold an environment from reopen_taker().
reopen_hold_vars <- function(new, restore, hold) {
  if (is.null(restore)) return(FALSE)
  if (!identical(hold$at, restore$at)) {
    hold$at <- restore$at
    hold$seen <- FALSE
    hold$done <- FALSE
    hold$since <- Sys.time()
  }
  if (isTRUE(hold$done)) return(FALSE)
  if (identical(new, restore$vars)) {
    hold$done <- TRUE
    return(FALSE)
  }
  static <- c("responses", "group", "factor2", "block", "order_col", "id_col")
  if (identical(new[static], restore$vars[static])) {
    hold$seen <- TRUE
    # the controls drawn later (unit, fill-down, dose, censored values) are
    # held while they are not on screen; one that shows another value was
    # changed by the user
    other <- setdiff(union(names(new), names(restore$vars)), static)
    diff <- other[!vapply(other, function(k) identical(new[[k]], restore$vars[[k]]),
                          logical(1))]
    absent <- vapply(diff, function(k) {
      x <- new[[k]]
      is.null(x) || !length(x) || isFALSE(x)
    }, logical(1))
    if (all(absent)) return(TRUE)
    hold$done <- TRUE
    return(FALSE)
  }
  # the selectors never showed the restored variables (a column that could
  # not be selected): the hold ends after a while instead of never
  if (!isTRUE(hold$seen) &&
      difftime(Sys.time(), hold$since, units = "secs") < 20) {
    return(TRUE)
  }
  hold$done <- TRUE
  FALSE
}

#' Whether a change of an analysis option is only the restored value arriving
#' (step_state.R): the input now shows what the reopened analysis used.
reopen_expected_input <- function(restore, id, value) {
  if (is.null(restore) || is.null(restore$inputs)) return(FALSE)
  if (!id %in% names(restore$inputs)) return(FALSE)
  want <- restore$inputs[[id]]
  norm <- function(x) sort(as.character(unlist(x)))
  identical(norm(value), norm(want))
}

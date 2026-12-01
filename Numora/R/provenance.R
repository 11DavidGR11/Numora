## ---------------------------------------------------------------------------
## provenance.R -- what produced these results, and the machine-readable record.
##
## A result that cannot be traced to its input, its software and its settings
## cannot be reproduced. Every run therefore stores:
##
##   * the application version, R and every package the engine uses, with
##     their versions;
##   * the input file name and its MD5 checksum, with its dimensions;
##   * the seed, the number of permutations and every option of the run;
##   * the experimental-unit decision, every exclusion with its reason, and the
##     stability filter with its role;
##   * the time of the run.
##
## The analysis record is the same information plus every result table, as one
## JSON document: something another program, or a later audit, can read without
## parsing a report written for people.
##
## Provenance v2 (record_version 2) adds an analysis identifier and, when the
## data come from an Excel for Numora, the `source` block: the experiments,
## their SHA-256 and the BioTracker version. Version 3 adds the results of
## every design, from the registry of results (results_registry.R).
## ---------------------------------------------------------------------------

#' Identifier of one analysis run: "NU-<local time>-<6 hex digits>".
#'
#' The suffix comes from the clock's microseconds and the process id, not from
#' the random-number generator, so creating an identifier never changes the
#' seeded stream the analysis uses.
new_analysis_id <- function(time = Sys.time()) {
  frac <- as.numeric(time) %% 1
  bits <- bitwXor(as.integer(round(frac * 1e6)), Sys.getpid())
  paste0("NU-", format(time, "%Y%m%dT%H%M%S"), "-",
         sprintf("%06x", bitwAnd(bits, 0xFFFFFFL)))
}

#' Provenance of one analysis run.
#'
#' @param source the origin block of an Excel for Numora (data_bt_excel.R). By
#'   default it is read from the data, which carry it as an attribute; NULL for
#'   any other file.
#' @param validation what was done with the validation controls
#'   (run_analysis(), N10): their levels and status.
build_provenance <- function(source_name, source_hash, raw, analysed, options,
                             vars, unit, exclusions, filter,
                             source = bt_source_of(raw) %||% bt_source_of(analysed),
                             validation = NULL) {
  pkgs <- c(REQUIRED_PACKAGES, "stats")
  versions <- vapply(pkgs, function(p) {
    tryCatch(as.character(utils::packageVersion(p)),
             error = function(e) NA_character_)
  }, character(1))

  list(
    analysis_id = new_analysis_id(),
    application = list(name = APP_NAME, version = APP_VERSION),
    r = list(version = R.version.string, platform = R.version$platform),
    packages = as.list(versions),
    input = list(
      file = source_name %||% NA_character_,
      md5 = source_hash %||% NA_character_,
      rows = if (is.null(raw)) NA_integer_ else nrow(raw),
      columns = if (is.null(raw)) NA_integer_ else ncol(raw),
      rows_analysed = if (is.null(analysed)) NA_integer_ else nrow(analysed)
    ),
    variables = vars,
    options = options,
    random = list(seed = options$seed, n_perm = options$n_perm,
                  rng = paste(RNGkind(), collapse = " / ")),
    experimental_unit = list(
      status = unit$structure$status,
      classification = unit$class %||% NA_character_,
      action = unit$decision$action,
      # rows of a condition left out for lack of an identifier, and rows that
      # took the identifier of the row above at the user's request
      rows_without_id = as.integer(unit$structure$n_missing_id %||% 0L),
      rows_id_filled = as.integer(unit$structure$n_filled %||% 0L)
    ),
    exclusions = list(
      manual_rows = exclusions$manual %||% integer(0),
      manual_reason = exclusions$manual_reason %||% NA_character_,
      rules = lapply(exclusions$rules %||% list(), function(r) {
        list(column = r$column, operator = r$op, value = r$value,
             reason = r$reason %||% NA_character_)
      })
    ),
    stability_filter = if (isTRUE(filter$enabled)) {
      filter[intersect(c("role", "reason", "method", "ref", "by", "threshold", "k",
                         "n_tail", "thr_unit", "n_min", "max_trend", "which",
                         "which_n", "steady_col", "period_col", "stage_col",
                         "reduce", "n_top", "top_dir"), names(filter))]
    } else list(enabled = FALSE),
    # the validation controls set aside from the comparisons (N10)
    validation_controls = list(
      levels = as.character(validation$levels %||% character(0)),
      status = validation$status %||% "none",
      reference_kept = validation$reference_kept %||% NA_character_),
    timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    source = source
  )
}

#' Provenance as a two-column table, for the report and the downloads.
provenance_table <- function(prov, lang = DEFAULT_LANG) {
  if (is.null(prov)) return(NULL)
  pk <- unlist(prov$packages)
  rows <- c(
    stats::setNames(paste(prov$application$name, prov$application$version),
                    tr("prov_app", lang)),
    stats::setNames(prov$r$version, "R"),
    stats::setNames(paste(names(pk), pk, collapse = ", "),
                    tr("prov_packages", lang)),
    stats::setNames(prov$input$file %||% "-", tr("prov_file", lang)),
    stats::setNames(prov$input$md5 %||% "-", "MD5"),
    stats::setNames(paste(prov$input$rows, "×", prov$input$columns),
                    tr("prov_dims", lang)),
    stats::setNames(as.character(prov$input$rows_analysed),
                    tr("prov_rows_analysed", lang)),
    stats::setNames(as.character(prov$random$seed), tr("an_seed", lang)),
    stats::setNames(as.character(prov$random$n_perm), tr("an_nperm", lang)),
    stats::setNames(prov$random$rng, tr("prov_rng", lang)),
    # The validation controls, and whether they were set aside (N10).
    if (length(prov$validation_controls$levels)) {
      stats::setNames(
        tr(paste0("prov_validation_", prov$validation_controls$status), lang,
           levels = paste(prov$validation_controls$levels, collapse = ", ")),
        tr("prov_validation", lang))
    },
    ## --- Tanda 5: cells corrected by hand in step 1 (mod_editor.R) ---
    if (!is.null(prov$data_edits) && nrow(prov$data_edits)) {
      stats::setNames(tr("prov_data_edits_val", lang, n = nrow(prov$data_edits)),
                      tr("prov_data_edits", lang))
    },
    stats::setNames(prov$timestamp, tr("prov_time", lang)),
    if (!is.null(prov$analysis_id)) {
      stats::setNames(prov$analysis_id, tr("prov_analysis_id", lang))
    }
  )
  src <- prov[["source", exact = TRUE]]
  if (identical(src$kind, BX_KIND)) {
    # An Excel for Numora: the experiments it holds and their SHA-256.
    tab <- bx_origin_table(src, lang)
    keep <- tab[[1]] %in% tr_vec(c("bx_item_kind", "mf_item_experiment",
                                   "bx_item_sha", "mf_item_biotracker",
                                   "bx_item_seal"), lang)
    rows <- c(rows, stats::setNames(tab[[2]][keep], tab[[1]][keep]))
  }
  rows <- c(rows, t3_provenance_rows(prov, lang))  # Tanda 3 (N21): runs, pre-tests
  data.frame(Item = names(rows), Value = unname(rows),
             stringsAsFactors = FALSE, check.names = FALSE) |>
    stats::setNames(c(tr("prov_item", lang), tr("prov_value", lang)))
}

#' The machine-readable analysis record, as a JSON string.
#'
#' Language-neutral on purpose: keys, codes and numbers only, so the record of
#' the same analysis is identical whichever language the interface was in.
#'
#' Version 3 (NC-6 of the audit of 04-10-2026): every design writes its results,
#' from its entry in the registry of results (results_registry.R) -- one
#' reactor, paired units, curves, categorical and non-linear responses, dose,
#' correlation, blocks, linear models and the complementary analyses. The keys
#' of version 2 stay as they were.
analysis_record_json <- function(state) {
  prov <- state$provenance
  record <- c(
    list(record_version = 3L,
         analysis_id = prov$analysis_id,
         source = prov[["source", exact = TRUE]],
         provenance = prov[setdiff(names(prov), c("analysis_id", "source"))]),
    results_record(state),
    list(issues = results_notes_df(state$issues)))
  # Tanda 3 (N21): the pre-tests that chose the method, only when present
  pt <- analysis_pretests(state)
  if (!is.null(pt)) record$pretests <- pt
  jsonlite::toJSON(record, auto_unbox = TRUE, pretty = TRUE, digits = NA,
                   na = "null", null = "null", dataframe = "rows")
}

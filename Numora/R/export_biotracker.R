## ---------------------------------------------------------------------------
## export_biotracker.R -- "For BioTracker": the analysis, back to the study it
## came from. (UTF-8)
##
## BioTracker writes the Excel for Numora of a study or of one experiment, and
## keeps its checksum in the notebook of the study. This export takes the
## analysis back: a .zip (format "numora-for-biotracker", version 1) with
##
##   manifest.json         what it is: the analysis identifier, the input file
##                         with its MD5 (and SHA-256 when R can compute it),
##                         the BioTracker origin of the data, the methods
##                         paragraph in Spanish and in English, and the list of
##                         tables and figures;
##   analysis_record.json  the record of Export (analysis_record_json_reopen());
##   tables/*.csv          every table of the results, with the decimal point;
##   figures/*.png         the figures of the results that exist.
##
## BioTracker reads the manifest, recognises the Excel by its checksum, warns
## when the data of an experiment changed after that export, and uses the
## paragraph in the methods of the manuscript of the study.
## ---------------------------------------------------------------------------

BT_BUNDLE_FORMAT <- "numora-for-biotracker"
BT_BUNDLE_VERSION <- 1L

# SHA-256 of each loaded file, by its MD5 (mod_data.R): the analysis state
# keeps the MD5 only, and the export looks the SHA-256 up from it.
.bt_sha_cache <- new.env(parent = emptyenv())

#' Remember the SHA-256 of a loaded file (tools::sha256sum(), R >= 4.5;
#' nothing with an older R).
bt_remember_sha256 <- function(path, md5) {
  if (!is.character(md5) || length(md5) != 1 || is.na(md5) || !nzchar(md5)) return(invisible(NULL))
  if (!exists("sha256sum", envir = asNamespace("tools"), inherits = FALSE)) return(invisible(NULL))
  sha <- tryCatch(unname(tolower(get("sha256sum", envir = asNamespace("tools"))(path))), error = function(e) NA_character_)
  if (length(sha) == 1 && !is.na(sha)) assign(md5, sha, envir = .bt_sha_cache)
  invisible(sha)
}

#' The SHA-256 remembered for a file with this MD5, or NA.
bt_sha256_of <- function(md5) {
  if (!is.character(md5) || length(md5) != 1 || is.na(md5)) return(NA_character_)
  get0(md5, envir = .bt_sha_cache, inherits = FALSE, ifnotfound = NA_character_)
}

#' A short title of the analysis in `lang`: the responses and the factor.
bt_bundle_title <- function(state, lang = DEFAULT_LANG) {
  v <- state$provenance$variables %||% list()
  resp <- as.character(unlist(v$responses %||% character(0)))
  lab <- if (length(resp)) paste(response_label(state, resp, lang), collapse = ", ") else ""
  grp <- as.character(unlist(v$group %||% character(0)))
  grp <- grp[!is.na(grp) & nzchar(grp)]
  if (nzchar(lab) && length(grp)) tr("bt_bundle_title", lang, resp = lab, group = paste(grp, collapse = " × "))
  else if (nzchar(lab)) lab
  else tr("bt_bundle_untitled", lang)
}

#' The figures of the results that exist, by key (groups, interaction, ...).
bt_bundle_plots <- function(plots) {
  if (!is.list(plots)) return(list())
  keys <- setdiff(names(plots), "label")
  out <- plots[keys]
  out[vapply(out, function(p) inherits(p, "ggplot"), logical(1))]
}

#' Write the .zip "For BioTracker" of `state` to `file`.
#'
#' @param plots rv$current_plots (the figures on the screen), or NULL.
#' @param lang the language of the tables and the figures (the paragraph goes
#'   in both).
#' @return the manifest, invisibly.
write_biotracker_bundle <- function(state, file, plots = NULL, lang = DEFAULT_LANG) {
  if (is.null(state)) stop(tr("res_empty", lang), call. = FALSE)
  tmp <- tempfile("numora_bt_")
  dir.create(file.path(tmp, "tables"), recursive = TRUE)
  dir.create(file.path(tmp, "figures"))
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  prov <- state$provenance %||% list()

  ## the tables, with the decimal point (other programs read them)
  tabs <- with_decimal_mark(".", all_tables(state, lang))
  tabs <- tabs[vapply(tabs, function(d) is.data.frame(d) && nrow(d) > 0, logical(1))]
  tab_list <- list()
  for (i in seq_along(tabs)) {
    f <- sprintf("tables/%02d-%s.csv", i, bt_slug(names(tabs)[i]))
    write_table_csv(tabs[[i]], file.path(tmp, f), style = "standard")
    tab_list[[length(tab_list) + 1L]] <- list(file = f, name = names(tabs)[i])
  }

  ## the figures that exist, 16 x 10 cm at 300 dpi (as Export)
  fig_list <- list()
  for (k in names(bt_bundle_plots(plots))) {
    f <- paste0("figures/", bt_slug(k), ".png")
    ok <- tryCatch({ save_plot(plots[[k]], file.path(tmp, f), width_cm = 16, height_cm = 10, dpi = 300); TRUE },
                   error = function(e) FALSE)
    if (ok) fig_list[[length(fig_list) + 1L]] <- list(file = f, key = k, label = as.character(plots$label %||% "")[1])
  }

  md5 <- as.character(prov$input$md5 %||% NA_character_)[1]
  src <- prov[["source", exact = TRUE]]
  man <- list(
    format = BT_BUNDLE_FORMAT, version = BT_BUNDLE_VERSION,
    analysis_id = prov$analysis_id %||% NA_character_,
    created_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    analysed_at = prov$timestamp %||% NA_character_,
    numora = list(name = APP_NAME, version = APP_VERSION),
    lang = lang,
    input = list(file = prov$input$file %||% NA_character_, md5 = md5, sha256 = bt_sha256_of(md5)),
    source = if (is.list(src) && identical(src$kind, BX_KIND)) list(
      kind = src$kind, file = src$file %||% "",
      experiments = lapply(src$experiments %||% list(), function(e)
        list(name = e$name %||% "", id = e$id %||% "", sha256 = e$sha256 %||% "", exported_at = e$exported_at %||% "")),
      biotracker = src$biotracker) else NULL,
    title = list(es = bt_bundle_title(state, "es"), en = bt_bundle_title(state, "en")),
    methods = list(es = methods_paragraph(state, "es"), en = methods_paragraph(state, "en")),
    tables = tab_list, figures = fig_list)
  writeBin(charToRaw(enc2utf8(as.character(jsonlite::toJSON(man, auto_unbox = TRUE, pretty = TRUE, digits = NA,
                                                           na = "null", null = "null")))),
           file.path(tmp, "manifest.json"))
  writeBin(charToRaw(enc2utf8(as.character(analysis_record_json_reopen(state)))),
           file.path(tmp, "analysis_record.json"))

  if (file.exists(file)) unlink(file)
  files <- list.files(tmp)
  if (requireNamespace("zip", quietly = TRUE)) {
    zip::zipr(normalizePath(file, mustWork = FALSE), file.path(tmp, files))
  } else {
    old <- setwd(tmp); on.exit(setwd(old), add = TRUE)
    utils::zip(normalizePath(file, mustWork = FALSE), files, flags = "-r9Xq")
  }
  invisible(man)
}

#' Letters, digits and hyphens, accents folded (as export_filename()).
bt_slug <- function(x, n = 50) {
  x <- chartr("áéíóúÁÉÍÓÚñÑüÜçÇ",
              "aeiouAEIOUnNuUcC", as.character(x %||% ""))
  x <- gsub("[^A-Za-z0-9]+", "-", x)
  x <- substr(gsub("^-+|-+$", "", x), 1, n)
  if (nzchar(x)) x else "x"
}

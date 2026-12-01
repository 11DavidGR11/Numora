## ---------------------------------------------------------------------------
## rscript.R -- the reproducible R script of an analysis (N15, tanda 4). (UTF-8)
##
## Export writes a .R file that, next to the analysed data exported as CSV,
## redoes the analysis with base R, stats, car and nlme -- never with Numora --
## and reaches the same numbers as the results tables: estimate, interval, p
## and multiplicity adjustment. It is commented in Spanish (the language of the
## lab), states the Numora version, the seed and every option, and says plainly
## what it does not redo.
##
## The generator is a REGISTRY. Each analysis registers one section:
##
##   rscript_register(
##     id      = "oneway",              # unique name of the section
##     covers  = "oneway",              # components of the result state it redoes
##     title   = "Un factor",           # one line, for the export card
##     code    = function(state) c("...lines of R..."),
##     helpers = c("ajuste_familia"),   # helper functions the code calls
##     limits  = function(state) c("...what it does not redo..."),
##     data    = function(state, d) d,  # columns it adds to the exported CSV
##     order   = 10)
##
## and, for the helpers it needs and nobody else has written yet,
##
##   rscript_helper("mi_funcion", "mi_funcion <- function(...) { ... }")
##
## A new analysis puts its registration in a file of its own named
## R/rscript_<analysis>.R: the sources load in byte order, so that file runs
## after this one (rscript.R < rscript_*.R). A state component that no section
## covers is listed by the script and the export card as NOT redone.
##
## Since NC-14 of the audit of 04-10-2026 every design has its section:
## rscript_numora.R (one and two factors, paired units, curves),
## rscript_disenos.R (one reactor, blocks, dose, correlation), rscript_t2b.R
## (ANCOVA, regression, three factors), rscript_categorical.R,
## rscript_nonlinear.R (Gompertz, 4PL and Monod), rscript_censored.R
## (survival methods) and rscript_tanda5.R (the complementary analyses), with
## the helpers several of them share in rscript_comun.R and their texts in
## i18n_guion_*.R. Each has its test-guion-r-*.R, which runs the script in
## another R process and compares its numbers with the app's tables.
##
## The script works on the analysed data (state$data: one row per unit, after
## the exclusions, the filter, the validation controls and the averaging of
## repeated rows), so it reproduces the inference, not the cleaning: the
## cleaning is described in its header and in the analysis record (JSON).
## ---------------------------------------------------------------------------

# The registry lives in an environment created once, whatever the order in
# which the files that use it are sourced.
if (!exists(".rscript_env", inherits = FALSE) || !is.environment(.rscript_env)) {
  .rscript_env <- new.env(parent = emptyenv())
}
if (is.null(.rscript_env$sections)) .rscript_env$sections <- list()
if (is.null(.rscript_env$helpers)) .rscript_env$helpers <- list()

#' Register the section of the script that redoes one analysis.
#'
#' @param id unique name; registering it again replaces it.
#' @param covers names of the components of the result state that the section
#'   redoes (state$oneway, state$twoway...).
#' @param title one line in Spanish: what the section redoes (export card and
#'   header of the script).
#' @param code function(state) returning the lines of R of the section.
#' @param applies function(state): whether the section is written for this
#'   result; by default, whether any component in `covers` is present.
#' @param helpers names of helper functions (rscript_helper()) the code calls.
#' @param packages packages the code calls with `::` (besides base and stats).
#' @param limits function(state) returning what the section does not redo,
#'   one sentence each, in Spanish.
#' @param order sections are written in increasing order.
#' @param data function(state, d) returning the analysed data `d` with the
#'   columns the section needs and Numora computed (the time of each row, for
#'   instance), added to the CSV the script reads; NULL adds nothing.
rscript_register <- function(id, covers, title, code, applies = NULL,
                             helpers = character(0), packages = character(0),
                             limits = NULL, order = 50, data = NULL) {
  stopifnot(is.character(id), length(id) == 1, is.function(code))
  if (is.null(applies)) {
    applies <- function(state) {
      any(vapply(covers, function(k) !is.null(rscript_component(state, k)), logical(1)))
    }
  }
  .rscript_env$sections[[id]] <- list(
    id = id, covers = covers, title = title, code = code, applies = applies,
    helpers = helpers, packages = packages,
    limits = limits %||% function(state) character(0), order = order,
    data = data)
  invisible(id)
}

#' Register a helper function written once into every script that needs it.
#'
#' @param name the name of the function in the script.
#' @param code its definition, as R source (one string or several lines).
#' @param needs other helpers it calls.
rscript_helper <- function(name, code, needs = character(0)) {
  code <- trimws(paste(code, collapse = "\n"), whitespace = "[\r\n]")
  .rscript_env$helpers[[name]] <- list(code = code, needs = needs)
  invisible(name)
}

#' The registered sections, in their order.
rscript_sections <- function() {
  s <- .rscript_env$sections
  if (!length(s)) return(list())
  s[order(vapply(s, `[[`, numeric(1), "order"), names(s))]
}

## ---------------------------------------------------------------------------
## What a result holds and what the script covers
## ---------------------------------------------------------------------------

#' Components of a result state that are not analyses: they describe the run.
RSCRIPT_META <- c("filter_summary", "filter", "exclusions", "unit", "vars",
                  "source_name", "validation", "data", "options", "issues",
                  "provenance", "reopened", "reopen", "rscript")

#' Parts of every analysis that the script never redoes: they are diagnostics
#' or sensitivity checks, not the estimate, its interval, its p or its
#' adjustment. One sentence each, keyed by the component that holds them.
RSCRIPT_NEVER <- c(
  sensitivity = "el análisis de sensibilidad (escenarios robusto, sin exclusiones y con el filtro) y la confianza diagnóstica",
  independence = "la autocorrelación de orden 1 (independencia de las observaciones)")

#' The analysis components present in a result (non-NULL and not meta).
rscript_components <- function(state) {
  nm <- names(state)[!vapply(state, is.null, logical(1))]
  # the complementary analyses of tanda 5 count one by one ("tanda5.bayes"),
  # and only those that ran: the cells edited in step 1 describe the run
  if ("tanda5" %in% nm) {
    t5 <- state$tanda5
    hit <- RSCRIPT_T5_PARTS[vapply(RSCRIPT_T5_PARTS, function(k) !is.null(t5[[k]]),
                                   logical(1))]
    nm <- c(setdiff(nm, "tanda5"), if (length(hit)) paste0("tanda5.", hit))
  }
  setdiff(nm, RSCRIPT_META)
}

#' The parts of the complementary analyses (stats_tanda5.R) that are analyses.
RSCRIPT_T5_PARTS <- c("agreement", "partial", "friedman", "rank2", "bayes")

#' One component of a result: "oneway", or a part of one ("tanda5.bayes").
rscript_component <- function(state, k) {
  for (p in strsplit(k, ".", fixed = TRUE)[[1]]) {
    if (is.null(state)) return(NULL)
    state <- state[[p]]
  }
  state
}

#' What the script of this result redoes and what it does not.
#'
#' @return list(sections = the sections that apply, covered = their titles,
#'   uncovered = sentences on what is not redone).
rscript_coverage <- function(state) {
  secs <- Filter(function(s) isTRUE(tryCatch(s$applies(state), error = function(e) FALSE)),
                 rscript_sections())
  comps <- rscript_components(state)
  covered <- unique(unlist(lapply(secs, `[[`, "covers")))
  missing <- setdiff(comps, covered)
  uncovered <- vapply(missing, function(k) {
    if (k %in% names(RSCRIPT_NEVER)) RSCRIPT_NEVER[[k]]
    else paste0("el análisis «", k, "» (sin sección en el guion)")
  }, character(1), USE.NAMES = FALSE)
  limits <- unlist(lapply(secs, function(s) {
    tryCatch(s$limits(state), error = function(e) character(0))
  }))
  list(sections = secs,
       covered = vapply(secs, `[[`, character(1), "title"),
       uncovered = unique(c(uncovered, limits)))
}

## ---------------------------------------------------------------------------
## Literals of R written into the script
## ---------------------------------------------------------------------------

#' A character vector as R source: "a" or c("a", "b").
rs_chr <- function(x) {
  x <- as.character(x)
  if (!length(x)) return("character(0)")
  s <- encodeString(x, quote = "\"")
  s[is.na(x)] <- "NA"
  if (length(x) == 1) s else paste0("c(", paste(s, collapse = ", "), ")")
}

#' A number (or a few) as R source, exactly (17 significant digits).
rs_num <- function(x) {
  if (!length(x)) return("numeric(0)")
  one <- function(v) {
    if (is.na(v)) return("NA")
    # the shortest of 15, 16 or 17 significant digits that reads back exactly
    for (d in 15:17) {
      s <- trimws(formatC(v, digits = d, format = "g"))
      if (identical(as.numeric(s), as.numeric(v))) return(s)
    }
    s
  }
  s <- vapply(as.numeric(x), one, character(1))
  if (length(x) == 1) s else paste0("c(", paste(s, collapse = ", "), ")")
}

#' A named character vector as R source, one element per line.
rs_named_chr <- function(x, indent = "  ") {
  if (!length(x)) return("character(0)")
  paste0("c(\n", paste0(indent, encodeString(names(x), quote = "\""), " = ",
                        vapply(unname(x), rs_chr, ""), collapse = ",\n"), ")")
}

#' A named list of character vectors as R source, one element per line.
rs_named_list <- function(x, indent = "  ") {
  if (!length(x)) return("list()")
  paste0("list(\n", paste0(indent, encodeString(names(x), quote = "\""), " = ",
                           vapply(x, rs_chr, ""), collapse = ",\n"), ")")
}

#' Text that goes into a comment of the script, on one line: line breaks and
#' other control characters become a space (Numora 1.2.0, NC-2). A column name
#' with a line break (Alt+Enter in an Excel header) ended the comment, and the
#' rest of the name ran as code.
rs_inline <- function(x) {
  gsub("[[:cntrl:]]+", " ", as.character(x))
}

#' A comment block: each line of `text` wrapped and prefixed with "## ".
rs_comment <- function(text, width = 76) {
  text <- rs_inline(text)
  out <- unlist(lapply(text, function(t) {
    if (!nzchar(t)) return("##")
    paste("##", strwrap(t, width = width - 3))
  }))
  out
}

## ---------------------------------------------------------------------------
## The analysed data written next to the script
## ---------------------------------------------------------------------------

#' The column with the time of each row that the curves use (days from the
#' first sampling of each unit, or the order), added to the exported data.
RSCRIPT_TIME_COL <- "numora_tiempo"

#' The data the script reads: the analysed rows (state$data) and, for the
#' curves, the time Numora computed for each row; then the columns that the
#' sections that apply add (their `data` hook).
rscript_data <- function(state) {
  d <- state$data
  if (is.null(d)) return(NULL)
  d <- as.data.frame(d, stringsAsFactors = FALSE, check.names = FALSE)
  attr(d, "bt_source") <- NULL
  if (!is.null(state$curves)) {
    v <- state$vars
    tm <- tryCatch(curves_time(state$data, v$group, v$id_col,
                               state$unit$structure$time_cols, v$order_col),
                   error = function(e) NULL)
    if (!is.null(tm)) d[[RSCRIPT_TIME_COL]] <- tm$t
  }
  for (s in rscript_sections()) {
    if (!is.function(s$data)) next
    if (!isTRUE(tryCatch(s$applies(state), error = function(e) FALSE))) next
    d2 <- tryCatch(s$data(state, d), error = function(e) NULL)
    if (is.data.frame(d2) && nrow(d2) == nrow(d)) d <- d2
  }
  d
}

#' Write the analysed data as a standard CSV (comma, decimal point, UTF-8),
#' the one the script reads.
write_rscript_data <- function(state, file) {
  d <- rscript_data(state)
  if (is.null(d)) stop("no analysed data to export")
  # Factors and dates as their text; numbers with 15 significant digits.
  for (k in names(d)) if (is.factor(d[[k]])) d[[k]] <- as.character(d[[k]])
  con <- file(file, open = "wb")
  on.exit(close(con), add = TRUE)
  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp), add = TRUE)
  utils::write.csv(d, tmp, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  writeBin(readBin(tmp, "raw", file.size(tmp)), con)
  invisible(file)
}

#' The name of the data file the script reads (the download of the export
#' card gives it that name).
rscript_data_filename <- function(source = NULL, lang = DEFAULT_LANG,
                                  date = Sys.Date()) {
  export_filename("analysed_data", "csv", source = source, lang = lang,
                  date = date)
}

## ---------------------------------------------------------------------------
## The script
## ---------------------------------------------------------------------------

#' The helpers that a set of sections needs, with their own needs first.
rscript_needed_helpers <- function(names_needed) {
  out <- character(0)
  add <- function(n) {
    if (n %in% out) return(invisible(NULL))
    h <- .rscript_env$helpers[[n]]
    if (is.null(h)) stop("rscript: helper not registered: ", n)
    for (m in h$needs) add(m)
    out <<- c(out, n)
  }
  for (n in names_needed) add(n)
  out
}

#' The reproducible R script of an analysis, as lines.
#'
#' @param state the result of run_analysis().
#' @param data_file the name of the CSV with the analysed data
#'   (write_rscript_data()); the script looks for it in its working directory.
#' @return character vector, one line each.
rscript_build <- function(state, data_file = "datos_analizados.csv") {
  cov <- rscript_coverage(state)
  secs <- cov$sections
  o <- state$options %||% analysis_options()
  v <- state$vars %||% list()
  prov <- state$provenance %||% list()
  d <- rscript_data(state)
  numeric_cols <- intersect(unique(c(v$responses)), names(d))
  pk <- unique(unlist(lapply(secs, `[[`, "packages")))

  line <- strrep("=", 75)
  header <- c(
    paste0("## ", line),
    "## Guion R reproducible de un análisis de Numora",
    paste0("## ", line),
    rs_comment(c(
      paste0("Numora ", APP_VERSION, ". Análisis ",
             prov$analysis_id %||% "-", ", ", prov$timestamp %||% format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), "."),
      paste0("Hecho con ", R.version.string, ". Este guion no usa Numora: rehace ",
             "el análisis con R base y stats", if (length(pk)) paste0(" (y ", paste(pk, collapse = ", "), ")"),
             ", y debe dar los mismos números que las tablas de resultados ",
             "(efecto, intervalo de confianza, p y ajuste de multiplicidad)."),
      "",
      paste0("Datos: ", prov$input$file %||% state$source_name %||% "-",
             if (!is.null(prov$input$md5) && !is.na(prov$input$md5)) paste0(" (MD5 ", prov$input$md5, ")"),
             ". El guion lee los datos ANALIZADOS, exportados junto a él como «",
             data_file, "»: ", nrow(d) %||% 0, " filas, una por unidad (o por muestreo en las curvas), ",
             "después de las exclusiones, del filtro de estabilidad, de apartar los controles ",
             "de validación y de promediar las filas repetidas de una unidad. Esa depuración ",
             "está descrita en el registro del análisis (JSON) y en el informe; aquí no se repite."),
      "",
      "Cómo usarlo: pon este fichero y el CSV en la misma carpeta, abre R en esa carpeta (en RStudio, Session > Set Working Directory > To Source File Location) y ejecuta source(\"este_guion.R\", encoding = \"UTF-8\"). Los resultados quedan en la lista «resultados» y se imprimen al final.",
      "",
      "Lo que rehace:")),
    if (length(cov$covered)) paste0("##   - ", cov$covered) else "##   - (nada: ningún análisis de este resultado tiene sección en el guion)",
    "##",
    "## Lo que NO rehace (sus números están solo en las tablas de Numora):",
    if (length(cov$uncovered)) {
      unlist(lapply(cov$uncovered, function(u) {
        w <- strwrap(u, width = 70)
        c(paste0("##   - ", w[1]), if (length(w) > 1) paste0("##     ", w[-1]))
      }))
    } else "##   - (todo lo de este resultado está cubierto)",
    "##   - los tamaños de efecto estandarizados (d, ω², ε², PS...) y sus intervalos,",
    "##     la prueba de permutaciones, los diagnósticos y las letras de grupos.",
    paste0("## ", line),
    ""
  )

  setup <- c(
    "## --- Opciones del análisis (las de Numora en esta ejecución) ---------------",
    paste0("alpha <- ", rs_num(o$alpha %||% 0.05), "            # nivel de significación; los IC son del ",
           format(100 * (1 - (o$alpha %||% 0.05))), " %"),
    "conf <- 1 - alpha",
    paste0("semilla <- ", rs_num(o$seed %||% 1234), "         # la semilla de Numora (los pasos aleatorios no se rehacen aquí)"),
    "set.seed(semilla)",
    paste0("estimando <- ", rs_chr(o$estimand %||% "mean"),
           "     # mean = diferencia de medias; trimmed = medias recortadas al 20 %; rank = desplazamiento de Hodges-Lehmann"),
    paste0("metodos_ajuste <- c(confirmatory = ", rs_chr((o$adjust %||% list())$confirmatory %||% "holm"),
           ", exploratory = ", rs_chr((o$adjust %||% list())$exploratory %||% "BH"),
           ")   # familias primaria/secundaria y exploratoria"),
    paste0("comparaciones <- ", rs_chr(o$comparisons %||% "all"),
           "   # all = todos los pares; control = cada tratamiento frente a la referencia"),
    paste0("referencia <- ", rs_chr(o$reference_level %||% NA_character_)),
    paste0("permutaciones <- ", rs_num(o$n_perm %||% 0), "   # (Numora las usa solo como sensibilidad)"),
    "",
    "## --- Datos analizados ----------------------------------------------------",
    paste0("fichero_datos <- ", rs_chr(data_file)),
    "# Si se descargó otro día (la fecha va en el nombre), se busca el mismo",
    "# fichero con otra fecha en la carpeta de trabajo; si no, se pregunta.",
    "if (!file.exists(fichero_datos)) {",
    "  prefijo <- sub(\"[0-9]{4}-[0-9]{2}-[0-9]{2}( \\\\([0-9]+\\\\))?\\\\.csv$\", \"\", fichero_datos)",
    "  otros <- list.files(pattern = \"\\\\.csv$\")",
    "  otros <- otros[startsWith(otros, prefijo)]",
    "  if (length(otros)) {",
    "    fichero_datos <- otros[which.max(file.mtime(otros))]",
    "  } else if (interactive()) fichero_datos <- file.choose()",
    "}",
    "datos <- utils::read.csv(fichero_datos, check.names = FALSE, colClasses = \"character\",",
    "                         na.strings = \"\", fileEncoding = \"UTF-8-BOM\")",
    "# Inf, -Inf y NaN no son medidas: vacíos, como en Numora",
    "numero <- function(x) { x <- suppressWarnings(as.numeric(x)); x[!is.finite(x)] <- NA; x }",
    paste0("respuestas <- ", rs_chr(v$responses %||% character(0))),
    paste0("stopifnot(nrow(datos) == ", nrow(d) %||% 0, ", all(respuestas %in% names(datos)))"),
    "resultados <- list()",
    ""
  )

  helpers <- rscript_needed_helpers(unique(unlist(lapply(secs, `[[`, "helpers"))))
  helper_code <- if (length(helpers)) {
    c("## --- Funciones auxiliares (las mismas cuentas que Numora) ------------------",
      unlist(lapply(helpers, function(h) c(.rscript_env$helpers[[h]]$code, ""))))
  }

  body <- unlist(lapply(secs, function(s) c(s$code(state), "")))

  footer <- c(
    "## --- Resultados -------------------------------------------------------------",
    "## Cada tabla tiene las columnas de las tablas de Numora con el mismo nombre",
    "## (Estimate, CI_low, CI_high, P_value, P_adj o P_adjusted), para compararlas.",
    "if (!length(resultados)) message(\"Este guion no rehace ningún análisis de este resultado.\")",
    "for (nm in names(resultados)) {",
    "  cat(\"\\n==\", nm, \"==\\n\")",
    "  for (tb in names(resultados[[nm]])) {",
    "    if (is.null(resultados[[nm]][[tb]])) next",
    "    cat(\"--\", tb, \"--\\n\")",
    "    print(resultados[[nm]][[tb]], digits = 6, row.names = FALSE)",
    "  }",
    "}",
    "invisible(resultados)"
  )
  enc2utf8(c(header, setup, helper_code, body, footer))
}

#' Write the script of a result to a file (UTF-8, without BOM).
write_rscript <- function(state, file, data_file = "datos_analizados.csv") {
  txt <- rscript_build(state, data_file = data_file)
  con <- file(file, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(charToRaw(paste0(paste(txt, collapse = "\n"), "\n")), con)
  invisible(file)
}

#' What the script of a result redoes and does not, in the language of the
#' screen (the card of Export). A section or a limit with a translation
#' (rs_sec_<id>, rs_never_<component>, the name of a limit) is translated;
#' one registered without it is shown as registered, in Spanish.
#'
#' @return list(covered = character, uncovered = character).
rscript_coverage_text <- function(state, lang = DEFAULT_LANG) {
  tr_or <- function(key, fallback) {
    if (length(key) && nzchar(key) && !is.null(I18N[[key]])) tr(key, lang) else fallback
  }
  secs <- Filter(function(s) isTRUE(tryCatch(s$applies(state), error = function(e) FALSE)),
                 rscript_sections())
  covered <- vapply(secs, function(s) tr_or(paste0("rs_sec_", s$id), s$title),
                    character(1), USE.NAMES = FALSE)
  missing <- setdiff(rscript_components(state),
                     unique(unlist(lapply(secs, `[[`, "covers"))))
  never <- vapply(missing, function(k) {
    fallback <- if (k %in% names(RSCRIPT_NEVER)) RSCRIPT_NEVER[[k]]
                else tr("rs_never_other", lang, what = k)
    tr_or(paste0("rs_never_", k), fallback)
  }, character(1), USE.NAMES = FALSE)
  limits <- unlist(lapply(secs, function(s) {
    l <- tryCatch(s$limits(state), error = function(e) character(0))
    if (!length(l)) return(character(0))
    nm <- names(l) %||% rep("", length(l))
    vapply(seq_along(l), function(i) tr_or(nm[i], l[[i]]), character(1))
  }))
  list(covered = covered, uncovered = unique(c(never, limits)))
}

## ---------------------------------------------------------------------------
## helper-bmp.R -- a small BMP test whose responses carry labels and units,
## as the data of an Excel for Numora do. (UTF-8)
##
## Nine synthetic bottles: cellulose (positive control) and two sludges, with
## two responses whose column names (bmp_net, vs_removal) differ from their
## labels ("BMP neto", "Net BMP") and carry a unit, so that the tests can tell
## a label from a column name. The origin block is the one bx_dataset() builds
## (kind BX_KIND), trimmed to what the labels, the report and the provenance
## read. Until Numora 2.5.0 these were the data of the example package "bmp".
## ---------------------------------------------------------------------------

labelled_bmp <- function() {
  d <- data.frame(
    Unidad = c("CEL-1", "CEL-2", "CEL-3", "LA-1", "LA-2", "LA-3",
               "LB-1", "LB-2", "LB-3"),
    Tratamiento = rep(c("Celulosa", "Lodo A", "Lodo B"), each = 3),
    bmp_net = c(352.4, 361.8, 344.1, 281.6, 274.9, 290.3, 228.7, 236.2, 219.5),
    vs_removal = c(86.2, 88.1, 84.9, 55.4, 53.8, 57.2, 47.9, 49.3, 45.6),
    stringsAsFactors = FALSE)
  resp <- function(column, es, en, unit) {
    list(column = column, label_es = es, label_en = en, unit = unit, group = "",
         description = "", censored_n = 0L, invalid_n = 0L, states = list())
  }
  src <- list(
    kind = BX_KIND, schema = "biotracker-excel", format = "xlsx", lang = "es",
    file = "bmp.xlsx",
    experiments = list(list(name = "BMP de celulosa y dos lodos (sintético)",
                            id = "exp_20260901_bmp", sha256 = strrep("ab", 32))),
    experiment_names = I("BMP de celulosa y dos lodos (sintético)"),
    biotracker = list(name = "BioTracker", version = "2.5.0", calc_version = "2.5.0"),
    unit_col = "Unidad", treatment_col = "Tratamiento",
    fixed = I(c("Unidad", "Tratamiento")), state_columns = I(character(0)),
    responses = list(resp("bmp_net", "BMP neto", "Net BMP", "NmL CH4 g VS-1"),
                     resp("vs_removal", "Eliminación de SV", "VS removal", "%")),
    positive_controls = I("Celulosa"), notes = I(character(0)), seal = "",
    n_blank = 0L, blanks_included = FALSE, n_units = 9L, n_rows = 9L,
    factors = I(character(0)))
  attr(d, "bt_source") <- src
  list(data = d,
       vars = list(responses = c("bmp_net", "vs_removal"), group = "Tratamiento",
                   factor2 = NULL, id_col = "Unidad",
                   order_col = NULL, unit_class = NULL),
       manifest = bx_manifest(d),
       source_name = "bmp.xlsx", source_hash = strrep("0", 32))
}

#' A 2 x 2 factorial (inoculum x temperature) with three bottles per cell and
#' one labelled response, as an Excel for Numora would carry it.
labelled_two <- function() {
  d <- data.frame(
    Unidad = c("A35-1", "A35-2", "A35-3", "A55-1", "A55-2", "A55-3",
               "B35-1", "B35-2", "B35-3", "B55-1", "B55-2", "B55-3"),
    Tratamiento = rep(c("Inóculo A", "Inóculo B"), each = 6),
    Temperatura = rep(rep(c("35 °C", "55 °C"), each = 3), 2),
    ch4_yield = c(301.5, 295.2, 308.8, 342.1, 336.7, 350.4,
                  288.3, 279.6, 293.1, 305.8, 298.2, 311.9),
    stringsAsFactors = FALSE)
  src <- attr(labelled_bmp()$data, "bt_source")
  src$responses <- list(list(column = "ch4_yield", label_es = "Rendimiento de metano",
                             label_en = "Methane yield", unit = "NmL CH4 g VS-1",
                             group = "", description = "", censored_n = 0L,
                             invalid_n = 0L, states = list()))
  src$positive_controls <- I(character(0))
  src$n_units <- 12L; src$n_rows <- 12L
  attr(d, "bt_source") <- src
  list(data = d,
       vars = list(responses = "ch4_yield", group = "Tratamiento",
                   factor2 = "Temperatura", id_col = "Unidad",
                   order_col = NULL, unit_class = NULL),
       manifest = bx_manifest(d),
       source_name = "dos_factores.xlsx", source_hash = strrep("0", 32))
}

#' An Excel for Numora read as step 1 reads it (NULL for any other file).
bx_load <- function(path, name = basename(path), blanks = FALSE) {
  df <- read_dataset(path, name)
  o <- bx_open(df, path, name, 1)
  if (is.null(o)) return(NULL)
  bx_dataset(o, blanks = blanks)
}

#' El ensayo BMP analizado como lo lanza la interfaz.
bmp_run <- function(options = analysis_options(), responses = NULL) {
  a <- labelled_bmp()
  v <- a$vars
  if (!is.null(responses)) v$responses <- responses
  run_analysis(a$data, v, options, raw = a$data, source_name = a$source_name,
               source_hash = a$source_hash)
}

# The path of an example of the app (Numora/ejemplos).
ej_numora <- function(name) file.path(numora_root(), "ejemplos", name)

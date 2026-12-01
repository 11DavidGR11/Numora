## ---------------------------------------------------------------------------
## i18n_presentacion.R -- texts of the presentation fixes. (UTF-8)
##
## The texts DataTables writes around a table (dt_language(), ui_helpers.R), the
## level of a message written as a word ("Aviso", not "WARNING"), the singular
## of the sentences that count something with {n} (tr() picks "<key>_sing"
## when n = 1), the export previews (mod_export.R) and the labels bslib writes
## in English on the side panel. Loaded after i18n.R, which defines the
## dictionary this file extends.
## ---------------------------------------------------------------------------

#' The level of a message as a word of the language: "error", "warning" and
#' "info" (in any case, as BioTracker writes them) become "Error", "Aviso" and
#' "Información". Any other value is returned as it is.
level_label <- function(level, lang = DEFAULT_LANG) {
  level <- as.character(level)
  key <- paste0("lvl_", tolower(trimws(level)))
  vapply(seq_along(level), function(i) {
    if (is.na(level[i])) return("")
    if (is.null(I18N[[key[i]]])) level[i] else tr(key[i], lang)
  }, character(1))
}

I18N <- c(I18N, list(

  ## --- DataTables (dt_language(), ui_helpers.R) --------------------------------
  # _START_, _END_, _TOTAL_, _MAX_ and _MENU_ are DataTables' own placeholders.
  dt_empty = c(es = "No hay datos en la tabla", en = "No data in the table"),
  dt_info = c(es = "Filas _START_ a _END_ de _TOTAL_",
      en = "Rows _START_ to _END_ of _TOTAL_"),
  dt_info_empty = c(es = "Ninguna fila", en = "No rows"),
  dt_info_filtered = c(es = "(de _MAX_ en total)", en = "(of _MAX_ in total)"),
  dt_length_menu = c(es = "Mostrar _MENU_ filas", en = "Show _MENU_ rows"),
  dt_loading = c(es = "Cargando…", en = "Loading…"),
  dt_processing = c(es = "Procesando…", en = "Processing…"),
  dt_search = c(es = "Buscar:", en = "Search:"),
  dt_zero = c(es = "Ninguna fila coincide con la búsqueda",
      en = "No row matches the search"),
  dt_first = c(es = "Primera", en = "First"),
  dt_last = c(es = "Última", en = "Last"),
  dt_next = c(es = "Siguiente", en = "Next"),
  dt_previous = c(es = "Anterior", en = "Previous"),
  dt_sort_asc = c(es = ": ordenar de menor a mayor", en = ": sort ascending"),
  dt_sort_desc = c(es = ": ordenar de mayor a menor", en = ": sort descending"),
  # Thousands in the row counts: a (non-breaking) space in Spanish, as the
  # methods paragraph writes them, a comma in English.
  dt_thousands = c(es = " ", en = ","),

  ## --- the level of a message (level_label()) ---------------------------------
  lvl_error = c(es = "Error", en = "Error"),
  lvl_warning = c(es = "Aviso", en = "Warning"),
  lvl_info = c(es = "Información", en = "Information"),

  ## --- export (mod_export.R) ---------------------------------------------------
  exp_preview_rows = c(es = "Vista previa: las primeras 8 filas de la tabla elegida.",
      en = "Preview: the first 8 rows of the chosen table."),
  exp_fig_unavailable = c(es = "Esta figura no existe para este análisis.",
      en = "This figure does not exist for this analysis."),

  ## --- the side panel, as bslib writes it (i18n_head(), ui_helpers.R) -----------
  sb_resize_label = c(es = "Cambiar el ancho del panel lateral",
      en = "Resize sidebar"),
  sb_resize_title = c(es = "Arrastra para cambiar el ancho del panel lateral",
      en = "Drag to resize sidebar"),
  sb_resize_help = c(es = "Usa las flechas para cambiar el ancho del panel lateral, Mayús para pasos más largos e Inicio o Fin para el ancho mínimo o máximo.",
      en = "Use arrow keys to resize the sidebar, Shift for larger steps, Home/End for min/max width."),
  sb_toggle = c(es = "Mostrar u ocultar el panel lateral",
      en = "Toggle sidebar"),

  ## --- singular of the sentences that count with {n} (tr()) ---------------------
  # Each one says the same as its plural entry, for a count of one.
  clean_manual_count_sing = c(es = "{n} fila excluida a mano.",
      en = "{n} row excluded by hand."),
  excl_sentence_manual_sing = c(es = "Se excluyó manualmente {n} observación por un motivo documentado de control de calidad: {reason}.",
      en = "{n} observation was excluded manually for a documented quality-control reason: {reason}."),
  val_too_few_rows_sing = c(es = "El archivo solo tiene {n} fila: no hay observaciones suficientes para ninguna prueba.",
      en = "The file has only {n} row: not enough observations for any test."),
  val_twoway_empty_cell_sing = c(es = "En {col} hay {n} combinación de los dos factores sin ninguna observación: la interacción no es estimable.",
      en = "In {col} there is {n} combination of the two factors with no observation: the interaction is not estimable."),
  val_twoway_thin_cell_sing = c(es = "En {col}, {n} combinación tiene una sola observación. La interacción se estimará con muy poca precisión.",
      en = "In {col}, {n} cell holds a single observation. The interaction will be estimated very imprecisely."),
  val_filter_drops_conditions_sing = c(es = "{n} condición se queda sin ninguna observación: ese nivel desaparecerá del análisis. Si es lo que buscas, decláralo en el informe.",
      en = "{n} condition is left with no observation: that level will disappear from the analysis. If that is what you intend, declare it in the report."),
  val_filter_thin_groups_sing = c(es = "Tras la depuración queda {n} condición con menos de {min} observaciones. Con esa muestra ninguna prueba es defendible.",
      en = "After cleaning, {n} condition is left with fewer than {min} observations. No test is defensible at that sample size."),
  note_twoway_empty_cell_sing = c(es = "{n} combinación sin observaciones: la interacción no es estimable",
      en = "{n} cell with no observation: the interaction is not estimable"),
  note_twoway_thin_cell_sing = c(es = "{n} combinación con una sola observación",
      en = "{n} cell with a single observation"),
  unit_status_nested_sing = c(es = "{n} identificador se repite ({max} filas), siempre dentro de la misma condición: {ids}. Indica qué son esas repeticiones.",
      en = "{n} identifier repeats ({max} rows), always within the same condition: {ids}. Say what these repetitions are."),
  unit_status_crossed_sing = c(es = "{n} identificador se repite y aparece en más de una condición: {ids}. Eso indica medidas repetidas sobre la misma unidad, que no son independientes.",
      en = "{n} identifier repeats and appears in more than one condition: {ids}. That points to repeated measures on the same unit, which are not independent."),
  val_unit_nested_unclassified_sing = c(es = "{n} identificador se repite dentro de la misma condición ({max} filas; {ids}). Clasifica la repetición en el paso 2 antes de analizar.",
      en = "{n} identifier repeats within the same condition ({max} rows; {ids}). Classify the repetition in step 2 before analysing."),
  val_unit_crossed_unclassified_sing = c(es = "{n} identificador se repite y aparece en más de una condición ({ids}). Clasifica la repetición en el paso 2 antes de analizar.",
      en = "{n} identifier repeats and appears in more than one condition ({ids}). Classify the repetition in step 2 before analysing."),
  val_unit_aggregated_sing = c(es = "Las réplicas técnicas de {n} unidad se promedian: el análisis usa un valor por unidad experimental.",
      en = "The technical replicates of {n} unit are averaged: the analysis uses one value per experimental unit."),
  val_manual_reason_missing_sing = c(es = "Hay {n} fila excluida a mano sin motivo documentado. Elige el motivo o reincorpórala.",
      en = "{n} row is excluded by hand with no documented reason. Choose the reason or restore it."),
  rat_reason_extremes_sing = c(es = "Se detectó {n} observación extrema (puntuación z modificada superior a 3,5 dentro de su grupo): el efecto estimado puede estar muy influido por ella.",
      en = "{n} extreme observation was detected (modified z-score above 3.5 within its group): the estimated effect may be strongly influenced by it."),
  note_sens_reversed_sing = c(es = "{n} resultado cambia de signo en algún escenario de sensibilidad: la dirección del efecto no es robusta y debe indicarse en el informe.",
      en = "{n} result changes sign in some sensitivity scenario: the direction of the effect is not robust and must be stated in the report."),
  note_sens_shifted_sing = c(es = "{n} resultado se desplaza en algún escenario: la estimación cae fuera del intervalo principal o cambia la conclusión (el intervalo deja de excluir el cero, o empieza a excluirlo, o el p cruza α), así que el resultado depende de las decisiones del análisis.",
      en = "{n} result shifts in some scenario: the estimate falls outside the primary interval or the conclusion changes (the interval stops or starts excluding zero, or p crosses α), so the result depends on the analysis decisions."),
  unit_status_nested_time_sing = c(es = "{n} identificador se repite ({max} filas), siempre dentro de la misma condición, y el tiempo cambia dentro de él ({cols}): es una serie temporal ({ids}). Promediar la curva construiría un endpoint que nadie ha elegido, así que esa opción no se ofrece. Con 3 o más unidades por condición se pueden comparar las «Curvas» (nivel y tendencia); si no, construye el endpoint (valor final, máximo, velocidad, área...) en BioTracker o a mano y carga una fila por unidad.",
      en = "{n} identifier repeats ({max} rows), always within the same condition, and the time changes within it ({cols}): it is a time course ({ids}). Averaging the curve would build an endpoint nobody chose, so that option is not offered. With 3 or more units per condition their «Curves» can be compared (level and trend); otherwise build the endpoint (final value, maximum, rate, area...) in BioTracker or by hand and load one row per unit.")
))

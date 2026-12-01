## ---------------------------------------------------------------------------
## i18n_datos.R -- texts of the data fixes. (UTF-8)
##
## Reading a CSV saved by Excel in Spanish and writing one it opens
## (data_io.R, mod_data.R, export.R), the error of a file that cannot be read,
## the rule of "Usable as factor", results that no longer match the selection
## (results_stale.R), changes in the cleaning step that were not applied
## (mod_filter.R), the stability filter within each experimental unit
## (data_filter.R), the step-2 wording of the messages that pointed to step
## 2 while the user was already there (mod_variables.R) and the note on a
## header with fewer names than columns (mod_data.R). Loaded after i18n.R,
## which defines the dictionary this file extends.
## ---------------------------------------------------------------------------

#' The issues of step 2, worded for step 2.
#'
#' Several messages end with "... in step 2", which is right when they appear
#' in step 4 and odd in step 2 itself. Where a "<key>_here" entry exists it is
#' used instead: it points to the control or the card of the page.
in_this_step <- function(issues, suffix = "_here") {
  lapply(issues, function(i) {
    here <- paste0(i$key, suffix)
    if (!is.null(i$key) && !is.null(I18N[[here]])) i$key <- here
    i
  })
}

I18N <- c(I18N, list(

  ## --- reading a text file (data_io.R, mod_data.R) --------------------------
  dat_dec_auto = c(es = "Automático", en = "Automatic"),
  dat_read_info = c(es = "Leído como {encoding}, con «{sep}» entre campos y «{dec}» como separador decimal.",
      en = "Read as {encoding}, with \"{sep}\" between fields and \"{dec}\" as decimal mark."),
  dat_read_info_auto = c(es = "Si algo no cuadra, elige el separador o el decimal a mano.",
      en = "If something looks wrong, choose the separator or the decimal mark by hand."),
  dat_enc_utf8 = c(es = "UTF-8", en = "UTF-8"),
  dat_enc_utf8_bom = c(es = "UTF-8 con marca BOM", en = "UTF-8 with a BOM"),
  dat_enc_utf16 = c(es = "UTF-16", en = "UTF-16"),
  dat_enc_cp1252 = c(es = "Windows-1252 (ANSI, el de Excel en Windows)",
      en = "Windows-1252 (ANSI, as Excel on Windows writes it)"),
  dat_tab = c(es = "tabulador", en = "tab"),
  dat_err_read_file = c(es = "No se ha podido leer «{file}». {detail} Los datos que había en pantalla se han retirado, para que no se tomen por los de este archivo.",
      en = "\"{file}\" could not be read. {detail} The data that were on screen have been removed, so that they are not taken for this file's."),
  dat_err_empty = c(es = "El archivo está vacío.", en = "The file is empty."),
  dat_err_columns = c(es = "Alguna fila tiene más campos que la cabecera: comprueba el separador de campos.",
      en = "Some row has more fields than the header: check the field separator."),
  dat_err_not_text = c(es = "No es un archivo de texto: ¿es un libro de Excel con la extensión cambiada?",
      en = "It is not a text file: is it an Excel workbook with a changed extension?"),
  dat_err_other = c(es = "Comprueba el formato, la hoja y el separador (detalle: {msg}).",
      en = "Check the format, the sheet and the separator (detail: {msg})."),
  dat_err_long_path = c(es = "Su ruta es demasiado larga para Windows (260 caracteres o más): acorta el nombre de la carpeta o el del archivo, o llévalo más cerca de la raíz del disco, y vuelve a intentarlo.",
      en = "Its path is too long for Windows (260 characters or more): shorten the name of the folder or of the file, or move it closer to the root of the drive, and try again."),
  dat_err_not_found = c(es = "El archivo ya no está en su sitio: ¿se ha movido o borrado?",
      en = "The file is no longer where it was: has it been moved or deleted?"),

  ## --- "Usable as factor" (data_io.R) ----------------------------------------
  dat_factor_rule = c(es = "«Sirve como factor» dice «Sí» cuando la columna tiene de 2 a 15 valores distintos, al menos dos de ellos en dos filas o más, y no es el identificador de la unidad experimental ni una medida con decimales. Una columna de números enteros con pocos niveles (una dosis 0, 50, 100) sí sirve.",
      en = "\"Usable as factor\" says \"Yes\" when the column has 2 to 15 distinct values, at least two of them on two rows or more, and it is neither the experimental unit identifier nor a measurement with decimals. A column of whole numbers with few levels (a dose 0, 50, 100) is usable."),

  ## --- a CSV that Excel in Spanish opens (export.R, mod_export.R) -------------
  dat_csv_style = c(es = "Formato del CSV", en = "CSV format"),
  dat_csv_excel_es = c(es = "Excel en español («;» y coma decimal)",
      en = "Excel in Spanish (\";\" and decimal comma)"),
  dat_csv_standard = c(es = "Estándar («,» y punto decimal)",
      en = "Standard (\",\" and decimal point)"),

  ## --- results that no longer match the selection (results_stale.R) --------
  dat_stale_vars = c(es = "Has cambiado las variables después de ejecutar el análisis: sus resultados ya no corresponden a la selección y se han retirado.",
      en = "You changed the variables after running the analysis: its results no longer match the selection and have been removed."),
  dat_stale_options = c(es = "Has cambiado las opciones del análisis después de ejecutarlo: sus resultados ya no corresponden a ellas y se han retirado.",
      en = "You changed the analysis options after running it: its results no longer match them and have been removed."),
  dat_stale_rerun = c(es = "Vuelve a ejecutar el análisis para obtener los de la selección actual.",
      en = "Run the analysis again to get those of the current selection."),
  dat_go_analysis = c(es = "Ir a Análisis", en = "Go to Analysis"),

  ## --- changes in the cleaning step that were not applied (mod_filter.R) -----
  dat_clean_pending = c(es = "Hay cambios en Depuración sin aplicar: con ellos entrarían {after} de {total} filas, y el análisis usa ahora {now}. Hasta que pulses «Aplicar y continuar», el análisis usa lo último que se aplicó.",
      en = "There are changes in Cleaning that were not applied: with them {after} of {total} rows would enter, and the analysis now uses {now}. Until you press \"Apply and continue\", the analysis uses what was last applied."),
  dat_clean_pending_same = c(es = "Hay cambios en Depuración sin aplicar (no cambian el número de filas: {now} de {total}, pero sí lo que se declara). Hasta que pulses «Aplicar y continuar», el análisis usa lo último que se aplicó.",
      en = "There are changes in Cleaning that were not applied (they do not change the number of rows, {now} of {total}, but they change what is declared). Until you press \"Apply and continue\", the analysis uses what was last applied."),
  dat_clean_unapplied = c(es = "Estos cambios aún no se han aplicado: el análisis usa {now} de {total} filas hasta que pulses «Aplicar y continuar».",
      en = "These changes have not been applied yet: the analysis uses {now} of {total} rows until you press \"Apply and continue\"."),
  dat_go_filter = c(es = "Ir a Depuración", en = "Go to Cleaning"),

  ## --- the stability filter within each experimental unit (mod_filter.R) -----
  dat_filt_tail_sub = c(es = "Conserva las k últimas observaciones de cada unidad experimental (el identificador del paso 2) dentro de su condición. Útil cuando el transitorio está siempre al principio.",
      en = "Keeps the last k observations of each experimental unit (the identifier of step 2) within its condition. Useful when the transient is always at the start."),
  dat_filt_diff_sub = c(es = "Conserva una observación cuando su cambio absoluto respecto a la anterior de la misma unidad experimental queda por debajo de un umbral.",
      en = "Keeps an observation when its absolute change from the previous one of the same experimental unit falls below a threshold."),
  dat_filter_reduce_on = c(es = "Cada unidad entra con la media de su estado estacionario: un valor por unidad (y por etapa, si hay columna de etapa).",
      en = "Each unit enters with the mean of its steady state: one value per unit (and per stage, when there is a stage column)."),
  dat_filter_reduce_off = c(es = "Sin resumir, cada unidad conserva varios muestreos, que no son réplicas: el análisis se bloqueará por pseudorreplicación si el tiempo cambia dentro de cada unidad.",
      en = "Without summarising, each unit keeps several samplings, which are not replicates: the analysis will be blocked for pseudoreplication if the time changes within each unit."),
  dat_filter_period_stage = c(es = "Hay columna de etapa ({stage}): el tramo se elige dentro de cada etapa de cada unidad, así que cada etapa aporta su propio estado estacionario.",
      en = "There is a stage column ({stage}): the period is chosen within each stage of each unit, so each stage contributes its own steady state."),
  dat_filter_period_no_time = c(es = "No hay columna de orden (paso 2): los tramos siguen el orden de las filas y la tendencia se mide por fila, no por unidad de tiempo.",
      en = "There is no order column (step 2): the periods follow the order of the rows and the trend is measured per row, not per unit of time."),
  dat_filter_unit_on = c(es = "El criterio se calcula dentro de cada unidad experimental ({unit}) de cada condición: las filas de una unidad solo se comparan entre sí.",
      en = "The criterion is computed within each experimental unit ({unit}) of every condition: the rows of a unit are only compared with each other."),
  dat_filter_unit_single = c(es = "Cada unidad experimental ({unit}) tiene una sola fila en su condición: el criterio se calcula sobre las filas de cada condición.",
      en = "Every experimental unit ({unit}) has a single row in its condition: the criterion is computed over the rows of each condition."),
  dat_filter_unit_none = c(es = "No has indicado el identificador de la unidad experimental (paso 2): el criterio se calcula sobre las filas de cada condición, mezclando unidades. Si las filas son muestreos sucesivos de las mismas botellas o reactores, indica el identificador en el paso 2.",
      en = "No experimental unit identifier was given (step 2): the criterion is computed over the rows of each condition, mixing units. If the rows are successive samplings of the same bottles or reactors, give the identifier in step 2."),

  ## --- step 2: the messages that pointed to step 2 (mod_variables.R) ---------
  val_twoway_needs_second_factor_here = c(es = "El análisis factorial necesita un segundo factor: elígelo en «Segundo factor», en el panel de la izquierda.",
      en = "The factorial analysis needs a second factor: choose it in \"Second factor\", in the left panel."),
  val_unit_nested_unclassified_here = c(es = "{n} identificadores se repiten dentro de la misma condición (hasta {max} filas cada uno; p. ej. {ids}). Clasifica la repetición en la tarjeta «Unidad experimental» antes de analizar.",
      en = "{n} identifiers repeat within the same condition (up to {max} rows each; e.g. {ids}). Classify the repetition in the \"Experimental unit\" card before analysing."),
  val_unit_crossed_unclassified_here = c(es = "{n} identificadores se repiten y {cross} aparecen en más de una condición (p. ej. {ids}). Clasifica la repetición en la tarjeta «Unidad experimental» antes de analizar.",
      en = "{n} identifiers repeat and {cross} appear in more than one condition (e.g. {ids}). Classify the repetition in the \"Experimental unit\" card before analysing."),
  val_response_censored_here = c(es = "{col} contiene valores censurados (n = {n}; p. ej. {examples}); resuélvelos en origen. Su análisis queda bloqueado: Numora no los convierte en números. Si decides tratarlos como ausentes, decláralo expresamente en la tarjeta «Valores censurados».",
      en = "{col} contains censored values (n = {n}; e.g. {examples}); resolve them at the source. Its analysis is blocked: Numora does not turn them into numbers. If you decide to treat them as missing, declare it explicitly in the \"Censored values\" card."),
  val_unit_units_over_time_here = c(es = "{units} sigue a las mismas unidades a lo largo del tiempo ({cols}): las filas no son unidades independientes. Elige {units} en «Identificador de la unidad experimental», en el panel de la izquierda.",
      en = "{units} follows the same units through time ({cols}): the rows are not independent units. Choose {units} in \"Experimental unit identifier\", in the left panel."),
  val_unit_no_id_time_here = c(es = "Sin identificador de unidad, las filas están situadas en el tiempo ({cols}): no se puede suponer que sean unidades independientes. Elige el identificador en «Identificador de la unidad experimental», en el panel de la izquierda, o declara en la tarjeta «Unidad experimental» que cada fila es una unidad independiente.",
      en = "Without a unit identifier, the rows are placed in time ({cols}): they cannot be assumed to be independent units. Choose the identifier in \"Experimental unit identifier\", in the left panel, or declare in the \"Experimental unit\" card that every row is an independent unit."),
  val_unit_unique_time_here = c(es = "Cada identificador aparece una vez, pero las filas están situadas en el tiempo ({cols}): no se puede suponer que sean unidades independientes. Elige en «Identificador de la unidad experimental», en el panel de la izquierda, la columna que identifica la unidad, o declara en la tarjeta «Unidad experimental» que cada fila es una unidad independiente.",
      en = "Every identifier appears once, but the rows are placed in time ({cols}): they cannot be assumed to be independent units. Choose the column that identifies the unit in \"Experimental unit identifier\", in the left panel, or declare in the \"Experimental unit\" card that every row is an independent unit."),

  ## --- a header with fewer names than the rows have fields (data_io.R, mod_data.R)
  # {n}: names in the header; {cols}: columns of the data; {unnamed}: the
  # dat_header_unnamed sentence. Each _sing entry is its plural for a count of one.
  dat_header_short = c(es = "La cabecera tiene {n} nombres y los datos, {cols} columnas: {unnamed}.",
      en = "The header has {n} names but the data have {cols} columns: {unnamed}."),
  dat_header_short_sing = c(es = "La cabecera tiene {n} nombre y los datos, {cols} columnas: {unnamed}.",
      en = "The header has {n} name but the data have {cols} columns: {unnamed}."),
  dat_header_unnamed = c(es = "las {n} columnas sin nombre se llaman {names}",
      en = "the {n} columns without a name are called {names}"),
  dat_header_unnamed_sing = c(es = "la columna sin nombre se llama {names}",
      en = "the column without a name is called {names}"),

  ## --- a title above the header (data_io.R guess_header_row(), mod_data.R, NB-3)
  data_header_row = c(es = "La cabecera está en la fila", en = "The header is in row"),
  data_header_row_help = c(es = "Vacío: Numora la busca. Si encima de la tabla hay un título, es la primera fila con los nombres de las columnas.",
      en = "Empty: Numora finds it. With a title above the table, it is the first row with the names of the columns."),
  dat_header_found = c(es = "La cabecera se ha tomado de la fila {row}: lo que hay encima («{title}») parece un título. Si no es así, escribe la fila de la cabecera en «La cabecera está en la fila».",
      en = "The header was taken from row {row}: what is above it («{title}») looks like a title. If it is not, write the row of the header in «The header is in row»."),

  ## --- a decimal comma without quotes in a file separated by "," (data_io.R
  ## comma_split_info(), mod_data.R read_issues(), mod_variables.R, NB-2)
  # {n}: the named columns read as whole numbers in those rows, the ones that
  # may have been cut (_sing: one), listed in {cols}; {rows}: rows with more
  # fields than names; {total}: rows with data; {example}: the first of them;
  # {extra}: the columns without a name.
  dat_comma_split = c(es = "Con «,» como separador, en {rows} de {total} filas de datos hay más campos que nombres en la cabecera (p. ej. «{example}»): parece una coma decimal (o de miles) sin comillas, que parte cada número en dos. Así leídas, las columnas {cols} pueden haber perdido los decimales, que han ido a {extra}, y por eso no se proponen como respuesta. Guarda el archivo con «;» como separador, con punto decimal o con los números entre comillas, y vuelve a cargarlo.",
      en = "With \",\" as separator, in {rows} of {total} data rows there are more fields than names in the header (e.g. \"{example}\"): it looks like a decimal (or thousands) comma without quotes, which cuts every number in two. Read this way, columns {cols} may have lost their decimals, which went to {extra}; that is why they are not proposed as a response. Save the file with \";\" as separator, with a decimal point or with the numbers in quotes, and load it again."),
  dat_comma_split_sing = c(es = "Con «,» como separador, en {rows} de {total} filas de datos hay más campos que nombres en la cabecera (p. ej. «{example}»): parece una coma decimal (o de miles) sin comillas, que parte cada número en dos. Así leída, la columna {cols} puede haber perdido los decimales, que han ido a {extra}, y por eso no se propone como respuesta. Guarda el archivo con «;» como separador, con punto decimal o con los números entre comillas, y vuelve a cargarlo.",
      en = "With \",\" as separator, in {rows} of {total} data rows there are more fields than names in the header (e.g. \"{example}\"): it looks like a decimal (or thousands) comma without quotes, which cuts every number in two. Read this way, column {cols} may have lost its decimals, which went to {extra}; that is why it is not proposed as a response. Save the file with \";\" as separator, with a decimal point or with the numbers in quotes, and load it again."),
  dat_comma_split_nocols = c(es = "Con «,» como separador, en {rows} de {total} filas de datos hay más campos que nombres en la cabecera (p. ej. «{example}»): parece una coma decimal (o de miles) sin comillas, que parte cada número en dos; lo de detrás de la coma ha ido a {extra}. Guarda el archivo con «;» como separador, con punto decimal o con los números entre comillas, y vuelve a cargarlo.",
      en = "With \",\" as separator, in {rows} of {total} data rows there are more fields than names in the header (e.g. \"{example}\"): it looks like a decimal (or thousands) comma without quotes, which cuts every number in two; what came after the comma went to {extra}. Save the file with \";\" as separator, with a decimal point or with the numbers in quotes, and load it again."),
  vars_flag_comma_split = c(es = "¿coma decimal sin comillas? (paso 1)",
      en = "decimal comma without quotes? (step 1)"),

  ## --- Inf, -Inf and NaN (utils_format.R cell_kinds(), data_validation.R, NB-5)
  # {n}: cells; {examples}: up to three of them, quoted.
  val_nonfinite_cells = c(es = "La columna {col} tiene valores que no son números finitos (n = {n}; p. ej. {examples}): «Inf», «-Inf» y «NaN» suelen salir de una división por cero o del logaritmo de 0. Numora los lee como valores ausentes; si tienen un valor, corrígelos en origen.",
      en = "Column {col} has values that are not finite numbers (n = {n}; e.g. {examples}): \"Inf\", \"-Inf\" and \"NaN\" usually come from a division by zero or the logarithm of 0. Numora reads them as missing values; if they have a value, fix them at the source."),
  val_response_nonfinite_na = c(es = "{col} tiene valores infinitos o indefinidos (n = {n}; p. ej. {examples}): se tratarán como valores ausentes.",
      en = "{col} has infinite or undefined values (n = {n}; e.g. {examples}): they will be treated as missing values.")
))

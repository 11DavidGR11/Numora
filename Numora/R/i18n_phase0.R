## ---------------------------------------------------------------------------
## i18n_phase0.R -- texts of the phase-0 fixes. (UTF-8)
##
## Censored values and decimal commas in numeric columns, time / date / order
## columns and the declaration that every row is an independent unit, and the
## time courses that must be reduced to an endpoint before Numora sees them.
## Loaded after i18n.R, which defines the dictionary this file extends.
## ---------------------------------------------------------------------------

I18N <- c(I18N, list(

  ## --- column types ------------------------------------------------------------
  type_text_censored = c(es = "texto con censurados (<LD)",
      en = "text with censored values (<LOD)"),
  type_text_comma = c(es = "texto con coma decimal", en = "text with decimal commas"),

  ## --- step 1: cells of numeric columns that are not numbers --------------------
  val_censored_cells = c(es = "La columna {col} tiene valores censurados (n = {n}; p. ej. {examples}). No son números y Numora no los sustituye por el límite, su mitad ni cero: resuélvelos en origen o decláralos ausentes en el paso 2. Mientras tanto, esa columna no puede analizarse.",
      en = "Column {col} has censored values (n = {n}; e.g. {examples}). They are not numbers, and Numora does not replace them by the limit, half of it or zero: resolve them at the source or declare them missing in step 2. Until then this column cannot be analysed."),
  val_decimal_comma_cells = c(es = "La columna {col} tiene números escritos con coma (n = {n}; p. ej. {examples}). Si la coma es el separador decimal, vuelve a leer el archivo eligiendo «,» como separador decimal o corrígelo en origen: Numora no cambia esos valores por su cuenta. Mientras tanto, esa columna no puede analizarse.",
      en = "Column {col} has numbers written with a comma (n = {n}; e.g. {examples}). If the comma is the decimal mark, read the file again choosing \",\" as decimal mark, or fix it at the source: Numora does not change those values on its own. Until then this column cannot be analysed."),
  val_text_cells_na = c(es = "La columna {col} tiene celdas que no son números (n = {n}; p. ej. {examples}): si la usas como respuesta, se leerán como valores ausentes.",
      en = "Column {col} has cells that are not numbers (n = {n}; e.g. {examples}): if it is used as a response, they will be read as missing values."),
  val_time_columns = c(es = "Estas columnas parecen tiempos, fechas u órdenes de muestreo: {cols}. Si las mismas unidades (botellas, reactores) se midieron en varios momentos, las filas no son unidades independientes: Numora compara un valor por unidad. En el paso 2 tendrás que indicar el identificador de unidad o declarar que cada fila es una unidad independiente.",
      en = "These columns look like times, dates or sampling orders: {cols}. If the same units (bottles, reactors) were measured at several times, the rows are not independent units: Numora compares one value per unit. In step 2 you will have to point to the unit identifier or declare that every row is an independent unit."),

  ## --- step 2: the response columns ----------------------------------------------
  vars_flag_censored = c(es = "censurados: {n}", en = "censored: {n}"),
  vars_flag_comma = c(es = "con coma decimal: {n}", en = "with decimal comma: {n}"),
  vars_flag_text = c(es = "no numéricos: {n}", en = "not numeric: {n}"),
  val_response_decimal_comma = c(es = "{col} tiene números escritos con coma (n = {n}; p. ej. {examples}). Su análisis queda bloqueado: vuelve a leer el archivo con «,» como separador decimal (paso 1) o corrígelo en origen.",
      en = "{col} has numbers written with a comma (n = {n}; e.g. {examples}). Its analysis is blocked: read the file again with \",\" as decimal mark (step 1) or fix it at the source."),
  val_response_censored = c(es = "{col} contiene valores censurados (n = {n}; p. ej. {examples}); resuélvelos en origen. Su análisis queda bloqueado: Numora no los convierte en números. Si decides tratarlos como ausentes, decláralo expresamente en el paso 2.",
      en = "{col} contains censored values (n = {n}; e.g. {examples}); resolve them at the source. Its analysis is blocked: Numora does not turn them into numbers. If you decide to treat them as missing, declare it explicitly in step 2."),
  val_response_censored_na = c(es = "{col}: has declarado ausentes (NA) sus valores censurados (n = {n}; p. ej. {examples}). Se excluyen del análisis sin sustituirlos; como están por debajo (o por encima) de un límite, las medias y las diferencias pueden quedar sesgadas. La decisión consta en el informe.",
      en = "{col}: you declared its censored values missing (NA) (n = {n}; e.g. {examples}). They are left out of the analysis without being replaced; since they lie below (or above) a limit, the means and the differences may be biased. The decision is recorded in the report."),
  val_response_text_na = c(es = "{col} tiene celdas que no son números (n = {n}; p. ej. {examples}): se tratarán como valores ausentes.",
      en = "{col} has cells that are not numbers (n = {n}; e.g. {examples}): they will be treated as missing values."),
  cens_title = c(es = "Valores censurados", en = "Censored values"),
  cens_explain = c(es = "Algunas respuestas elegidas contienen valores censurados («<0,5», «<LD», «n.d.»...). No son números: Numora nunca los sustituye por el límite, su mitad o cero, y bloquea el análisis de esas columnas. Lo correcto es resolverlos en origen (en BioTracker o en la hoja original). Si aun así quieres analizarlas, puedes declararlos ausentes: esas celdas se excluyen y, como suelen ser los valores más bajos, la media del grupo puede quedar sesgada al alza. El informe lo hará constar.",
      en = "Some chosen responses contain censored values (\"<0.5\", \"<LOD\", \"n.d.\"...). They are not numbers: Numora never replaces them by the limit, half of it or zero, and blocks the analysis of those columns. The right fix is at the source (in BioTracker or in the original sheet). If you still want to analyse them, you can declare them missing: those cells are left out and, since they are usually the lowest values, the group means may be biased upwards. The report will say so."),
  cens_declare = c(es = "Declarar ausentes (NA) los valores censurados de:",
      en = "Declare missing (NA) the censored values of:"),
  cens_declare_col = c(es = "{col} (n = {n})", en = "{col} (n = {n})"),

  ## --- step 2: the experimental unit when the rows are placed in time ------------
  unit_status_no_id_time = c(es = "No has indicado un identificador de unidad, y estas columnas sitúan las filas en el tiempo: {cols}. Nada indica si las filas de distintos momentos son unidades distintas o las mismas unidades muestreadas de nuevo (6 botellas muestreadas 5 veces parecen 30 botellas). Indica la columna que identifica cada unidad o, si de verdad cada fila es una unidad independiente, decláralo.",
      en = "No unit identifier was given, and these columns place the rows in time: {cols}. Nothing says whether rows taken at different times are different units or the same units sampled again (6 bottles sampled 5 times look like 30 bottles). Point to the column that identifies each unit or, if every row really is an independent unit, declare it."),
  unit_status_unique_time = c(es = "Cada identificador aparece una sola vez, pero estas columnas sitúan las filas en el tiempo: {cols}. Si el identificador es el de la muestra y no el de la unidad (botella, reactor), varias filas pueden proceder de la misma unidad. Indica la columna que identifica la unidad o declara que cada fila es una unidad independiente.",
      en = "Every identifier appears only once, but these columns place the rows in time: {cols}. If the identifier names the sample rather than the unit (bottle, reactor), several rows may come from the same unit. Point to the column that identifies the unit or declare that every row is an independent unit."),
  unit_status_nested_time = c(es = "{n} identificadores se repiten (hasta {max} filas cada uno), siempre dentro de la misma condición, y el tiempo cambia dentro de cada uno ({cols}): cada identificador es una serie temporal (p. ej. {ids}). Promediar la curva construiría un endpoint que nadie ha elegido, así que esa opción no se ofrece. Con 3 o más unidades por condición se pueden comparar las «Curvas» (nivel y tendencia); si no, construye el endpoint (valor final, máximo, velocidad, área...) en BioTracker o a mano y carga una fila por unidad.",
      en = "{n} identifiers repeat (up to {max} rows each), always within the same condition, and the time changes within each of them ({cols}): every identifier is a time course (e.g. {ids}). Averaging the curve would build an endpoint nobody chose, so that option is not offered. With 3 or more units per condition their «Curves» can be compared (level and trend); otherwise build the endpoint (final value, maximum, rate, area...) in BioTracker or by hand and load one row per unit."),
  unit_status_units_over_time = c(es = "Estas columnas sitúan las filas en el tiempo: {cols}. Además, {units} sigue a las mismas unidades a lo largo de él: cada etiqueta (p. ej. {ids}) aparece en varias filas, cada una en un momento distinto. Así se ve una unidad (botella, reactor) muestreada varias veces, no varias unidades, y no se puede declarar que cada fila sea independiente. Indica {units} como identificador de unidad.",
      en = "These columns place the rows in time: {cols}. Besides, {units} follows the same units through it: every label (e.g. {ids}) appears on several rows, each at a different time. That is what one unit (a bottle, a reactor) sampled several times looks like, not several units, and every row cannot be declared independent. Point to {units} as the unit identifier."),
  val_unit_units_over_time = c(es = "{units} sigue a las mismas unidades a lo largo del tiempo ({cols}): las filas no son unidades independientes. Indica {units} como identificador de unidad en el paso 2.",
      en = "{units} follows the same units through time ({cols}): the rows are not independent units. Point to {units} as the unit identifier in step 2."),
  unit_declare = c(es = "¿De dónde salen estas filas?",
      en = "Where do these rows come from?"),
  unit_class_rows_independent = c(es = "Cada fila es una unidad experimental independiente",
      en = "Every row is an independent experimental unit"),
  unit_class_rows_independent_sub = c(es = "Decláralo solo si cada fila procede de una botella, reactor o matraz distinto (por ejemplo, muestreo destructivo: una botella abierta en cada momento). Se analiza cada fila, la declaración consta en el informe y la confianza diagnóstica se rebaja.",
      en = "Declare it only if every row comes from a different bottle, reactor or flask (for example, destructive sampling: one bottle opened at each time). Every row is analysed, the declaration is recorded in the report and the diagnostic confidence is lowered."),
  val_unit_no_id_time = c(es = "Sin identificador de unidad, las filas están situadas en el tiempo ({cols}): no se puede suponer que sean unidades independientes. Indica el identificador de unidad en el paso 2 o declara que cada fila es una unidad independiente.",
      en = "Without a unit identifier, the rows are placed in time ({cols}): they cannot be assumed to be independent units. Point to the unit identifier in step 2 or declare that every row is an independent unit."),
  val_unit_unique_time = c(es = "Cada identificador aparece una vez, pero las filas están situadas en el tiempo ({cols}): no se puede suponer que sean unidades independientes. Indica en el paso 2 la columna que identifica la unidad o declara que cada fila es una unidad independiente.",
      en = "Every identifier appears once, but the rows are placed in time ({cols}): they cannot be assumed to be independent units. In step 2, point to the column that identifies the unit or declare that every row is an independent unit."),
  val_unit_rows_declared = c(es = "Has declarado que cada fila es una unidad experimental independiente, aunque las filas están situadas en el tiempo ({cols}). Se analiza cada fila; la declaración consta en el informe y la confianza diagnóstica se rebaja. Si las mismas unidades se midieron varias veces, los intervalos y los p-valores serán demasiado optimistas.",
      en = "You declared that every row is an independent experimental unit, although the rows are placed in time ({cols}). Every row is analysed; the declaration is recorded in the report and the diagnostic confidence is lowered. If the same units were measured several times, the intervals and p-values will be too optimistic."),
  rat_unit_rows_declared = c(es = "Cada fila se analizó como una unidad experimental independiente porque así lo declaró el usuario, aunque las filas están situadas en el tiempo ({cols}); la declaración rebaja la confianza.",
      en = "Every row was analysed as an independent experimental unit because the user declared so, although the rows are placed in time ({cols}); the declaration lowers the confidence grade."),
  meth_unit_rows_independent = c(es = "Cada fila se trató como una unidad experimental independiente por declaración expresa del usuario, pese a la presencia de columnas de tiempo, fecha u orden.",
      en = "Each row was treated as an independent experimental unit by explicit declaration of the user, despite the presence of time, date or order columns."),
  conf_rows_declared = c(es = "independencia declarada por el usuario: los datos contienen tiempos, fechas u órdenes que no permiten comprobarla",
      en = "independence declared by the user: the data hold times, dates or orders that do not allow it to be checked")
))

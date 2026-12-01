## ---------------------------------------------------------------------------
## i18n_bt_excel.R -- text of the "Excel for Numora" of BioTracker. (UTF-8)
##
## data_bt_excel.R and the data, variables and export steps. Loaded after
## i18n.R, which defines I18N.
## ---------------------------------------------------------------------------

I18N <- c(I18N, list(

  ## --- the origin card -------------------------------------------------------
  bx_origin = c(es = "Origen: Excel para Numora de BioTracker",
      en = "Source: BioTracker Excel for Numora"),
  bx_origin_lead = c(es = "De dónde vienen los datos (experimento, versión de BioTracker y huella SHA-256) y qué propone Numora para analizarlos.",
      en = "Where the data come from (experiment, BioTracker version and SHA-256 fingerprint) and what Numora proposes to analyse them."),
  bx_variables = c(es = "Parámetros del fichero (hoja «variables»)",
      en = "Parameters of the file (\"variables\" sheet)"),
  bx_tile_experiments = c(es = "Experimentos", en = "Experiments"),
  bx_tile_parameters = c(es = "Parámetros", en = "Parameters"),
  bx_include_blanks = c(es = "Incluir los blancos ({n} filas con Papel = Blanco)",
      en = "Include the blanks ({n} rows with Role = Blank)"),
  bx_include_blanks_sing = c(es = "Incluir los blancos ({n} fila con Papel = Blanco)",
      en = "Include the blanks ({n} row with Role = Blank)"),
  bx_proposal = c(es = "Numora propone en el paso 2: unidad experimental = {unit}; factor = {group}; tiempo = {time}. Puedes cambiarlo.",
      en = "Numora proposes in step 2: experimental unit = {unit}; factor = {group}; time = {time}. You can change it."),
  bx_none = c(es = "ninguno", en = "none"),

  ## --- the rows of the origin table -------------------------------------------
  bx_item_kind = c(es = "Origen", en = "Source"),
  bx_kind_xlsx = c(es = "Excel para Numora de BioTracker (.xlsx)",
      en = "BioTracker Excel for Numora (.xlsx)"),
  bx_kind_csv = c(es = "Excel para Numora de BioTracker, solo los datos (.csv)",
      en = "BioTracker Excel for Numora, data only (.csv)"),
  bx_item_file = c(es = "Fichero", en = "File"),
  bx_item_sha = c(es = "SHA-256 del experimento", en = "Experiment SHA-256"),
  bx_item_blanks = c(es = "Blancos", en = "Blanks"),
  bx_blanks_left = c(es = "{n} filas fuera del análisis", en = "{n} rows left out of the analysis"),
  bx_blanks_left_sing = c(es = "{n} fila fuera del análisis", en = "{n} row left out of the analysis"),
  bx_blanks_kept = c(es = "{n} filas incluidas", en = "{n} rows included"),
  bx_blanks_kept_sing = c(es = "{n} fila incluida", en = "{n} row included"),
  bx_item_seal = c(es = "Errores del cálculo en BioTracker", en = "Calculation errors in BioTracker"),
  bx_no_seal = c(es = "ninguno", en = "none"),

  ## --- the variables table ------------------------------------------------------
  bx_col_column = c(es = "Columna", en = "Column"),
  bx_col_label = c(es = "Etiqueta", en = "Label"),
  bx_col_group = c(es = "Grupo", en = "Group"),
  bx_col_description = c(es = "Descripción", en = "Description"),
  bx_col_states = c(es = "Estados de las celdas", en = "Cell states"),
  bx_state_censored = c(es = "{n} censurados (< LD)", en = "{n} censored (< LOD)"),
  bx_state_censored_sing = c(es = "{n} censurado (< LD)", en = "{n} censored (< LOD)"),
  bx_state_invalid = c(es = "{n} no válidos", en = "{n} invalid"),
  bx_state_invalid_sing = c(es = "{n} no válido", en = "{n} invalid"),

  ## --- the notes of the data step ---------------------------------------------
  bx_pseudorep = c(es = "Excel para Numora de BioTracker: cada fila es un muestreo (en un BMP, una botella). Los muestreos sucesivos de una misma unidad (reactor o botella) no son réplicas independientes: compara tratamientos con las unidades ({unit}) como réplicas, no los muestreos. Comparar las etapas de un solo reactor con estas filas da diferencias «significativas» con demasiada facilidad.",
      en = "BioTracker Excel for Numora: each row is a sampling (in a BMP, a bottle). Successive samplings of the same unit (reactor or bottle) are not independent replicates: compare treatments with the units ({unit}) as replicates, not the samplings. Comparing the stages of a single reactor with these rows gives \"significant\" differences far too easily."),
  bx_seal = c(es = "BioTracker marcó este cálculo con errores: «{seal}». Corrígelos en BioTracker y vuelve a exportar antes de usar estos números.",
      en = "BioTracker flagged this calculation with errors: \"{seal}\". Fix them in BioTracker and export again before using these numbers."),
  bx_combined_unit = c(es = "Varios experimentos usan los mismos códigos de {unit}: la columna «{col}» ({exp} + {unit}) identifica cada unidad experimental, para que dos reactores o botellas con el mismo nombre en experimentos distintos no cuenten como uno.",
      en = "Several experiments use the same {unit} codes: the column \"{col}\" ({exp} + {unit}) identifies each experimental unit, so that two reactors or bottles with the same name in different experiments do not count as one."),
  bx_blanks_out = c(es = "{n} filas de blancos ({role} = Blanco) quedan fuera del análisis, como en BioTracker. Para incluirlas, márcalo en la tarjeta de origen.",
      en = "{n} rows of blanks ({role} = Blank) are left out of the analysis, as in BioTracker. To include them, tick it in the source card."),
  bx_blanks_out_sing = c(es = "{n} fila de blanco ({role} = Blanco) queda fuera del análisis, como en BioTracker. Para incluirla, márcalo en la tarjeta de origen.",
      en = "{n} row of a blank ({role} = Blank) is left out of the analysis, as in BioTracker. To include it, tick it in the source card."),
  bx_blanks_in = c(es = "Los blancos están incluidos ({n} filas con {role} = Blanco): un blanco no es un tratamiento; déjalo fuera de la comparación o exclúyelo en el paso 3.",
      en = "The blanks are included ({n} rows with {role} = Blank): a blank is not a treatment; keep it out of the comparison or exclude it in step 3."),
  bx_blanks_in_sing = c(es = "El blanco está incluido ({n} fila con {role} = Blanco): un blanco no es un tratamiento; déjalo fuera de la comparación o exclúyelo en el paso 3.",
      en = "The blank is included ({n} row with {role} = Blank): a blank is not a treatment; keep it out of the comparison or exclude it in step 3."),
  bx_censored = c(es = "{col}: {n} valores censurados según su columna «· estado». Venían vacíos y se marcan como «{cell}» para que Numora los trate como censurados (paso 2), no como datos que faltan.",
      en = "{col}: {n} values censored according to its \"· state\" column. They came empty and are marked \"{cell}\" so that Numora treats them as censored (step 2), not as missing data."),
  bx_censored_sing = c(es = "{col}: {n} valor censurado según su columna «· estado». Venía vacío y se marca como «{cell}» para que Numora lo trate como censurado (paso 2), no como un dato que falta.",
      en = "{col}: {n} value censored according to its \"· state\" column. It came empty and is marked \"{cell}\" so that Numora treats it as censored (step 2), not as missing data."),
  bx_invalid = c(es = "{col}: {n} valores no válidos según BioTracker; vienen vacíos y quedan fuera del análisis.",
      en = "{col}: {n} values invalid according to BioTracker; they come empty and stay out of the analysis."),
  bx_invalid_sing = c(es = "{col}: {n} valor no válido según BioTracker; viene vacío y queda fuera del análisis.",
      en = "{col}: {n} value invalid according to BioTracker; it comes empty and stays out of the analysis."),
  bx_states = c(es = "{col}: otros estados de BioTracker (el número se conserva): {states}.",
      en = "{col}: other BioTracker states (the number is kept): {states}."),
  bx_single_unit = c(es = "Solo hay una unidad ({unit}) por condición: no hay réplicas que comparar. Los muestreos o las etapas de un reactor no son réplicas independientes; para comparar condiciones hacen falta varias unidades (varios reactores o botellas) por condición. Con un solo reactor, sus etapas se pueden describir con «Un solo reactor: describir sus etapas» (paso 2): el resultado solo vale para ese reactor.",
      en = "There is only one unit ({unit}) per condition: there are no replicates to compare. The samplings or the stages of a reactor are not independent replicates; comparing conditions needs several units (several reactors or bottles) per condition. With one reactor, its stages can be described with «One reactor: describe its stages» (step 2): the result holds for that reactor only."),

  ## --- step 2 -------------------------------------------------------------------
  bx_reduce_hint = c(es = "Cada unidad ({unit}) tiene varios muestreos. Para comparar con las unidades como réplicas, reduce cada una a un valor: en «3 · Depuración», el filtro de estabilidad «Marcas de BioTracker» (o «Tramos estables») como «Valor de cada unidad» deja la media de su estado estacionario; «Últimas observaciones» con 1 observación deja su último muestreo.",
      en = "Each unit ({unit}) has several samplings. To compare with the units as replicates, reduce each one to one value: in \"3 · Cleaning\", the stability filter \"BioTracker marks\" (or \"Steady periods\") as \"Value of each unit\" leaves the mean of its steady state; \"Last observations\" with 1 observation leaves its last sampling."),

  ## --- labels shared with the provenance record (provenance.R) ---------------
  mf_tile_units = c(es = "Unidades", en = "Units"),
  mf_item_experiment = c(es = "Experimento", en = "Experiment"),
  mf_item_created = c(es = "Fecha de exportación", en = "Exported on"),
  mf_item_biotracker = c(es = "Versión de BioTracker", en = "BioTracker version"),
  mf_item_unit = c(es = "Unidad experimental", en = "Experimental unit"),
  mf_item_n_units = c(es = "Unidades experimentales", en = "Experimental units"),
  mf_calc = c(es = "cálculo", en = "calculation"),
  mf_col_unit = c(es = "Unidad", en = "Unit"),
  prov_analysis_id = c(es = "ID del análisis", en = "Analysis ID")
))

## ---------------------------------------------------------------------------
## i18n_diseno.R -- texts of the design fixes. (UTF-8)
##
## The experimental unit counted by units and never by rows (stats_design.R),
## the second factor analysed with the two-way model by default instead of
## pooled (pipeline.R, mod_analysis.R), the positive control that validates an
## assay and is not proposed as the reference level (stats_control.R) and
## the order of the analysis panel (mod_analysis.R).
## Loaded after i18n.R, which defines the dictionary this file extends. The
## texts of i18n.R that described the previous behaviour were rewritten there.
## ---------------------------------------------------------------------------

I18N <- c(I18N, list(

  ## --- the experimental unit (stats_design.R, mod_variables.R) ---------------
  val_unit_time_course = c(es = "{n} identificadores se repiten (hasta {max} filas cada uno; p. ej. {ids}) y el tiempo cambia dentro de cada uno ({cols}): cada identificador es la serie temporal de una sola unidad. Sus filas no son unidades independientes y ninguna clasificación lo cambia: contarlas como unidades multiplicaría la N (pseudorreplicación), y promediarlas construiría un endpoint que nadie ha elegido. Elige abajo «Curvas» para comparar las curvas de las condiciones con un modelo mixto (al menos 3 unidades por condición), o construye un valor por unidad (valor final, máximo, velocidad, área bajo la curva…) en BioTracker o a mano y analiza esa tabla.",
      en = "{n} identifiers repeat (up to {max} rows each; e.g. {ids}) and the time changes within each of them ({cols}): every identifier is the time course of a single unit. Its rows are not independent units and no classification changes that: counting them as units would multiply the N (pseudoreplication), and averaging them would build an endpoint nobody chose. Choose «Curves» below to compare the curves of the conditions with a mixed model (at least 3 units per condition), or build one value per unit (final value, maximum, rate, area under the curve…) in BioTracker or by hand and analyse that table."),
  val_unit_override_repeats = c(es = "Has declarado que el identificador solo es una etiqueta que se repite en cada condición, pero {n} combinaciones de identificador y condición tienen varias filas (hasta {max}; p. ej. {ids}). Esas filas son la misma unidad, no unidades distintas: contarlas por separado multiplicaría la N (pseudorreplicación). Si son lecturas de una misma unidad (réplicas técnicas) y la numeración vuelve a empezar en cada tratamiento (Botella 1 a 3 en A y otras Botella 1 a 3 en B), dale a cada unidad su propia etiqueta en el fichero (A1, A2, A3, B1…) y vuelve a cargarlo: Numora promediará entonces las lecturas de cada una. Si son muestreos en el tiempo, construye un valor por unidad (valor final, máximo, velocidad, área…) con «Valor de cada unidad» en el paso 3 o en BioTracker; si cada fila es de verdad una unidad distinta, elige como identificador la columna que las distingue.",
      en = "You declared that the identifier is only a label reused in every condition, but {n} identifier-condition combinations have several rows (up to {max}; e.g. {ids}). Those rows are the same unit, not different units: counting them separately would multiply the N (pseudoreplication). If they are readings of one unit (technical replicates) and the numbering starts again in every treatment (Bottle 1 to 3 in A and other Bottles 1 to 3 in B), give every unit its own label in the file (A1, A2, A3, B1…) and load it again: Numora then averages the readings of each one. If they are samplings over time, build one value per unit (final value, maximum, rate, area…) with «Value of each unit» in step 3 or in BioTracker; if every row really is a different unit, choose as identifier the column that tells them apart."),
  unit_nested_not_id = c(es = "Las filas que comparten identificador dentro de una condición nunca se cuentan como unidades distintas: la N es el número de identificadores. Si en realidad cada fila es una unidad independiente, esta columna no identifica la unidad experimental: elige otra, o ninguna.",
      en = "Rows sharing an identifier within one condition are never counted as different units: the N is the number of identifiers. If every row really is an independent unit, this column does not identify the experimental unit: choose another one, or none."),

  ## --- rows without an identifier (stats_design.R, mod_variables.R) ----------
  val_unit_missing_id = c(es = "{n} filas no tienen identificador (filas {rows}) y se dejan fuera del análisis: no se pueden asignar a ninguna unidad, y contarlas como unidades inflaría la N. Si vienen de celdas combinadas en Excel (el identificador solo en la primera fila de cada unidad), marca «Rellenar hacia abajo el identificador» en la tarjeta de la unidad experimental; si no, escribe el identificador que falta en el fichero.",
      en = "{n} rows have no identifier (rows {rows}) and are left out of the analysis: they cannot be assigned to any unit, and counting them as units would inflate the N. If they come from merged cells in Excel (the identifier only in the first row of each unit), tick “Fill the identifier down” in the experimental-unit card; otherwise, write the missing identifier in the file."),
  val_unit_missing_id_sing = c(es = "{n} fila no tiene identificador (fila {rows}) y se deja fuera del análisis: no se puede asignar a ninguna unidad, y contarla como unidad inflaría la N. Si viene de celdas combinadas en Excel (el identificador solo en la primera fila de cada unidad), marca «Rellenar hacia abajo el identificador» en la tarjeta de la unidad experimental; si no, escribe el identificador que falta en el fichero.",
      en = "{n} row has no identifier (row {rows}) and is left out of the analysis: it cannot be assigned to any unit, and counting it as a unit would inflate the N. If it comes from merged cells in Excel (the identifier only in the first row of each unit), tick “Fill the identifier down” in the experimental-unit card; otherwise, write the missing identifier in the file."),
  val_unit_id_filled = c(es = "{n} filas sin identificador recibieron el de la fila de encima de su misma condición («Rellenar hacia abajo el identificador»): son filas de esa unidad, no unidades nuevas. Queda anotado en el informe.",
      en = "{n} rows without an identifier took the one of the row above in their condition (“Fill the identifier down”): they are rows of that unit, not new units. This is recorded in the report."),
  val_unit_id_filled_sing = c(es = "{n} fila sin identificador recibió el de la fila de encima de su misma condición («Rellenar hacia abajo el identificador»): es una fila de esa unidad, no una unidad nueva. Queda anotado en el informe.",
      en = "{n} row without an identifier took the one of the row above in its condition (“Fill the identifier down”): it is a row of that unit, not a new unit. This is recorded in the report."),
  val_unit_all_missing_id = c(es = "Ninguna de las {n} filas tiene identificador en la columna elegida: no queda nada que analizar. Elige otra columna como identificador, o ninguna.",
      en = "None of the {n} rows has an identifier in the chosen column: nothing is left to analyse. Choose another column as identifier, or none."),
  unit_fill_down = c(es = "Rellenar hacia abajo el identificador (celdas combinadas)",
      en = "Fill the identifier down (merged cells)"),
  unit_fill_down_sub = c(es = "Cada fila sin identificador toma el de la fila de encima si es de la misma condición, como si la celda estuviera combinada. Úsalo solo si en tu hoja es así; queda anotado en el informe.",
      en = "Every row without an identifier takes the one of the row above when it is in the same condition, as if the cell were merged. Use it only if that is how your sheet is; it is recorded in the report."),
  meth_unit_id_filled = c(es = "{n} filas sin identificador (celdas combinadas) recibieron, a petición del usuario, el identificador de la fila anterior de su misma condición.",
      en = "{n} rows without an identifier (merged cells) took, at the user's request, the identifier of the previous row in their condition."),
  meth_unit_id_filled_sing = c(es = "{n} fila sin identificador (celda combinada) recibió, a petición del usuario, el identificador de la fila anterior de su misma condición.",
      en = "{n} row without an identifier (a merged cell) took, at the user's request, the identifier of the previous row in its condition."),
  meth_unit_missing_id = c(es = "{n} filas sin identificador de unidad se excluyeron del análisis.",
      en = "{n} rows without a unit identifier were excluded from the analysis."),
  meth_unit_missing_id_sing = c(es = "{n} fila sin identificador de unidad se excluyó del análisis.",
      en = "{n} row without a unit identifier was excluded from the analysis."),

  ## --- the second factor (pipeline.R, mod_analysis.R) -------------------------
  val_oneway_pools_factor2 = c(es = "La comparación de grupos compara los niveles de {g} juntando los de {f2}: cada grupo mezcla todos los niveles de {f2}. Si {f2} influye en la respuesta, su efecto se confunde con el de {g} o se suma al error. El análisis factorial de dos vías estima el efecto de {g} ajustado por {f2}, y su interacción.",
      en = "The group comparison compares the levels of {g} pooling those of {f2}: every group mixes all the levels of {f2}. If {f2} affects the response, its effect is confounded with that of {g} or added to the error. The two-way factorial analysis estimates the effect of {g} adjusted for {f2}, and their interaction."),
  val_oneway_pools_factor2_forced = c(es = "Con estos datos no se puede ajustar el análisis factorial de dos vías (el motivo se indica en las notas), así que la comparación de grupos compara los niveles de {g} juntando los de {f2}. Si {f2} influye en la respuesta, su efecto se confunde con el de {g} o se suma al error: lee el resultado con esa limitación, o quita {f2} si no forma parte de la pregunta.",
      en = "The two-way factorial analysis cannot be fitted to these data (the reason is given in the notes), so the group comparison compares the levels of {g} pooling those of {f2}. If {f2} affects the response, its effect is confounded with that of {g} or added to the error: read the result with that limitation, or remove {f2} if it is not part of the question."),
  an_twoway_default = c(es = "Hay un segundo factor ({f2}): por defecto se ejecuta el análisis factorial de dos vías, que estima el efecto de {g} ajustado por {f2} y su interacción. La comparación de grupos de un factor juntaría los niveles de {f2}; sigue disponible en «Análisis a ejecutar».",
      en = "There is a second factor ({f2}): by default the two-way factorial analysis is run, which estimates the effect of {g} adjusted for {f2} and their interaction. The one-factor group comparison would pool the levels of {f2}; it is still available under “Analyses to run”."),

  ## --- the analysis panel (mod_analysis.R) ------------------------------------
  an_advanced = c(es = "Opciones avanzadas", en = "Advanced options"),
  an_modules_line = c(es = "Se ejecutará: {mods}.", en = "Will run: {mods}."),

  ## --- the positive control (stats_control.R) ---------------------------------
  an_reference_positive = c(es = "{levels}: control positivo. Valida el ensayo: no se propone como referencia y, como control de validación, queda fuera de las comparaciones (se resume aparte). Elígelo como referencia solo si tu pregunta es frente a él.",
      en = "{levels}: positive control. It validates the assay: it is not proposed as the reference and, as a validation control, it is left out of the comparisons (it is summarised apart). Choose it as the reference only if your question is against it.")
))

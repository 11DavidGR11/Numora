## ---------------------------------------------------------------------------
## i18n_decisiones.R -- texts of Numora 1.2.1: the decisions taken on the
## points the independent audit of 04-10-2026 left open (the IDs NA-, NB- and
## NC- of each entry are those of the audit of 04-10-2026).
## (UTF-8)
##
## Loaded after i18n.R, which defines the dictionary this file extends.
## ---------------------------------------------------------------------------

## --- the pairs of the responses of a family, corrected across them (NA-3) ---------
## Means: each response at α/m with its own method (as in 1.2.0). Trimmed means
## and ranks: Holm over every pair of every response of the family.
I18N <- c(I18N, list(
  ph_family_alpha_m = c(es = "α/{m} (Bonferroni entre {m} respuestas)",
      en = "α/{m} (Bonferroni across {m} responses)"),
  ph_family_pool = c(es = "{method} sobre {n} pares de {m} respuestas",
      en = "{method} over {n} pairs of {m} responses"),
  note_pairs_family_mean = c(es = "Con {m} respuestas en su familia, esta respuesta se compara a α/{m}: los p ajustados de sus pares están multiplicados por {m} y sus intervalos son del {conf} %, de modo que el error de familia queda controlado sobre los pares de todas las respuestas.",
      en = "With {m} responses in its family, this response is compared at α/{m}: the adjusted p-values of its pairs are multiplied by {m} and their intervals are at {conf} %, so that the familywise error is controlled over the pairs of every response."),
  meth_pairs_family_mean = c(es = "En las familias de varias respuestas corregidas con Holm o Bonferroni, los pares de cada respuesta se compararon además a α/m (Bonferroni entre las m respuestas de la familia: p ajustados multiplicados por m e intervalos al nivel 1 − α/m), de modo que el error de familia queda controlado sobre todos los pares; se mantuvo el procedimiento de Games-Howell dentro de cada respuesta porque, al aprovechar la correlación entre sus pares, es más potente que Holm sobre todos los pares con la t de Welch.",
      en = "In the families of several responses corrected with Holm or Bonferroni, the pairs of each response were also compared at α/m (Bonferroni over the m responses of the family: adjusted p-values multiplied by m and intervals at level 1 − α/m), so that the familywise error is controlled over every pair; the Games-Howell procedure was kept within each response because, using the correlation among its pairs, it is more powerful than Holm over every pair with Welch's t."),
  meth_control_family_mean = c(es = "En las familias de varias respuestas corregidas con Holm o Bonferroni, las comparaciones frente al control de cada respuesta se hicieron además a α/m (Bonferroni entre las m respuestas: p ajustados multiplicados por m e intervalos, también los del cambio porcentual, al nivel de Bonferroni dividido además entre m; la equivalencia, también a α/m).",
      en = "In the families of several responses corrected with Holm or Bonferroni, the comparisons of each response with the control were also made at α/m (Bonferroni over the m responses: adjusted p-values multiplied by m and intervals, also those of the percentage change, at the Bonferroni level further divided by m; the equivalence, also at α/m)."),
  meth_pairwise_always_pool = c(es = "Las diferencias por pares se estimaron siempre, sin depender de la prueba global.",
      en = "Pairwise differences were always estimated, regardless of the global test."),
  meth_pairwise_omnibus_pool = c(es = "Las diferencias por pares se estimaron solo cuando la prueba global fue significativa.",
      en = "Pairwise differences were estimated only when the global test was significant."),
  meth_pool_trimmed = c(es = "cada par con la prueba de Yuen sobre medias recortadas al 20 %",
      en = "each pair with Yuen's test on 20% trimmed means"),
  meth_pool_rank = c(es = "cada par con la prueba de Mann-Whitney y el desplazamiento de Hodges-Lehmann",
      en = "each pair with the Mann-Whitney test and the Hodges-Lehmann shift"),
  src_pairs_family = c(es = "Pares de todas las respuestas de una familia corregidos juntos (Holm sobre todos los pares; intervalos de Bonferroni, sin intervalos compatibles propios de Holm)",
      en = "Pairs of every response of a family corrected together (Holm over every pair; Bonferroni intervals, as Holm has no compatible intervals of its own)")
))

## --- Gompertz: the units that do not produce (NB-6) -------------------------------
I18N <- c(I18N, list(
  t2_gz_zero_pct = c(es = "Umbral de «no produce» (% del grupo que más produce)",
      en = "Threshold of «does not produce» (% of the group that produces most)"),
  t2_gz_zero_pct_help = c(es = "Una unidad no produce si su valor final (el del último muestreo) es menor que este porcentaje de la media del valor final del grupo que más produce; por defecto, el 5 %. Esa unidad entra en la comparación de P con P = 0 (no produjo nada), y queda fuera de las de Rm y λ, que no existen sin curva. Con 0 no se aplica: una unidad sin curva deja su grupo sin comparar.",
      en = "A unit does not produce if its final value (that of the last sampling) is below this percentage of the mean final value of the group that produces most; 5 % by default. That unit enters the comparison of P with P = 0 (it produced nothing), and is left out of those of Rm and λ, which do not exist without a curve. With 0 it does not apply: a unit without a curve leaves its group uncompared."),
  t2_status_no_production = c(es = "No produce (P = 0)", en = "Does not produce (P = 0)"),
  t2_gz_n_zero = c(es = "{n} no producen", en = "{n} do not produce"),
  t2_gz_n_zero_sing = c(es = "1 no produce", en = "1 does not produce"),
  t2_gz_interp_zero = c(es = "{n} unidades no producen: en P cuentan con P = 0, y Rm y λ se comparan sin ellas, porque no existen sin curva (ver Avisos).",
      en = "{n} units do not produce: in P they count as P = 0, and Rm and λ are compared without them, as they do not exist without a curve (see Warnings)."),
  t2_gz_interp_zero_sing = c(es = "1 unidad no produce: en P cuenta con P = 0, y Rm y λ se comparan sin ella, porque no existen sin curva (ver Avisos).",
      en = "1 unit does not produce: in P it counts as P = 0, and Rm and λ are compared without it, as they do not exist without a curve (see Warnings)."),
  t2_gz_zero_in_p = c(es = "con {n} unidades que no producen como P = 0", en = "with {n} units that do not produce as P = 0"),
  t2_gz_zero_in_p_sing = c(es = "con 1 unidad que no produce como P = 0", en = "with 1 unit that does not produce as P = 0"),
  t2_gz_zero_out = c(es = "sin {n} unidades que no producen", en = "without {n} units that do not produce"),
  t2_gz_zero_out_sing = c(es = "sin 1 unidad que no produce", en = "without 1 unit that does not produce"),
  t2_gz_zero_as0 = c(es = "{n} como P = 0", en = "{n} as P = 0"),
  t2_gz_zero_left = c(es = "{n} fuera", en = "{n} left out"),
  t2_tbl_zero = c(es = "No producen", en = "Do not produce"),
  t2_tbl_final = c(es = "Valor final", en = "Final value"),
  t2_gz_plot_caption_zero = c(es = "Puntos y líneas finas: cada unidad. Línea gruesa: la curva con los parámetros medios de la condición (P cuenta con 0 las unidades que no producen; Rm y λ, solo las que tienen curva).",
      en = "Points and thin lines: each unit. Thick line: the curve with the mean parameters of the condition (P counts the units that do not produce as 0; Rm and λ, only those with a curve)."),
  t2_meth_gz_zero = c(es = "Una unidad se consideró sin producción si su valor final era menor que el {pct} % de la media del valor final del grupo que más produjo: entró en la comparación de P con P = 0 y quedó fuera de las de Rm y λ, que no existen sin curva ({n} unidades por debajo del umbral).",
      en = "A unit was considered not to produce if its final value was below {pct} % of the mean final value of the group that produced most: it entered the comparison of P with P = 0 and was left out of those of Rm and λ, which do not exist without a curve ({n} units below the threshold)."),
  t2_meth_gz_zero_sing = c(es = "Una unidad se consideró sin producción si su valor final era menor que el {pct} % de la media del valor final del grupo que más produjo: entró en la comparación de P con P = 0 y quedó fuera de las de Rm y λ, que no existen sin curva (1 unidad por debajo del umbral).",
      en = "A unit was considered not to produce if its final value was below {pct} % of the mean final value of the group that produced most: it entered the comparison of P with P = 0 and was left out of those of Rm and λ, which do not exist without a curve (1 unit below the threshold)."),
  t2_meth_gz_zero_off = c(es = "No se aplicó ningún umbral de «sin producción»: las comparaciones con un grupo que perdió alguna unidad sin curva no se probaron.",
      en = "No threshold of «no production» was applied: the comparisons with a group that lost some unit without a curve were not tested."),
  val_gz_no_production = c(es = "{var}: {n} unidades no producen ({ids}): su valor final es menor que el {pct} % de la media del grupo que más produce ({group}), es decir, {thr}. En la comparación de P cuentan con P = 0; Rm y λ no existen sin curva, así que esas comparaciones se hacen sin ellas. El umbral se cambia en «4 · Análisis».",
      en = "{var}: {n} units do not produce ({ids}): their final value is below {pct} % of the mean of the group that produces most ({group}), that is, {thr}. In the comparison of P they count as P = 0; Rm and λ do not exist without a curve, so those comparisons are made without them. The threshold is changed in «4 · Analysis»."),
  val_gz_no_production_sing = c(es = "{var}: 1 unidad no produce ({ids}): su valor final es menor que el {pct} % de la media del grupo que más produce ({group}), es decir, {thr}. En la comparación de P cuenta con P = 0; Rm y λ no existen sin curva, así que esas comparaciones se hacen sin ella. El umbral se cambia en «4 · Análisis».",
      en = "{var}: 1 unit does not produce ({ids}): its final value is below {pct} % of the mean of the group that produces most ({group}), that is, {thr}. In the comparison of P it counts as P = 0; Rm and λ do not exist without a curve, so those comparisons are made without it. The threshold is changed in «4 · Analysis».")
))

## --- trimmed means with five units or fewer (NA-9) ---------------------------------
I18N <- c(I18N, list(
  note_trim_few = c(es = "Con n = {n} en el grupo más pequeño, cada media recortada al 20 % se apoya en {h} valores: el p y el intervalo de Yuen (y de la ANOVA de medias recortadas) son aproximados con tan pocas réplicas; léelos con margen, sobre todo cerca de α.",
      en = "With n = {n} in the smallest group, each 20% trimmed mean rests on {h} values: the p and the interval of Yuen (and of the trimmed-means ANOVA) are approximate with so few replicates; read them with some margin, above all near α."),
  meth_trim_few = c(es = "Con {n} unidades o menos en el grupo más pequeño, las pruebas sobre medias recortadas al 20 % (Yuen y la ANOVA de medias recortadas) son aproximadas con pocas réplicas, porque cada media recortada se apoya en muy pocos valores.",
      en = "With {n} units or fewer in the smallest group, the tests on 20% trimmed means (Yuen and the trimmed-means ANOVA) are approximate with few replicates, as each trimmed mean rests on very few values.")
))

## --- rows without a condition from merged cells: fill down (NB-13) ----------------
I18N <- c(I18N, list(
  vars_fill_down = c(es = "Rellenar hacia abajo ({n} filas)", en = "Fill down ({n} rows)"),
  vars_fill_down_sing = c(es = "Rellenar hacia abajo (1 fila)", en = "Fill down (1 row)"),
  vars_fill_down_help = c(es = "Copia en cada celda vacía de «{col}» el valor de la fila de arriba, como si las celdas combinadas de Excel se hubieran repetido en cada fila: rellenará {n} filas (las filas vacías de lado a lado se dejan como están). Comprueba antes que es lo que quieres: cada cambio queda en el registro y se puede deshacer, celda a celda, en «1 · Datos».",
      en = "Copies into every empty cell of «{col}» the value of the row above, as if the merged cells of Excel had been repeated on every row: it will fill {n} rows (rows empty from end to end are left as they are). Check first that this is what you want: every change goes into the log and can be undone, cell by cell, in «1 · Data»."),
  vars_fill_down_help_sing = c(es = "Copia en la celda vacía de «{col}» el valor de la fila de arriba, como si las celdas combinadas de Excel se hubieran repetido en cada fila: rellenará 1 fila (las filas vacías de lado a lado se dejan como están). Comprueba antes que es lo que quieres: el cambio queda en el registro y se puede deshacer en «1 · Datos».",
      en = "Copies into the empty cell of «{col}» the value of the row above, as if the merged cells of Excel had been repeated on every row: it will fill 1 row (rows empty from end to end are left as they are). Check first that this is what you want: the change goes into the log and can be undone in «1 · Data»."),
  ed_fill_reason = c(es = "Condición rellenada hacia abajo (celdas combinadas)",
      en = "Condition filled down (merged cells)"),
  ed_fill_done = c(es = "{n} filas de «{col}» rellenadas hacia abajo.", en = "{n} rows of «{col}» filled down."),
  ed_fill_done_sing = c(es = "1 fila de «{col}» rellenada hacia abajo.", en = "1 row of «{col}» filled down.")
))

## --- the risk ratio with no event in a condition (NB-11) ---------------------------
I18N <- c(I18N, list(
  t2_rr_short = c(es = "razón de riesgos", en = "risk ratio"),
  val_cat_rr_open = c(es = "En {pairs}, una condición no tiene ningún evento: la razón de riesgos es ∞ (o 0, si es la otra condición la que no tiene) y su intervalo solo tiene una cota finita, la que se da. La diferencia de proporciones, con su intervalo de Newcombe, mide el mismo contraste con un intervalo cerrado: léela junto a la razón.",
      en = "In {pairs}, one condition has no event: the risk ratio is ∞ (or 0, when it is the other condition that has none) and its interval has a single finite bound, the one given. The difference of proportions, with its Newcombe interval, measures the same contrast with a closed interval: read it next to the ratio.")
))

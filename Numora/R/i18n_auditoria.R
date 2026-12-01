## ---------------------------------------------------------------------------
## i18n_auditoria.R -- texts of the fixes of Numora 1.2.0, after the
## independent audit of 04-10-2026 (the IDs NA-, NB- and NC- of each entry are
## those of the audit of 04-10-2026). (UTF-8)
##
## Loaded after i18n.R, which defines the dictionary this file extends.
## ---------------------------------------------------------------------------

## --- labels and numbers of the data (NA-7, NB-2, NB-3, NB-13) -----------------
I18N <- c(I18N, list(
  val_label_variants = c(es = "La columna {col} tiene etiquetas que parecen la misma condición escrita de otra forma: {sets}. Cada forma cuenta como un grupo distinto. Si son la misma condición, únelas (en el archivo o con «Unir las etiquetas casi iguales» del paso 1).",
      en = "Column {col} has labels that look like the same condition written in another way: {sets}. Each form counts as a separate group. If they are the same condition, merge them (in the file, or with «Merge the near-identical labels» in step 1)."),
  val_group_missing_rows = c(es = "{n} filas tienen valores pero no condición en {col} y quedan fuera del análisis. Suele pasar con celdas combinadas de Excel: rellena la condición en cada fila.",
      en = "{n} rows have values but no condition in {col} and are left out of the analysis. It usually comes from merged cells in Excel: fill in the condition on every row."),
  val_group_missing_rows_sing = c(es = "1 fila tiene valores pero no condición en {col} y queda fuera del análisis. Suele pasar con celdas combinadas de Excel: rellena la condición en cada fila.",
      en = "1 row has values but no condition in {col} and is left out of the analysis. It usually comes from merged cells in Excel: fill in the condition on every row."),
  ed_merge = c(es = "Unir las etiquetas casi iguales", en = "Merge the near-identical labels"),
  ed_merge_help = c(es = "Cada celda toma la forma más frecuente de su etiqueta («control» pasa a «Control»); cada cambio queda en el registro.",
      en = "Each cell takes the most frequent form of its label («control» becomes «Control»); every change goes into the log."),
  ed_merge_reason = c(es = "Etiquetas casi iguales unidas", en = "Near-identical labels merged"),
  ed_merge_done = c(es = "{n} celdas cambiadas para unir las etiquetas casi iguales.",
      en = "{n} cells changed to merge the near-identical labels."),
  ed_merge_done_sing = c(es = "1 celda cambiada para unir las etiquetas casi iguales.",
      en = "1 cell changed to merge the near-identical labels."),
  dat_thousands_read = c(es = "En {col}, {n} celdas llevaban punto de miles (p. ej. {examples}) y se han leído sin él, como las escribe Excel en español: «1.234» es 1234. Si el punto era el separador decimal, vuelve a leer el archivo con «.» como separador decimal.",
      en = "In {col}, {n} cells had a thousands point (e.g. {examples}) and have been read without it, as Excel in Spanish writes them: «1.234» is 1234. If the point was the decimal mark, read the file again with «.» as decimal mark."),
  dat_thousands_read_sing = c(es = "En {col}, 1 celda llevaba punto de miles ({examples}) y se ha leído sin él, como las escribe Excel en español: «1.234» es 1234. Si el punto era el separador decimal, vuelve a leer el archivo con «.» como separador decimal.",
      en = "In {col}, 1 cell had a thousands point ({examples}) and has been read without it, as Excel in Spanish writes it: «1.234» is 1234. If the point was the decimal mark, read the file again with «.» as decimal mark.")
))

## --- letters of the groups (NA-2, NA-6) -----------------------------------------
I18N <- c(I18N, list(
  note_letters_na_missing_p = c(es = "Sin letras de agrupación: algún par no tiene p-valor (por ejemplo, un grupo sin variación, o dos grupos de solo dos unidades, con los que Games-Howell no está definido). Las comparaciones por pares de la tabla dicen lo que se pudo comparar.",
      en = "No grouping letters: some pair has no p-value (for example, a group without variation, or two groups of only two units, for which Games-Howell is not defined). The pairwise table says what could be compared."),
  note_letters_na_failed = c(es = "Sin letras de agrupación: no se pudieron construir con estas comparaciones. Las comparaciones por pares de la tabla siguen siendo válidas.",
      en = "No grouping letters: they could not be built from these comparisons. The pairwise table is still valid.")
))

## --- the pairs in the family of responses (NA-3, NA-17) ---------------------------
I18N <- c(I18N, list(
  note_pairs_family = c(es = "Con {m} respuestas en su familia, los pares de esta respuesta se corrigen junto con los de las demás: {method} sobre los {n} pares de las {m} respuestas, cada uno con su propia prueba. El error de familia queda controlado sobre todos ellos. Los intervalos son de Bonferroni, del {conf} % (1 − α/{n}): un intervalo sin el cero implica un p ajustado menor que α, pero un p ajustado menor que α puede venir con el cero dentro del intervalo.",
      en = "With {m} responses in its family, the pairs of this response are corrected together with those of the others: {method} over the {n} pairs of the {m} responses, each with its own test. The familywise error is controlled over all of them. The intervals are Bonferroni ones, at {conf} % (1 − α/{n}): an interval without zero implies an adjusted p below α, but an adjusted p below α may come with zero inside the interval."),
  meth_pairs_family = c(es = "En las familias de varias respuestas corregidas con {method}, los pares de todas sus respuestas se corrigieron juntos: {tests}, con la corrección de {method} sobre todos los pares de todas las respuestas de la familia (Holm, paso a paso, controla el error de familia en sentido fuerte y nunca es menos potente que Bonferroni). Los intervalos de cada par y de su tamaño del efecto son de Bonferroni, al nivel 1 − α/M, con M el número de pares de la familia: Holm no tiene intervalos compatibles propios (Strassburger y Bretz, 2008), así que un p ajustado menor que α puede venir con el cero dentro del intervalo, nunca al revés.",
      en = "In the families of several responses corrected with {method}, the pairs of all their responses were corrected together: {tests}, with the {method} correction over every pair of every response of the family (Holm, step by step, controls the familywise error in the strong sense and is never less powerful than Bonferroni). The intervals of each pair and of its effect size are Bonferroni ones, at level 1 − α/M, with M the number of pairs of the family: Holm has no compatible intervals of its own (Strassburger & Bretz, 2008), so an adjusted p below α may come with zero inside the interval, never the other way round."),
  meth_pairs_within = c(es = "En las familias de varias respuestas corregidas con Benjamini-Hochberg o sin corrección, los pares se corrigieron solo dentro de cada respuesta.",
      en = "In the families of several responses corrected with Benjamini-Hochberg or without correction, the pairs were corrected within each response only.")
))

## --- the Excel for Numora of BioTracker (NB-4 / BB-6, NC-9) -----------------------
I18N <- c(I18N, list(
  bx_no_states = c(es = "Este Excel para Numora se exportó sin las columnas «· estado» (lo dicen sus notas). Un valor < LD llega como celda vacía y Numora solo puede tratarlo como dato que falta, no como censurado; los valores imputados o extrapolados llegan sin marca. Celdas vacías por respuesta: {cols}. Si alguna era < LD, vuelve a exportar desde BioTracker con las columnas de estado.",
      en = "This Excel for Numora was exported without the «· state» columns (its notes say so). A < LOD value comes as an empty cell and Numora can only treat it as missing, not as censored; imputed or extrapolated values come without a mark. Empty cells per response: {cols}. If any was < LOD, export again from BioTracker with the state columns."),
  bx_no_states_csv = c(es = "Este CSV de BioTracker no trae columnas «· estado» y sus respuestas tienen celdas vacías: {cols}. Si alguna era un valor < LD, Numora lo trata como dato que falta, no como censurado. Exporta desde BioTracker con las columnas de estado para que se lean como censurados.",
      en = "This CSV from BioTracker has no «· state» columns and its responses have empty cells: {cols}. If any was a < LOD value, Numora treats it as missing, not as censored. Export from BioTracker with the state columns so that they are read as censored."),
  bx_open_failed = c(es = "El archivo tiene las columnas de un Excel para Numora de BioTracker, pero no se pudo abrir como tal ({msg}). Se ha cargado como una tabla cualquiera: sin el origen, las etiquetas, las unidades ni los estados de las celdas (los < LD llegan vacíos).",
      en = "The file has the columns of an Excel for Numora from BioTracker, but it could not be opened as one ({msg}). It has been loaded as an ordinary table: without the origin, labels, units or cell states (< LOD values come empty).")
))

## --- the filter of periods and the Gompertz curves (NB-8, NB-6) --------------------
I18N <- c(I18N, list(
  t2_status_units_lost = c(es = "sin comparar: faltan unidades sin curva",
      en = "not compared: units without a curve are missing"),
  val_gz_units_lost = c(es = "En {groups}, alguna unidad que sí produjo (su valor final pasa del umbral de «no produce») no tiene curva de Gompertz: el ajuste no convergió. Dejarla fuera movería P, Rm y λ de su grupo hacia las demás unidades, así que las comparaciones con ese grupo no se prueban. Para compararlo, usa un valor por unidad que exista en todas (el acumulado final, en «3 · Depuración») y compara los grupos con él.",
      en = "In {groups}, some unit that did produce (its final value is above the threshold of «does not produce») has no Gompertz curve: the fit did not converge. Leaving it out would move P, Rm and λ of its group towards the other units, so the comparisons with that group are not tested. To compare it, use one value per unit that every unit has (the final cumulative value, in «3 · Cleaning») and compare the groups with it.")
))

## --- degenerate groups and few units (NA-4, NA-5, NA-6) --------------------------
I18N <- c(I18N, list(
  note_within_constant = c(es = "no aplicable: dentro de cada grupo todas las unidades valen lo mismo, así que no hay varianza dentro de los grupos con la que comparar (los grupos se describen en la tabla descriptiva)",
      en = "not applicable: within each group every unit has the same value, so there is no within-group variance to compare with (the groups are described in the descriptive table)"),
  note_not_testable = c(es = "no aplicable: la prueba no se puede hacer con estos datos (R: {msg}); las demás respuestas se analizan igual",
      en = "not applicable: the test cannot be run on these data (R: {msg}); the other responses are analysed as usual"),
  note_group_no_variance_p = c(es = "Los grupos {levels} no tienen variación (todas sus unidades valen lo mismo): la prueba global no está definida con ellos y su p falta. La respuesta sigue contando en su familia, que mantiene su número de hipótesis.",
      en = "Groups {levels} have no variation (all their units have the same value): the global test is not defined with them and its p is missing. The response still counts in its family, which keeps its number of hypotheses."),
  note_rank_pairs_min_p = c(es = "Con tan pocas unidades por grupo, el p ajustado más pequeño que puede dar un par de Mann-Whitney es {pmin}, no menor que α = {alpha}: ningún par puede salir significativo, pase lo que pase con los datos. No hay letras de agrupación; lee los desplazamientos y la prueba global.",
      en = "With so few units per group, the smallest adjusted p-value a Mann-Whitney pair can reach is {pmin}, not below α = {alpha}: no pair can come out significant, whatever the data. There are no grouping letters; read the shifts and the global test.")
))

## --- what the bars of the main figure are (NC-4) ----------------------------------
I18N <- c(I18N, list(
  plot_groups_caption_mean = c(es = "Puntos: unidades. Punto blanco y barra: media de cada grupo con su IC del {conf} % (de cada grupo, sin ajuste por multiplicidad).",
      en = "Points: units. White point and bar: mean of each group with its {conf} % CI (of each group, not adjusted for multiplicity)."),
  plot_groups_caption_trimmed = c(es = "Puntos: unidades. Punto blanco y barra: media recortada al 20 % de cada grupo con su IC del {conf} % (Tukey-McLaughlin; de cada grupo, sin ajuste por multiplicidad).",
      en = "Points: units. White point and bar: 20 % trimmed mean of each group with its {conf} % CI (Tukey-McLaughlin; of each group, not adjusted for multiplicity)."),
  plot_groups_caption_rank = c(es = "Puntos: unidades. Punto blanco y barra: mediana de cada grupo con su IC de al menos el {conf} % sin supuestos de distribución (sin barra cuando hay demasiado pocas unidades para ese nivel).",
      en = "Points: units. White point and bar: median of each group with its distribution-free CI of at least {conf} % (no bar when there are too few units for that level).")
))

## --- doses (NB-1, NB-7) -----------------------------------------------------------
I18N <- c(I18N, list(
  ds_method_short_hc3 = c(es = "Pendiente frente a la dosis · mínimos cuadrados con errores HC3",
      en = "Slope against the dose · least squares with HC3 errors"),
  ds_why_hc3 = c(es = "Alguna dosis no tiene varianza propia (una sola unidad, o todas iguales, como una inhibición completa), y la pendiente de Welch no se puede calcular: la pendiente es la de mínimos cuadrados sobre todas las unidades, con errores estándar robustos HC3 y n − 2 grados de libertad. Ninguna dosis se quita.",
      en = "Some dose has no variance of its own (a single unit, or all equal, as a complete inhibition), and the Welch slope cannot be computed: the slope is the least-squares one over every unit, with HC3 robust standard errors and n − 2 degrees of freedom. No dose is removed."),
  ds_lof_na_hc3 = c(es = "no se comprueba: alguna dosis no tiene varianza propia",
      en = "not checked: some dose has no variance of its own"),
  ds_meth_hc3 = c(es = "En {vars}, alguna dosis no tenía varianza propia (una sola unidad o todas iguales): su pendiente se estimó por mínimos cuadrados sobre todas las unidades, con errores estándar robustos HC3 (Long y Ervin, 2000; MacKinnon y White, 1985) y n − 2 grados de libertad, sin prueba de falta de ajuste.",
      en = "In {vars}, some dose had no variance of its own (a single unit, or all equal): its slope was estimated by least squares over every unit, with HC3 robust standard errors (Long & Ervin, 2000; MacKinnon & White, 1985) and n − 2 degrees of freedom, without a lack-of-fit test."),
  src_dose_hc3 = c(es = "Pendiente con una dosis sin varianza (mínimos cuadrados, HC3)",
      en = "Slope with a dose without variance (least squares, HC3)"),
  val_dose_hc3_flat = c(es = "{var}: en las dosis {doses} todas las unidades valen lo mismo (DE 0, como una inhibición completa). La pendiente de Welch no se puede calcular; se da la de mínimos cuadrados con errores HC3, sin quitar ninguna dosis y sin prueba de falta de ajuste.",
      en = "{var}: at doses {doses} every unit has the same value (SD 0, as a complete inhibition). The Welch slope cannot be computed; the least-squares slope with HC3 errors is given, without removing any dose and without a lack-of-fit test."),
  val_dose_hc3_single = c(es = "{var}: las dosis {doses} tienen una sola unidad, sin varianza propia. La pendiente de Welch no se puede calcular; se da la de mínimos cuadrados con errores HC3, sin quitar ninguna dosis y sin prueba de falta de ajuste.",
      en = "{var}: doses {doses} have a single unit, without a variance of their own. The Welch slope cannot be computed; the least-squares slope with HC3 errors is given, without removing any dose and without a lack-of-fit test.")
))

## --- smaller fixes (NA-13, NB-12, NB-14, NC-8, NC-11, NC-12) ------------------------
I18N <- c(I18N, list(
  val_exclusion_below_lod = c(es = "Has excluido filas «por debajo del límite de detección». Un valor < LD se midió: no es un dato que falte. Quitarlo sube la media de su grupo y atenúa, o invierte, las diferencias. Para usarlos, márcalos como censurados en el paso 2 (empate por debajo del límite, o métodos de supervivencia).",
      en = "You have excluded rows as «below the limit of detection». A value < LOD was measured: it is not a missing value. Leaving it out raises the mean of its group and weakens, or reverses, the differences. To use them, mark them as censored in step 2 (a tie below the limit, or survival methods)."),
  t5_bf_unequal_var = c(es = "Factores de Bayes: en {pairs} una varianza es más de {ratio} veces la otra. El factor de Bayes usa la t de Student, que supone varianzas iguales, mientras que la comparación principal (Welch) no lo supone: léelo con cautela.",
      en = "Bayes factors: in {pairs} one variance is more than {ratio} times the other. The Bayes factor uses Student's t, which assumes equal variances, while the main comparison (Welch) does not: read it with caution.")
))

## --- this computer only (E-1 of the 18-10 audit; local_requests.R) ----------------
I18N <- c(I18N, list(
  local_only = c(es = "Numora solo se abre en este ordenador: escribe 127.0.0.1 o localhost en la dirección.",
      en = "Numora only opens on this computer: type 127.0.0.1 or localhost in the address bar.")
))

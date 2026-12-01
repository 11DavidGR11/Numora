## ---------------------------------------------------------------------------
## i18n_v26.R -- texts of Numora 2.6.0 (to-do N10, N11 and N13). (UTF-8)
##
## Validation controls set aside from the comparisons (stats_control.R,
## pipeline.R, mod_analysis.R, mod_results.R), how the Hodges-Lehmann interval
## was computed (stats_robust.R) and the warning on Welch / Games-Howell with a
## group of three or fewer among larger ones (stats_oneway.R). Loaded after
## i18n.R, which defines the dictionary this file extends.
## ---------------------------------------------------------------------------

I18N <- c(I18N, list(

  ## --- validation controls (N10) ----------------------------------------------
  val_validation_out = c(es = "Controles de validación fuera de las comparaciones: {levels}. No entran en la prueba global, en las comparaciones por pares ni en la corrección por multiplicidad; se resumen aparte (media ± DE, n) como comprobación de la validez del ensayo, en «Controles de validación».",
      en = "Validation controls left out of the comparisons: {levels}. They do not enter the global test, the pairwise comparisons or the multiplicity correction; they are summarised apart (mean ± SD, n) as a check of the validity of the assay, in «Validation controls»."),
  val_validation_out_curves = c(es = "Controles de validación fuera de la comparación de las curvas: {levels}. No entran en el modelo ni en la corrección por multiplicidad; un control de validación elegido como referencia sí entra.",
      en = "Validation controls left out of the comparison of the curves: {levels}. They do not enter the model or the multiplicity correction; a validation control chosen as the reference does enter."),
  val_validation_in_family = c(es = "Controles de validación incluidos en las comparaciones a petición tuya: {levels}. Cuentan en la prueba global y en la corrección por multiplicidad, lo que ensancha los intervalos de los tratamientos.",
      en = "Validation controls included in the comparisons at your request: {levels}. They count in the global test and in the multiplicity correction, which widens the intervals of the treatments."),
  val_validation_too_few = c(es = "{levels} se marcó como control de validación, pero sin él quedaría menos de dos grupos que comparar: se mantiene en el análisis.",
      en = "{levels} was marked as a validation control, but without it fewer than two groups would be left to compare: it stays in the analysis."),
  val_validation_reference = c(es = "{ref} es la referencia elegida y también estaba marcado como control de validación: se mantiene como referencia (un control de referencia sigue en las comparaciones).",
      en = "{ref} is the chosen reference and was also marked as a validation control: it stays as the reference (a reference control stays in the comparisons)."),

  prov_validation = c(es = "Controles de validación", en = "Validation controls"),
  prov_validation_out = c(es = "{levels}: fuera de las comparaciones (resumen descriptivo)",
      en = "{levels}: left out of the comparisons (descriptive summary)"),
  prov_validation_in_family = c(es = "{levels}: incluidos en las comparaciones a petición del analista",
      en = "{levels}: included in the comparisons at the analyst's request"),
  prov_validation_too_few = c(es = "{levels}: mantenidos (quedaría menos de dos grupos)",
      en = "{levels}: kept (fewer than two groups would be left)"),
  prov_validation_none = c(es = "{levels}: ninguno fuera de las comparaciones",
      en = "{levels}: none left out of the comparisons"),

  an_validation = c(es = "Controles de validación (fuera de las comparaciones)",
      en = "Validation controls (left out of the comparisons)"),
  an_validation_help = c(es = "Un control de validación, como la celulosa de un ensayo BMP, demuestra que el ensayo funciona; no es uno de los tratamientos de la pregunta. Los marcados aquí no entran en la prueba global, en las comparaciones ni en la corrección por multiplicidad, y se describen aparte (media ± DE, n). Un control de referencia (un blanco, el grupo sin tratar frente al que se miden los demás) no es de validación: déjalo sin marcar. Se proponen los controles positivos de los datos.",
      en = "A validation control, such as the cellulose of a BMP test, shows that the assay works; it is not one of the treatments of the question. Those ticked here do not enter the global test, the comparisons or the multiplicity correction, and are described apart (mean ± SD, n). A reference control (a blank, the untreated group the others are measured from) is not a validation control: leave it unticked. The positive controls of the data are proposed."),
  an_validation_include = c(es = "Incluirlos en las comparaciones de todos modos",
      en = "Include them in the comparisons anyway"),

  res_validation = c(es = "Controles de validación", en = "Validation controls"),
  res_validation_intro = c(es = "Estos grupos validan el ensayo y no se han comparado con los tratamientos: no hay prueba ni valor p. Compara su media, su dispersión (CV) y su n con la referencia de tu protocolo; en un ensayo BMP, la celulosa frente a su BMP teórico y los criterios de aceptación de Holliger et al. (2016), que BioTracker evalúa en su informe. Numora no conoce esa referencia y no da ningún número para ella.",
      en = "These groups validate the assay and have not been compared with the treatments: there is no test and no p-value. Compare their mean, their spread (CV) and their n with the reference of your protocol; in a BMP test, the cellulose against its theoretical BMP and the acceptance criteria of Holliger et al. (2016), which BioTracker evaluates in its report. Numora does not know that reference and gives no number for it."),
  meth_validation_out = c(es = "Los controles de validación ({levels}) se excluyeron de la prueba global, de las comparaciones y de la corrección por multiplicidad, y se describen aparte (media ± DE, n, IC 95 % de la media y CV) como comprobación de la validez del ensayo.",
      en = "The validation controls ({levels}) were excluded from the global test, the comparisons and the multiplicity correction, and are described apart (mean ± SD, n, 95% CI of the mean and CV) as a check of the validity of the assay."),
  # In a BMP test only (bmp_assay()): the guideline is of BMP tests.
  meth_validation_out_bmp = c(es = "Los controles de validación ({levels}) se excluyeron de la prueba global, de las comparaciones y de la corrección por multiplicidad, y se describen aparte (media ± DE, n, IC 95 % de la media y CV) como comprobación de la validez del ensayo (Holliger et al., 2016).",
      en = "The validation controls ({levels}) were excluded from the global test, the comparisons and the multiplicity correction, and are described apart (mean ± SD, n, 95% CI of the mean and CV) as a check of the validity of the assay (Holliger et al., 2016)."),
  meth_validation_in_family = c(es = "Los controles de validación ({levels}) se incluyeron en las comparaciones a petición del analista.",
      en = "The validation controls ({levels}) were included in the comparisons at the analyst's request."),
  src_validation = c(es = "Controles de validación del ensayo", en = "Validation controls of the assay"),

  ## --- how the Hodges-Lehmann interval was computed (N11b) --------------------
  rat_hl_exact = c(es = "El intervalo de Hodges-Lehmann y el p de Mann-Whitney se calcularon con la distribución exacta (dada la presencia de empates, si los hay), porque el producto de los tamaños de los grupos comparados no pasa de {max}.",
      en = "The Hodges-Lehmann interval and the Mann-Whitney p were computed from the exact distribution (given the ties, if any), because the product of the sizes of the groups compared is at most {max}."),
  rat_hl_asymptotic = c(es = "El intervalo de Hodges-Lehmann y el p de Mann-Whitney se calcularon con la aproximación normal (con corrección de continuidad y por empates), porque el producto de los tamaños de los grupos comparados pasa de {max}.",
      en = "The Hodges-Lehmann interval and the Mann-Whitney p were computed with the normal approximation (with continuity and tie corrections), because the product of the sizes of the groups compared is above {max}."),
  rat_hl_mixed = c(es = "Los intervalos de Hodges-Lehmann se calcularon con la distribución exacta en los pares cuyo producto de tamaños no pasa de {max}, y con la aproximación normal en los demás.",
      en = "The Hodges-Lehmann intervals were computed from the exact distribution for the pairs whose product of sizes is at most {max}, and with the normal approximation for the others."),

  ## --- Welch / Games-Howell with a very small group (N13) ---------------------
  note_welch_small_group = c(es = "hay un grupo de {n} unidades entre grupos claramente mayores (hasta {nmax}): con Welch y Games-Howell el p puede ser algo liberal (en la simulación de validación, ≈6–9 % de falsos positivos en lugar del 5 %, más cuanto más desiguales son los grupos; 7–8 % en diseños como 3/5/8/12). Léelo con cautela, sobre todo si queda cerca del umbral, y contrástalo con la alternativa robusta: si las varianzas también difieren, la prueba de permutación puede equivocarse igual.",
      en = "there is a group of {n} units among clearly larger groups (up to {nmax}): with Welch and Games-Howell the p-value can be somewhat liberal (in the validation simulation, ≈6–9% false positives instead of 5%, more the more unequal the groups; 7–8% in designs such as 3/5/8/12). Read it with caution, especially near the threshold, and check it against the robust alternative: when the variances differ too, the permutation test can be wrong in the same way."),
  meth_welch_small_group = c(es = "Con un grupo de tres unidades o menos y otro de al menos el doble de tamaño (el cuádruple con dos grupos), la prueba de Welch y Games-Howell pueden ser algo liberales (≈6–9 % de error de tipo I en lugar del 5 % en la simulación de validación de Numora); esos valores p se leyeron con cautela.",
      en = "With a group of three units or fewer and another at least twice as large (four times with two groups), Welch's test and Games-Howell can be somewhat liberal (≈6–9% type I error instead of 5% in Numora's validation simulation); those p-values were read with caution."),
  conf_welch_small_group = c(es = "un grupo de tres unidades o menos entre grupos mucho mayores: Welch y Games-Howell pueden dar un p algo liberal",
      en = "a group of three units or fewer among much larger groups: Welch and Games-Howell can give a somewhat liberal p-value")
))

## ---------------------------------------------------------------------------
## i18n_stats.R -- the texts of the statistical engine's newer parts. (UTF-8)
##
## Kept apart from i18n.R so the engine's messages about small samples, the
## control, the percentage change, equivalence and planning live next to each
## other. Sourced after i18n.R (files load in alphabetical order); it adds its
## keys to the same dictionary, and the dictionary test checks them like any
## other: both languages, the same placeholders, no duplicated names.
## ---------------------------------------------------------------------------

I18N <- c(I18N, list(

  ## --- analysis step: reference level, comparisons, equivalence -------------
  an_reference = c(es = "Nivel de referencia (control)",
                   en = "Reference level (control)"),
  an_reference_help = c(es = "Cada diferencia con este nivel se expresa como tratamiento − control, y el cambio porcentual se calcula sobre su media.",
      en = "Every difference with this level reads treatment − control, and the percentage change is computed on its mean."),
  an_reference_name = c(es = "Propuesto porque su nombre parece un control; cámbialo si no lo es.",
      en = "Suggested because its name looks like a control; change it if it is not one."),
  an_reference_culture = c(es = "Propuesto porque es la condición normal del cultivo (el control positivo de un ensayo de botellas de BioTracker): frente a ella se mide lo que hace cada tratamiento. Es el mismo que propone BioTracker.",
      en = "Suggested because it is the normal condition of the culture (the positive control of a BioTracker bottle assay): what each treatment does is measured against it. It is the one BioTracker suggests."),
  an_reference_no_inoculum = c(es = "Fuera de las comparaciones: {levels}. Sin inóculo no hay actividad, y frente a él todo difiere.",
      en = "Left out of the comparisons: {levels}. Without inoculum there is no activity, and everything differs from it."),
  an_reference_first = c(es = "Ningún nivel parece un control, así que se propone el primero. Elige el control real si lo hay.",
      en = "No level looks like a control, so the first one is suggested. Pick the real control if there is one."),
  an_comparisons = c(es = "Qué comparar", en = "What to compare"),
  an_comparisons_help = c(es = "Frente al control, la familia son k − 1 comparaciones (t de Welch con Holm) en lugar de todos los pares: la pregunta habitual, con menos corrección, más el cambio porcentual y la equivalencia.",
      en = "Against the control, the family is k − 1 comparisons (Welch's t with Holm) instead of every pair: the usual question, with less correction, plus the percentage change and equivalence."),
  an_comp_all = c(es = "Todos los pares", en = "Every pair"),
  an_comp_control = c(es = "Cada tratamiento frente al control",
                      en = "Each treatment against the control"),
  an_tost = c(es = "Prueba de equivalencia frente al control (TOST)",
              en = "Equivalence test against the control (TOST)"),
  an_tost_help = c(es = "Dos pruebas unilaterales: la equivalencia se demuestra solo si la razón tratamiento/control queda dentro del margen. Un p alto en la prueba de diferencia no demuestra equivalencia. Solo con el estimando de medias.",
      en = "Two one-sided tests: equivalence is shown only when the treatment/control ratio lies within the margin. A high p in the difference test does not show equivalence. Mean estimand only."),
  an_tost_margin = c(es = "Margen de equivalencia (± % de la media del control)",
                     en = "Equivalence margin (± % of the control mean)"),

  ## --- notes from the statistical core -------------------------------------
  note_small_n_ci_first = c(es = "Con este número de unidades, el intervalo de confianza es la información principal; el p-valor apenas discrimina.",
      en = "With this number of units, the confidence interval is the main information; the p-value hardly discriminates."),
  note_reference_missing = c(es = "el nivel de referencia «{level}» no está entre los grupos analizados (o tiene menos de 2 unidades): los contrastes siguen el orden de los datos",
      en = "the reference level “{level}” is not among the analysed groups (or has fewer than 2 units): the contrasts follow the order of the data"),
  note_control_missing = c(es = "el control «{level}» no está entre los grupos analizados de esta respuesta (o tiene menos de 2 unidades): en lugar de comparar cada tratamiento con él, se comparan todos los pares, y no se calculan el cambio porcentual ni la equivalencia",
      en = "the control “{level}” is not among the analysed groups of this response (or has fewer than 2 units): instead of comparing each treatment with it, every pair is compared, and neither the percentage change nor equivalence is computed"),
  note_trim_equals_mean = c(es = "Con n = {n} en el grupo más pequeño, la media recortada al 20 % no recorta ninguna observación: coincide con la media, y la prueba de Yuen con la de Welch.",
      en = "With n = {n} in the smallest group, the 20% trimmed mean trims no observation: it equals the mean, and Yuen's test equals Welch's."),
  note_robust_na = c(es = "La estimación basada en medias es sensible a rasgos de la distribución, pero con n = {n} en el grupo más pequeño no existe alternativa robusta: la media recortada al 20 % no recorta nada. Cuánto depende el resultado de observaciones concretas no se puede evaluar con estos datos; muéstralas todas.",
      en = "The mean-based estimate is sensitive to distributional features, but with n = {n} in the smallest group there is no robust alternative: the 20% trimmed mean trims nothing. How much the result depends on particular observations cannot be assessed with these data; show them all."),
  note_perm_min_p = c(es = "La permutación es exacta ({n} reordenaciones posibles), pero el p más pequeño que puede dar es {pmin}, mayor que α = {alpha}: con este diseño ningún resultado de permutación puede quedar por debajo de α.",
      en = "The permutation is exact ({n} possible allocations), but the smallest p it can give is {pmin}, larger than α = {alpha}: with this design no permutation result can fall below α."),
  note_hl_not_estimable = c(es = "el intervalo del desplazamiento de Hodges-Lehmann no es estimable con este n: con {n1} y {n2} unidades el p bilateral más pequeño posible es {pmin}, y ninguna ordenación de los datos alcanza la confianza pedida",
      en = "the interval of the Hodges-Lehmann shift is not estimable with this n: with {n1} and {n2} units the smallest possible two-sided p is {pmin}, and no ordering of the data reaches the requested confidence"),
  note_hl_conf_achieved = c(es = "con tan pocas unidades, el intervalo exacto de Hodges-Lehmann solo puede tener una confianza del {achieved} % (se pidió el {conf} %)",
      en = "with so few units, the exact Hodges-Lehmann interval can only have {achieved}% confidence ({conf}% was requested)"),
  note_tost_needs_control = c(es = "la prueba de equivalencia solo se calcula con el estimando de medias y comparando cada tratamiento con el control",
      en = "the equivalence test is only computed with the mean estimand and when each treatment is compared with the control"),
  note_sens_robust_na = c(es = "El escenario del estimando robusto no se muestra para {vars}: con n ≤ 4 en algún grupo, la media recortada al 20 % coincide con la media y el escenario repetiría el análisis principal.",
      en = "The robust-estimand scenario is not shown for {vars}: with n ≤ 4 in some group, the 20% trimmed mean equals the mean and the scenario would repeat the primary analysis."),
  note_twoway_eta_descriptive = c(es = "el η² parcial es descriptivo: procede de las sumas de cuadrados clásicas y su intervalo supone varianzas iguales, así que no corresponde a la prueba de Welch-James cuando se usa",
      en = "the partial η² is descriptive: it comes from the classical sums of squares and its interval assumes equal variances, so it does not match the Welch-James test when that is used"),
  note_twoway_cells_unadjusted = c(es = "los intervalos del {conf} % de las medias de celda son individuales, sin ajuste por el número de celdas: describen cada celda; para comparar celdas usa los contrastes",
      en = "the {conf}% intervals of the cell means are individual, not adjusted for the number of cells: they describe each cell; to compare cells use the contrasts"),

  ## --- why this analysis ---------------------------------------------------
  rat_robust_na = c(es = "No hay análisis robusto de sensibilidad: con n = {n} en el grupo más pequeño, la media recortada al 20 % no recorta ninguna observación y solo repetiría el análisis principal.",
      en = "There is no robust sensitivity analysis: with n = {n} in the smallest group, the 20% trimmed mean trims no observation and would only repeat the primary analysis."),
  rat_perm_exact = c(es = "Se ejecutó una prueba de permutación exacta: se enumeraron las {n} reordenaciones posibles de las unidades entre los grupos. El p más pequeño que puede dar es {pmin}. Acompaña al análisis principal y no lo sustituye.",
      en = "An exact permutation test was run: the {n} possible allocations of the units to the groups were enumerated. The smallest p it can give is {pmin}. It accompanies the primary analysis and does not replace it."),
  rat_reference = c(es = "«{level}» es el nivel de referencia: cada diferencia con él se expresa como tratamiento − control.",
      en = "“{level}” is the reference level: every difference with it reads treatment − control."),
  rat_control_mean = c(es = "Cada tratamiento se comparó con «{level}» ({m} comparaciones) en lugar de todos los pares: t de Welch, p ajustado por Holm dentro de la familia e intervalos de Bonferroni.",
      en = "Each treatment was compared with “{level}” ({m} comparisons) instead of every pair: Welch's t, Holm-adjusted p within the family and Bonferroni intervals."),
  rat_control_trimmed = c(es = "Cada tratamiento se comparó con «{level}» ({m} comparaciones) en lugar de todos los pares: prueba de Yuen, p ajustado por Holm e intervalos de Bonferroni.",
      en = "Each treatment was compared with “{level}” ({m} comparisons) instead of every pair: Yuen's test, Holm-adjusted p and Bonferroni intervals."),
  rat_control_rank = c(es = "Cada tratamiento se comparó con «{level}» ({m} comparaciones) en lugar de todos los pares: Mann-Whitney, p ajustado por Holm e intervalos de Bonferroni del desplazamiento de Hodges-Lehmann.",
      en = "Each treatment was compared with “{level}” ({m} comparisons) instead of every pair: Mann-Whitney, Holm-adjusted p and Bonferroni intervals for the Hodges-Lehmann shift."),
  rat_es_d_av = c(es = "El tamaño del efecto es d con la DE promedio de los dos grupos (d_av), no con una DE combinada: como Welch, no supone varianzas iguales. Su intervalo lleva el mismo ajuste que la diferencia (simultáneo con Games-Howell, de Bonferroni frente al control), así que excluye el cero exactamente cuando lo excluye el de la diferencia. Con pocas unidades es muy impreciso: lee primero la diferencia en las unidades de la respuesta.",
      en = "The effect size is d with the average SD of the two groups (d_av), not a pooled SD: like Welch, it does not assume equal variances. Its interval carries the same adjustment as the difference (simultaneous with Games-Howell, Bonferroni against the control), so it excludes zero exactly when that of the difference does. With few units it is very imprecise: read the difference in the units of the response first."),

  ## --- names of tests, effect sizes and intervals -------------------------
  test_trim_na = c(es = "Medias recortadas: no aplicable con n ≤ 4",
                   en = "Trimmed means: not applicable with n ≤ 4"),
  es_d_av = c(es = "d con DE promedio (d_av)", en = "d with average SD (d_av)"),
  ci_not_estimable = c(es = "IC no estimable con este n",
                       en = "CI not estimable with this n"),
  # Level of the interval of a pairwise effect size (table_posthoc()).
  es_ci_note = c(es = "IC {level} {type}", en = "{level} {type} CI"),

  ## --- two groups, several responses: the interval with the p (N5) ----------
  ci_fcr = c(es = "ajustado a la FCR", en = "FCR-adjusted"),
  interp_gap_holm = c(es = "Con la corrección de Holm la p corregida ({p}) queda por debajo de {alpha} aunque este intervalo de Bonferroni incluye el cero: Holm no tiene intervalo propio y es algo más potente que el de Bonferroni que lo acompaña (lo contrario no puede pasar).",
      en = "With the Holm correction the corrected p ({p}) is below {alpha} although this Bonferroni interval includes zero: Holm has no interval of its own and is slightly more powerful than the Bonferroni interval shown with it (the reverse cannot happen)."),
  interp_gap_p_below = c(es = "La p corregida ({p}) queda por debajo de {alpha} aunque el intervalo incluye el cero: el intervalo y la prueba no se calculan del mismo modo; léelos juntos.",
      en = "The corrected p ({p}) is below {alpha} although the interval includes zero: the interval and the test are not computed in the same way; read them together."),
  interp_gap_p_above = c(es = "La p corregida ({p}) no llega a {alpha} aunque el intervalo excluye el cero: el intervalo y la prueba no se calculan del mismo modo; léelos juntos.",
      en = "The corrected p ({p}) does not reach {alpha} although the interval excludes zero: the interval and the test are not computed in the same way; read them together."),
  rat_family_ci_bonferroni = c(es = "Con dos grupos, la diferencia es lo que se corrige en la familia, así que su intervalo y el del tamaño del efecto llevan el mismo ajuste que la p: nivel de Bonferroni ({conf} %). Si el intervalo excluye el cero, la p corregida es menor que α; con Holm, una p corregida menor que α puede venir con el cero dentro del intervalo.",
      en = "With two groups, the difference is what the family corrects, so its interval and that of the effect size carry the same adjustment as the p-value: the Bonferroni level ({conf}%). If the interval excludes zero, the corrected p is below α; with Holm, a corrected p below α can come with zero inside the interval."),
  rat_family_ci_fcr = c(es = "Con dos grupos, la diferencia es lo que se corrige en la familia, así que su intervalo y el del tamaño del efecto llevan el mismo ajuste que la p: el nivel ajustado a la tasa de falsos descubrimientos de Benjamini y Yekutieli ({conf} %, 1 − R·α/m con R respuestas seleccionadas). Excluye el cero exactamente cuando la p de Benjamini-Hochberg es menor que α.",
      en = "With two groups, the difference is what the family corrects, so its interval and that of the effect size carry the same adjustment as the p-value: the false-discovery-rate-adjusted level of Benjamini and Yekutieli ({conf}%, 1 − R·α/m with R selected responses). It excludes zero exactly when the Benjamini-Hochberg p is below α."),
  note_hl_family_not_estimable = c(es = "El intervalo de Hodges-Lehmann no existe al nivel de la familia ({conf} %) con estos tamaños de grupo: se da la estimación sola.",
      en = "The Hodges-Lehmann interval does not exist at the level of the family ({conf}%) with these group sizes: the estimate is given alone."),
  meth_family_ci_bonf = c(es = "Con dos grupos, el intervalo de la diferencia y el del tamaño del efecto se dieron al nivel de Bonferroni de su familia (1 − α/m), el mismo ajuste que la p.",
      en = "With two groups, the intervals of the difference and of the effect size were given at the Bonferroni level of their family (1 − α/m), the same adjustment as the p-value."),
  meth_family_ci_holm = c(es = "Holm no tiene intervalos compatibles propios (Strassburger & Bretz, 2008): un intervalo de Bonferroni sin el cero implica una p de Holm menor que α, pero una p de Holm menor que α puede venir con el cero dentro del intervalo.",
      en = "Holm has no compatible intervals of its own (Strassburger & Bretz, 2008): a Bonferroni interval without zero implies a Holm p below α, but a Holm p below α can come with zero inside the interval."),
  meth_family_ci_fcr = c(es = "En la familia con Benjamini-Hochberg, esos intervalos se dieron al nivel ajustado a la tasa de falsos descubrimientos (1 − R·α/m, con R respuestas seleccionadas; Benjamini & Yekutieli, 2005), que excluye el cero exactamente cuando la p corregida es menor que α.",
      en = "In the family with Benjamini-Hochberg, those intervals were given at the false-discovery-rate-adjusted level (1 − R·α/m, with R selected responses; Benjamini & Yekutieli, 2005), which excludes zero exactly when the corrected p is below α."),

  ## --- methods: the interval of each pairwise effect size (N4) ---------------
  meth_es_adj_gh = c(es = "En las comparaciones por pares, el intervalo de d_av lleva el mismo ajuste que su comparación: la t no central se invierte con el valor crítico de Games-Howell (el cuantil del rango studentizado dividido por √2, con los grados de libertad de Welch del par), así que es simultáneo al {conf} % y excluye el cero exactamente cuando la comparación es significativa.",
      en = "In the pairwise comparisons, the interval of d_av carries the same adjustment as its comparison: the noncentral t is inverted at the Games-Howell critical value (the studentized range quantile divided by √2, with the Welch degrees of freedom of the pair), so it is a {conf}% simultaneous interval and excludes zero exactly when the comparison is significant."),
  meth_es_adj_bonf = c(es = "En las comparaciones con la corrección de Holm, el intervalo del tamaño del efecto se calculó al mismo nivel de Bonferroni (1 − α/m) que el de su diferencia.",
      en = "In the comparisons with the Holm correction, the interval of the effect size was computed at the same Bonferroni level (1 − α/m) as that of its difference."),
  meth_es_adj_border = c(es = "Los intervalos de {what} en los pares no son la inversión de la prueba, así que cerca del límite de significación pueden no coincidir con ella.",
      en = "The pairwise intervals of {what} are not the inversion of the test, so near the significance threshold they may disagree with it."),
  meth_es_what_akp_d = c(es = "la d robusta", en = "the robust d"),
  meth_es_what_prob_superiority = c(es = "la probabilidad de superioridad",
      en = "the probability of superiority"),

  ## --- tables --------------------------------------------------------------
  tbl_eta2_descriptive = c(es = "η² parcial [IC] (descriptivo)",
                           en = "Partial η² [CI] (descriptive)"),
  tbl_mean_ci_cell = c(es = "Media [IC {conf} % por celda, sin ajustar]",
                       en = "Mean [{conf}% CI per cell, unadjusted]"),
  tbl_n_vs = c(es = "n (tratamiento / control)", en = "n (treatment / control)"),
  tbl_ci_level = c(es = "Nivel del IC", en = "CI level"),
  tbl_pct_change = c(es = "Cambio frente al control", en = "Change from control"),
  tbl_pct_method = c(es = "Método del cambio", en = "Change method"),
  tbl_equivalence = c(es = "Equivalencia (TOST)", en = "Equivalence (TOST)"),
  tbl_n_per_group = c(es = "n por grupo", en = "n per group"),
  tbl_mde = c(es = "Diferencia mínima detectable", en = "Minimum detectable difference"),
  tbl_mde_pct = c(es = "% de la media de referencia", en = "% of the reference mean"),
  tbl_sd_used = c(es = "DE usada", en = "SD used"),
  tbl_alpha_m = c(es = "α / m", en = "α / m"),
  tbl_reference = c(es = "Referencia", en = "Reference"),
  lbl_observed = c(es = "(observado)", en = "(observed)"),
  pct_change_fmt = c(es = "{est} % [IC {conf} %: {lo} %, {hi} %]",
                     en = "{est}% [{conf}% CI: {lo}%, {hi}%]"),
  pct_method_fieller = c(es = "razón de medias (Fieller)",
                         en = "ratio of means (Fieller)"),
  pct_method_log = c(es = "razón de medias geométricas (escala log)",
                     en = "ratio of geometric means (log scale)"),
  pct_status_unbounded = c(es = "IC no acotado: la media del control es demasiado imprecisa",
                           en = "unbounded CI: the control mean is too imprecise"),
  pct_status_control_nonpositive = c(es = "no definido: la media del control no es positiva",
                                     en = "not defined: the control mean is not positive"),
  pct_status_too_few = c(es = "no estimable con este n", en = "not estimable with this n"),
  tost_fmt = c(es = "{verdict} (p = {p}, Holm; margen ±{margin} % = ±{abs})",
               en = "{verdict} (p = {p}, Holm; margin ±{margin}% = ±{abs})"),
  tost_shown = c(es = "equivalencia demostrada", en = "equivalence shown"),
  tost_not_shown = c(es = "equivalencia no demostrada", en = "equivalence not shown"),

  ## --- results: the control tab and the planning table ---------------------
  res_control = c(es = "Frente al control", en = "Against the control"),
  res_control_help = c(es = "Cada tratamiento frente a «{level}»: la diferencia con su intervalo (t de Welch, Holm dentro de la familia, intervalos de Bonferroni), d con la DE promedio y el cambio porcentual respecto a la media del control, con el mismo nivel de confianza.",
      en = "Each treatment against “{level}”: the difference with its interval (Welch's t, Holm within the family, Bonferroni intervals), d with the average SD and the percentage change relative to the control mean, at the same confidence level."),
  res_control_none = c(es = "Para ver el cambio porcentual y la equivalencia frente al control, elige «Cada tratamiento frente al control» y el estimando de medias en el paso de análisis.",
      en = "To see the percentage change and equivalence against the control, choose “Each treatment against the control” and the mean estimand in the analysis step."),
  res_planning = c(es = "Planificación del siguiente ensayo", en = "Planning the next trial"),
  res_planning_help = c(es = "Diferencia mínima que un ensayo con n unidades por grupo detectaría con una potencia del {power} % (t de Welch bilateral, con su potencia exacta; α dividido entre las m comparaciones de la familia), con la variabilidad observada. Sirve para planificar el siguiente ensayo, no para justificar el anterior: no es una «potencia observada».",
      en = "Smallest difference a trial with n units per group would detect with {power}% power (two-sided Welch t, with its exact power; α divided by the m comparisons of the family), given the observed variability. It is for planning the next trial, not for justifying the last one: it is not an “observed power”."),
  plot_pct_axis = c(es = "Cambio frente a {control} (%)", en = "Change from {control} (%)"),
  plot_margin = c(es = "margen de equivalencia", en = "equivalence margin"),
  plot_qq_title = c(es = "Q-Q normal de los residuos estandarizados por grupo", en = "Normal Q-Q of the residuals standardised by group"),
  plot_qq_x = c(es = "Cuantiles teóricos", en = "Theoretical quantiles"),
  plot_qq_y = c(es = "Residuo / DE de su grupo", en = "Residual / SD of its group"),
  plot_resid_title = c(es = "Residuos", en = "Residuals"),
  plot_resid_x = c(es = "Valores ajustados (media del grupo)", en = "Fitted values (group mean)"),

  ## --- methods paragraph ---------------------------------------------------
  meth_control = c(es = "Cada tratamiento se comparó con el control ({level}) mediante la t de Welch, con p ajustados por Holm dentro de la familia de {m} comparaciones e intervalos de Bonferroni; el cambio porcentual respecto al control se estimó con intervalos de Fieller para la razón de medias.",
      en = "Each treatment was compared with the control ({level}) using Welch's t, with Holm-adjusted p-values within the family of {m} comparisons and Bonferroni intervals; the percentage change from the control was estimated with Fieller intervals for the ratio of means."),
  meth_tost = c(es = "La equivalencia con el control se evaluó con dos pruebas unilaterales (TOST) sobre la razón de medias, con un margen de ±{margin} % de la media del control y p ajustados por Holm.",
      en = "Equivalence with the control was assessed with two one-sided tests (TOST) on the ratio of means, with a margin of ±{margin}% of the control mean and Holm-adjusted p-values."),
  meth_perm_exact = c(es = "Como análisis de sensibilidad, se calculó un p-valor por permutación exacta con el {stat}, enumerando todas las reordenaciones posibles de las unidades entre los grupos ({n}).",
      en = "As a sensitivity analysis, an exact permutation p-value was computed with the {stat}, enumerating every possible allocation of the units to the groups ({n})."),
  meth_perm_mixed = c(es = "Como análisis de sensibilidad, se calculó un p-valor por permutación con el {stat}: exacto, enumerando todas las reordenaciones posibles de las unidades entre los grupos ({n}), para {vars}, y con {nperm} permutaciones aleatorias (semilla {seed}) para las demás respuestas.",
      en = "As a sensitivity analysis, a permutation p-value was computed with the {stat}: exact, enumerating every possible allocation of the units to the groups ({n}), for {vars}, and from {nperm} random permutations (seed {seed}) for the other responses."),
  meth_control_pairs = c(es = "Cada tratamiento se comparó solo con el control ({level}), con p ajustados por Holm dentro de esa familia de comparaciones e intervalos de Bonferroni.",
      en = "Each treatment was compared with the control ({level}) only, with Holm-adjusted p-values within that family of comparisons and Bonferroni intervals."),
  meth_small_n = c(es = "Con {n} unidades o menos en algún grupo, los resultados se interpretan por sus intervalos de confianza más que por sus p-valores.",
      en = "With {n} units or fewer in some group, the results are read from their confidence intervals rather than from their p-values.")
))

## Texts of i18n.R that described the previous effect size (Hedges' g with a
## pooled SD). Replaced here, not duplicated, so the dictionary keeps one entry
## per key and the rest of i18n.R stays untouched.
I18N[["flow_es_mean2"]] <- c(
  es = "Diferencia de medias y d con la DE promedio (d_av), con IC",
  en = "Mean difference and d with the average SD (d_av), with CI")

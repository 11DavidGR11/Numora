## ---------------------------------------------------------------------------
## i18n_modelos.R -- texts of the models revised for Numora 2.0.0 after the
## audit of 04-10-2026:
## the ANCOVA with robust tests, the type III hypotheses of the two-factor
## analyses, the pseudo-ranks of the ATS, the blocks with HC2 and
## Bell-McCaffrey, the exact conditional signed-rank test and the reactor
## with a high autocorrelation. (UTF-8)
##
## Loaded after i18n.R, which defines the dictionary this file extends.
## ---------------------------------------------------------------------------

I18N <- c(I18N, list(

  ## --- ANCOVA (stats_ancova.R, ui_tanda2b.R) --------------------------------------
  t2b_test_htz = c(es = "HC2, T² de Hotelling aprox. (HTZ)", en = "HC2, approx. Hotelling T² (HTZ)"),
  t2b_par_wb = c(es = "F* ({q} gl) = {stat}; {p} (bootstrap salvaje, {B} muestras)",
      en = "F* ({q} df) = {stat}; {p} (wild bootstrap, {B} samples)"),
  t2b_meth_ancova_robust = c(es = "Cada término se contrastó con errores estándar HC2 y la T² de Hotelling aproximada de Pustejovsky y Tipton (2018, prueba HTZ), que no supone varianzas iguales en los grupos; las medias ajustadas, las pendientes y sus contrastes llevan errores HC2 con los grados de libertad de Bell y McCaffrey (Bell y McCaffrey, 2002; Imbens y Kolesár, 2016), y la homogeneidad de las pendientes se contrastó por bootstrap salvaje del estadístico de Wald con errores HC3 ({B} muestras; Davidson y Flachaire, 2008). En una simulación de validación (grupos de 3 a 15 unidades, uno de ellos hasta tres veces más variable) el error de tipo I de la prueba de los grupos no pasó de 0,071 y el de familia de los pares de 0,064, donde la F clásica llegaba a 0,23.",
      en = "Each term was tested with HC2 standard errors and the approximate Hotelling T² of Pustejovsky and Tipton (2018, HTZ test), which does not assume equal variances in the groups; the adjusted means, the slopes and their contrasts carry HC2 errors with the Bell-McCaffrey degrees of freedom (Bell & McCaffrey, 2002; Imbens & Kolesár, 2016), and the homogeneity of the slopes was tested by wild bootstrap of the Wald statistic with HC3 errors ({B} samples; Davidson & Flachaire, 2008). In a validation simulation (groups of 3 to 15 units, one of them up to three times as variable) the type I error of the test of the groups did not exceed 0.071 and the familywise error of the pairs 0.064, where the classical F reached 0.23."),
  t2b_meth_ancova_classical = c(es = "En {vars}, alguna unidad tenía palanca 1 y los errores robustos no estaban definidos: se usaron la F clásica de tipo III y la t clásica, que suponen varianzas iguales.",
      en = "For {vars}, some unit had leverage 1 and the robust errors were not defined: the classical type III F and the classical t, which assume equal variances, were used."),
  t2b_anc_hetero_robust = c(es = "{var}: las varianzas de los grupos difieren (Levene o cociente > 4). Las pruebas usan errores HC2, que lo admiten; aun así, con grupos de 3 o 4 unidades y el pequeño el más variable, el error de tipo I puede llegar a 0,07 en la simulación de validación.",
      en = "{var}: the variances of the groups differ (Levene or ratio > 4). The tests use HC2 errors, which allow for it; even so, with groups of 3 or 4 units and the small one the most variable, the type I error can reach 0.07 in the validation simulation."),

  ## --- two factors (stats_twoway.R) ----------------------------------------------
  note_twoway_interaction_adj = c(es = "la interacción tiene p ajustado = {p}: interpreta los efectos simples y los contrastes de interacción, no los efectos principales por separado",
      en = "the interaction has adjusted p = {p}: interpret the simple effects and the interaction contrasts, not the main effects on their own"),

  ## --- paired, ranks (stats_paired.R, ui_paired.R) -------------------------------
  pa_meth_wilcoxon_cond = c(es = "Con empates o diferencias nulas, el p se calculó con la distribución exacta condicionada de la suma de rangos con signo (todas las asignaciones de signo a los rangos medios, sin las diferencias nulas) y el intervalo de Hodges-Lehmann invirtiendo esa prueba; como la distribución es discreta, el intervalo se da con el nivel que alcanza, indicado en la tabla.",
      en = "With ties or zero differences, the p-value was computed with the exact conditional distribution of the signed-rank sum (every assignment of signs to the mid-ranks, without the zero differences) and the Hodges-Lehmann interval by inverting that test; as the distribution is discrete, the interval is given with the level it reaches, stated in the table.")
))

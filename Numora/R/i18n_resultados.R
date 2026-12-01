## ---------------------------------------------------------------------------
## i18n_resultados.R -- texts of the result cards and the methods. (UTF-8)
##
## The result cards that lead with the effect and show one p-value, of the
## one-way and of the factorial model (ui_helpers.R), the labels of the factors when only
## the origin block is at hand (tables.R), the Hodges-Lehmann interval with
## ties (stats_oneway.R) and the methods sentences that name only what was
## applied (explain.R). Loaded after i18n.R, which defines the dictionary this
## file extends; every key here is new.
## ---------------------------------------------------------------------------

I18N <- c(I18N, list(

  ## --- result cards (ui_helpers.R) ---------------------------------------------
  rc_lead_control = c(es = "Cada tratamiento frente al control ({level})",
      en = "Each treatment against the control ({level})"),
  rc_lead_pairs = c(es = "Comparaciones por pares",
      en = "Pairwise comparisons"),
  rc_details = c(es = "Detalles", en = "Details"),
  rc_p_raw = c(es = "p sin corregir", en = "Unadjusted p"),
  rc_global_p = c(es = "p de la prueba global", en = "p of the global test"),
  rc_global_p_raw = c(es = "p de la prueba global, sin corregir",
      en = "p of the global test, unadjusted"),
  interp_pairs_all = c(es = "Los {m} intervalos excluyen el cero.",
      en = "All {m} intervals exclude zero."),
  interp_pairs_all_sing = c(es = "El intervalo excluye el cero.",
      en = "The interval excludes zero."),
  interp_pairs_none = c(es = "Los {m} intervalos incluyen el cero: los datos son compatibles con diferencias en ambos sentidos y con la ausencia de diferencia. No es una prueba de que no haya efecto.",
      en = "All {m} intervals include zero: the data are compatible with differences in either direction and with no difference. It is not evidence that there is no effect."),
  interp_pairs_none_sing = c(es = "El intervalo incluye el cero: los datos son compatibles con diferencias en ambos sentidos y con la ausencia de diferencia. No es una prueba de que no haya efecto.",
      en = "The interval includes zero: the data are compatible with differences in either direction and with no difference. It is not evidence that there is no effect."),
  interp_pairs_some = c(es = "{x} de los {m} intervalos excluyen el cero; los demás lo incluyen: en esas comparaciones los datos son compatibles con diferencias en ambos sentidos y con la ausencia de diferencia.",
      en = "{x} of the {m} intervals exclude zero; the others include it: in those comparisons the data are compatible with differences in either direction and with no difference."),
  interp_global_never = c(es = "La prueba global dice si los grupos difieren en conjunto, no cuáles: no se pidieron comparaciones por pares.",
      en = "The global test says whether the groups differ as a whole, not which ones: no pairwise comparisons were requested."),
  interp_global_gated = c(es = "La prueba global dice si los grupos difieren en conjunto, no cuáles. Las comparaciones por pares se muestran solo cuando la prueba global, corregida, queda por debajo de α, y aquí no ha sido así.",
      en = "The global test says whether the groups differ as a whole, not which ones. Pairwise comparisons are shown only when the adjusted global test falls below α, which is not the case here."),

  ## --- Hodges-Lehmann interval with ties (stats_oneway.R) -----------------------
  note_hl_ties = c(es = "hay valores repetidos (empates): el intervalo de Hodges-Lehmann se obtiene invirtiendo la misma prueba con empates que da la p, así que excluye el cero exactamente cuando p < α; su confianza es al menos del {conf} %",
      en = "there are repeated values (ties): the Hodges-Lehmann interval is obtained by inverting the same test with ties that gives the p-value, so it excludes zero exactly when p < α; its confidence is at least {conf}%"),
  note_hl_ties_open = c(es = "hay valores repetidos (empates): el intervalo de Hodges-Lehmann se obtiene invirtiendo la misma prueba con empates que da la p, así que excluye el cero exactamente cuando p < α; su confianza es al menos del {conf} %. Un límite con paréntesis no pertenece al intervalo: «(0; 3]» contiene todos los desplazamientos mayores que 0 hasta 3, pero no el 0",
      en = "there are repeated values (ties): the Hodges-Lehmann interval is obtained by inverting the same test with ties that gives the p-value, so it excludes zero exactly when p < α; its confidence is at least {conf}%. A limit with a parenthesis does not belong to the interval: “(0; 3]” holds every shift above 0 up to 3, but not 0"),
  interp_open_limit = c(es = "Con empates, un límite con paréntesis queda fuera del intervalo: {ci}.",
      en = "With ties, a limit with a parenthesis lies outside the interval: {ci}."),
  ## --- probability of superiority widened to 0.5 (stats_effectsize.R) ----------
  note_ps_widened = c(es = "con tan pocas unidades, el intervalo de la probabilidad de superioridad se ha ampliado hasta 0,5 porque la prueba de Mann-Whitney no rechaza: el intervalo de Newcombe solo lo excluía por su aproximación",
      en = "with so few units, the interval of the probability of superiority was widened to 0.5 because the Mann-Whitney test does not reject: Newcombe's interval excluded it only through its approximation"),
  ## --- percentage change without a bounded interval (plots.R) -------------------
  plot_pct_unbounded = c(es = "IC no acotado", en = "unbounded CI"),

  ## --- methods: only what was applied (explain.R) -------------------------------
  word_and = c(es = "y", en = "and"),
  meth_pairwise_always_m = c(es = "Las diferencias por pares se estimaron siempre, sin depender de la prueba global, con {method}, que controla el error de familia entre los pares de cada respuesta.",
      en = "Pairwise differences were always estimated, regardless of the global test, with {method}, which controls the familywise error over the pairs of each response."),
  meth_pairwise_omnibus_m = c(es = "Las diferencias por pares se estimaron solo cuando la prueba global fue significativa, con {method}.",
      en = "Pairwise differences were estimated only when the global test was significant, with {method}."),
  meth_ph_mean = c(es = "el procedimiento de Games-Howell",
      en = "the Games-Howell procedure"),
  meth_ph_trimmed = c(es = "pruebas de Yuen con la corrección de Holm e intervalos de Bonferroni",
      en = "Yuen tests with the Holm correction and Bonferroni intervals"),
  meth_ph_rank = c(es = "pruebas de Mann-Whitney con la corrección de Holm e intervalos de Bonferroni del desplazamiento de Hodges-Lehmann",
      en = "Mann-Whitney tests with the Holm correction and Bonferroni intervals of the Hodges-Lehmann shift"),
  meth_control_pairs_sing = c(es = "El tratamiento se comparó con el control ({level}) en una sola comparación, sin ajuste por multiplicidad.",
      en = "The treatment was compared with the control ({level}) in a single comparison, without multiplicity adjustment."),
  meth_es_list = c(es = "Cada estimación y cada tamaño del efecto se acompañan de su intervalo de confianza del {conf} % ({list}).",
      en = "Every estimate and effect size is reported with its {conf}% confidence interval ({list})."),
  meth_es_plain = c(es = "Cada estimación se acompaña de su intervalo de confianza del {conf} %.",
      en = "Every estimate is reported with its {conf}% confidence interval."),
  meth_ci_d_av = c(es = "t no central en la t de Welch para d con la DE promedio",
      en = "noncentral t at Welch's t for d with the average SD"),
  meth_ci_omega2 = c(es = "F no central para ω²", en = "noncentral F for ω²"),
  meth_ci_newcombe = c(es = "el intervalo de puntuación de Newcombe (2006, método 5) para la probabilidad de superioridad",
      en = "the score interval of Newcombe (2006, Method 5) for the probability of superiority"),
  meth_ci_boot = c(es = "bootstrap percentil para {what}",
      en = "percentile bootstrap for {what}"),
  meth_ci_what_epsilon2_rank = c(es = "ε²", en = "ε²"),
  meth_ci_what_akp_d = c(es = "la d robusta", en = "the robust d"),
  meth_ci_hl = c(es = "la inversión de la prueba de Mann-Whitney para el desplazamiento de Hodges-Lehmann (exacta cuando el producto de los tamaños de los dos grupos no pasa de 2500; por encima, aproximación normal con corrección de continuidad y por empates)",
      en = "the inversion of the Mann-Whitney test for the Hodges-Lehmann shift (exact when the product of the two group sizes is at most 2500; above it, the normal approximation with continuity and tie corrections)"),

  ## --- result cards of the factorial model (ui_helpers.R, mod_results.R) ------
  rc_tw_model = c(es = "Modelo factorial: {f1} × {f2}",
      en = "Factorial model: {f1} × {f2}"),
  rc_tw_question = c(es = "Interacción: ¿cambia el efecto de {f1} según {f2}?",
      en = "Interaction: does the effect of {f1} change with {f2}?"),
  rc_tw_inter_test = c(es = "Prueba F de la interacción ({test})",
      en = "F test of the interaction ({test})"),
  rc_tw_interp_test = c(es = "La prueba F dice si el efecto de {f1} cambia según {f2} en conjunto, no en qué combinaciones. Hay demasiados contrastes de interacción para esta tarjeta: los tienes en la tabla «Efectos simples y contrastes de interacción».",
      en = "The F test says whether the effect of {f1} changes with {f2} as a whole, not in which combinations. There are too many interaction contrasts for this card: they are in the table “Simple effects and interaction contrasts”."),
  rc_tw_simple = c(es = "Efectos simples: {f1} en cada nivel de {f2}",
      en = "Simple effects: {f1} at each level of {f2}"),
  rc_tw_n = c(es = "n por celda", en = "n per cell"),
  rc_tw_anova = c(es = "Pruebas F del modelo", en = "F tests of the model"),
  rc_tw_notes = c(es = "Avisos:", en = "Warnings:"),
  res_summary_tw_help = c(es = "Una tarjeta por variable respuesta para el modelo factorial. Arriba, la interacción, porque decide cómo se lee lo demás: el contraste de interacción con su intervalo de confianza (o la prueba F, si hay demasiadas combinaciones) y un solo p-valor, el corregido. Debajo, los efectos simples: el primer factor en cada nivel del segundo, con sus intervalos y sus p corregidos. En «Detalles», las pruebas F del modelo y sus avisos.",
      en = "One card per response variable for the factorial model. At the top, the interaction, because it decides how the rest is read: the interaction contrast with its confidence interval (or the F test, when there are too many combinations) and a single p-value, the corrected one. Below, the simple effects: the first factor at each level of the second, with their intervals and corrected p-values. Under “Details”, the F tests of the model and its warnings.")
))

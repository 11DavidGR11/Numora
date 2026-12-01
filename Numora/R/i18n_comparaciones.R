## ---------------------------------------------------------------------------
## i18n_comparaciones.R -- texts of the comparisons of Numora 2.0.0 (decision
## of 05-10-2026 on the audit of 04-10-2026): Dunn's test with its permutation p for the rank
## pairs that Mann-Whitney cannot make significant (NA-4), the maximum |t|
## against the control (NA-14), Gompertz's P, Rm and lambda corrected
## together, and the permutation Peto-Peto test with small groups. (UTF-8)
##
## Loaded after i18n.R, which defines the dictionary this file extends. Every
## key is new: none replaces one of another file.
## ---------------------------------------------------------------------------

## --- rank pairs: Dunn with its permutation p (NA-4) ----------------------------
I18N <- c(I18N, list(
  note_rank_pairs_dunn = c(es = "Con tan pocas unidades por grupo, el p ajustado más pequeño que podría dar un par de Mann-Whitney es {pmw}, no menor que α = {alpha}: ningún par podría salir significativo. Los pares se han comparado con la prueba de Dunn sobre los rangos de todas las unidades, con su p exacto de permutación y la corrección de Holm; el desplazamiento de Hodges-Lehmann se sigue dando como estimación.",
      en = "With so few units per group, the smallest adjusted p-value a Mann-Whitney pair could reach is {pmw}, not below α = {alpha}: no pair could come out significant. The pairs have been compared with Dunn's test on the ranks of all the units, with its exact permutation p-value and Holm's correction; the Hodges-Lehmann shift is still given as the estimate."),
  note_rank_pairs_dunn_family = c(es = "Con tan pocas unidades por grupo, el p corregido más pequeño que podría dar un par de Mann-Whitney entre los {n} pares de la familia es {pmw}, no menor que α = {alpha}: ningún par podría salir significativo. Los pares se han comparado con la prueba de Dunn sobre los rangos de todas las unidades de cada respuesta, con su p exacto de permutación, y la corrección de la familia sobre los {n} pares.",
      en = "With so few units per group, the smallest corrected p-value a Mann-Whitney pair could reach among the {n} pairs of the family is {pmw}, not below α = {alpha}: no pair could come out significant. The pairs have been compared with Dunn's test on the ranks of all the units of each response, with its exact permutation p-value, and the family's correction over the {n} pairs."),
  note_rank_pairs_min_p_dunn = c(es = "Ni siquiera con la prueba de Dunn puede salir significativo un par con tan pocas unidades: su p ajustado más pequeño es {pmin}, no menor que α = {alpha}, pase lo que pase con los datos. No hay letras de agrupación; lee los desplazamientos y la prueba global.",
      en = "Not even with Dunn's test can a pair come out significant with so few units: its smallest adjusted p-value is {pmin}, not below α = {alpha}, whatever the data. There are no grouping letters; read the shifts and the global test."),
  meth_ph_dunn = c(es = "Cuando, por el tamaño de los grupos, ningún par de Mann-Whitney podía salir significativo tras la corrección, los pares se compararon con la prueba de Dunn (diferencia de los rangos medios sobre los rangos conjuntos de la prueba de Kruskal-Wallis; Dunn, 1964), con su p exacto de permutación (o de Monte Carlo con {B} permutaciones y la semilla del análisis si la enumeración era demasiado grande) y la misma corrección; su elección depende solo del tamaño de los grupos, nunca de los datos, y se comprobó por simulación que controla el error de familia.",
      en = "When, because of the group sizes, no Mann-Whitney pair could come out significant after the correction, the pairs were compared with Dunn's test (difference of the mean ranks on the joint ranks of the Kruskal-Wallis test; Dunn, 1964), with its exact permutation p-value (or a Monte Carlo one with {B} permutations and the seed of the analysis when the enumeration was too large) and the same correction; it is chosen from the group sizes only, never from the data, and it was checked by simulation that it controls the familywise error."),
  src_ph_dunn_holm = c(es = "Pares de rangos con la prueba de Dunn, p de permutación y corrección de Holm",
      en = "Rank pairs with Dunn's test, permutation p-values and Holm's correction")
))

## --- each treatment against the control: maximum |t| (NA-14) ------------------
I18N <- c(I18N, list(
  meth_control_maxt = c(es = "Cada tratamiento se comparó con el control ({level}) mediante la t de Welch; los p de la familia de {m} comparaciones se ajustaron con el máximo de las |t|, el procedimiento de Dunnett en un solo paso en su versión con varianzas distintas (Dunnett, 1955; Hasler y Hothorn, 2008), en su forma equilibrada: cada |t| en la escala de su propia t de Welch, es decir, el mínimo de los p (Westfall y Young, 1993). Su distribución se obtuvo por bootstrap paramétrico ({B} réplicas con la semilla del análisis), y los intervalos simultáneos usan el mismo nivel crítico, así que un intervalo excluye el cero exactamente cuando su p ajustado es menor que α; el cambio porcentual respecto al control se estimó con intervalos de Fieller para la razón de medias al mismo nivel.",
      en = "Each treatment was compared with the control ({level}) using Welch's t; the p-values of the family of {m} comparisons were adjusted with the maximum |t|, Dunnett's single-step procedure in its version for unequal variances (Dunnett, 1955; Hasler & Hothorn, 2008), in its balanced form: each |t| on the scale of its own Welch t, that is, the minimum of the p-values (Westfall & Young, 1993). Its distribution was obtained by a parametric bootstrap ({B} replicates with the seed of the analysis), and the simultaneous intervals use the same critical level, so an interval excludes zero exactly when its adjusted p is below α; the percentage change from the control was estimated with Fieller intervals for the ratio of means at the same level."),
  meth_control_family_maxt = c(es = "En las familias de varias respuestas corregidas con Holm o Bonferroni, las comparaciones frente al control de cada respuesta se hicieron además a α/m (Bonferroni entre las m respuestas): p ajustados multiplicados por m e intervalos simultáneos, también los del cambio porcentual, al nivel 1 − α/m; la equivalencia, también a α/m.",
      en = "In the families of several responses corrected with Holm or Bonferroni, the comparisons of each response with the control were also made at α/m (Bonferroni over the m responses): adjusted p-values multiplied by m and simultaneous intervals, also those of the percentage change, at level 1 − α/m; the equivalence, also at α/m."),
  meth_es_adj_maxt = c(es = "Frente al control, el intervalo de d_av lleva el mismo ajuste que su diferencia: la t no central se invierte al nivel crítico del máximo de las |t|, así que es simultáneo al {conf} % y excluye el cero exactamente cuando la comparación es significativa.",
      en = "Against the control, the interval of d_av carries the same adjustment as its difference: the noncentral t is inverted at the critical level of the maximum |t|, so it is a {conf}% simultaneous interval and excludes zero exactly when the comparison is significant."),
  rat_control_mean_maxt = c(es = "Cada tratamiento se comparó con «{level}» ({m} comparaciones) en lugar de todos los pares: t de Welch, con el p ajustado y el intervalo simultáneo del máximo de las |t| (Dunnett con varianzas distintas), que siempre coinciden en la decisión.",
      en = "Each treatment was compared with “{level}” ({m} comparisons) instead of every pair: Welch's t, with the adjusted p and the simultaneous interval of the maximum |t| (Dunnett with unequal variances), which always agree on the decision."),
  rat_es_d_av_maxt = c(es = "El tamaño del efecto es d con la DE promedio de los dos grupos (d_av), no con una DE combinada: como Welch, no supone varianzas iguales. Su intervalo lleva el mismo ajuste que la diferencia (simultáneo con Games-Howell y frente al control), así que excluye el cero exactamente cuando lo excluye el de la diferencia. Con pocas unidades es muy impreciso: lee primero la diferencia en las unidades de la respuesta.",
      en = "The effect size is d with the average SD of the two groups (d_av), not a pooled SD: like Welch, it does not assume equal variances. Its interval carries the same adjustment as the difference (simultaneous with Games-Howell and against the control), so it excludes zero exactly when that of the difference does. With few units it is very imprecise: read the difference in the units of the response first."),
  an_padj_maxt = c(es = "máx. |t| (Dunnett)", en = "max |t| (Dunnett)"),
  src_control_maxt = c(es = "Comparaciones frente al control: t de Welch con el máximo de las |t| (Dunnett con varianzas distintas) y sus intervalos simultáneos",
      en = "Comparisons against the control: Welch's t with the maximum |t| (Dunnett with unequal variances) and its simultaneous intervals"),
  src_control_one = c(es = "Comparación frente al control: t de Welch", en = "Comparison against the control: Welch's t")
))

## --- Gompertz: P, Rm and lambda corrected together ------------------------------
I18N <- c(I18N, list(
  t2_meth_gz_joint = c(es = "Las comparaciones de P, Rm y λ de cada par de condiciones y de cada respuesta se corrigieron juntas en su familia de hipótesis (Holm sobre las tres preguntas a la vez, no cada una por separado), con intervalos al nivel que corresponde a esa corrección; en simulación, sin diferencias, el error de familia pasó de 0,10–0,16 (cada parámetro por su lado) a 0,02–0,05.",
      en = "The comparisons of P, Rm and λ of every pair of conditions and every response were corrected together in their hypothesis family (Holm over the three questions at once, not each on its own), with intervals at the level of that correction; in simulation, without differences, the familywise error went from 0.10–0.16 (each parameter on its own) to 0.02–0.05."),
  src_gz_joint = c(es = "Gompertz: P, Rm y λ corregidos juntos (Holm)",
      en = "Gompertz: P, Rm and λ corrected together (Holm)")
))

## --- censored values: the permutation Peto-Peto test ----------------------------
I18N <- c(I18N, list(
  cs_meth_perm = c(es = "Con grupos de menos de {n} unidades, el p de la prueba de Peto-Peto se obtuvo por permutación de las etiquetas sobre las mismas puntuaciones: exacto, enumerando todos los repartos, con dos grupos y como mucho {max} repartos; si no, de Monte Carlo con {B} permutaciones y la semilla del análisis. La aproximación χ² no controla el error con tan pocas unidades.",
      en = "With groups of fewer than {n} units, the p-value of the Peto-Peto test was obtained by permuting the labels over the same scores: exact, enumerating every split, with two groups and at most {max} splits; otherwise Monte Carlo with {B} permutations and the seed of the analysis. The χ² approximation does not control the error with so few units."),
  cs_tbl_pmethod = c(es = "Cálculo del p", en = "p computed by"),
  cs_pmeth_exact = c(es = "permutación exacta", en = "exact permutation"),
  cs_pmeth_monte_carlo = c(es = "permutación (Monte Carlo)", en = "permutation (Monte Carlo)"),
  cs_pmeth_asymptotic = c(es = "χ² (asintótico)", en = "χ² (asymptotic)"),
  src_cs_perm = c(es = "Prueba de Peto-Peto con p de permutación para grupos pequeños",
      en = "Peto-Peto test with permutation p-values for small groups")
))

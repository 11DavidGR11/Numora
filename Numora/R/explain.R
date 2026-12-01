## ---------------------------------------------------------------------------
## explain.R -- short statistical explanations attached to every result. (UTF-8)
##
## Each explanation answers four questions and nothing more:
##
##   what   what the procedure does
##   why    why it is used here
##   means  how to read the number on screen
##   care   what to be careful about
##
## The application is a tool, not a statistics course: these are deliberately
## four short sentences, collapsed by default in the interface.
## ---------------------------------------------------------------------------

#' Retrieve one explanation.
#'
#' @return a named list with subject / what / why / means / care, or NULL if the
#'   key is unknown. `subject` names what the explanation is about, so a panel
#'   never sits on the page as an unlabelled "how to read this" link with no
#'   indication of which table or figure it belongs to.
explain <- function(key, lang = DEFAULT_LANG) {
  e <- EXPLANATIONS[[key]]
  if (is.null(e)) return(NULL)
  body <- e[[lang]] %||% e[["en"]]
  body$subject <- explain_subject(key, lang)
  body
}

#' The short title of an explanation.
explain_subject <- function(key, lang = DEFAULT_LANG) {
  s <- EXPLANATION_SUBJECTS[[key]]
  if (is.null(s)) return(key)
  unname(s[[lang]] %||% s[["en"]])
}

# Kept next to the explanations, so adding one without a title is impossible to
# miss: the test suite checks that every explanation has a subject.
EXPLANATION_SUBJECTS <- list(
  descriptives     = c(es = "Estadística descriptiva", en = "Descriptive statistics"),
  unit             = c(es = "La unidad experimental", en = "The experimental unit"),
  estimand         = c(es = "Qué se estima", en = "What is estimated"),
  assumptions      = c(es = "Diagnósticos de distribución", en = "Distributional diagnostics"),
  independence     = c(es = "Independencia de las observaciones", en = "Independence of the observations"),
  global_test      = c(es = "El análisis principal", en = "The primary analysis"),
  multiplicity     = c(es = "Familias de hipótesis y multiplicidad", en = "Hypothesis families and multiplicity"),
  permutation      = c(es = "Análisis de sensibilidad por permutaciones", en = "Permutation-based sensitivity analysis"),
  effect_size      = c(es = "Tamaño del efecto", en = "Effect size"),
  confidence       = c(es = "Confianza diagnóstica", en = "Diagnostic confidence"),
  posthoc          = c(es = "Comparaciones por pares", en = "Pairwise comparisons"),
  letters          = c(es = "Letras de agrupación", en = "Grouping letters"),
  twoway           = c(es = "Modelo factorial de dos vías", en = "The two-way factorial model"),
  sensitivity      = c(es = "Análisis de sensibilidad", en = "The sensitivity analysis"),
  exclusions       = c(es = "Exclusión de observaciones", en = "Excluding observations"),
  plot_groups      = c(es = "Observaciones, medias e intervalos", en = "Observations, means and intervals"),
  plot_interaction = c(es = "Gráfico de interacción", en = "The interaction plot"),
  diagnostics_plot = c(es = "Gráficos de diagnóstico", en = "Diagnostic plots"),
  control          = c(es = "Cada tratamiento frente al control", en = "Each treatment against the control"),
  pct_change       = c(es = "Cambio porcentual frente al control", en = "Percentage change from the control"),
  equivalence      = c(es = "Prueba de equivalencia", en = "The equivalence test"),
  planning         = c(es = "Diferencia mínima detectable", en = "Minimum detectable difference"),
  small_n          = c(es = "Muy pocas unidades por grupo", en = "Very few units per group")
)

EXPLANATIONS <- list(

  descriptives = list(
    es = list(
      what  = "Resume cada grupo con su número de unidades válidas, media, desviación típica, intervalo de confianza del 95 % de la media, media recortada al 20 %, mediana, rango y coeficiente de variación.",
      why   = "Un p-valor por sí solo no es publicable: hay que mostrar la dispersión y el tamaño muestral real que hay detrás de cada estimación.",
      means = "El intervalo de la media usa la t de Student de cada grupo, así que se ensancha automáticamente cuando n es pequeño. Es siempre del 95 %, también si cambias α: describe cada grupo por separado (como las figuras) y no contrasta nada; los intervalos de las diferencias, que son la inferencia, sí usan 1 − α y dicen su nivel. La media recortada y la mediana muestran cuánto depende la media de los valores de las colas.",
      care  = "Un coeficiente de variación muy alto, o una media muy distinta de la media recortada, indican que la media no describe bien al grupo."
    ),
    en = list(
      what  = "Summarises each group with its number of valid units, mean, standard deviation, 95% confidence interval of the mean, 20% trimmed mean, median, range and coefficient of variation.",
      why   = "A p-value on its own is not reportable: the dispersion and the actual sample size behind each estimate must be shown.",
      means = "The interval of the mean uses each group's Student t, so it widens automatically when n is small. It is always 95%, also when you change α: it describes each group on its own (like the figures) and tests nothing; the intervals of the differences, which are the inference, do use 1 − α and state their level. The trimmed mean and the median show how much the mean depends on the values in the tails.",
      care  = "A very large coefficient of variation, or a mean far from the trimmed mean, means the mean does not describe the group well."
    )
  ),

  unit = list(
    es = list(
      what  = "Comprueba si el identificador de muestra se repite y cómo se reparte entre las condiciones, y aplica la decisión que tomaste al clasificar la repetición.",
      why   = "Todas las pruebas de grupos independientes suponen que cada fila es una unidad experimental distinta. Si un mismo animal, pocillo o muestra aparece varias veces, el tamaño muestral real es menor que el número de filas y el p-valor sale demasiado pequeño.",
      means = "Réplicas técnicas: se promedian por unidad antes del análisis. Medidas repetidas: el análisis se bloquea, porque necesita un modelo de medidas repetidas o mixto. Réplicas biológicas de una unidad identificada: se promedian igual, y la N es el número de identificadores. Series temporales (el tiempo cambia dentro del identificador): se bloquea hasta que haya un valor por unidad. Etiquetas reutilizadas entre condiciones: cada combinación de etiqueta y condición es una unidad, con un aviso que rebaja la confianza diagnóstica; si alguna tiene varias filas, se bloquea. Las filas de una misma unidad nunca cuentan como unidades distintas.",
      care  = "La aplicación solo ve el patrón de repetición; lo que significa lo sabes tú. Clasificarlo mal invalida todo lo que viene después."
    ),
    en = list(
      what  = "Checks whether the sample identifier repeats and how it is spread over the conditions, and applies the decision you made when classifying the repetition.",
      why   = "Every independent-groups test assumes each row is a distinct experimental unit. If the same animal, well or sample appears several times, the real sample size is smaller than the number of rows and the p-value comes out too small.",
      means = "Technical replicates: averaged per unit before the analysis. Repeated measurements: the analysis is blocked, because it needs a repeated-measures or mixed model. Biological replicates of an identified unit: averaged the same way, and the N is the number of identifiers. Time courses (the time changes within the identifier): blocked until there is one value per unit. Labels reused across conditions: every label-condition combination is a unit, with a warning that lowers the diagnostic confidence; if any has several rows, blocked. The rows of one unit never count as different units.",
      care  = "The application only sees the pattern of repetition; what it means is something you know. Classifying it wrongly invalidates everything that follows."
    )
  ),

  estimand = list(
    es = list(
      what  = "El estimando es la cantidad que responde a tu pregunta: diferencia de medias, diferencia de medias recortadas al 20 %, o desplazamiento de rangos (desplazamiento de Hodges-Lehmann y probabilidad de superioridad).",
      why   = "La prueba se deriva del estimando y del diseño, no de un test de normalidad: la media contesta a «¿cuánto cambia el valor medio?», la media recortada a lo mismo resistiendo colas pesadas, y los rangos a «¿cuán a menudo supera un grupo al otro?».",
      means = "Media → Welch (t o ANOVA) con Games-Howell. Media recortada → Yuen / ANOVA de Welch recortado con Yuen y Holm por pares. Rangos → Mann-Whitney / Kruskal-Wallis con Mann-Whitney y Holm por pares.",
      care  = "Elige el estimando por la pregunta científica, antes de ver los resultados. Cambiarlo después de mirar los p-valores es otra forma de búsqueda de significación."
    ),
    en = list(
      what  = "The estimand is the quantity that answers your question: difference in means, difference in 20% trimmed means, or a rank-based shift (Hodges-Lehmann shift and probability of superiority).",
      why   = "The test follows from the estimand and the design, not from a normality test: the mean answers “how much does the average value change?”, the trimmed mean the same while resisting heavy tails, and ranks “how often does one group exceed the other?”.",
      means = "Mean → Welch (t or ANOVA) with Games-Howell. Trimmed mean → Yuen / trimmed Welch ANOVA with pairwise Yuen and Holm. Ranks → Mann-Whitney / Kruskal-Wallis with pairwise Mann-Whitney and Holm.",
      care  = "Choose the estimand from the scientific question, before seeing results. Switching it after looking at p-values is another form of significance hunting."
    )
  ),

  assumptions = list(
    es = list(
      what  = "Shapiro-Wilk sobre los residuos estandarizados dentro de cada grupo (con p de Monte Carlo si algún grupo tiene menos de 10 unidades), Levene centrado en la mediana, cociente entre la mayor y la menor varianza, asimetría, valores extremos (z modificado > 3,5) e influencia de la observación más influyente.",
      why   = "Se informan como descripción, NO como compuertas: ninguno de ellos elige la prueba. Welch no necesita varianzas iguales y es la opción por defecto; lo que estos diagnósticos deciden es si se añade un análisis de sensibilidad robusto y cuánta confianza merece el resultado.",
      means = "Con n pequeño estas pruebas casi no detectan nada, y con n grande detectan desviaciones sin importancia práctica. Por eso se leen junto con los gráficos y el diseño, nunca como un sí/no.",
      care  = "Un Shapiro-Wilk no significativo no demuestra normalidad. Si el resultado cambia entre el análisis principal y el robusto, eso es lo que hay que comunicar."
    ),
    en = list(
      what  = "Shapiro-Wilk on the residuals standardised within each group (with a Monte Carlo p if some group has fewer than 10 units), median-centred Levene, ratio of the largest to the smallest variance, skewness, extreme values (modified z > 3.5) and the influence of the most influential observation.",
      why   = "They are reported as description, NOT as gates: none of them chooses the test. Welch does not need equal variances and is the default; what these diagnostics decide is whether a robust sensitivity analysis is added and how much confidence the result deserves.",
      means = "With a small n these tests detect almost nothing, and with a large n they detect departures of no practical importance. That is why they are read together with the plots and the design, never as a yes/no.",
      care  = "A non-significant Shapiro-Wilk does not prove normality. If the result changes between the primary and the robust analysis, that is what has to be reported."
    )
  ),

  independence = list(
    es = list(
      what  = "Calcula la autocorrelación de retardo 1 de las observaciones de cada grupo, en el orden en que se tomaron.",
      why   = "Cuando las réplicas son muestras consecutivas de un mismo proceso y no unidades independientes, tienden a parecerse entre sí. Ni Shapiro-Wilk ni Levene detectan ese problema.",
      means = "Si el valor absoluto de r₁ supera el límite 2/√n, hay correlación serial apreciable: el tamaño muestral efectivo es menor que el nominal y los p-valores son optimistas. La confianza diagnóstica baja en consecuencia.",
      care  = "Si aparece correlación apreciable, declara en el informe que las réplicas son muestras tomadas a lo largo del tiempo y apoya la interpretación en el intervalo de confianza, no en el p-valor."
    ),
    en = list(
      what  = "Computes the lag-1 autocorrelation of the observations of each group, in the order they were taken.",
      why   = "When the replicates are consecutive samples of one continuous process rather than independent units, they tend to resemble each other. Neither Shapiro-Wilk nor Levene detects that.",
      means = "If |r₁| exceeds the 2/√n limit there is appreciable serial correlation: the effective sample size is smaller than the nominal one and the p-values are optimistic. The diagnostic confidence is lowered accordingly.",
      care  = "When appreciable correlation appears, state in the report that the replicates are samples taken over time, and base the interpretation on the confidence interval rather than on the p-value."
    )
  ),

  global_test = list(
    es = list(
      what  = "El análisis principal estima el efecto elegido con su intervalo de confianza y lo contrasta. Con dos grupos, la estimación es la propia diferencia; con tres o más, una prueba global resume la evidencia y las comparaciones por pares estiman cada diferencia.",
      why   = "Welch es la opción por defecto porque no supone varianzas iguales: con grupos desequilibrados, la prueba de varianza combinada puede equivocarse mucho en cualquiera de las dos direcciones (en la simulación de validación de la app, con 8 unidades de DE 3 frente a 24 de DE 1 y sin efecto, la t de Student da p < 0,05 el 19,2 % de las veces; Welch, el 3,6 %). Tampoco lo cubre todo: con tres grupos de 5 de la misma media pero cada vez más asimétricos y dispersos (lognormales con CV del 31, 66 y 131 %), Welch da p < 0,05 el 12 % de las veces y la permutación, el 15 %. Con datos positivos y asimétricos (concentraciones, recuentos) cuya dispersión cambia entre grupos, plantéate analizar su logaritmo (la comparación pasa a ser de medias geométricas) o los rangos; con todos los valores positivos, un cociente de varianzas de 4 o más y algún grupo con CV > 50 %, la confianza diagnóstica de las medias baja a «baja» por eso. Ese seguro tiene un coste con pocas unidades: Welch estima sus grados de libertad a partir de las varianzas y, si en realidad son iguales, pierde potencia. Con 3 grupos de 3, la prueba global de Welch detecta el efecto simulado el 25 % de las veces, frente al 38 % de la ANOVA clásica (el 75 % frente al 91 % con un efecto mayor); con dos grupos de 3, la t de Welch llega al 70 % de potencia donde la de Student llega al 80 %. La diferencia se reduce deprisa al crecer n (con 8 por grupo, 79 % frente a 80 %). La diferencia mínima detectable de la planificación usa la potencia de Welch, no la de Student.",
      means = "Lee primero la estimación y su intervalo: dicen cuánto y con qué precisión. El p-valor ajustado dice con qué frecuencia aparecería una discrepancia así si no hubiera efecto, dentro de su familia de hipótesis.",
      care  = "Un intervalo que incluye el cero no demuestra que no haya efecto: indica que los datos son compatibles tanto con ninguno como con los valores dentro del intervalo."
    ),
    en = list(
      what  = "The primary analysis estimates the chosen effect with its confidence interval and tests it. With two groups the estimate is the difference itself; with three or more, an omnibus test summarises the evidence and the pairwise comparisons estimate each difference.",
      why   = "Welch is the default because it does not assume equal variances: with unbalanced groups the pooled-variance test can be badly wrong in either direction (in the app's validation simulation, with 8 units of SD 3 against 24 of SD 1 and no effect, Student's t gives p < 0.05 19.2% of the time; Welch, 3.6%). Nor does it cover everything: with three groups of 5 with the same mean but more and more skewed and spread out (lognormal with CVs of 31, 66 and 131%), Welch gives p < 0.05 12% of the time and the permutation 15%. With positive, skewed data (concentrations, counts) whose spread changes between groups, consider analysing their logarithm (the comparison becomes one of geometric means) or the ranks; with every value positive, a variance ratio of 4 or more and some group with CV > 50%, the diagnostic confidence of the means drops to «low» for that reason. That insurance has a cost with few units: Welch estimates its degrees of freedom from the variances and, when they are in fact equal, loses power. With 3 groups of 3, Welch's global test detects the simulated effect 25% of the time, against 38% for the classical ANOVA (75% against 91% with a larger effect); with two groups of 3, Welch's t reaches 70% power where Student's reaches 80%. The gap closes quickly as n grows (with 8 per group, 79% against 80%). The minimum detectable difference of the planning table uses the power of Welch's test, not Student's.",
      means = "Read the estimate and its interval first: they say how much and how precisely. The adjusted p-value says how often a discrepancy like this would arise if there were no effect, within its hypothesis family.",
      care  = "An interval that includes zero does not prove there is no effect: it means the data are compatible with no effect as well as with the values inside the interval."
    )
  ),

  multiplicity = list(
    es = list(
      what  = "Cada variable respuesta pertenece a una familia: primaria, secundaria o exploratoria. Los p-valores se ajustan dentro de cada familia, no entre todas a la vez.",
      why   = "La corrección tiene que seguir a la estructura de las preguntas. Las hipótesis confirmatorias (primarias y secundarias) usan Holm, que controla la probabilidad de cualquier falso positivo; las exploratorias usan Benjamini-Hochberg, que controla la proporción de falsos descubrimientos.",
      means = "Junto a cada p ajustado se indica el método y el tamaño de la familia (m). Dentro de cada respuesta, las comparaciones por pares tienen su propia corrección (Games-Howell o Holm). Con dos grupos, la diferencia es la respuesta que se corrige, así que su intervalo y el del tamaño del efecto llevan el mismo ajuste que la p: el nivel de Bonferroni (1 − α/m) con Holm o Bonferroni y el ajustado a la tasa de falsos descubrimientos (1 − R·α/m, con R respuestas seleccionadas; Benjamini & Yekutieli, 2005) con Benjamini-Hochberg; la tabla dice el nivel. Con Bonferroni y con Benjamini-Hochberg el intervalo excluye el cero exactamente cuando la p corregida es menor que α (con Welch y Yuen, que invierten la prueba). Holm no tiene intervalo propio (Strassburger & Bretz, 2008): un intervalo de Bonferroni sin el cero implica una p de Holm menor que α, pero una respuesta puede salir significativa por Holm con el cero dentro del intervalo; la frase de interpretación lo avisa. Con tres grupos o más, la familia corrige la prueba global de cada respuesta y, si tiene varias respuestas y Holm o Bonferroni, también sus pares: con medias, cada respuesta a α/m (p por m e intervalos a 1 − α/m); con medias recortadas y rangos, los de todas las respuestas juntos (cada par con su prueba y Holm sobre todos ellos, con intervalos de Bonferroni a 1 − α/M, M = número de pares de la familia). En una familia con Benjamini-Hochberg, o de una sola respuesta, los pares llevan solo la corrección de su método dentro de la respuesta (con «Solo si la prueba global es significativa», la p corregida de la prueba global hace de filtro).",
      care  = "Declara las familias antes de mirar los resultados. Si repites el análisis con otras opciones, o analizas otros subconjuntos, esa multiplicidad no está contada."
    ),
    en = list(
      what  = "Each response variable belongs to a family: primary, secondary or exploratory. The p-values are adjusted within each family, not across all of them at once.",
      why   = "The correction has to follow the structure of the questions. Confirmatory hypotheses (primary and secondary) use Holm, which controls the probability of any false positive; exploratory ones use Benjamini-Hochberg, which controls the proportion of false discoveries.",
      means = "Each adjusted p is shown with its method and the family size (m). Within each response, the pairwise comparisons carry their own correction (Games-Howell or Holm). With two groups, the difference is the answer that is corrected, so its interval and that of the effect size carry the same adjustment as the p-value: the Bonferroni level (1 − α/m) with Holm or Bonferroni and the false-discovery-rate-adjusted level (1 − R·α/m, with R selected responses; Benjamini & Yekutieli, 2005) with Benjamini-Hochberg; the table gives the level. With Bonferroni and with Benjamini-Hochberg the interval excludes zero exactly when the corrected p is below α (with Welch and Yuen, which invert the test). Holm has no interval of its own (Strassburger & Bretz, 2008): a Bonferroni interval without zero implies a Holm p below α, but a response can be significant by Holm with zero inside the interval; the interpretation sentence says so. With three groups or more, the family corrects the global test of each response and, when it has several responses and Holm or Bonferroni, their pairs too: with means, each response at α/m (p times m and intervals at 1 − α/m); with trimmed means and ranks, those of every response together (each pair with its own test and Holm over all of them, with Bonferroni intervals at 1 − α/M, M = the number of pairs of the family). In a family with Benjamini-Hochberg, or of a single response, the pairs carry only the correction of their method within the response (with “Only if the global test is significant”, the corrected p of the global test acts as a gate).",
      care  = "Declare the families before looking at the results. If you repeat the analysis with other options, or analyse other subsets, that multiplicity is not accounted for."
    )
  ),

  permutation = list(
    es = list(
      what  = "Análisis de sensibilidad basado en permutaciones: baraja las etiquetas de grupo muchas veces y recalcula un estadístico studentizado (Welch, Welch recortado o sobre rangos, según el estimando) en cada barajado.",
      why   = "Un estadístico studentizado se acerca más que el F clásico a la hipótesis de medias iguales cuando las varianzas difieren, pero no hace exacta la permutación: solo lo es si las distribuciones de los grupos son iguales bajo la hipótesis nula. Con varianzas o formas distintas y pocas unidades puede ser tan liberal como la prueba principal (en la simulación de validación de la app, con 3 grupos de 3 de DE 1, 2 y 3 y ningún efecto, rechaza el 7 % de las veces en lugar del 5 %).",
      means = "Es un p-valor de sensibilidad, no de validación: si no coincide con el principal, el resultado es frágil y debe presentarse como tal; si coincide, no lo confirma cuando las varianzas o las formas de los grupos difieren, porque las dos pruebas pueden equivocarse a la vez y en la misma dirección. Se registran el estadístico, el número de permutaciones y la semilla.",
      care  = "Supone intercambiabilidad de las etiquetas bajo la hipótesis nula. Su valor mínimo es 1/(permutaciones + 1): con 4999, 0,0002. Con grupos muy pequeños se enumeran todas las reordenaciones (permutación exacta) y el p mínimo es el que permite el diseño: con 3 + 3 unidades, 2/20 = 0,1."
    ),
    en = list(
      what  = "Permutation-based sensitivity analysis: shuffles the group labels many times and recomputes a studentized statistic (Welch, trimmed Welch or rank-based, depending on the estimand) for every shuffle.",
      why   = "A studentized statistic stays closer than the classical F to the hypothesis of equal means when the variances differ, but it does not make the permutation exact: it is exact only when the group distributions are equal under the null hypothesis. With different variances or shapes and few units it can be as liberal as the primary test (in the app's validation simulation, with 3 groups of 3 of SD 1, 2 and 3 and no effect, it rejects 7% of the time instead of 5%).",
      means = "It is a sensitivity p-value, not a validation: if it does not agree with the primary one, the result is fragile and must be reported as such; if it agrees, that does not confirm it when the variances or the shapes of the groups differ, because both tests can be wrong at once and in the same direction. The statistic, the number of permutations and the seed are recorded.",
      care  = "It assumes exchangeability of the labels under the null hypothesis. Its minimum value is 1/(permutations + 1): with 4999, 0.0002. With very small groups every allocation is enumerated (exact permutation) and the minimum p is the one the design allows: with 3 + 3 units, 2/20 = 0.1."
    )
  ),

  effect_size = list(
    es = list(
      what  = "Cuantifica la magnitud del efecto, siempre con su intervalo de confianza: d con la DE promedio de los grupos (d_av) o d robusta de AKP en unidades de desviación típica, probabilidad de superioridad para rangos, ω² y ε² como proporción de varianza explicada.",
      why   = "Significación estadística y relevancia práctica son cosas distintas. El intervalo del tamaño del efecto dice qué magnitudes son compatibles con los datos.",
      means = "d_av divide la diferencia de medias por la raíz de la media de las dos varianzas, así que, como Welch, no supone varianzas iguales; su intervalo invierte la t no central en la t y los grados de libertad de Welch, con el mismo ajuste por multiplicidad que la diferencia: en las comparaciones por pares con Games-Howell, con su valor crítico (el cuantil del rango studentizado dividido por √2), así que es simultáneo; con Holm, al nivel de Bonferroni. Por eso excluye el cero exactamente cuando lo excluye el intervalo de la diferencia, y con Games-Howell exactamente cuando el par es significativo. La tabla de pares dice el nivel de cada intervalo. Solo la estimación lleva la corrección de Hedges para muestras pequeñas (J), con los grados de libertad de la media de las dos varianzas; los límites del intervalo, no. El de ω² invierte la F no central; los de d robusta y ε² salen de un bootstrap con semilla fija (solo con al menos 10 unidades por grupo); el de la probabilidad de superioridad es el intervalo de puntuación de Newcombe (2006, método 5), que siempre contiene la estimación. En los pares, estos dos últimos se calculan al nivel de Bonferroni de su comparación, pero no invierten la prueba: cerca del límite de significación pueden no coincidir con ella.",
      care  = "Las etiquetas «pequeño / medio / grande» son convenciones genéricas y están desactivadas por defecto: la relevancia de una magnitud depende de tu campo, no de un umbral universal."
    ),
    en = list(
      what  = "Quantifies the size of the effect, always with its confidence interval: d with the average SD of the groups (d_av) or the AKP robust d in standard-deviation units, probability of superiority for ranks, ω² and ε² as a proportion of explained variance.",
      why   = "Statistical significance and practical relevance are different things. The interval of the effect size says which magnitudes are compatible with the data.",
      means = "d_av divides the difference in means by the square root of the average of the two variances, so, like Welch, it does not assume equal variances; its interval inverts the noncentral t at Welch's t and degrees of freedom, with the same multiplicity adjustment as the difference: in the pairwise comparisons with Games-Howell, at its critical value (the studentized range quantile divided by √2), so it is simultaneous; with Holm, at the Bonferroni level. It therefore excludes zero exactly when the interval of the difference does, and with Games-Howell exactly when the pair is significant. The pairwise table gives the level of each interval. Only the estimate carries Hedges' small-sample correction (J), at the degrees of freedom of the average of the two variances; the limits of the interval do not. That of ω² inverts the noncentral F; those of the robust d and ε² come from a fixed-seed bootstrap (only with at least 10 units per group); that of the probability of superiority is the score interval of Newcombe (2006, Method 5), which always contains the estimate. In the pairs, these last two are computed at the Bonferroni level of their comparison, but they do not invert the test: near the significance threshold they may disagree with it.",
      care  = "The labels “small / medium / large” are generic conventions and are switched off by default: whether a magnitude matters depends on your field, not on a universal threshold."
    )
  ),

  confidence = list(
    es = list(
      what  = "Una valoración alta / moderada / baja de cuánto depende el resultado de cosas que el p-valor no muestra.",
      why   = "Dos p-valores iguales pueden merecer confianzas muy distintas: uno con 30 unidades por grupo y estable ante todos los análisis de sensibilidad, otro con 4 unidades, grupos muy desequilibrados y una observación que lo decide todo.",
      means = "Baja: algún grupo con menos de 5 unidades, desequilibrio de 4:1 o más, posible pseudorreplicación, una observación con influencia desproporcionada o un resultado que cambia de dirección o de conclusión en la sensibilidad. Moderada: n limitado, desequilibrio moderado, asimetría, extremos, exclusiones de más del 20 % o autocorrelación.",
      care  = "No es una medida de significación ni de tamaño del efecto. Los umbrales son heurísticos y se muestran junto a cada grado para que puedas discrepar de ellos."
    ),
    en = list(
      what  = "A high / moderate / low grade of how much the result depends on things the p-value does not show.",
      why   = "Two equal p-values can deserve very different confidence: one with 30 units per group and stable across every sensitivity analysis, another with 4 units, heavily unbalanced groups and one observation that decides everything.",
      means = "Low: a group with fewer than 5 units, imbalance of 4:1 or more, possible pseudoreplication, an observation with disproportionate influence, or a result that changes direction or conclusion in the sensitivity analysis. Moderate: limited n, moderate imbalance, skewness, extremes, exclusions above 20% or autocorrelation.",
      care  = "It is neither a measure of significance nor of effect size. The thresholds are heuristic and are shown next to every grade so you can disagree with them."
    )
  ),

  posthoc = list(
    es = list(
      what  = "Estima cada diferencia entre pares de grupos con el método que corresponde al estimando: Games-Howell para medias, Yuen con Holm para medias recortadas, Mann-Whitney con Holm (desplazamiento de Hodges-Lehmann) para rangos.",
      why   = "Estos métodos controlan por sí mismos el error de familia entre las comparaciones de cada respuesta, así que por defecto se muestran siempre, con independencia de la prueba global. Con varias respuestas en una familia corregida con Holm o Bonferroni, los pares se corrigen además entre las respuestas: con medias, cada respuesta se compara a α/m (Games-Howell, que aprovecha la correlación entre los pares de una respuesta); con medias recortadas y rangos, los pares de todas las respuestas se corrigen juntos (cada par con su prueba y Holm sobre todos ellos, con intervalos de Bonferroni). El error queda controlado sobre los pares de todas las respuestas. Puedes limitarlos a cuando la prueba global sea significativa.",
      means = "La diferencia se calcula como el segundo grupo menos el primero (el orden de los niveles). Games-Howell da intervalos simultáneos; con Holm, los intervalos son de Bonferroni, algo más anchos: un intervalo puede rozar el cero con un p de Holm por debajo de α. El intervalo del tamaño del efecto lleva el mismo ajuste que el de la diferencia, y la tabla dice su nivel.",
      care  = "Para rangos, la estimación es un desplazamiento de localización, no una diferencia de medias, y su interpretación supone distribuciones de forma parecida."
    ),
    en = list(
      what  = "Estimates every pairwise difference with the method matching the estimand: Games-Howell for means, Yuen with Holm for trimmed means, Mann-Whitney with Holm (Hodges-Lehmann shift) for ranks.",
      why   = "These methods control the family-wise error across the comparisons of each response themselves, so by default they are always shown, whatever the omnibus test says. With several responses in a family corrected with Holm or Bonferroni, the pairs are also corrected across the responses: with means, each response is compared at α/m (Games-Howell, which uses the correlation among the pairs of a response); with trimmed means and ranks, the pairs of every response are corrected together (each pair with its own test and Holm over all of them, with Bonferroni intervals). The error is controlled over the pairs of every response. You can restrict them to a significant omnibus test.",
      means = "The difference is the second group minus the first (the order of the levels). Games-Howell gives simultaneous intervals; with Holm the intervals are Bonferroni ones, slightly wider: an interval may touch zero while the Holm p is below α. The interval of the effect size carries the same adjustment as that of the difference, and the table gives its level.",
      care  = "For ranks the estimate is a location shift, not a difference in means, and its interpretation assumes distributions of similar shape."
    )
  ),

  letters = list(
    es = list(
      what  = "Convierte la matriz de comparaciones por pares en letras de agrupación.",
      why   = "Son un resumen compacto que muchas revistas todavía piden, pero pierden la magnitud y la precisión de cada diferencia.",
      means = "Dos grupos que comparten letra no difieren según el p ajustado de su comparación. La letra «a» corresponde al grupo de estimación más alta.",
      care  = "Úsalas como índice, no como resultado: la información está en las estimaciones y sus intervalos. Dependen de α y del método de corrección."
    ),
    en = list(
      what  = "Turns the matrix of pairwise comparisons into grouping letters.",
      why   = "They are a compact summary many journals still ask for, but they lose the size and the precision of every difference.",
      means = "Two groups sharing a letter do not differ according to the adjusted p of their comparison. The letter “a” corresponds to the group with the highest estimate.",
      care  = "Use them as an index, not as a result: the information is in the estimates and their intervals. They depend on α and on the correction method."
    )
  ),

  twoway = list(
    es = list(
      what  = "Ajusta el modelo y ~ A × B, contrasta los efectos principales y la interacción con la prueba de Welch-James (cada celda con su varianza, como el Welch de un factor), y lo descompone en medias de celda, efectos simples de cada factor dentro de cada nivel del otro y contrastes de interacción.",
      why   = "La pregunta interesante de un diseño factorial es cómo cambia el efecto de un factor según el nivel del otro. Una tabla de F no responde a eso; los efectos simples y los contrastes de interacción, con su intervalo, sí.",
      means = "Los contrastes usan errores estándar de tipo Welch (cada celda con su varianza) y grados de libertad de Satterthwaite, con Holm dentro de cada familia e intervalos de Bonferroni. η² parcial se da con su intervalo.",
      care  = "Si la interacción es apreciable, los efectos principales promedian efectos distintos y no deben interpretarse solos: lee los efectos simples."
    ),
    en = list(
      what  = "Fits the model y ~ A × B, tests the main effects and the interaction with the Welch-James test (each cell with its own variance, like the one-way Welch test), and decomposes it into cell means, simple effects of each factor within each level of the other, and interaction contrasts.",
      why   = "The interesting question of a factorial design is how the effect of one factor changes with the level of the other. An F table does not answer it; simple effects and interaction contrasts, with their intervals, do.",
      means = "The contrasts use Welch-type standard errors (each cell with its own variance) and Satterthwaite degrees of freedom, with Holm within each family and Bonferroni intervals. Partial η² is given with its interval.",
      care  = "If the interaction is appreciable, the main effects average different effects and must not be interpreted on their own: read the simple effects."
    )
  ),

  sensitivity = list(
    es = list(
      what  = "Repite la estimación de cada contraste bajo varios escenarios: el análisis principal, el estimando robusto alternativo, sin los valores extremos, con todas las filas excluidas en la depuración y con el filtro de estabilidad cuando se declaró como sensibilidad.",
      why   = "Las decisiones del analista (qué excluir, qué estimando usar) cambian el resultado. Mostrar cuánto lo cambian es la única forma honesta de comunicarlo.",
      means = "Para cada escenario se informa de la estimación, su intervalo, el p, n, el porcentaje excluido y el tamaño del efecto. Cada escenario se clasifica frente al análisis principal como «consistente»; «desplazado», si la estimación cae fuera del intervalo principal o cambia la conclusión (un intervalo excluye el cero y el otro no, o el p queda al otro lado de α), o «INVERTIDO», si cambia el signo y alguno de los dos intervalos excluye el cero. Cada respuesta toma el peor de sus escenarios. En los escenarios, el intervalo bootstrap del tamaño del efecto es el normal con 100 remuestras: basta para mostrarlo y no interviene en la clasificación.",
      care  = "Un escenario que excluye más del 20 % de las unidades se marca: su estimación puede describir otra población. Si el resultado es inestable, dilo en el informe."
    ),
    en = list(
      what  = "Repeats the estimate of every contrast under several scenarios: the primary analysis, the alternative robust estimand, without the extreme values, with all the rows excluded during cleaning, and with the stability filter when it was declared as a sensitivity analysis.",
      why   = "The analyst's decisions (what to exclude, which estimand to use) change the result. Showing how much they change it is the only honest way to report it.",
      means = "Each scenario reports the estimate, its interval, p, n, the percentage excluded and the effect size. Each scenario is classified against the primary analysis as “consistent”; “shifted”, when the estimate falls outside the primary interval or the conclusion changes (one interval excludes zero and the other does not, or p is on the other side of α); or “REVERSED”, when the sign changes and either interval excludes zero. Each response takes the worst of its scenarios. In the scenarios, the bootstrap interval of the effect size is the normal one with 100 resamples: enough to show it, and it plays no part in the classification.",
      care  = "A scenario that excludes more than 20% of the units is flagged: its estimate may describe a different population. If the result is unstable, say so in the report."
    )
  ),

  exclusions = list(
    es = list(
      what  = "Retira observaciones del análisis principal solo por un motivo de control de calidad documentado: fallo del instrumento, valor fuera del intervalo de medida, contaminación, fallo de protocolo, por debajo del límite de detección o artefacto de arranque.",
      why   = "Excluir un valor porque es extremo o porque estorba al resultado no es control de calidad: cambia la pregunta. Los criterios basados en el propio resultado solo se usan como análisis de sensibilidad.",
      means = "Cada exclusión queda registrada con su motivo y se declara en el texto de métodos, el informe y el registro de análisis. El análisis de sensibilidad repite la estimación con todas las filas.",
      care  = "Decide los criterios ANTES de mirar los resultados. Si el resultado cambia al reincorporar las filas excluidas, eso forma parte del resultado."
    ),
    en = list(
      what  = "Removes observations from the primary analysis only for a documented quality-control reason: instrument failure, value outside the measurement range, contamination, protocol failure, below the limit of detection, or a start-up artefact.",
      why   = "Excluding a value because it is extreme, or because it gets in the way of the result, is not quality control: it changes the question. Outcome-based criteria are only used as sensitivity analyses.",
      means = "Every exclusion is recorded with its reason and declared in the methods text, the report and the analysis record. The sensitivity analysis repeats the estimate with all the rows.",
      care  = "Decide the criteria BEFORE looking at the results. If the result changes when the excluded rows are restored, that is part of the result."
    )
  ),

  plot_groups = list(
    es = list(
      what  = "Las observaciones individuales de cada grupo, con su media y su intervalo de confianza al nivel 1 − α del análisis (la media recortada o la mediana si ese es el estimando; el pie de la figura lo dice) y, con 5 o más unidades por grupo, un diagrama de caja tenue. Nunca barras solas.",
      why   = "Con n pequeño el lector debe ver los puntos reales: una barra o una caja con tres valores esconde lo poco que hay (Weissgerber et al., 2015). La media con su intervalo es lo que el análisis principal estima.",
      means = "El punto grande y la barra son la media y su intervalo; la caja, cuando aparece, marca los cuartiles y la mediana. Las letras, si se muestran, resumen las comparaciones por pares.",
      care  = "Que dos intervalos se solapen no significa que la diferencia no sea significativa: la comparación correcta es el intervalo de la diferencia, en la tabla de comparaciones."
    ),
    en = list(
      what  = "The individual observations of each group, with their mean and its confidence interval at the 1 − α level of the analysis (the trimmed mean or the median when that is the estimand; the caption of the figure says which) and, with 5 or more units per group, a faint box plot. Never bars alone.",
      why   = "With a small n the reader must see the actual points: a bar or a box drawn from three values hides how little there is (Weissgerber et al., 2015). The mean with its interval is what the primary analysis estimates.",
      means = "The large dot and the bar are the mean and its interval; the box, when drawn, marks the quartiles and the median. The letters, when shown, summarise the pairwise comparisons.",
      care  = "Two overlapping intervals do not mean the difference is not significant: the correct comparison is the interval of the difference, in the comparisons table."
    )
  ),

  plot_interaction = list(
    es = list(
      what  = "Media e intervalo de confianza del 95 % de cada combinación de los dos factores, unidas por líneas, con las unidades individuales detrás.",
      why   = "Es la forma más directa de ver una interacción antes de leer sus contrastes.",
      means = "Líneas paralelas sugieren que no hay interacción; líneas que se cruzan o divergen sugieren que sí.",
      care  = "Es una ayuda visual, no una prueba: la respuesta formal está en los contrastes de interacción."
    ),
    en = list(
      what  = "Mean and 95% confidence interval of every combination of the two factors, joined by lines, with the individual units behind them.",
      why   = "It is the most direct way to see an interaction before reading its contrasts.",
      means = "Parallel lines suggest there is no interaction; crossing or diverging lines suggest there is one.",
      care  = "It is a visual aid, not a test: the formal answer is in the interaction contrasts."
    )
  ),

  control = list(
    es = list(
      what  = "Compara cada tratamiento solo con el control: k − 1 comparaciones en lugar de todos los pares, cada una con la t de Welch. Con medias, los p ajustados y los intervalos simultáneos salen del mismo nivel crítico, el del máximo de las |t| (Dunnett con varianzas distintas, cada |t| en la escala de su propia t de Welch), así que un intervalo sin el cero va siempre con un p ajustado menor que α; con medias recortadas y rangos, Holm e intervalos de Bonferroni.",
      why   = "Es la pregunta de la mayoría de los ensayos con un control, y una familia más pequeña corrige menos. El máximo de las |t| aprovecha que todas las comparaciones comparten el control y da intervalos más estrechos que los de Bonferroni; su distribución se obtiene por bootstrap paramétrico con una semilla fija, sin paquetes adicionales (Dunnett, 1955; Hasler & Hothorn, 2008).",
      means = "Cada diferencia se lee como tratamiento − control. Los intervalos son simultáneos al 1 − α: con α = 0,05, todos los tratamientos a la vez al 95 %. Con varias respuestas en una familia con Holm o Bonferroni, cada respuesta se compara además a α/m (m respuestas): con dos respuestas, al 97,5 %.",
      care  = "Las letras de agrupación no se calculan: resumen todos los pares, y aquí no se han comparado los tratamientos entre sí."
    ),
    en = list(
      what  = "Compares each treatment with the control only: k − 1 comparisons instead of every pair, each with Welch's t. With means, the adjusted p-values and the simultaneous intervals come from the same critical level, that of the maximum |t| (Dunnett with unequal variances, each |t| on the scale of its own Welch t), so an interval without zero always comes with an adjusted p below α; with trimmed means and ranks, Holm and Bonferroni intervals.",
      why   = "It is the question of most trials with a control, and a smaller family needs less correction. The maximum |t| uses the fact that every comparison shares the control and gives narrower intervals than Bonferroni's; its distribution is obtained by a parametric bootstrap with a fixed seed, without extra packages (Dunnett, 1955; Hasler & Hothorn, 2008).",
      means = "Each difference reads treatment − control. The intervals are simultaneous at 1 − α: with α = 0.05, all the treatments at once at 95%. With several responses in a family with Holm or Bonferroni, each response is also compared at α/m (m responses): with two responses, at 97.5%.",
      care  = "Grouping letters are not computed: they summarise every pair, and the treatments were not compared with each other here."
    )
  ),

  pct_change = list(
    es = list(
      what  = "El cambio de cada tratamiento en porcentaje de la media del control, 100 · (tratamiento / control − 1), con su intervalo.",
      why   = "Es la escala en la que suele razonarse en el laboratorio («un 18 % más»), y su intervalo tiene en cuenta que la media del control también es incierta: el intervalo de Fieller para una razón de medias (Dilba et al., 2006; Fieller, 1954).",
      means = "«+18 % [IC 95 %: 6 %, 31 %]» significa que los datos son compatibles con aumentos de entre el 6 % y el 31 % respecto al control. Si la media del control es demasiado imprecisa, el intervalo de Fieller no está acotado y así se dice («IC no acotado»), junto a la estimación: los datos son compatibles con cambios de cualquier tamaño. No se sustituye por otro estimando (como la razón de medias geométricas), que respondería a otra pregunta.",
      care  = "No se define si la media del control es cero o negativa. Un intervalo asimétrico es lo esperable en una razón, no un error."
    ),
    en = list(
      what  = "The change of each treatment as a percentage of the control mean, 100 · (treatment / control − 1), with its interval.",
      why   = "It is the scale laboratories usually reason on (“18% more”), and its interval accounts for the control mean being uncertain too: Fieller's interval for a ratio of means (Dilba et al., 2006; Fieller, 1954).",
      means = "“+18% [95% CI: 6%, 31%]” means the data are compatible with increases of 6% to 31% over the control. When the control mean is too imprecise, Fieller's interval is unbounded and that is what is said (“unbounded CI”), next to the estimate: the data are compatible with changes of any size. It is not replaced by another estimand (such as the ratio of geometric means), which would answer a different question.",
      care  = "It is not defined when the control mean is zero or negative. An asymmetric interval is what a ratio should give, not an error."
    )
  ),

  equivalence = list(
    es = list(
      what  = "Dos pruebas unilaterales (TOST): ¿queda la razón tratamiento/control por encima de 1 − margen y por debajo de 1 + margen? (Lakens, 2017; Schuirmann, 1987).",
      why   = "Un p alto en la prueba de diferencia no demuestra que no haya diferencia: solo dice que no se detectó. La equivalencia hay que demostrarla con su propia prueba y un margen decidido antes de ver los datos.",
      means = "«Equivalencia demostrada» significa que las dos pruebas unilaterales rechazan, con p ajustado por Holm: la diferencia es menor que el margen. «No demostrada» significa que el intervalo es más ancho que el margen, no que los grupos difieran.",
      care  = "Nunca se concluye que los grupos sean «iguales». Con pocas unidades, casi ningún margen razonable es demostrable: eso es información sobre la precisión, no sobre el tratamiento."
    ),
    en = list(
      what  = "Two one-sided tests (TOST): does the treatment/control ratio lie above 1 − margin and below 1 + margin? (Lakens, 2017; Schuirmann, 1987).",
      why   = "A high p in the difference test does not show there is no difference: it only says none was detected. Equivalence must be shown with its own test and a margin chosen before seeing the data.",
      means = "“Equivalence shown” means both one-sided tests reject, with a Holm-adjusted p: the difference is smaller than the margin. “Not shown” means the interval is wider than the margin, not that the groups differ.",
      care  = "The groups are never concluded to be “equal”. With few units hardly any reasonable margin can be shown: that is information about precision, not about the treatment."
    )
  ),

  planning = list(
    es = list(
      what  = "La diferencia más pequeña que un ensayo con n unidades por grupo detectaría con una potencia del 80 %, con la variabilidad observada y α dividido entre las comparaciones de la familia: los pares (o los tratamientos frente al control) con tres grupos o más, multiplicados por el número de respuestas cuando la familia tiene varias y Holm o Bonferroni; con dos grupos, las respuestas de su familia de hipótesis (Bonferroni, también con Benjamini-Hochberg, cuyo nivel en el ensayo siguiente no se conoce de antemano pero nunca baja de α/m). La potencia es la exacta de la t de Welch, cuyos grados de libertad se estiman de los datos: con pocas unidades pide una diferencia mayor que la fórmula de la t de Student (con 3 + 3, un 14 % mayor).",
      why   = "Es la forma útil de usar la variabilidad de este ensayo: decidir cuántas unidades necesita el siguiente para detectar la diferencia que importa (Lakens, 2022).",
      means = "Si la diferencia que te interesa es menor que la de la fila de tu n, el ensayo siguiente necesita más unidades; mira qué n la alcanza.",
      care  = "Es para planificar el siguiente ensayo, no para justificar el anterior: calcular la «potencia observada» de un resultado ya obtenido no añade información. La DE observada con pocas unidades es a su vez imprecisa."
    ),
    en = list(
      what  = "The smallest difference a trial with n units per group would detect with 80% power, given the observed variability and α divided by the comparisons of the family: the pairs (or the treatments against the control) with three groups or more, times the number of responses when the family has several and Holm or Bonferroni; with two groups, the responses of its hypothesis family (Bonferroni, also with Benjamini-Hochberg, whose level in the next trial is not known in advance but is never below α/m). The power is the exact one of Welch's t, whose degrees of freedom are estimated from the data: with few units it needs a larger difference than the formula of Student's t (14% larger with 3 + 3).",
      why   = "It is the useful way to use this trial's variability: deciding how many units the next one needs to detect the difference that matters (Lakens, 2022).",
      means = "If the difference you care about is smaller than the one on the row of your n, the next trial needs more units; see which n reaches it.",
      care  = "It is for planning the next trial, not for justifying the last one: the “observed power” of a result already obtained adds no information. The observed SD from few units is itself imprecise."
    )
  ),

  small_n = list(
    es = list(
      what  = "Con 4 unidades o menos por grupo, varias herramientas dejan de funcionar y la aplicación lo dice en lugar de ocultarlo.",
      why   = "La media recortada al 20 % no recorta nada, el intervalo de Hodges-Lehmann puede no existir al nivel pedido y una permutación exacta tiene tan pocas reordenaciones que su p mínimo puede superar α.",
      means = "Con este número de unidades, el intervalo de confianza es la información principal; el p-valor apenas discrimina (Wasserstein et al., 2019).",
      care  = "Presenta los puntos individuales y la estimación con su intervalo; una conclusión del tipo «significativo / no significativo» con n = 3 dice muy poco."
    ),
    en = list(
      what  = "With 4 units or fewer per group, several tools stop working and the application says so instead of hiding it.",
      why   = "The 20% trimmed mean trims nothing, the Hodges-Lehmann interval may not exist at the requested level, and an exact permutation has so few allocations that its minimum p can exceed α.",
      means = "With this number of units, the confidence interval is the main information; the p-value hardly discriminates (Wasserstein et al., 2019).",
      care  = "Show the individual points and the estimate with its interval; a “significant / not significant” conclusion with n = 3 says very little."
    )
  ),

  diagnostics_plot = list(
    es = list(
      what  = "Gráfico cuantil-cuantil de los residuos y residuos frente a valores ajustados.",
      why   = "Son el diagnóstico principal de la forma de la distribución: con n pequeño, Shapiro-Wilk y Levene detectan poco, y con n grande detectan demasiado.",
      means = "En el gráfico cuantil-cuantil los puntos deberían seguir la diagonal. En el de residuos, la dispersión debería ser parecida en todos los grupos (si no lo es, Welch ya lo tiene en cuenta).",
      care  = "Con pocas observaciones estos gráficos son ruidosos; busca desviaciones claras, no imperfecciones."
    ),
    en = list(
      what  = "Quantile-quantile plot of the residuals, and residuals against fitted values.",
      why   = "They are the main diagnostic of the shape of the distribution: with a small n Shapiro-Wilk and Levene detect little, and with a large n they detect too much.",
      means = "In the Q-Q plot the points should follow the diagonal. In the residual plot the spread should be similar across groups (if it is not, Welch already accounts for it).",
      care  = "With few observations these plots are noisy; look for clear departures, not for imperfections."
    )
  )
)

#' Paragraph describing what the application actually did, ready for a methods
#' section. Built from the options and results that were really used, never
#' from defaults.
#'
#' @param state the whole analysis state (see mod_analysis.R).
## --- Tanda 5 (02-10-2026): the sentences of the complementary analyses and of
## the edited cells follow the paragraph of the design (t5_methods_sentences(),
## ui_tanda5.R).
methods_paragraph <- function(state, lang = DEFAULT_LANG) {
  ## Tanda 3 (N20, N21): the sentences of the censored responses analysed
  ## with survival methods, of the two-stage procedures and of the runs
  ## (t3_methods_sentences(), ui_tanda3.R) follow the paragraph of each kind
  base <- methods_paragraph_core(state, lang)
  extra <- c(t3_methods_sentences(state, lang), t5_methods_sentences(state, lang))
  paste(c(base, extra)[nzchar(c(base, extra))], collapse = " ")
}
## --- end of Tanda 5 -------------------------------------------------------------

#' The paragraph of each kind of analysis (before tanda 3, methods_paragraph()).
methods_paragraph_core <- function(state, lang = DEFAULT_LANG) {
  # tanda 2a: categorical and count responses, non-linear curves (ui_tanda2a.R)
  if (!is.null(state$categorical) || !is.null(state$nonlinear)) {
    return(t2a_methods_paragraph(state, lang))
  }
  if (!is.null(state$reactor)) return(reactor_methods_paragraph(state, lang))
  if (!is.null(state$block)) return(block_methods_paragraph(state, lang))
  if (!is.null(state$dose)) return(dose_methods_paragraph(state, lang))
  if (!is.null(state$paired)) return(paired_methods_paragraph(state, lang))
  if (!is.null(state$curves)) return(curves_methods_paragraph(state, lang))
  if (!is.null(state$t2b)) return(t2b_methods_paragraph(state, lang))  # tanda 2b (N19)
  res <- state$oneway
  # the correlation alone (modules "cor"; BioTracker, decision 1 of 27-10)
  if (is.null(res)) return(correlation_methods_paragraph(state, lang))
  o <- state$options %||% list()
  g <- res$global
  L <- function(key, ...) tr(key, lang, ...)

  tests <- unique(g$Test[!is.na(g$Test) & g$Test != "not_applicable"])
  test_names <- paste(tr_vec(paste0("test_", tests), lang), collapse = ", ")
  conf <- round(100 * (1 - (o$alpha %||% res$alpha %||% 0.05)))
  # Which tested responses had an exact permutation test (older results have
  # no such column: none).
  tested <- !is.na(g$Test) & g$Test != "not_applicable"
  perm_exact <- (g$Perm_exact %||% rep(FALSE, nrow(g)))[tested] %in% TRUE
  sens_long <- state$sensitivity$long
  sens_scen <- if (!is.null(sens_long)) {
    setdiff(intersect(SENS_SCENARIOS, sens_long$Scenario), "primary")
  } else character(0)
  # Against the control only if some response kept it: one whose control
  # level was missing fell back to every pair (its own $comparisons).
  vs_control <- identical(res$comparisons, "control") &&
    any(vapply(res$results, function(r) {
      identical(r$comparisons %||% res$comparisons, "control")
    }, logical(1)))

  # Pairwise comparisons exist only with more than two groups.
  any_k3 <- any(g$k[tested] > 2, na.rm = TRUE)

  parts <- c(
    L("meth_software", r = R_version_string(), app = APP_NAME,
      version = APP_VERSION),
    L(paste0("meth_estimand_", res$estimand %||% "mean"), tests = test_names,
      tr = TRIM_DEFAULT * 100),
    if (vs_control && !is.null(res$control)) {
      # several treatments: the maximum |t| (NA-14); one: Welch's t itself
      c(if (max(res$control$m) > 1) {
          L("meth_control_maxt", level = res$control$Control[1],
            m = max(res$control$m), B = CONTROL_MAXT_B)
        } else L("meth_control_sing", level = res$control$Control[1]),
        # and at α/m across the responses of the family (NA-3)
        if (any(!is.na(res$control$Family_m %||% NA))) L("meth_control_family_maxt"))
    } else if (vs_control) {
      # Trimmed means or ranks: the same family against the control, without
      # the percentage change (which belongs to the means). With two groups
      # it is one comparison: no Holm, no Bonferroni.
      L(if (any_k3) "meth_control_pairs" else "meth_control_pairs_sing",
        level = res$reference %||% res$desc$Group[1] %||% "-")
    } else if (any_k3) {
      pairwise_sentence(res, lang)
    },
    # rank pairs that went to Dunn, with its permutation p (NA-4)
    if (any(vapply(res$results %||% list(), function(r) isTRUE(r$rank_dunn),
                   logical(1)))) {
      L("meth_ph_dunn", B = DUNN_MC_B)
    },
    if (isTRUE(res$tost) && !is.null(res$control)) {
      L("meth_tost", margin = res$tost_margin)
    },
    es_methods_sentence(res, conf, lang),
    L("meth_diag"),
    value_exclusion_sentence(state, lang),
    unit_sentence(state, lang),
    validation_sentence(state, lang),
    families_sentence(res, lang, source = state),
    # Small groups get the exact test and larger ones the random draws; a
    # family can hold both, and the sentence says which got which.
    if (isTRUE((o$n_perm %||% 0) > 0)) {
      stat <- tr(PERM_STATISTICS[[res$estimand %||% "mean"]], lang)
      n_exact <- paste(unique(g$N_perm[tested][perm_exact]), collapse = ", ")
      n_random <- format(o$n_perm, big.mark = if (lang == "es") " " else ",")
      if (length(perm_exact) && all(perm_exact)) {
        L("meth_perm_exact", n = n_exact, stat = stat)
      } else if (any(perm_exact)) {
        L("meth_perm_mixed", n = n_exact, stat = stat, nperm = n_random,
          seed = o$seed,
          vars = paste(column_label(state, g$Parameter[tested][perm_exact], lang),
                       collapse = ", "))
      } else {
        L("meth_perm", n = n_random, seed = o$seed, stat = stat)
      }
    },
    if (small_n_results(res)) L("meth_small_n", n = SMALL_N_MAX),
    # Welch / Games-Howell with a very small group among larger ones (N13).
    if (any(vapply(seq_len(nrow(g)), function(i) {
      tested[i] && welch_small_group_risk(g$Estimand[i], g$k[i], g$n_min[i],
                                          g$n_max[i], isTRUE(g$Small_noisier[i]))
    }, logical(1)))) L("meth_welch_small_group"),
    # Trimmed means on five units or fewer, as the estimand or as the robust
    # scenario of the sensitivity analysis: approximate (NA-9)
    if ((identical(res$estimand, "trimmed") ||
         ("robust" %in% sens_scen && identical(ROBUST_ALTERNATIVE[[res$estimand %||% "mean"]],
                                               "trimmed"))) &&
        any(vapply(seq_len(nrow(g)), function(i) tested[i] && trim_few(g$n_min[i]),
                   logical(1)))) {
      L("meth_trim_few", n = TRIM_FEW_N_MAX)
    },
    # Only the scenarios that produced contrasts: with every group of 4 units
    # or fewer there may be none besides the primary analysis.
    if (length(sens_scen)) {
      scen <- tr_vec(paste0("scen_", sens_scen), lang)
      # Named inside a sentence, so they lose their capital.
      substr(scen, 1, 1) <- tolower(substr(scen, 1, 1))
      paste(c(L("meth_sens", scen = paste(scen, collapse = ", ")),
              # their bootstrap intervals, the light ones of boot_ci() (NB-6)
              if (any(sens_long$Scenario != "primary" &
                      sens_long$ES_type %in% c("akp_d", "epsilon2_rank") &
                      is.finite(sens_long$ES_low))) {
                L("meth_sens_boot", b = BOOT_SE_B[["min"]])
              }), collapse = " ")
    },
    twoway_methods_sentence(state, lang),
    correlation_sentence(state, lang),
    data_handling_sentence(state, lang),
    L("meth_alpha", alpha = format(o$alpha %||% res$alpha,
                                   decimal.mark = if (lang == "es") "," else ".")),
    # The descriptive intervals stay at 95 % (N8, 2.4.0); said when α is not
    # the one that makes them coincide.
    if (!isTRUE(all.equal(o$alpha %||% res$alpha %||% 0.05, 0.05))) {
      L("meth_desc_ci95",
        conf = format(100 * (1 - (o$alpha %||% res$alpha)),
                      decimal.mark = if (lang == "es") "," else "."))
    }
  )
  paste(parts[nzchar(parts)], collapse = " ")
}

#' Whether the data are of a BMP test (biochemical methane potential): a
#' column called so, or measured as methane per gram of solids («NmL CH4/g
#' SV»), in its name, its label or its unit; any column of the file, since
#' the analysis of a BMP test may be of the removal of solids alone. Only
#' then is the BMP guideline of Holliger et al. (2016) cited for the
#' validation controls (Numora 2.0.0: it was cited for any assay, the bottles
#' of methanol too).
bmp_assay <- function(state) {
  cols <- unique(c(state$vars$responses, names(state$data),
                   vapply(bt_responses_of(state) %||% list(),
                          function(r) bt_chr(r$column), character(1))))
  if (!length(cols)) return(FALSE)
  txt <- c(cols, response_label(state, cols, "es"), response_label(state, cols, "en"),
           response_unit(state, cols))
  any(grepl("\\bBMP\\b|biometano|biomethane|methane potential|potencial de metano|CH[4₄].*\\b(SV|VS)\\b",
            txt, ignore.case = TRUE, perl = TRUE))
}

#' What was done with the validation controls, as a methods sentence (Numora
#' 2.6.0, N10): set aside and described, or included at the analyst's
#' request. Nothing when there were none.
validation_sentence <- function(state, lang = DEFAULT_LANG) {
  v <- state$validation
  if (is.null(v) || !length(v$levels)) return("")
  lv <- paste(v$levels, collapse = ", ")
  switch(v$status %||% "none",
         out = tr(if (bmp_assay(state)) "meth_validation_out_bmp" else "meth_validation_out",
                  lang, levels = lv),
         in_family = tr("meth_validation_in_family", lang, levels = lv),
         "")
}

#' Whether any observation was excluded because of its value, as a methods
#' sentence (Numora 2.4.0, to-do N8).
#'
#' Until then the methods paragraph always said that none was. It is not true
#' when a rule of step 3 reads an analysed response itself (e.g. "below the
#' limit of detection" on that column), when rows were excluded by hand for a
#' reason that is a value (below the limit of detection, outside the range),
#' or when the stability filter was applied as quality control with a
#' criterion on values ("mad", "diff"; "tail" keeps positions). Those are
#' named, and the full-data scenario, when it was run, is said to restore them.
value_exclusion_sentence <- function(state, lang = DEFAULT_LANG) {
  L <- function(key, ...) tr(key, lang, ...)
  responses <- state$vars$responses %||% character(0)
  ex <- state$exclusions
  what <- character(0)
  rules <- Filter(function(r) {
    isTRUE(r$column %in% responses) && !isTRUE(r$op %in% RULE_OPS_ANY)
  }, ex$rules %||% list())
  for (r in rules) what <- c(what, L("meth_value_rule", rule = rule_text(r, lang)))
  n_manual <- length(ex$manual %||% integer(0))
  if (n_manual > 0 && isTRUE(ex$manual_reason %in% c("below_lod", "outside_range"))) {
    what <- c(what, L("meth_value_manual", n = n_manual,
                      reason = tr(paste0("qc_", ex$manual_reason), lang)))
  }
  f <- state$filter
  if (isTRUE(f$enabled) && identical(f$role, "qc") &&
      isTRUE(f$method %in% c("mad", "diff", "periods"))) {
    what <- c(what, L("meth_value_filter",
                      ref = column_label(state, f$ref, lang)))
  }
  if (!length(what)) return(L("meth_no_value_exclusion"))
  full <- "full_data" %in% (state$sensitivity$long$Scenario %||% character(0))
  L(if (full) "meth_value_exclusion_full" else "meth_value_exclusion",
    what = paste(what, collapse = "; "))
}

#' The factorial model, as a methods sentence naming the test each response
#' really got: Welch-James, or the classical F with the reason it replaced
#' Welch-James (Test_reason of two_way_anova()), and, when the contrasts were
#' corrected across the responses of a family (NA-5), how. "" without a
#' fitted model.
twoway_methods_sentence <- function(state, lang = DEFAULT_LANG) {
  tests <- twoway_tests_sentence(state, lang)
  if (!nzchar(tests)) return(tests)
  ct <- state$twoway$contrasts
  if (is.null(ct) || is.null(ct$Family_responses)) return(tests)
  across <- ct[!is.na(ct$Family_responses) & ct$Family_responses > 1, , drop = FALSE]
  if (!nrow(across)) return(tests)
  tab <- state$twoway$table
  fams <- unique(tab$Family[match(across$Parameter, tab$Parameter)])
  fams <- fams[!is.na(fams)]
  paste(tests, tr("meth_twoway_contrasts_family", lang,
                  families = and_list(tolower(vapply(paste0("role_", fams), tr, "", lang = lang)), lang),
                  method = and_list(unname(adjust_label(unique(across$P_adjust_method), lang)), lang)))
}

twoway_tests_sentence <- function(state, lang = DEFAULT_LANG) {
  tab <- state$twoway$table
  if (is.null(tab) || !nrow(tab)) return("")
  L <- function(key, ...) tr(key, lang, ...)
  first <- tab[!duplicated(tab$Parameter), , drop = FALSE]
  # Results saved before 2.4.0 have no reason: the classical F was a fallback.
  reason <- first$Test_reason %||% rep("wj_unavailable", nrow(first))
  classical <- first$Test_type != "welch_james"
  why_key <- function(r) {
    if (identical(r, "pairs")) "meth_twoway_why_pairs" else "meth_twoway_why_unavailable"
  }
  if (!any(classical)) return(L("meth_twoway_wj"))
  if (all(classical)) {
    whys <- unique(vapply(reason, why_key, character(1)))
    return(L("meth_twoway_classical",
             why = paste(vapply(whys, L, character(1)), collapse = "; ")))
  }
  groups <- split(first$Parameter[classical],
                  vapply(reason[classical], why_key, character(1)))
  some <- vapply(names(groups), function(k) {
    L("meth_twoway_classical_some",
      vars = paste(column_label(state, groups[[k]], lang), collapse = ", "),
      why = L(k))
  }, character(1))
  paste(c(L("meth_twoway_wj"), some), collapse = " ")
}

#' The pairwise comparisons, as a methods sentence naming only the method of
#' the estimand that was analysed (Games-Howell, Yuen or Mann-Whitney with
#' Holm) and when the pairs were estimated. Only called with more than two
#' groups in some response.
pairwise_sentence <- function(res, lang = DEFAULT_LANG) {
  mode <- res$pairwise %||% "always"
  if (identical(mode, "never")) return(tr("meth_pairwise_never", lang))
  est <- res$estimand %||% "mean"
  main <- tr(paste0("meth_pairwise_", mode, "_m"), lang,
             method = tr(paste0("meth_ph_", est), lang))
  # Whether the pairs were also corrected across the responses of their
  # family (family_pairs_pool(), NA-3): said only for the responses with
  # pairs. Means at α/m with their own method; trimmed means and ranks
  # together with the pairs of the other responses.
  g <- res$global
  if (is.null(g) || is.null(g$Family_size)) return(main)
  with_pairs <- g[!is.na(g$k) & g$k > 2 & !is.na(g$Test) & g$Test != "not_applicable",
                  , drop = FALSE]
  across <- vapply(seq_len(nrow(with_pairs)), function(i) pairs_in_family(with_pairs[i, ]),
                   logical(1))
  multi_within <- any(!across & !is.na(with_pairs$Family_size) & with_pairs$Family_size > 1)
  if (!any(across) || identical(est, "mean")) {
    return(paste(c(main,
                   if (any(across)) tr("meth_pairs_family_mean", lang),
                   if (multi_within) tr("meth_pairs_within", lang)), collapse = " "))
  }
  meths <- unique(with_pairs$P_adjust_method[across])
  pooled <- tr("meth_pairs_family", lang,
               tests = tr(paste0("meth_pool_", est), lang),
               method = and_list(unname(vapply(meths, function(m) {
                 ADJUST_NAMES[[m]] %||% m
               }, character(1))), lang))
  within <- with_pairs[!across, , drop = FALSE]
  paste(c(
    # the method of the responses whose pairs are corrected within, or only
    # when the pairs are shown
    if (nrow(within)) main else tr(paste0("meth_pairwise_", mode, "_pool"), lang),
    pooled,
    if (multi_within) tr("meth_pairs_within", lang)), collapse = " ")
}

#' "a, b and c" in the language of the interface.
and_list <- function(x, lang = DEFAULT_LANG) {
  x <- as.character(x)
  if (length(x) < 2) return(paste(x, collapse = ""))
  paste(paste(x[-length(x)], collapse = ", "), tr("word_and", lang),
        x[length(x)])
}

#' The intervals of the estimates and effect sizes, as a methods sentence
#' that names only the interval methods of the effect sizes that were reported
#' (the rows of the global table, and the pairs and control comparisons that
#' were shown) and the Hodges-Lehmann interval when it was computed.
es_methods_sentence <- function(res, conf, lang = DEFAULT_LANG) {
  g <- res$global
  tested <- !is.na(g$Test) & g$Test != "not_applicable"
  es_types <- unique(stats::na.omit(c(
    g$ES_type[tested & is.finite(g$Effect_size)],
    res$posthoc$ES_type[is.finite(res$posthoc$Effect_size %||% numeric(0))],
    res$control$ES_type[is.finite(res$control$Effect_size %||% numeric(0))])))
  est_types <- unique(stats::na.omit(c(g$Est_type[tested], res$posthoc$Est_type)))
  boot <- intersect(c("epsilon2_rank", "akp_d"), es_types)
  phrases <- c(
    if ("d_av" %in% es_types) tr("meth_ci_d_av", lang),
    if ("omega2_welch" %in% es_types) tr("meth_ci_omega2", lang),
    if ("prob_superiority" %in% es_types) tr("meth_ci_newcombe", lang),
    if (length(boot)) {
      # with thousands of units, the normal interval of boot_ci() (NC-7)
      n_pct <- boot_percentile_max_n()
      paste0(tr("meth_ci_boot", lang,
                what = and_list(tr_vec(paste0("meth_ci_what_", boot), lang), lang)),
             if (any(g$N > n_pct, na.rm = TRUE)) {
               paste0(" (", tr("meth_ci_boot_normal", lang, n = n_pct,
                               bmin = BOOT_SE_B[["min"]], bmax = BOOT_SE_B[["max"]]), ")")
             })
    },
    if ("hl_shift" %in% est_types) tr("meth_ci_hl", lang)
  )
  if (!length(phrases)) {
    return(if (length(est_types)) tr("meth_es_plain", lang, conf = conf))
  }
  paste(c(tr("meth_es_list", lang, conf = conf, list = and_list(phrases, lang)),
          pairwise_es_sentence(res, conf, lang)), collapse = " ")
}

#' How the intervals of the pairwise effect sizes were adjusted (Numora 2.4.0,
#' to-do N4): at the Games-Howell critical value, or at the Bonferroni
#' level of the difference; NULL when no pairwise effect size was shown.
pairwise_es_sentence <- function(res, conf, lang = DEFAULT_LANG) {
  with_ci <- function(x) {
    if (is.null(x) || !nrow(x)) return(0L)
    sum(is.finite(x$ES_low) & is.finite(x$ES_high))
  }
  ph <- res$posthoc
  ok <- if (with_ci(ph)) is.finite(ph$ES_low) & is.finite(ph$ES_high)
  # the maximum |t| against the control (NA-14) has simultaneous intervals of
  # its own, not those of Games-Howell
  ph_type <- if (length(ok)) {
    ifelse(ph$Method[ok] %in% "Welch (Dunnett)", "maxt", ph$ES_CI_type[ok])
  }
  types <- unique(c(ph_type,
                    # the control family: d_av at the level of the maximum |t|
                    # (with two groups its m is the family of responses, N5,
                    # said by families_sentence())
                    if (with_ci(res$control) &&
                        any(res$control$m > 1 & res$control$Parameter %in%
                              res$global$Parameter[res$global$k > 2],
                            na.rm = TRUE))
                      "maxt"))
  border <- intersect(c("akp_d", "prob_superiority"),
                      if (length(ok)) ph$ES_type[ok])
  c(if ("simultaneous" %in% types) tr("meth_es_adj_gh", lang, conf = conf),
    if ("maxt" %in% types) tr("meth_es_adj_maxt", lang, conf = conf),
    if ("bonferroni" %in% types) tr("meth_es_adj_bonf", lang),
    if (length(border)) {
      tr("meth_es_adj_border", lang, what = and_list(
        tr_vec(paste0("meth_es_what_", border), lang), lang))
    })
}

#' How the experimental unit was handled, as a methods sentence, followed by
#' the rows filled down and the rows left out for lack of an identifier.
unit_sentence <- function(state, lang = DEFAULT_LANG) {
  u <- state$unit
  if (is.null(u)) return(NULL)
  st <- u$structure$status %||% "no_id"
  main <- if (unit_id_candidate(u)) {
    cand <- u$structure$candidates
    tr("meth_unit_no_id_candidate", lang, cols = paste(cand, collapse = ", "),
       col = cand[1], n_rows = u$structure$cand_rows %||% "-",
       n_units = u$structure$cand_units %||% "-")
  } else if (st %in% c("no_id", "unique")) {
    tr(paste0("meth_unit_", st), lang)
  } else {
    args <- u$decision$args %||% list()
    tr(paste0("meth_unit_", u$class %||% "none"), lang,
       n_before = args$n_before %||% "-", n_after = args$n_after %||% "-")
  }
  if (st == "no_id") return(main)
  n_fill <- u$structure$n_filled %||% 0L
  n_miss <- u$structure$n_missing_id %||% 0L
  paste(c(main,
          if (n_fill > 0) tr("meth_unit_id_filled", lang, n = n_fill),
          if (n_miss > 0) tr("meth_unit_missing_id", lang, n = n_miss)),
        collapse = " ")
}

#' The hypothesis families and their corrections, as a methods sentence.
#'
#' @param source what the labels of the responses are read from (the analysis
#'   state; column_label()). NULL keeps the column names.
families_sentence <- function(res, lang = DEFAULT_LANG, source = NULL) {
  g <- res$global
  if (is.null(g) || !nrow(g) || is.null(g$Family)) return(NULL)
  # the censored responses count in the same families (F-3, 18-10-2026)
  cg <- if (is.list(source)) source$censored_surv$global
  if (is.null(cg$Family)) cg <- NULL
  fams <- unique(c(g$Family, cg$Family))
  fams <- fams[!is.na(fams)]
  parts <- vapply(fams, function(f) {
    rows <- g[g$Family %in% f, , drop = FALSE]
    crow <- cg[cg$Family %in% f, , drop = FALSE]
    m <- if (nrow(rows)) rows$Family_size[1] else crow$m[1]
    meth <- if (nrow(rows)) rows$P_adjust_method[1] else crow$P_adjust_method[1]
    tr_n("meth_family_one", m, lang,
         family = tolower(tr(paste0("role_", f), lang)),
       m = m, method = if (isTRUE(m > 1)) {
         adjust_label(meth, lang)
       } else tr("meth_no_adjust", lang),
       vars = paste(column_label(source, c(rows$Parameter, crow$Parameter), lang),
                    collapse = ", "))
  }, character(1))
  out <- tr("meth_families", lang, list = paste(parts, collapse = "; "))
  # The intervals of the two-group contrasts, adjusted like their p (N5).
  ci_t <- if (!is.null(g$CI_type)) g$CI_type[!is.na(g$CI_type)] else character(0)
  if (length(ci_t)) {
    holm <- any(g$P_adjust_method[!is.na(g$CI_type)] == "holm")
    out <- paste(c(out,
                   if ("bonferroni" %in% ci_t) tr("meth_family_ci_bonf", lang),
                   if (holm) tr("meth_family_ci_holm", lang),
                   if ("fcr" %in% ci_t) tr("meth_family_ci_fcr", lang)),
                 collapse = " ")
  }
  out
}

#' R version string, isolated so the methods paragraph stays testable.
R_version_string <- function() {
  paste(R.version$major, R.version$minor, sep = ".")
}

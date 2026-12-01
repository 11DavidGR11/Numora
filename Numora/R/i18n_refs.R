## ---------------------------------------------------------------------------
## i18n_refs.R -- text of the procedures and references of the report. (UTF-8)
##
## Labels of the "Procedures and sources" list (references.R). The tests and
## effect sizes reuse their own entries (test_<name>, es_<type>). Loaded after
## i18n.R, which defines I18N.
## ---------------------------------------------------------------------------

I18N <- c(I18N, list(

  ## --- sections ---------------------------------------------------------------
  rep_sources = c(es = "Procedimientos y fuentes", en = "Procedures and sources"),
  rep_references = c(es = "Referencias", en = "References"),

  ## --- design, effect sizes and interpretation --------------------------------
  src_unit = c(es = "Unidad experimental y pseudorreplicación",
      en = "Experimental unit and pseudoreplication"),
  src_hodges_lehmann = c(es = "Desplazamiento de Hodges-Lehmann y su intervalo",
      en = "Hodges-Lehmann shift and its interval"),
  src_bootstrap = c(es = "Intervalos bootstrap percentil (remuestreo dentro de cada grupo, semilla fija)",
      en = "Percentile bootstrap intervals (resampling within each group, fixed seed)"),
  src_magnitude = c(es = "Etiquetas de magnitud del efecto",
      en = "Effect-size magnitude labels"),
  src_interpretation = c(es = "Interpretación por la estimación y su intervalo, sin umbral de significación",
      en = "Interpretation by the estimate and its interval, without a significance threshold"),

  ## --- multiplicity -------------------------------------------------------------
  src_adj_holm = c(es = "Ajuste de Holm dentro de cada familia de hipótesis",
      en = "Holm adjustment within each hypothesis family"),
  src_adj_bh = c(es = "Ajuste de Benjamini-Hochberg (tasa de falsos descubrimientos) dentro de la familia",
      en = "Benjamini-Hochberg adjustment (false discovery rate) within the family"),
  src_adj_bonf = c(es = "Ajuste de Bonferroni dentro de la familia",
      en = "Bonferroni adjustment within the family"),

  ## --- pairwise comparisons -----------------------------------------------------
  src_ph_games_howell = c(es = "Comparaciones por pares de Games-Howell",
      en = "Games-Howell pairwise comparisons"),
  src_ph_yuen_holm = c(es = "Pruebas de Yuen por pares con p de Holm e intervalos de Bonferroni",
      en = "Pairwise Yuen tests with Holm p-values and Bonferroni intervals"),
  src_ph_mw_holm = c(es = "Mann-Whitney por pares con desplazamiento de Hodges-Lehmann, p de Holm e intervalos de Bonferroni",
      en = "Pairwise Mann-Whitney with Hodges-Lehmann shift, Holm p-values and Bonferroni intervals"),
  src_letters = c(es = "Letras de agrupación a partir de las p ajustadas",
      en = "Compact letter display from the adjusted p-values"),

  ## --- against the control ------------------------------------------------------
  src_control = c(es = "Comparaciones frente al control: contrastes de Welch con p de Holm e intervalos de Bonferroni",
      en = "Comparisons against the control: Welch contrasts with Holm p-values and Bonferroni intervals"),
  src_fieller = c(es = "Cambio porcentual con el intervalo de Fieller del cociente de medias",
      en = "Percentage change with the Fieller interval of the ratio of means"),
  src_log_ratio = c(es = "Cociente de medias geométricas (Welch sobre los logaritmos)",
      en = "Ratio of geometric means (Welch on the logarithms)"),
  src_tost = c(es = "Equivalencia por dos pruebas unilaterales (TOST) sobre el cociente de medias",
      en = "Equivalence by two one-sided tests (TOST) on the ratio of means"),
  src_planning = c(es = "Efecto mínimo detectable para planificar el siguiente ensayo",
      en = "Minimum detectable effect to plan the next trial"),

  ## --- descriptives and diagnostics ---------------------------------------------
  src_desc = c(es = "Media recortada al 20 %", en = "20% trimmed mean"),
  src_shapiro = c(es = "Shapiro-Wilk sobre los residuos estandarizados por grupo (informativo)",
      en = "Shapiro-Wilk on the residuals standardised by group (informative)"),
  src_levene = c(es = "Levene centrado en la mediana (Brown-Forsythe, informativo)",
      en = "Median-centred Levene test (Brown-Forsythe, informative)"),
  src_skew = c(es = "Asimetría de Fisher-Pearson ajustada (G1)",
      en = "Adjusted Fisher-Pearson skewness (G1)"),
  src_extremes = c(es = "Observaciones extremas: z modificada (mediana y MAD) mayor que 3,5",
      en = "Extreme observations: modified z-score (median and MAD) above 3.5"),
  src_influence = c(es = "Influencia de cada observación al dejarla fuera",
      en = "Leave-one-out influence of each observation"),
  src_independence = c(es = "Autocorrelación de orden 1 dentro de cada grupo",
      en = "Lag-1 autocorrelation within each group"),
  src_perm = c(es = "Prueba de permutación de sensibilidad",
      en = "Permutation sensitivity test"),
  src_sensitivity = c(es = "Escenarios de sensibilidad juzgados por la estimación y su intervalo",
      en = "Sensitivity scenarios judged on the estimate and its interval"),
  src_plots = c(es = "Gráficos con cada observación, la media y su intervalo",
      en = "Plots showing every observation, the mean and its interval"),

  ## --- two-way model ------------------------------------------------------------
  src_twoway = c(es = "Modelo factorial: hipótesis de tipo III sobre las medias de celda sin ponderar",
      en = "Factorial model: type III hypotheses about the unweighted cell means"),
  src_welch_james = c(es = "Pruebas de Welch-James del modelo factorial (varianzas distintas en cada celda)",
      en = "Welch-James tests of the factorial model (a different variance in each cell)"),
  src_eta2p = c(es = "η² parcial con intervalo por la F no central",
      en = "Partial η² with a noncentral-F interval"),
  src_tw_contrasts = c(es = "Efectos simples y contrastes de interacción (Welch-Satterthwaite, p de Holm, intervalos de Bonferroni)",
      en = "Simple effects and interaction contrasts (Welch-Satterthwaite, Holm p-values, Bonferroni intervals)"),

  ## --- software -------------------------------------------------------------------
  src_software = c(es = "Cálculo", en = "Computation")
))

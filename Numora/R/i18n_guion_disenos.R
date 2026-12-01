## ---------------------------------------------------------------------------
## i18n_guion_disenos.R -- texts of the sections of the reproducible R script
## for one reactor, blocks, a numeric dose and the correlation between
## responses (rscript_disenos.R): what each section redoes (rs_sec_<id>, the
## same text as its Spanish title) and what it does not (rs_lim_<name>), on
## the card of Export. (UTF-8)
##
## Loaded after i18n.R, which defines the dictionary this file extends.
## ---------------------------------------------------------------------------

I18N <- c(I18N, list(

  ## --- what each section redoes ------------------------------------------------
  rs_sec_reactor = c(es = "Un reactor por etapas: contrastes con autocorrelación (gls), intervalo, p y ajuste",
      en = "One reactor through its stages: contrasts with autocorrelation (gls), interval, p and adjustment"),
  rs_sec_block = c(es = "Bloques: modelo aditivo con errores HC2 y gl de Bell-McCaffrey, intervalo, p y ajuste",
      en = "Blocks: additive model with HC2 errors and Bell-McCaffrey df, interval, p and adjustment"),
  rs_sec_dose = c(es = "Dosis: pendiente lineal (Welch o HC3), falta de ajuste, intervalo, p y ajuste",
      en = "Dose: linear slope (Welch or HC3), lack of fit, interval, p and adjustment"),
  rs_sec_correlation = c(es = "Correlaciones entre respuestas: Spearman y Pearson con su intervalo, p y Holm, y con varios tratamientos, Pearson dentro de ellos",
      en = "Correlations between responses: Spearman and Pearson with their interval, p and Holm, and with several treatments, Pearson within them"),

  ## --- what they do not redo ---------------------------------------------------
  rs_lim_reactor = c(es = "en un reactor, los avisos (etapas con pocos muestreos, deriva dentro de una etapa, autocorrelación muy alta) y el gráfico de la serie",
      en = "for one reactor, the warnings (stages with few samplings, drift within a stage, very high autocorrelation) and the plot of the series"),
  rs_lim_block = c(es = "en bloques, las medias descriptivas de cada tratamiento, la dispersión entre bloques, los avisos y el gráfico",
      en = "for blocks, the descriptive means of each treatment, the spread between blocks, the warnings and the plot"),
  rs_lim_dose = c(es = "en la dosis, la tabla de medias por dosis, los avisos (falta de ajuste, varianzas muy distintas, dosis sin varianza) y el gráfico",
      en = "for the dose, the table of means by dose, the warnings (lack of fit, very unequal variances, doses without variance) and the plot"),
  rs_lim_correlation = c(es = "en las correlaciones, los diagramas de dispersión",
      en = "for the correlations, the scatter plots")
))

## ---------------------------------------------------------------------------
## i18n_guion_tanda5.R -- texts of the reproducible R script for the
## complementary analyses of tanda 5 (rscript_tanda5.R): the sections it
## writes and what they do not redo, for the card of Export. (UTF-8)
##
## Loaded after i18n.R, which defines the dictionary this file extends.
## ---------------------------------------------------------------------------

I18N <- c(I18N, list(

  ## the sections of the script (rscript_tanda5.R)
  rs_sec_t5_agreement = c(es = "Concordancia de dos métodos (Bland-Altman): sesgo, límites de concordancia y sus intervalos",
      en = "Agreement of two methods (Bland-Altman): bias, limits of agreement and their intervals"),
  rs_sec_t5_partial = c(es = "Correlación parcial (Pearson y Spearman, intervalo de Fisher y Holm) y la correlación sin controles",
      en = "Partial correlation (Pearson and Spearman, Fisher interval and Holm) and the correlation without controls"),
  rs_sec_t5_friedman = c(es = "Friedman con la W de Kendall y los pares (Conover o Wilcoxon) con Holm",
      en = "Friedman with Kendall's W and the pairs (Conover or Wilcoxon) with Holm"),
  rs_sec_t5_rank2 = c(es = "Dos factores sin normalidad: ART (rangos alineados) y ATS sobre pseudo-rangos",
      en = "Two factors without normality: ART (aligned ranks) and ATS on pseudo-ranks"),
  rs_sec_t5_bayes = c(es = "Factores de Bayes por defecto (JZS de cada par, ANOVA de un factor) y la posterior del efecto",
      en = "Default Bayes factors (JZS of each pair, one-way ANOVA) and the posterior of the effect"),

  ## what they do not redo
  rs_lim_t5_ba_rows = c(es = "en el Bland-Altman, leer los pares de las filas sin promediar: el CSV lleva las unidades analizadas, así que el guion trae escritas la media y la diferencia de cada par que usó Numora y rehace desde ellas el sesgo, los límites y sus intervalos",
      en = "in the Bland-Altman analysis, reading the pairs from the rows before averaging: the CSV holds the analysed units, so the script carries the mean and the difference of every pair Numora used and redoes from them the bias, the limits and their intervals"),
  rs_lim_t5_pcor_rows = c(es = "la correlación parcial cuando las variables de control se promedian por unidad desde filas que el CSV no lleva",
      en = "the partial correlation when the control variables are averaged per unit from rows the CSV does not hold")
))

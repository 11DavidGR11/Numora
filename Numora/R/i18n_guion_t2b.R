## ---------------------------------------------------------------------------
## i18n_guion_t2b.R -- texts of the sections of the reproducible R script for
## the analyses of tanda 2b (rscript_t2b.R): the ANCOVA, the multiple
## regression and the three-factor model, with what each does not redo.
## (UTF-8)
##
## Loaded after i18n.R, which defines the dictionary this file extends.
## ---------------------------------------------------------------------------

I18N <- c(I18N, list(

  ## the sections (the same text as their Spanish `title`)
  rs_sec_ancova = c(es = "ANCOVA: términos (HC2 y HTZ), pendientes, medias ajustadas y pares (HC2, Bell-McCaffrey), pendientes paralelas (bootstrap salvaje) y ajuste",
      en = "ANCOVA: terms (HC2 and HTZ), slopes, adjusted means and pairs (HC2, Bell-McCaffrey), parallel slopes (wild bootstrap) and adjustment"),
  rs_sec_regression = c(es = "Regresión múltiple: F de tipo II de cada término, coeficientes (también tipificados) con su intervalo, VIF, R² y ajuste por familias",
      en = "Multiple regression: type II F of each term, coefficients (also standardized) with their interval, VIF, R² and adjustment by family"),
  rs_sec_threeway = c(es = "Tres factores: Welch-James (o F clásica) de los siete términos, medias marginales y pares, y ajuste por familias",
      en = "Three factors: Welch-James (or classical F) of the seven terms, marginal means and pairs, and adjustment by family"),

  ## what they do not redo
  rs_lim_anc_diag = c(es = "en la ANCOVA, la eta² parcial (descriptiva), los diagnósticos de los residuos (normalidad, Levene, Cook) y la comprobación de la covariable entre los grupos (desequilibrio y extrapolación)",
      en = "in the ANCOVA, the partial eta² (descriptive), the residual diagnostics (normality, Levene, Cook) and the check of the covariate across the groups (imbalance and extrapolation)"),
  rs_lim_anc_jn = c(es = "en la ANCOVA, la región de Johnson-Neyman de cada par (los valores de la covariable en los que la diferencia es significativa)",
      en = "in the ANCOVA, the Johnson-Neyman region of each pair (the values of the covariate at which the difference is significant)"),
  rs_lim_reg_diag = c(es = "en la regresión, la eta² parcial (descriptiva) y los diagnósticos de los residuos y la influencia (normalidad, varianza no constante, Cook y palanca)",
      en = "in the regression, the partial eta² (descriptive) and the diagnostics of the residuals and the influence (normality, non-constant variance, Cook and leverage)"),
  rs_lim_threeway = c(es = "en tres factores, la eta² parcial (descriptiva), los intervalos de las medias de celda y los diagnósticos (normalidad, Levene)",
      en = "in three factors, the partial eta² (descriptive), the intervals of the cell means and the diagnostics (normality, Levene)")
))

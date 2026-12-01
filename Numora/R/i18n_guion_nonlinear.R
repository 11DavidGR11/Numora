## ---------------------------------------------------------------------------
## i18n_guion_nonlinear.R -- texts of the sections of the reproducible R
## script for the non-linear curves (rscript_nonlinear.R): the Gompertz of each
## unit and the dose–response curves (4PL or Monod). (UTF-8)
##
## Loaded after i18n.R, which defines the dictionary this file extends.
## ---------------------------------------------------------------------------

I18N <- c(I18N, list(

  ## the sections of the script
  rs_sec_gompertz = c(es = "Gompertz de cada unidad: P, Rm y lambda, comparación de Welch, intervalo, p y ajuste conjunto",
      en = "Gompertz of each unit: P, Rm and lambda, Welch comparison, interval, p and joint adjustment"),
  rs_sec_nonlinear_dose = c(es = "Curvas dosis-respuesta (4PL o Monod) por condición: parámetros, comparación de condiciones, intervalo, p y ajuste",
      en = "Dose–response curves (4PL or Monod) by condition: parameters, comparison of conditions, interval, p and adjustment"),

  ## what they do not redo
  rs_lim_gompertz = c(es = "en las curvas de Gompertz, las curvas medias del gráfico y los avisos (retardo negativo, pocas unidades, unidades sin curva)",
      en = "in the Gompertz curves, the mean curves of the plot and the warnings (negative lag, few units, units without a curve)"),
  rs_lim_nonlinear_dose = c(es = "en las curvas dosis-respuesta, las curvas ajustadas del gráfico, los avisos (CE50 fuera de las dosis ensayadas, intervalos abiertos) y la lectura de la dosis desde el texto de su columna (el guion usa la dosis numérica que leyó Numora)",
      en = "in the dose–response curves, the fitted curves of the plot, the warnings (EC50 outside the doses tried, open intervals) and the reading of the dose from the text of its column (the script uses the numeric dose Numora read)")
))

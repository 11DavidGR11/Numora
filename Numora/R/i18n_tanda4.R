## ---------------------------------------------------------------------------
## i18n_tanda4.R -- texts of Numora tanda 4: the reproducible R script of
## Export (rscript.R, rscript_numora.R) and the analysis reopened from its
## record (reopen.R). (UTF-8)
##
## Loaded after i18n.R, which defines the dictionary this file extends.
## ---------------------------------------------------------------------------

I18N <- c(I18N, list(

  ## --- step 6: the R script ---------------------------------------------------
  exp_rscript = c(es = "Guion R reproducible", en = "Reproducible R script"),
  exp_rscript_help = c(es = "Un guion de R que, con la tabla de datos analizados, rehace el análisis sin Numora: solo R base, stats y, si hace falta, car y nlme. Da los mismos números que las tablas (efecto, intervalo, p y ajuste por multiplicidad) y dice en su cabecera la versión de Numora, la semilla y las opciones. Descarga los dos archivos en la misma carpeta y ejecuta el guion con source() o desde RStudio. Está comentado en español.",
      en = "An R script that, with the table of analysed data, redoes the analysis without Numora: only base R, stats and, when needed, car and nlme. It gives the numbers of the tables (effect, interval, p and multiplicity adjustment) and states in its header the Numora version, the seed and the options. Download both files into the same folder and run the script with source() or from RStudio. Its comments are in Spanish."),
  exp_download_rscript = c(es = "Descargar el guion (.R)", en = "Download the script (.R)"),
  exp_download_rdata = c(es = "Descargar los datos analizados (.csv)", en = "Download the analysed data (.csv)"),
  exp_rscript_covers = c(es = "Lo que rehace", en = "What it redoes"),
  exp_rscript_not_covered = c(es = "Lo que no rehace (está en las tablas de Numora)", en = "What it does not redo (it is in Numora's tables)"),
  exp_rscript_none = c(es = "El guion de este análisis no rehace ningún cálculo: sirve para leer los datos analizados.", en = "The script of this analysis redoes no computation: it reads the analysed data."),
  fn_rscript = c(es = "guion-r", en = "r-script"),
  fn_analysed_data = c(es = "datos-analizados", en = "analysed-data"),

  ## the sections of the script (rscript_numora.R)
  rs_sec_oneway = c(es = "Un factor: prueba global, contraste o pares, intervalo, p y ajuste por familias",
      en = "One factor: global test, contrast or pairs, interval, p and adjustment by family"),
  rs_sec_oneway_censored = c(es = "Un factor con censurados ordenados como empate: no se rehace",
      en = "One factor with censored values ranked as a tie: not redone"),
  rs_sec_twoway = c(es = "Dos factores: Welch-James (o F clásica), efectos simples e interacción",
      en = "Two factors: Welch-James (or classical F), simple effects and interaction"),
  rs_sec_paired = c(es = "Medidas repetidas: contrastes dentro de las unidades, intervalo, p y ajuste",
      en = "Repeated measures: contrasts within the units, interval, p and adjustment"),
  rs_sec_curves = c(es = "Curvas: nivel y tendencia con el modelo mixto (o el valor de cada unidad), p y ajuste",
      en = "Curves: level and trend with the mixed model (or the value of each unit), p and adjustment"),

  ## what it does not redo (RSCRIPT_NEVER and the limits of each section)
  rs_never_sensitivity = c(es = "el análisis de sensibilidad (escenarios robusto, sin exclusiones y con el filtro) y la confianza diagnóstica",
      en = "the sensitivity analysis (robust, no-exclusion and filter scenarios) and the diagnostic confidence"),
  rs_never_independence = c(es = "la autocorrelación de orden 1 (independencia de las observaciones)",
      en = "the lag-1 autocorrelation (independence of the observations)"),
  rs_never_other = c(es = "el análisis «{what}» (sin sección en el guion)",
      en = "the analysis “{what}” (no section in the script)"),
  rs_lim_hl = c(es = "con empates, el intervalo de Hodges-Lehmann (el guion da el desplazamiento y el p, y deja el intervalo en NA)",
      en = "with ties, the Hodges-Lehmann interval (the script gives the shift and the p, and leaves the interval as NA)"),
  rs_lim_tost = c(es = "la prueba de equivalencia (TOST) y el cambio porcentual frente al control (Fieller)",
      en = "the equivalence test (TOST) and the percent change against the control (Fieller)"),
  rs_lim_fieller = c(es = "el cambio porcentual frente al control (Fieller)",
      en = "the percent change against the control (Fieller)"),
  rs_lim_mde = c(es = "la planificación del siguiente ensayo (diferencia mínima detectable)",
      en = "the planning of the next trial (minimum detectable difference)"),
  rs_lim_censored = c(es = "el análisis de un factor con valores censurados ordenados como empate",
      en = "the one-factor analysis with censored values ranked as a tie"),
  rs_lim_twoway = c(es = "en dos factores, la eta² parcial (descriptiva), los intervalos de las medias de celda y los diagnósticos",
      en = "with two factors, the partial eta² (descriptive), the intervals of the cell means and the diagnostics"),
  rs_lim_paired = c(es = "en medidas repetidas, el método alternativo, la comparación ingenua (como grupos independientes) y la influencia de cada unidad",
      en = "with repeated measures, the alternative method, the naive comparison (as independent groups) and the influence of each unit"),
  rs_lim_curves = c(es = "en las curvas, las rectas ajustadas del gráfico, las desviaciones típicas del modelo y la comparación alternativa por el valor de cada unidad cuando responde el modelo",
      en = "with curves, the fitted lines of the figure, the standard deviations of the model and the alternative comparison by the value of each unit when the model answers"),

  ## --- step 6 and step 1: reopening the record ------------------------------------
  exp_record_reopen = c(es = "Para retomar el análisis más adelante, carga este mismo archivo .json en el paso 1 (Datos): Numora recupera la tabla, las variables, la limpieza y las opciones, y vuelve a calcular los mismos resultados.",
      en = "To take the analysis up again later, load this same .json file in step 1 (Data): Numora restores the table, the variables, the cleaning and the options, and computes the same results again."),
  dat_reopen_ok = c(es = "Análisis reabierto desde «{file}»: datos, variables, limpieza y opciones recuperados y resultados calculados de nuevo.",
      en = "Analysis reopened from “{file}”: data, variables, cleaning and options restored and results computed again."),
  dat_reopen_no_block = c(es = "Este .json no es un registro de análisis de Numora que se pueda reabrir (solo se reabre un registro que lleve los datos).",
      en = "This .json is not a Numora analysis record that can be reopened (only a record that carries the data can be reopened)."),
  dat_reopen_version = c(es = "El registro es de una versión de Numora más nueva que esta: actualiza Numora para reabrirlo.",
      en = "The record comes from a newer version of Numora than this one: update Numora to reopen it."),
  dat_reopen_bad = c(es = "El registro está dañado o se ha modificado a mano, y no se puede reabrir.",
      en = "The record is damaged or was edited by hand, and cannot be reopened."),
  dat_reopen_run_failed = c(es = "Los datos y las opciones se han recuperado, pero el análisis no se ha podido repetir ({msg}). Revisa los pasos y pulsa «Ejecutar».",
      en = "The data and the options were restored, but the analysis could not be repeated ({msg}). Check the steps and press “Run”.")
))

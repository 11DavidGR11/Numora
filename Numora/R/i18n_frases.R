## ---------------------------------------------------------------------------
## i18n_frases.R -- texts that were written in the code in Spanish and English
## (NC-11 of the audit of 04-10-2026), and the texts of the large tables
## (NC-7, NC-8): the sentence of the stability filter in the methods, the
## titles of the explanations, the errors of the filter and of the export, the
## upload limit and the bootstrap interval with thousands of units. (UTF-8)
##
## Loaded after i18n.R, which defines the dictionary this file extends.
## ---------------------------------------------------------------------------

I18N <- c(I18N, list(

  ## --- the stability filter in the methods (filter_sentence(), mod_export.R) ---
  fs_pick_all = c(es = "todos los tramos", en = "every period"),
  fs_pick_n = c(es = "el tramo {n_period}", en = "period {n_period}"),
  fs_pick_last = c(es = "el último tramo", en = "the last period"),
  fs_of_unit = c(es = "de cada unidad experimental ({unit})", en = "of each experimental unit ({unit})"),
  fs_of_condition = c(es = "de cada condición", en = "of each condition"),
  fs_and_stage = c(es = "y etapa", en = "and stage"),
  fs_pct = c(es = "{x} %", en = "{x}%"),
  fs_trend = c(es = ", con una tendencia de como mucho un {trend} % de la media por unidad de tiempo",
      en = ", with a trend of at most {trend}% of the mean per unit of time"),
  fs_crit_periods = c(es = "que estaban en {pick} estable{of_unit}: {n_min} o más observaciones seguidas en las que ninguna difería de otra más de un {x}{trend} (criterio de estado estacionario de BioTracker)",
      en = "that were in {pick} steady{of_unit}: {n_min} or more consecutive observations none of which differed from another by more than {x}{trend} (steady-state criterion of BioTracker)"),
  fs_crit_bt = c(es = "que BioTracker marcaba en estado estacionario, en {pick}{of_unit}",
      en = "that BioTracker marked as steady state, in {pick}{of_unit}"),
  fs_crit_diff_unit = c(es = "cuyo cambio absoluto respecto a la observación anterior de la misma unidad experimental ({unit}) era inferior a {threshold}",
      en = "whose absolute change from the previous observation of the same experimental unit ({unit}) was below {threshold}"),
  fs_crit_tail_unit = c(es = "que estaban entre las {n_tail} últimas de su unidad experimental ({unit})",
      en = "that were among the last {n_tail} of their experimental unit ({unit})"),
  fs_crit_mad = c(es = "cuya desviación respecto a la mediana de su condición no superaba {k_mad} veces la MAD",
      en = "whose deviation from the median of their condition was at most {k_mad} MAD"),
  fs_crit_diff = c(es = "cuyo cambio absoluto respecto a la observación anterior era inferior a {threshold}",
      en = "whose absolute change from the previous observation was below {threshold}"),
  fs_crit_tail = c(es = "que estaban entre las {n_tail} últimas de su condición",
      en = "that were among the last {n_tail} of their condition"),
  fs_reduced = c(es = "; cada unidad entró en el análisis con la media de cada respuesta en esas observaciones",
      en = "; each unit entered the analysis with the mean of each response over those observations"),
  fs_counts_rows = c(es = "{kept} filas de {total}", en = "{kept} rows of {total}"),
  fs_counts_initial = c(es = "{kept} de las {total} observaciones iniciales", en = "{kept} of the initial {total} observations"),
  fs_counts_of = c(es = "{kept} de {total}", en = "{kept} of {total}"),
  fs_endpoint_tail = c(es = "con sus últimas observaciones", en = "by its last observations"),
  ## the n largest (Numora 2.0.0, with BioTracker's «la media de los n mayores»)
  fs_crit_top_max = c(es = "que estaban entre las {n_top} mayores{of_unit}",
      en = "that were among the {n_top} largest{of_unit}"),
  fs_crit_top_min = c(es = "que estaban entre las {n_top} menores{of_unit}",
      en = "that were among the {n_top} smallest{of_unit}"),
  fs_crit_top_max_one = c(es = "que eran la mayor{of_unit}", en = "that were the largest{of_unit}"),
  fs_crit_top_min_one = c(es = "que eran la menor{of_unit}", en = "that were the smallest{of_unit}"),
  fs_crit_tail_unit_one = c(es = "que eran la última de su unidad experimental ({unit})",
      en = "that were the last of their experimental unit ({unit})"),
  fs_endpoint_top_max = c(es = "por sus valores máximos", en = "by its maximum values"),
  fs_endpoint_top_min = c(es = "por sus valores mínimos", en = "by its minimum values"),
  fs_endpoint_steady = c(es = "como su estado estacionario", en = "as its steady state"),
  fs_endpoint = c(es = "El valor de cada unidad experimental se definió antes del análisis {how}, dentro de cada condición experimental ({by}): se conservaron las observaciones {crit}{counts}{reduced}.",
      en = "The value of each experimental unit was defined before the analysis {how}, within each experimental condition ({by}): the observations {crit} were kept{counts}{reduced}."),
  fs_qc = c(es = "Antes del análisis se aplicó, como exclusión de control de calidad (motivo: {reason}), un criterio de estabilidad dentro de cada condición experimental ({by}): se conservaron las observaciones {crit}{counts}.",
      en = "Before the analysis, a stability criterion was applied as a quality-control exclusion (reason: {reason}) within each experimental condition ({by}): the observations {crit} were kept{counts}."),
  fs_sens = c(es = "Como análisis de sensibilidad, y sin modificar el análisis principal, se repitió la estimación conservando dentro de cada condición experimental ({by}) solo las observaciones {crit}{counts}.",
      en = "As a sensitivity analysis, and without changing the primary analysis, the estimate was repeated keeping within each experimental condition ({by}) only the observations {crit}{counts}."),

  ## --- the explanations and the informational notes (ui_helpers.R) -------------
  expl_what = c(es = "Qué hace", en = "What it does"),
  expl_why = c(es = "Por qué se usa", en = "Why it is used"),
  expl_means = c(es = "Qué significa", en = "What it means"),
  expl_care = c(es = "Precauciones", en = "Be careful"),
  alert_info_group = c(es = "{n} notas informativas", en = "{n} informational notes"),

  ## --- errors of the engine said in the language of the page (NC-11) -----------
  val_filter_diff_threshold = c(es = "El criterio de cambio consecutivo necesita un umbral positivo, que fija quien analiza.",
      en = "The 'diff' criterion needs a positive threshold supplied by the analyst."),
  val_filter_periods_threshold = c(es = "El criterio de tramos estables necesita una variación máxima positiva.",
      en = "The 'periods' criterion needs a positive maximum variation."),
  val_filter_bt_column = c(es = "El criterio de BioTracker necesita la columna de estado estacionario de un Excel para Numora.",
      en = "The 'bt' criterion needs the steady-state column of an Excel for Numora."),
  exp_no_figure = c(es = "No hay ninguna figura que exportar.", en = "There is no figure to export."),

  ## --- the upload limit (mod_data.R, NC-8) -------------------------------------
  dat_too_big = c(es = "«{file}» ocupa {size} MB y el límite es de {max} MB: no se ha cargado. Guarda solo las columnas y filas que vayas a analizar, o un CSV en lugar de un Excel.",
      en = "«{file}» is {size} MB and the limit is {max} MB: it was not loaded. Save only the columns and rows you will analyse, or a CSV instead of an Excel file."),

  ## --- bootstrap intervals with thousands of units (stats_effectsize.R, NC-7) ---
  meth_ci_boot_normal = c(es = "con más de {n} unidades en una comparación, intervalo normal con el error estándar de entre {bmin} y {bmax} remuestras bootstrap",
      en = "with more than {n} units in a comparison, a normal interval with the standard error of {bmin} to {bmax} bootstrap resamples"),

  ## --- large analyses in another R process (analysis_background.R, NC-7) -------
  an_running_background = c(es = "Analizando en segundo plano: con tantos datos, o tantos pares de grupos, puede tardar unos minutos. La página sigue respondiendo; los resultados se abrirán solos al terminar.",
      en = "Analysing in the background: with this much data, or this many pairs of groups, it can take a few minutes. The page keeps responding; the results will open by themselves when it finishes."),
  an_background_failed = c(es = "El análisis en segundo plano no ha podido terminar. Vuelve a pulsar «Analizar»; si se repite, reduce los datos.",
      en = "The analysis in the background could not finish. Press «Analyse» again; if it happens again, reduce the data."),
  ## --- a process that stops, and «Cancelar» (analysis_background.R, NB-7) -----
  an_background_failed_detail = c(es = "El análisis en segundo plano no ha podido terminar; lo último que escribió fue «{detail}». Vuelve a pulsar «Analizar»; si se repite, reduce los datos.",
      en = "The analysis in the background could not finish; the last thing it wrote was «{detail}». Press «Analyse» again; if it happens again, reduce the data."),
  an_cancel_background = c(es = "Cancelar", en = "Cancel"),
  an_background_cancelled = c(es = "Análisis cancelado: no hay resultados nuevos.",
      en = "Analysis cancelled: there are no new results.")
))

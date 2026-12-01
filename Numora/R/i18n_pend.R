## ---------------------------------------------------------------------------
## i18n_pend.R -- texts of several small fixes. (UTF-8)
##
## "Load an example" (mod_data.R), the letters of the figure against a control
## (mod_results.R), percentages in the style of the language (tables.R) and the
## singular of the methods sentences that count hypotheses or comparisons
## (tr_n()). Loaded after i18n.R, which defines the dictionary this file
## extends.
## ---------------------------------------------------------------------------

#' Translate a key whose text counts something: with n = 1 the "<key>_sing"
#' entry is used when there is one ("1 hypothesis", not "1 hypotheses").
tr_n <- function(key, n, lang = DEFAULT_LANG, ...) {
  sing <- paste0(key, "_sing")
  if (isTRUE(n == 1) && !is.null(I18N[[sing]])) key <- sing
  tr(key, lang, ...)
}

I18N <- c(I18N, list(

  ## --- load an example (mod_data.R) -------------------------------------------
  ex_load = c(es = "Cargar un ejemplo (datos sintéticos)",
      en = "Load an example (synthetic data)"),
  ex_group_csv = c(es = "Archivos CSV (importación genérica)",
      en = "CSV files (generic import)"),
  ex_group_xlsx = c(es = "Excel para Numora (exportados por BioTracker)",
      en = "Excel for Numora (exported by BioTracker)"),
  ex_open = c(es = "Abrir el ejemplo", en = "Open the example"),
  ex_biotracker_bmp = c(es = "ensayo BMP de BioTracker",
      en = "BMP test from BioTracker"),
  ex_biotracker_botellas = c(es = "botellas de BioTracker muestreadas en el tiempo",
      en = "bottles from BioTracker sampled over time"),
  ex_desc_biotracker_bmp = c(es = "Excel para Numora de un ensayo BMP: 9 botellas, celulosa (control positivo) y dos algas, tres de cada; una fila por botella, con las etiquetas y unidades de BioTracker. La celulosa valida el ensayo: no se propone como referencia y queda fuera de las comparaciones como control de validación.",
      en = "Excel for Numora of a BMP test: 9 bottles, cellulose (positive control) and two algae, three of each; one row per bottle, with the labels and units of BioTracker. The cellulose validates the assay: it is not proposed as the reference and is left out of the comparisons as a validation control."),
  ex_desc_biotracker_botellas = c(es = "Excel para Numora de 15 botellas (sin dosis, tres de metanol y una de etanol como control positivo) muestreadas 8 veces: 120 filas, pero 15 unidades. Muestra cómo quedarse con un valor por botella en «3 · Depuración».",
      en = "Excel for Numora of 15 bottles (no dose, three of methanol and one of ethanol as positive control) sampled 8 times: 120 rows, but 15 units. Shows how to keep one value per bottle in «3 · Cleaning»."),
  ex_biotracker_airlift = c(es = "un reactor airlift de BioTracker en dos etapas",
      en = "one BioTracker airlift reactor in two stages"),
  ex_desc_biotracker_airlift = c(es = "Excel para Numora de un solo reactor (metano a ectoína) muestreado en dos etapas de salinidad, NaCl 3 % y 6 %: 35 muestreos de una única unidad. Se analiza con «Un solo reactor: describir sus etapas».",
      en = "Excel for Numora of a single reactor (methane to ectoine) sampled through two salinity stages, NaCl 3 % and 6 %: 35 samplings of one unit. Analysed with «One reactor: describe its stages»."),
  ex_biotracker_salinidad = c(es = "botellas de BioTracker a cuatro salinidades (el caso de la presentación)",
      en = "BioTracker bottles at four salinities (the case of the presentation)"),
  ex_desc_biotracker_salinidad = c(es = "Excel para Numora de 15 botellas de un cultivo metanótrofo: NaCl 1,5, 6 y 9 %, el 3 % del cultivo como control positivo y 3 sin inóculo, muestreadas 8 veces: 120 filas, pero 15 unidades. Es el caso que recorre BioTracker, Numora y MOSAIC en la presentación: el CH4 consumido como respuesta, el último muestreo de cada botella en «3 · Depuración», el 3 % como nivel de referencia y las botellas sin inóculo como control de validación.",
      en = "Excel for Numora of 15 bottles of a methanotrophic culture: NaCl 1.5, 6 and 9 %, the culture's 3 % as positive control and 3 without inoculum, sampled 8 times: 120 rows, but 15 units. It is the case that goes through BioTracker, Numora and MOSAIC in the presentation: CH4 consumed as the response, the last sampling of each bottle in «3 · Cleaning», the 3 % as the reference level and the bottles without inoculum as a validation control."),
  ex_bmp = c(es = "ensayo BMP, una fila por botella",
      en = "BMP test, one row per bottle"),
  ex_bmp_tres_inoculos = c(es = "BMP repetido con tres inóculos (bloques)",
      en = "BMP repeated with three inocula (blocks)"),
  ex_desc_bmp_tres_inoculos = c(es = "El mismo BMP montado tres veces, cada una con un inóculo: 3 sustratos × 3 inóculos × 3 botellas. El inóculo mueve todas las botellas de su tanda más de lo que difieren los sustratos; con «inoculo» como Bloque, las diferencias salen claras.",
      en = "The same BMP set up three times, each with an inoculum: 3 substrates × 3 inocula × 3 bottles. The inoculum moves every bottle of its run more than the substrates differ; with «inoculo» as the Block, the differences come out clearly."),
  ex_botellas_metanol_dosis = c(es = "botellas con cinco dosis de metanol",
      en = "bottles with five doses of methanol"),
  ex_desc_botellas_metanol_dosis = c(es = "15 botellas, tres por dosis (0 a 4 g/L de metanol), con el CH₄ acumulado y los AGV de cada una. Con «metanol (g/L)» como factor y «dosis numérica», da cuánto cae el metano por cada g/L; con «Correlación entre respuestas», si AGV y CH₄ van juntos.",
      en = "15 bottles, three per dose (0 to 4 g/L of methanol), with the cumulative CH₄ and the VFA of each. With «metanol (g/L)» as the factor and «numeric dose», it gives how much the methane falls per g/L; with «Correlation between responses», whether VFA and CH₄ go together."),
  ex_bottles_6x5 = c(es = "botellas muestreadas en el tiempo",
      en = "bottles sampled over time"),
  ex_continuous_reactor = c(es = "un reactor continuo por etapas",
      en = "one continuous reactor in stages"),
  ex_desc_bmp = c(es = "12 botellas (control de celulosa y tres sustratos) con su BMP y su cinética; cada fila es ya una unidad experimental y se analiza sin más.",
      en = "12 bottles (cellulose control and three substrates) with their BMP and kinetics; every row is already an experimental unit and is analysed as it is."),
  ex_desc_bottles_6x5 = c(es = "6 botellas muestreadas 5 veces: 30 filas, pero solo 6 unidades. Muestra por qué hay que indicar la botella como identificador y reducir cada curva a un valor.",
      en = "6 bottles sampled 5 times: 30 rows, but only 6 units. Shows why the bottle must be given as identifier and each curve reduced to one value."),
  ex_desc_continuous_reactor = c(es = "Un solo reactor en tres etapas, con dos valores <LD: 24 filas de una única unidad. Muestra por qué no se comparan etapas como grupos independientes y cómo describirlas con «Un solo reactor: describir sus etapas».",
      en = "A single reactor in three stages, with two <LOD values: 24 rows of a single unit. Shows why stages are not compared as independent groups and how to describe them with «One reactor: describe its stages»."),
  ex_bmp_codigestion = c(es = "BMP de una codigestión, seis botellas por mezcla",
      en = "BMP of a co-digestion, six bottles per mixture"),
  ex_desc_bmp_codigestion = c(es = "24 botellas: lodo solo (la referencia) y con 10, 20 y 30 % de grasa, seis de cada; una fila por botella. Con seis réplicas por grupo sale la pestaña «Sensibilidad» de Resultados; una botella del 30 % está en parte inhibida.",
      en = "24 bottles: sludge alone (the reference) and with 10, 20 and 30 % grease, six of each; one row per bottle. With six replicates per group the «Sensitivity» tab of Results appears; one 30 % bottle is partly inhibited."),

  ## --- letters of the figure (mod_results.R) ---------------------------------
  res_letters_control = c(es = "Sin letras de agrupamiento: resumen todos los pares, y aquí cada tratamiento solo se compara con el control.",
      en = "No grouping letters: they summarise every pair, and here each treatment is only compared with the control."),
  res_letters_none = c(es = "Sin letras de agrupamiento: no se muestran comparaciones por pares.",
      en = "No grouping letters: no pairwise comparisons are shown."),

  ## --- numbers (tables.R) -----------------------------------------------------
  fmt_pct = c(es = "{x} %", en = "{x}%"),

  ## --- singular of the methods sentences (explain.R, tr_n()) -----------------
  meth_family_one_sing = c(es = "familia {family} ({m} hipótesis, {method}: {vars})",
      en = "{family} family ({m} hypothesis, {method}: {vars})"),
  meth_control_sing = c(es = "El tratamiento se comparó con el control ({level}) mediante la t de Welch, en una sola comparación (sin ajuste por multiplicidad); el cambio porcentual respecto al control se estimó con intervalos de Fieller para la razón de medias.",
      en = "The treatment was compared with the control ({level}) using Welch's t, in a single comparison (no multiplicity adjustment); the percentage change from the control was estimated with Fieller intervals for the ratio of means.")
))

## ---------------------------------------------------------------------------
## i18n_biotracker.R -- texts of the export "For BioTracker"
## (export_biotracker.R, mod_export.R). (UTF-8) Loaded after i18n.R, which
## defines the dictionary this file extends.
## ---------------------------------------------------------------------------

I18N <- c(I18N, list(
  exp_biotracker = c(es = "Para BioTracker", en = "For BioTracker"),
  exp_biotracker_help = c(
    es = "Un .zip para importar este análisis en el estudio de BioTracker del que salió el Excel (Exportar/Importar › Del estudio › Importar un análisis de Numora): el registro del análisis, el párrafo de métodos en español y en inglés, las tablas y las figuras. BioTracker comprueba que el Excel es uno de los que exportó el estudio y usa el párrafo en los métodos del manuscrito.",
    en = "A .zip to import this analysis into the BioTracker study the Excel came from (Export/Import › From the study › Import a Numora analysis): the analysis record, the methods paragraph in Spanish and in English, the tables and the figures. BioTracker checks that the Excel is one the study exported and uses the paragraph in the methods of the manuscript."),
  exp_biotracker_other = c(
    es = "Estos datos no vienen de un Excel para Numora de BioTracker: el .zip se puede descargar, pero BioTracker no podrá decir de qué exportación salió.",
    en = "These data do not come from a BioTracker Excel for Numora: the .zip can be downloaded, but BioTracker will not be able to tell which export it came from."),
  exp_download_biotracker = c(es = "Descargar para BioTracker (.zip)", en = "Download for BioTracker (.zip)"),
  fn_biotracker = c(es = "para-BioTracker", en = "for-BioTracker"),
  bt_bundle_title = c(es = "{resp} según {group}", en = "{resp} by {group}"),
  bt_bundle_untitled = c(es = "Análisis de Numora", en = "Numora analysis")
))

## ---------------------------------------------------------------------------
## make_bt_examples.R -- the Excel for Numora examples of Numora. (UTF-8)
##
##   Rscript Developer/Numora/herramientas/make_bt_examples.R            (from the repository root)
##   Rscript Developer/Numora/herramientas/make_bt_examples.R Airlift    (only that one)
##
## Exports, with the BioTracker of this repository, the Excel for Numora of its
## synthetic examples (Developer/BioTracker/ejemplos) into Numora/ejemplos,
## with the parameters BioTracker marks by default:
##
##   biotracker_bmp.xlsx       BMP test, one row per bottle
##   biotracker_botellas.xlsx  bottles sampled over time
##   biotracker_airlift.xlsx   one continuous reactor through two stages
##                             (Numora 2.7.0: «One reactor: describe its stages»)
##   biotracker_salinidad.xlsx bottles at four salinities, the example that goes
##                             through BioTracker, Numora and MOSAIC in the
##                             presentation «Del reactor al resultado»
##
## Every value is synthetic. Run it again when the export of BioTracker changes.
## ---------------------------------------------------------------------------

here <- tryCatch(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))),
                 error = function(e) file.path(getwd(), "Developer", "Numora", "herramientas"))
root <- normalizePath(file.path(here, "..", "..", ".."))
out <- file.path(root, "Numora", "ejemplos")
# --salida=<carpeta>: the files go there and not to Numora/ejemplos (the test
# that regenerates them and compares, RF-18 of the review of 14-11).
args <- commandArgs(trailingOnly = TRUE)
dest <- sub("^--salida=", "", grep("^--salida=", args, value = TRUE))
if (length(dest)) { out <- normalizePath(dest[1], mustWork = FALSE); dir.create(out, recursive = TRUE, showWarnings = FALSE) }
setwd(file.path(root, "BioTracker"))
source(file.path("R", "deps.R"), encoding = "UTF-8")
load_app_sources("R")
set_lang("es")
# BioTracker writes nothing of its own: a temporary folder for its experiments.
tmp <- file.path(tempdir(), "_bt_examples"); unlink(tmp, recursive = TRUE); dir.create(tmp)
options(biotracker.dir = tmp)

examples <- c(BMP = "biotracker_bmp.xlsx", Botellas = "biotracker_botellas.xlsx",
              Airlift = "biotracker_airlift.xlsx", Salinidad = "biotracker_salinidad.xlsx")
only <- grep("^--", args, value = TRUE, invert = TRUE)
if (length(only)) examples <- examples[intersect(only, names(examples))]
files <- list.files(file.path(root, "Developer", "BioTracker", "ejemplos"), "json$", full.names = TRUE)
# The airlift of the application's own examples (the one of the guides: two
# stages, NaCl 3 % and 6 %, with steady state marked); the one in
# Developer/BioTracker/ejemplos has a single stage. The salinity bottles are
# the application's own example too (ejbotnac), the one of the presentation.
app_ex <- list.files(file.path(root, "BioTracker", "ejemplos"), "json$", full.names = TRUE)
for (key in names(examples)) {
  f <- if (key == "Airlift") app_ex[grepl("airlif", basename(app_ex), ignore.case = TRUE)] else
    if (key == "Salinidad") app_ex[grepl("__ejbotnac[.]json$", basename(app_ex))] else
    files[grepl(paste0("Ejemplo-", key, "-"), basename(files))]
  stopifnot(length(f) == 1)
  e <- load_experiment(f)
  r <- compute_all(e)
  tbl <- numora_excel_table(e, r, numora_excel_default(numora_excel_columns(e, r)))
  write_numora_excel(tbl, file.path(out, examples[[key]]), "xlsx")
  cat(basename(f), "->", examples[[key]], ":", nrow(tbl), "rows\n")
}

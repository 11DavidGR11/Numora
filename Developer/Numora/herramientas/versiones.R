## ---------------------------------------------------------------------------
## versiones.R -- registro de las versiones exactas de R y de los paquetes con
## los que se ha comprobado Numora, sin renv. (UTF-8)
##
##   Rscript Developer/Numora/herramientas/versiones.R
##
## Escribe Numora/R/versiones_paquetes.tsv (UTF-8, separado por tabuladores):
##   paquete            nombre (la primera fila es R)
##   version_instalada  la de este ordenador (la que se cargaría: la primera
##                      de .libPaths()); vacío si no está instalado
##   version_minima     la que exige Numora (MIN_VERSIONS de R/deps.R; para
##                      R, la de Depends en R/DESCRIPTION); vacío si no exige
##                      ninguna
##   tipo               necesario (REQUIRED_PACKAGES), «con R» (nlme: viene
##                      con R, para las curvas) o «con shiny» (httpuv y later)
## Lo lee tests/testthat/test-deps.R, que avisa si algún paquete
## instalado no llega a la mínima. Para reproducir el entorno en otro
## ordenador, instala esas versiones (p. ej. con remotes::install_version())
## o, al menos, las mínimas. Ejecútalo tras actualizar R o los paquetes y
## antes de cada entrega. Es la misma herramienta que la de BioTracker.
## ---------------------------------------------------------------------------

## La carpeta de la aplicación: la de NUMORA_APP_DIR si quien lo carga la da
## (el test), si no, la que está junto a Developer/ partiendo de este guion.
if (!exists("NUMORA_APP_DIR", inherits = FALSE)) {
  here <- tryCatch(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))),
                   error = function(e) file.path(getwd(), "Developer", "Numora", "herramientas"))
  NUMORA_APP_DIR <- file.path(here, "..", "..", "..", "Numora")
}
APP_DIR <- normalizePath(NUMORA_APP_DIR)
d <- new.env()
source(file.path(APP_DIR, "R", "deps.R"), local = d, encoding = "UTF-8")

#' Tabla de versiones (data.frame) para los paquetes de deps.R.
tabla_versiones <- function(d) {
  req <- d$REQUIRED_PACKAGES
  opc <- setdiff(c("nlme", "httpuv", "later"), req)
  pk <- c(req, opc)
  inst <- vapply(pk, function(p) d$installed_version(p), "")
  # la R mínima de R/DESCRIPTION, la misma en todos los sistemas y la misma que
  # pide min_r_version() desde la 1.2.1 (NC-13)
  dep <- d$parse_dependencies(read.dcf(file.path(APP_DIR, "R", "DESCRIPTION"), fields = "Depends")[1, 1])
  r_min <- dep$version[dep$package == "R"]
  if (!length(r_min) || !nzchar(r_min)) r_min <- d$min_r_version()
  data.frame(paquete = c("R", pk),
             version_instalada = c(as.character(getRversion()), ifelse(is.na(inst), "", inst)),
             version_minima = c(r_min, ifelse(pk %in% names(d$MIN_VERSIONS), unname(d$MIN_VERSIONS[pk]), "")),
             tipo = c("necesario", rep("necesario", length(req)),
                      ifelse(opc == "nlme", "con R", "con shiny")),
             stringsAsFactors = FALSE)
}

#' Escribe la tabla en UTF-8, sin BOM, con saltos de línea de Unix.
escribir_versiones <- function(v, f) {
  con <- file(f, "wb")
  on.exit(close(con))
  writeLines(enc2utf8(c(paste(names(v), collapse = "\t"), do.call(paste, c(v, sep = "\t")))),
             con, useBytes = TRUE)
  invisible(f)
}

if (sys.nframe() == 0L) {
  v <- tabla_versiones(d)
  f <- file.path(APP_DIR, "R", "versiones_paquetes.tsv")
  escribir_versiones(v, f)
  cat("Escrito", f, "\n")
  print(v, row.names = FALSE)
}

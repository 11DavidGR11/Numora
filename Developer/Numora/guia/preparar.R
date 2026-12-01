# Arranca Numora para rehacer las capturas de la guía (ver LEEME.md). Uso, desde la raíz del repositorio:
#   Rscript Developer/Numora/guia/preparar.R          (puerto 7842)
#   Rscript Developer/Numora/guia/preparar.R 7850     (otro puerto)
# No prepara datos: las capturas usan solo los ejemplos sintéticos que trae Numora (ejemplos/),
# nunca datos reales. No cambia nada de Numora ni de la configuración local.
# Numora queda en http://127.0.0.1:<puerto> hasta que cierras la ventana (o Ctrl+C).
# El puerto tiene que ser el mismo que el de «url», arriba de cada capturas/*.json.
puerto <- as.integer(commandArgs(trailingOnly = TRUE)[1])
if (is.na(puerto)) puerto <- 7842L
este <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
guia <- if (is.na(este)) file.path("Developer", "Numora", "guia") else dirname(este)
app <- normalizePath(file.path(guia, "..", "..", "..", "Numora"), winslash = "/")
stopifnot(file.exists(file.path(app, "R", "app.R")), dir.exists(file.path(app, "ejemplos")))
setwd(app)
# Como R/run.R: el objeto de la aplicación que devuelve R/app.R, no la carpeta.
numora <- source(file.path("R", "app.R"), local = new.env(parent = globalenv()),
                 encoding = "UTF-8")$value
cat("Numora para la guía en http://127.0.0.1:", puerto, "\n", sep = "")
shiny::runApp(numora, port = puerto, host = "127.0.0.1", launch.browser = FALSE)

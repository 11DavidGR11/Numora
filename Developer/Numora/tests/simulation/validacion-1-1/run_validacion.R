## ---------------------------------------------------------------------------
## run_validacion.R -- validación global de Numora 1.0.1 (pendiente N23).
##
##   Rscript Developer/Numora/tests/simulation/validacion-1-1/run_validacion.R
##       [--scale=1] [--cores=24] [--only=engine,a,b,c,d,mixto] [--dir=carpeta]
##
## Ejecuta, uno detrás de otro y cada uno con todos los núcleos (clúster PSOCK,
## parLapplyLB; mclapply no funciona en Windows), los guiones de simulación que
## llaman a las funciones de la app tal cual:
##
##   engine  ../validate_engine.R        55 escenarios (S01-S55), 1000 réplicas
##   a       ../fase_a/fase_a_app.R       reactor_analysis(), 76 esc., 500 rép.
##   b       ../fase_b/fase_b_app.R       block_analysis(), 117 esc., 2000 rép.
##   c       ../fase_c/fase_c_app.R       dose_analysis(), correlation_analysis(),
##                                         70 esc., 5000 rép.
##   d       ../fase_d/fase_d_app.R       paired_analysis(), 5000 rép.
##   mixto   ../fase_d/fase_d_mixto_app.R curves_analysis(), 24 esc., 2000 rép.
##
## Las réplicas son las de la última validación de cada guion; --scale las
## multiplica (0.05 para estimar el tiempo con una corrida pequeña). Cada
## salida (CSV y texto) queda en esta carpeta (o en --dir) con el nombre del
## guion; tiempos.csv guarda lo que tardó cada uno. Después, resumen.R hace la
## tabla única (error de tipo I y cobertura por escenario).
## ---------------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
opt <- function(name, default) {
  hit <- grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[1]) else default
}
here <- {
  a <- commandArgs(FALSE); f <- sub("^--file=", "", a[grepl("^--file=", a)])
  if (length(f)) dirname(normalizePath(f, winslash = "/")) else getwd()
}
SIM <- normalizePath(file.path(here, ".."), winslash = "/")
SCALE <- as.numeric(opt("scale", "1"))
CORES <- as.integer(opt("cores", "24"))
DIR <- normalizePath(opt("dir", here), winslash = "/", mustWork = FALSE)
dir.create(DIR, showWarnings = FALSE, recursive = TRUE)
ONLY <- strsplit(opt("only", "engine,a,b,c,d,mixto"), ",")[[1]]
RSCRIPT <- file.path(R.home("bin"), "Rscript")

jobs <- list(
  engine = list(script = "validate_engine.R", reps = 1000, name = "validate_engine"),
  a      = list(script = "fase_a/fase_a_app.R", reps = 500, name = "fase_a_app"),
  b      = list(script = "fase_b/fase_b_app.R", reps = 2000, name = "fase_b_app"),
  c      = list(script = "fase_c/fase_c_app.R", reps = 5000, name = "fase_c_app"),
  d      = list(script = "fase_d/fase_d_app.R", reps = 5000, name = "fase_d_app"),
  mixto  = list(script = "fase_d/fase_d_mixto_app.R", reps = 2000, name = "fase_d_mixto_app")
)

times <- data.frame()
for (k in intersect(names(jobs), ONLY)) {
  j <- jobs[[k]]
  reps <- max(20L, as.integer(round(j$reps * SCALE)))
  csv <- file.path(DIR, paste0(j$name, ".csv"))
  log <- file.path(DIR, paste0(j$name, "_stdout.txt"))
  a <- c(shQuote(file.path(SIM, j$script)), paste0("--reps=", reps),
         paste0("--cores=", CORES), paste0("--out=", csv))
  if (k == "engine") {
    a <- c(a, paste0("--txt=", file.path(DIR, paste0(j$name, ".txt"))),
           "--chunk=50")
  }
  cat(format(Sys.time(), "%H:%M:%S"), k, reps, "réplicas ...\n")
  t0 <- Sys.time()
  st <- system2(RSCRIPT, a, stdout = log, stderr = log)
  mins <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
  cat(sprintf("   %.1f min, estado %s\n", mins, st))
  times <- rbind(times, data.frame(job = k, script = j$script, reps = reps,
                                   cores = CORES, minutes = round(mins, 2),
                                   status = st))
  utils::write.csv(times, file.path(DIR, "tiempos.csv"), row.names = FALSE)
}
print(times, row.names = FALSE)

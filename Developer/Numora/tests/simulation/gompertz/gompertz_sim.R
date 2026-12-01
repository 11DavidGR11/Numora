## Gompertz (Numora 2.0.0): P, Rm y λ corregidos juntos. (pendientes de
## Numora, límites conocidos de la 1.1.0; decisión del 05-10-2026.)
##
## Como la parte Gompertz de tanda2a/sim_nonlinear.R: dos condiciones (Control
## y Co) de k botellas (k = 3, 4, 6), 9 muestreos de 0 a 30 d, P = 300,
## Rm = 40, λ = 3, variación entre botellas (CV 5 % o 15 %) y ruido de medida
## (DE 3 o 10). gompertz_analysis() de la app; para cada réplica:
##   antes    cada parámetro con su p sin corregir entre los tres (lo de la
##            1.2.1: con una respuesta y un par, P_value)
##   ahora    el p de la familia: Holm sobre los tres (P_adj)
##
## Escenarios:
##   H0    sin diferencia: P(alguno de los tres significativo)
##   DP    Co con P × 1,25 (Rm y λ iguales): potencia de P; P(Rm o λ
##         significativos)
##   DR    Co con Rm × 1,4 y λ + 2 d (P igual): potencia de Rm y de λ;
##         P(P significativo)
##   INH   una botella de Co inhibida (no produce; NB-6) y las demás como el
##         Control: potencia de P (la media de P baja un 1/k); P(Rm o λ
##         significativos)
##
## Uso, desde la raíz del repositorio:
##   Rscript Developer/Numora/tests/simulation/gompertz/gompertz_sim.R [réplicas] [núcleos]
## (por defecto 1000 réplicas y 6 núcleos). Semilla por réplica: 20261005 +
## 100000 × escenario + réplica. Salida: gompertz_sim_out.txt.

suppressMessages(library(parallel))
a <- commandArgs(trailingOnly = TRUE)
REPS  <- if (length(a) >= 1) as.integer(a[1]) else 1000L
CORES <- if (length(a) >= 2) as.integer(a[2]) else 6L
args <- commandArgs(trailingOnly = FALSE)
script <- sub("^--file=", "", args[grepl("^--file=", args)])
here <- if (length(script)) dirname(normalizePath(script)) else getwd()
root <- normalizePath(file.path(here, "..", "..", "..", "..", "..", "Numora"),
                      winslash = "/")
TIMES <- c(0, 2, 4, 6, 8, 10, 14, 20, 30)

grid <- rbind(
  expand.grid(id = "H0", k = c(3L, 4L, 6L), cv = c(0.05, 0.15), noise = c(3, 10),
              stringsAsFactors = FALSE),
  expand.grid(id = c("DP", "DR", "INH"), k = c(3L, 4L, 6L), cv = 0.15, noise = 10,
              stringsAsFactors = FALSE))

one_rep <- function(r, i) {
  s <- grid[i, ]
  set.seed(20261005 + 100000 * i + r)
  gd <- do.call(rbind, lapply(seq_len(2 * s$k), function(u) {
    co <- u > s$k
    P <- 300 * exp(stats::rnorm(1, 0, s$cv)); R <- 40 * exp(stats::rnorm(1, 0, s$cv))
    la <- 3 + stats::rnorm(1, 0, 3 * s$cv)
    if (co && s$id == "DP") P <- 1.25 * P
    if (co && s$id == "DR") { R <- 1.4 * R; la <- la + 2 }
    y <- if (co && s$id == "INH" && u == 2 * s$k) {
      stats::rnorm(length(TIMES), 0, s$noise / 3)       # inhibited: noise only
    } else f_gompertz(TIMES, log(P), log(R), la) + stats::rnorm(length(TIMES), 0, s$noise)
    data.frame(bot = paste0("B", u), g = if (co) "Co" else "Control", dia = TIMES, y = y)
  }))
  tm <- curves_time(gd, "g", "bot", time_cols = "dia")
  gx <- suppressWarnings(gompertz_analysis(gd, "y", "g", "bot", tm))
  ct <- gx$contrasts
  get <- function(q, col) {
    v <- ct[[col]][ct$Question == q]
    if (length(v) && is.finite(v)) v < 0.05 else NA
  }
  out <- c()
  for (q in c("P", "Rm", "lambda")) {
    out[paste0("antes_", q)] <- get(q, "P_value")
    out[paste0("ahora_", q)] <- get(q, "P_adj")
  }
  out
}

cl <- makeCluster(CORES)
on.exit(stopCluster(cl), add = TRUE)
clusterExport(cl, c("root", "grid", "TIMES", "one_rep"))
invisible(clusterEvalQ(cl, {
  owd <- setwd(root)
  source(file.path("R", "deps.R"), encoding = "UTF-8")
  suppressMessages(load_app_sources("R"))
  setwd(owd)
  NULL
}))

t0 <- Sys.time()
res <- NULL
for (i in seq_len(nrow(grid))) {
  m <- parSapply(cl, seq_len(REPS), one_rep, i = i)
  f <- function(when, qs) {
    x <- m[paste0(when, "_", qs), , drop = FALSE]
    mean(apply(x, 2, function(v) any(v, na.rm = TRUE)))
  }
  pw <- function(when, q) mean(m[paste0(when, "_", q), ], na.rm = TRUE)
  s <- grid[i, ]
  row <- switch(s$id,
    H0 = c(antes = f("antes", c("P", "Rm", "lambda")), ahora = f("ahora", c("P", "Rm", "lambda")),
           antes_P = pw("antes", "P"), antes_Rm = pw("antes", "Rm"), antes_lambda = pw("antes", "lambda")),
    DP = c(pot_antes = pw("antes", "P"), pot_ahora = pw("ahora", "P"),
           nulos_antes = f("antes", c("Rm", "lambda")), nulos_ahora = f("ahora", c("Rm", "lambda"))),
    DR = c(potRm_antes = pw("antes", "Rm"), potRm_ahora = pw("ahora", "Rm"),
           potL_antes = pw("antes", "lambda"), potL_ahora = pw("ahora", "lambda"),
           nuloP_antes = pw("antes", "P"), nuloP_ahora = pw("ahora", "P")),
    INH = c(pot_antes = pw("antes", "P"), pot_ahora = pw("ahora", "P"),
            nulos_antes = f("antes", c("Rm", "lambda")), nulos_ahora = f("ahora", c("Rm", "lambda"))))
  res[[i]] <- data.frame(s, t(round(row, 4)), check.names = FALSE)
}
elapsed <- difftime(Sys.time(), t0, units = "mins")
sink(file.path(here, "gompertz_sim_out.txt"))
cat("Gompertz: P, Rm y lambda, antes (cada uno a alfa) y ahora (Holm sobre los tres)\n")
cat("Réplicas por escenario:", REPS, " núcleos:", CORES, " minutos:",
    round(as.numeric(elapsed), 1), "\n")
cat("Error de Monte Carlo cerca de 0,05:", round(sqrt(0.05 * 0.95 / REPS), 4), "\n\n")
for (id in c("H0", "DP", "DR", "INH")) {
  cat(id, "\n")
  x <- do.call(rbind, lapply(res[grid$id == id], function(z) z))
  print(x, row.names = FALSE)
  cat("\n")
}
sink()
cat("Hecho en", round(as.numeric(elapsed), 1), "min\n")

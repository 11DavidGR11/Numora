## ---------------------------------------------------------------------------
## fase_d_mixto_app.R -- fase D, entrega 2: el modelo de curvas tal como lo
## ejecuta la app (curves_analysis(), Numora 1.0.1), en lo que fase_d_mixto.R
## no probó:
##   * muestreos perdidos al azar (0 % o 20 % de los puntos);
##   * curvas que no son rectas: una saturación (y = b0 + A (1 − e^(−r t)),
##     A y r propios de cada unidad), como la producción acumulada de un BMP;
##   * tiempos en días (0 a 21) y tres condiciones (tres pares por pregunta).
## Bajo la hipótesis nula (las tres condiciones iguales) se mide la
## proporción de réplicas con algún p corregido (Holm) < 0,05 en el nivel y en
## la tendencia (error por familia), y cuántas veces el modelo no convergió.
## Con efecto (la condición C con una asíntota un 30 % mayor), la potencia.
##
## Primera pasada (sin la comprobación de curvatura): con curvas rectas el
## modelo aguantó (0,035-0,051) y ganó potencia al valor de cada unidad; con
## saturación no detectó nada (error 0, potencia 0-3 % frente a 47-60 % del
## valor de cada unidad). De ahí curves_bend_p(): las curvas que se doblan se
## responden con el valor de cada unidad. Las columnas level y trend son lo
## que responde la app, ya con esa regla.
##
##   Rscript Developer/Numora/tests/simulation/fase_d/fase_d_mixto_app.R
##       [--reps=1000] [--cores=N] [--out=fase_d_mixto_app.csv]
## ---------------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
opt <- function(name, default) {
  hit <- grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[1]) else default
}
REPS <- as.integer(opt("reps", "1000"))
CORES <- as.integer(opt("cores", as.character(max(1L, parallel::detectCores() - 1L))))
here <- {
  a <- commandArgs(FALSE); f <- sub("^--file=", "", a[grepl("^--file=", a)])
  if (length(f)) dirname(normalizePath(f)) else getwd()
}
APP <- normalizePath(file.path(here, "..", "..", "..", "..", "..", "Numora"))
OUT <- opt("out", file.path(here, "fase_d_mixto_app.csv"))

grid <- expand.grid(k = c(3L, 4L, 6L), shape = c("line", "sat"), miss = c(0, 0.2),
                    eff = c(0, 1), stringsAsFactors = FALSE)
grid$id <- sprintf("A%02d", seq_len(nrow(grid)))

sim_one <- function(s) {
  days <- c(0, 1, 3, 5, 7, 10, 14, 21)
  conds <- c("A", "B", "C")
  d <- do.call(rbind, lapply(conds, function(g) {
    do.call(rbind, lapply(seq_len(s$k), function(i) {
      up <- if (g == "C" && s$eff == 1) 1.3 else 1
      if (s$shape == "line") {
        y <- stats::rnorm(1, 10, 1) + stats::rnorm(1, 1, 0.25) * up * days
      } else {
        A <- stats::rnorm(1, 20, 3) * up; r <- exp(stats::rnorm(1, log(0.2), 0.2))
        y <- stats::rnorm(1, 2, 0.5) + A * (1 - exp(-r * days))
      }
      e <- as.numeric(stats::arima.sim(list(ar = 0.5), length(days), sd = 0.8 * sqrt(1 - 0.25)))
      data.frame(reactor = paste0(g, i), cond = g, dia = days, y = y + e)
    }))
  }))
  if (s$miss > 0) {
    drop <- stats::runif(nrow(d)) < s$miss & d$dia > 0
    d <- d[!drop, ]
  }
  d
}

run_scenario <- function(i, grid, reps, app) {
  setwd(app)
  suppressMessages({
    source(file.path("R", "deps.R"), encoding = "UTF-8")
    load_app_sources("R")
  })
  s <- grid[i, ]
  set.seed(20261003 + 7919 * i)
  r <- t(vapply(seq_len(reps), function(j) {
    d <- sim_one(s)
    tm <- curves_time(d, "cond", "reactor", "dia")
    cx <- curves_analysis(d, "y", "cond", "reactor", tm)
    ct <- cx$contrasts
    lv <- ct$Question == "level"; tr <- ct$Question == "trend"
    alt_l <- stats::p.adjust(ct$Alt_p[lv], "holm"); alt_t <- stats::p.adjust(ct$Alt_p[tr], "holm")
    c(level = any(ct$P_adj[lv] < 0.05), trend = any(ct$P_adj[tr] < 0.05),
      alt_level = any(alt_l < 0.05), alt_trend = any(alt_t < 0.05),
      bent = isTRUE(cx$fits$Bent),
      units = cx$fits$Method == "units" && !isTRUE(cx$fits$Bent),
      no_car1 = cx$fits$Method == "lme")
  }, numeric(7)))
  data.frame(s, as.list(colMeans(r, na.rm = TRUE)), reps = reps)
}

t0 <- Sys.time()
cl <- parallel::makeCluster(CORES)
parallel::clusterExport(cl, "sim_one")
res <- do.call(rbind, parallel::parLapplyLB(cl, seq_len(nrow(grid)), run_scenario,
                                            grid = grid, reps = REPS, app = APP))
parallel::stopCluster(cl)
res <- res[order(res$id), ]
utils::write.csv(res, OUT, row.names = FALSE)

sink(sub("[.]csv$", "_out.txt", OUT))
cat("fase_d_mixto_app.R:", REPS, "réplicas por escenario,", CORES, "núcleos,",
    format(round(difftime(Sys.time(), t0, units = "mins"), 1)), "\n")
cat("columnas: proporción de réplicas con algún p corregido (Holm, 3 pares) < 0,05;\n",
    "alt_ = valor de cada unidad (Welch) siempre; bent = curvas que se doblan\n",
    "(la app responde con el valor de cada unidad); units = el modelo no\n",
    "convergió; no_car1 = convergió sin la correlación\n\n", sep = "")
for (e in unique(grid$eff)) {
  cat(if (e == 0) "== ERROR POR FAMILIA (sin efecto) ==\n" else "== POTENCIA (asíntota de C un 30 % mayor) ==\n")
  print(format(res[res$eff == e, c("k", "shape", "miss", "level", "trend", "alt_level",
                                   "alt_trend", "bent", "units", "no_car1")], digits = 3),
        row.names = FALSE)
  cat("\n")
}
sink()
cat(readLines(sub("[.]csv$", "_out.txt", OUT)), sep = "\n")

## Peto-Peto por permutaciones (Numora 2.0.0): valores censurados con grupos
## pequeños. (pendientes de Numora, límites conocidos de la 1.1.0; decisión del
## 05-10-2026.)
##
## Lo mismo que la parte A de tanda3/tanda3_sim.R (lognormales, 20 % o 50 %
## censurado, un LD, dos LD al azar o dos LD según el grupo), con 2 y 3 grupos
## de 5, 8 o 12 unidades, y dos formas de calcular el p:
##   asint   la χ² de survival::survdiff(rho = 1) (lo de la 1.2.1; cens_peto())
##   perm    la permutación de las etiquetas (cens_peto_perm(); lo elegido
##           por debajo de 15 unidades): exacta con dos grupos, Monte Carlo
##           con tres (aquí B = 1999 para que la simulación dure minutos; la
##           app usa 9999; el p (1 + b)/(B + 1) es válido con cualquier B)
## Con tres grupos, además, los tres pares con Holm: P(algún par
## significativo) bajo H0.
##
## Uso, desde la raíz del repositorio:
##   Rscript Developer/Numora/tests/simulation/peto/peto_sim.R [réplicas] [núcleos]
## (por defecto 2000 réplicas y 6 núcleos). Cada escenario fija su semilla
## (20261005 + fila) y cada réplica la suya (+ réplica). Salida:
## peto_sim_out.txt.

suppressMessages(library(parallel))
a <- commandArgs(trailingOnly = TRUE)
REPS  <- if (length(a) >= 1) as.integer(a[1]) else 2000L
CORES <- if (length(a) >= 2) as.integer(a[2]) else 6L
args <- commandArgs(trailingOnly = FALSE)
script <- sub("^--file=", "", args[grepl("^--file=", args)])
here <- if (length(script)) dirname(normalizePath(script)) else getwd()
root <- normalizePath(file.path(here, "..", "..", "..", "..", "..", "Numora"),
                      winslash = "/")

grid <- expand.grid(k = c(2L, 3L), n = c(5L, 8L, 12L), cens = c(0.2, 0.5),
                    lds = c("one", "two_random", "two_by_group"),
                    shift = c(0, 0.8), stringsAsFactors = FALSE)

lds_for <- function(cens, kind, g) {
  q <- stats::qlnorm(cens)
  switch(kind,
    one = rep(q, length(g)),
    two_random = sample(c(stats::qlnorm(cens * 0.5), stats::qlnorm(min(0.95, cens * 1.5))),
                        length(g), TRUE),
    two_by_group = ifelse(as.integer(g) %% 2 == 1, stats::qlnorm(cens * 0.5),
                          stats::qlnorm(min(0.95, cens * 1.5))))
}

one_rep <- function(r, i) {
  x <- grid[i, ]
  set.seed(20261005 + 100000 * i + r)
  g <- factor(rep(seq_len(x$k), each = x$n))
  mu <- c(0, rep(x$shift, x$k - 1))[as.integer(g)]
  y <- stats::rlnorm(length(g), mu, 1)
  ld <- lds_for(x$cens, x$lds, g)
  cen <- y < ld
  obs <- ifelse(cen, ld, y)
  if (sum(!cen) < 2) return(c(asint = NA, perm = NA, pairs_asint = NA, pairs_perm = NA))
  pa <- cens_peto(obs, cen, g)[["p"]]
  pp <- cens_peto_perm(obs, cen, g, seed = r)[["p"]]
  pairs <- c(NA, NA)
  if (x$k == 3) {
    cb <- utils::combn(3, 2)
    q <- apply(cb, 2, function(pr) {
      s <- as.integer(g) %in% pr
      gg <- droplevels(g[s])
      c(cens_peto(obs[s], cen[s], gg)[["p"]], cens_peto_perm(obs[s], cen[s], gg, seed = r)[["p"]])
    })
    pairs <- c(any(stats::p.adjust(q[1, ], "holm") < 0.05, na.rm = TRUE),
               any(stats::p.adjust(q[2, ], "holm") < 0.05, na.rm = TRUE))
  }
  c(asint = isTRUE(pa < 0.05), perm = isTRUE(pp < 0.05),
    pairs_asint = pairs[1], pairs_perm = pairs[2])
}

cl <- makeCluster(CORES)
on.exit(stopCluster(cl), add = TRUE)
clusterExport(cl, c("root", "grid", "lds_for", "one_rep"))
invisible(clusterEvalQ(cl, {
  suppressMessages(library(survival))
  source(file.path(root, "R", "stats_effectsize.R"), encoding = "UTF-8")   # with_seed()
  source(file.path(root, "R", "stats_censored_surv.R"), encoding = "UTF-8")
  CENS_PERM_B <- 1999L
  NULL
}))

t0 <- Sys.time()
res <- NULL
for (i in seq_len(nrow(grid))) {
  m <- parSapply(cl, seq_len(REPS), one_rep, i = i)
  res <- rbind(res, data.frame(grid[i, ], reps = sum(!is.na(m["asint", ])),
                               asint = mean(m["asint", ], na.rm = TRUE),
                               perm = mean(m["perm", ], na.rm = TRUE),
                               pairs_asint = mean(m["pairs_asint", ], na.rm = TRUE),
                               pairs_perm = mean(m["pairs_perm", ], na.rm = TRUE)))
}
elapsed <- difftime(Sys.time(), t0, units = "mins")
for (cc in c("asint", "perm", "pairs_asint", "pairs_perm")) res[[cc]] <- round(res[[cc]], 4)
sink(file.path(here, "peto_sim_out.txt"))
cat("Peto-Peto: asintótico (survdiff) frente a permutación\n")
cat("Réplicas por escenario:", REPS, " núcleos:", CORES, " minutos:",
    round(as.numeric(elapsed), 1), "\n")
cat("Error de Monte Carlo cerca de 0,05:", round(sqrt(0.05 * 0.95 / REPS), 4), "\n")
cat("asint/perm: P(rechazo) de la prueba global; pairs_*: P(algún par con Holm < 0,05) (3 grupos)\n\n")
cat("Desplazamiento 0 (error de tipo I)\n")
print(res[res$shift == 0, ], row.names = FALSE)
cat("\nDesplazamiento 0,8 en escala log (potencia)\n")
print(res[res$shift == 0.8, ], row.names = FALSE)
sink()
cat("Hecho en", round(as.numeric(elapsed), 1), "min\n")

## NA-4 (Numora 2.0.0): pares con rangos, tres grupos o más y pocas unidades.
## (AUDITORIA_04-10-2026, decisión del 05-10-2026.)
##
## Una respuesta, k grupos de n unidades (k = 3, 4, 5; n = 2, 3, 4, 5), datos
## normales con DE 1. En cada réplica se comparan tres formas de probar los
## pares, todas con Holm sobre los choose(k, 2) pares:
##   mw         Mann-Whitney exacto por par (cada par con sus rangos; lo de la
##              1.2.1)
##   dunn_z     Dunn (rangos conjuntos) con la aproximación normal
##   dunn_perm  Dunn con el p exacto de permutación (dunn_pairs() de la app;
##              lo elegido)
##
## Escenarios (medias de los grupos):
##   H0    todos 0: P(algún par significativo)
##   P1    (0, …, 0, 3): P(algún par NULO significativo) (nulo parcial)
##   P2    la mitad de abajo 0 y la de arriba 3: P(algún par nulo significativo)
##   HV    todos 0, el primero con DE 4 (heterocedástico; los grupos siguen
##         siendo estocásticamente iguales): P(algún par significativo)
##   D25   (0, …, 0, 2,5): potencia del par último − primero
##   TR    tendencia lineal de 0 a 3: potencia del par último − primero y
##         proporción media de pares detectados (todos distintos)
##
## Uso, desde la raíz del repositorio:
##   Rscript Developer/Numora/tests/simulation/na4/na4_sim.R [réplicas] [núcleos]
## (por defecto 2000 réplicas y 6 núcleos). Cada réplica fija su semilla
## (20261005 + réplica): el resultado no depende del número de núcleos.
## Salida: na4_sim_out.txt (en esta carpeta).

suppressMessages(library(parallel))
a <- commandArgs(trailingOnly = TRUE)
REPS  <- if (length(a) >= 1) as.integer(a[1]) else 2000L
CORES <- if (length(a) >= 2) as.integer(a[2]) else 6L

args <- commandArgs(trailingOnly = FALSE)
script <- sub("^--file=", "", args[grepl("^--file=", args)])
here <- if (length(script)) dirname(normalizePath(script)) else getwd()
root <- normalizePath(file.path(here, "..", "..", "..", "..", "..", "Numora"),
                      winslash = "/")
ALPHA <- 0.05

scen_mu <- function(id, k) {
  switch(id,
    H0 = rep(0, k), HV = rep(0, k),
    P1 = c(rep(0, k - 1), 3),
    P2 = c(rep(0, ceiling(k / 2)), rep(3, floor(k / 2))),
    D25 = c(rep(0, k - 1), 2.5),
    TR = seq(0, 3, length.out = k))
}
SCEN <- c("H0", "P1", "P2", "HV", "D25", "TR")

one_rep <- function(i, id, k, n) {
  set.seed(20261005 + i)
  mu <- scen_mu(id, k)
  sdv <- if (id == "HV") c(4, rep(1, k - 1)) else rep(1, k)
  lv <- LETTERS[seq_len(k)]
  g <- factor(rep(lv, each = n), levels = lv)
  y <- stats::rnorm(k * n, rep(mu, each = n), rep(sdv, each = n))
  pr <- utils::combn(lv, 2)
  p_mw <- apply(pr, 2, function(p) {
    suppressWarnings(stats::wilcox.test(y[g == p[2]], y[g == p[1]], exact = TRUE)$p.value)
  })
  dp <- dunn_pairs(y, g, pr, seed = 1234)
  p_dz <- 2 * stats::pnorm(-abs(dp$Z))
  p_dp <- dp$P
  ip <- utils::combn(k, 2)
  null_pair <- mu[ip[1, ]] == mu[ip[2, ]]
  last <- which(ip[1, ] == 1 & ip[2, ] == k)
  res <- lapply(list(mw = p_mw, dunn_z = p_dz, dunn_perm = p_dp), function(p) {
    s <- stats::p.adjust(p, "holm") < ALPHA
    c(any = any(s), any_null = any(s[null_pair]), last = s[last],
      prop = mean(s[!null_pair]))
  })
  unlist(res)
}

cl <- makeCluster(CORES)
on.exit(stopCluster(cl), add = TRUE)
clusterExport(cl, c("root", "scen_mu", "one_rep", "ALPHA"))
invisible(clusterEvalQ(cl, {
  source(file.path(root, "R", "stats_posthoc.R"), encoding = "UTF-8")
  NULL
}))

grid <- expand.grid(n = 2:5, k = 3:5, id = SCEN, stringsAsFactors = FALSE)
t0 <- Sys.time()
out <- NULL
for (r in seq_len(nrow(grid))) {
  gk <- grid[r, ]
  m <- parSapply(cl, seq_len(REPS), one_rep, id = gk$id, k = gk$k, n = gk$n)
  mm <- rowMeans(m, na.rm = TRUE)
  for (meth in c("mw", "dunn_z", "dunn_perm")) {
    out <- rbind(out, data.frame(id = gk$id, k = gk$k, n = gk$n, method = meth,
      any = mm[[paste0(meth, ".any")]], any_null = mm[[paste0(meth, ".any_null")]],
      last = mm[[paste0(meth, ".last")]], prop = mm[[paste0(meth, ".prop")]]))
  }
}
elapsed <- difftime(Sys.time(), t0, units = "mins")

fmt <- function(x) formatC(x, format = "f", digits = 3)
sink(file.path(here, "na4_sim_out.txt"))
cat("NA-4: pares con rangos (Holm sobre los choose(k, 2) pares de una respuesta)\n")
cat("Réplicas por celda:", REPS, " núcleos:", CORES, " minutos:",
    round(as.numeric(elapsed), 1), "\n")
cat("Error de Monte Carlo: 0,005 cerca de 0,05; 0,011 como máximo.\n\n")
show <- function(id, col, title) {
  cat(title, "\n")
  s <- out[out$id == id, ]
  w <- reshape(s[, c("k", "n", "method", col)], idvar = c("k", "n"),
               timevar = "method", direction = "wide")
  names(w) <- sub(paste0("^", col, "[.]"), "", names(w))
  w <- w[order(w$k, w$n), ]
  for (cc in c("mw", "dunn_z", "dunn_perm")) w[[cc]] <- fmt(w[[cc]])
  print(w, row.names = FALSE)
  cat("\n")
}
show("H0", "any", "H0: P(algún par significativo)")
show("P1", "any_null", "P1 (0, ..., 0, 3): P(algún par nulo significativo)")
show("P2", "any_null", "P2 (mitad 0, mitad 3): P(algún par nulo significativo)")
show("HV", "any", "HV (todos 0, el primero con DE 4): P(algún par significativo)")
show("D25", "last", "D25 (0, ..., 0, 2,5): potencia del par último - primero")
show("D25", "any_null", "D25: P(algún par nulo significativo)")
show("TR", "last", "TR (0 a 3): potencia del par último - primero")
show("TR", "prop", "TR: proporción media de pares detectados")
sink()
cat("Hecho en", round(as.numeric(elapsed), 1), "min\n")

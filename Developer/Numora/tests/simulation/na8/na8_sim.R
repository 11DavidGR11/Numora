## ---------------------------------------------------------------------------
## na8_sim.R -- NA-8 (auditoría del 04-10-2026): tratamientos en bloques.
## ¿HC2 con los grados de libertad de Bell-McCaffrey en vez de HC3 con los gl
## residuales? Mismo diseño que fase_b_sim.R (3 tratamientos, el primero
## control, b bloques, r unidades por tratamiento y bloque, efecto de bloque
## aleatorio con DE sb, error con la misma DE, el triple en un tratamiento o
## el triple en un bloque).
##
## Métodos, sobre los mismos datos (modelo aditivo y ~ trt + bloque):
##   ols     t clásica con los gl residuales
##   hc3     HC3, gl residuales (Numora 1.2)
##   hc2     HC2, gl residuales
##   hc2bm   HC2, gl de Bell-McCaffrey de cada contraste (la propuesta)
##
## Mide, para los tres pares con Holm: error de familia bajo la nula (o
## potencia de T2 − T1 con 1 DE de diferencia en T2 y T3), cobertura
## simultánea de los IC de Bonferroni (1 − 0,05/3) y la potencia de algún par.
##
## Uso: Rscript Developer/Numora/tests/simulation/na8/na8_sim.R [réplicas] [núcleos]
## Por defecto 2000 réplicas y 6 núcleos. Salida: na8_sim_out.txt.
## Semilla de cada escenario: 20261005 + 7919 * escenario.
## ---------------------------------------------------------------------------

suppressMessages(library(parallel))
args <- commandArgs(trailingOnly = TRUE)
REPS <- if (length(args) >= 1) as.integer(args[1]) else 2000L
CORES <- if (length(args) >= 2) as.integer(args[2]) else 6L
here <- "Developer/Numora/tests/simulation/na8"

grid <- rbind(
  expand.grid(b = c(2L, 3L, 4L), r = c(1L, 2L, 3L), sb = c(0, 1, 3),
              het = c("none", "trt", "block"), delta = 0, stringsAsFactors = FALSE),
  expand.grid(b = c(2L, 3L, 4L, 6L), r = c(1L, 2L, 3L), sb = 1, het = c("none", "trt"),
              delta = 1, stringsAsFactors = FALSE),
  expand.grid(b = 6L, r = 1L, sb = c(0, 1, 3), het = c("none", "trt", "block"),
              delta = 0, stringsAsFactors = FALSE))

sim_data <- function(s) {
  trt <- factor(rep(c("T1", "T2", "T3"), each = s$b * s$r))
  blk <- factor(rep(rep(paste0("B", seq_len(s$b)), each = s$r), 3))
  be <- stats::rnorm(s$b, 0, s$sb)[as.integer(blk)]
  sd <- switch(s$het, none = 1, trt = c(1, 1, 3)[as.integer(trt)],
               block = ifelse(as.integer(blk) == s$b, 3, 1))
  mu <- c(0, s$delta, s$delta)[as.integer(trt)]
  data.frame(y = mu + be + stats::rnorm(length(trt), 0, sd), trt = trt, blk = blk)
}

run_scen <- function(i) {
  s <- grid[i, ]
  set.seed(20261005 + 7919 * i)
  truth <- c(s$delta, s$delta, 0)                      # T2-T1, T3-T1, T3-T2
  meths <- c("ols", "hc3", "hc2", "hc2bm")
  acc <- matrix(0, 4, length(meths), dimnames = list(c("fwer", "cover", "pow21", "any"), meths))
  n_ok <- 0
  for (j in seq_len(REPS)) {
    d <- sim_data(s)
    X <- stats::model.matrix(~ trt + blk, d)
    p <- lmr_fit(X, d$y)
    if (is.null(p) || p$df < 1) next
    C <- rbind(c(0, 1, 0, rep(0, ncol(X) - 3)), c(0, 0, 1, rep(0, ncol(X) - 3)),
               c(0, -1, 1, rep(0, ncol(X) - 3)))
    colnames(C) <- colnames(X)
    est <- drop(C %*% p$beta)
    s2 <- sum(p$e^2) / p$df
    se <- list(ols = sqrt(rowSums((C %*% (s2 * p$XtXi)) * C)),
               hc3 = sqrt(rowSums((C %*% lmr_vcov(p, "HC3")) * C)),
               hc2 = sqrt(rowSums((C %*% lmr_vcov(p, "HC2")) * C)))
    bm <- lmr_contrasts_bm(p, C)
    se$hc2bm <- bm$SE
    dfs <- list(ols = rep(p$df, 3), hc3 = rep(p$df, 3), hc2 = rep(p$df, 3), hc2bm = bm$df)
    n_ok <- n_ok + 1
    for (m in meths) {
      pv <- 2 * stats::pt(-abs(est / se[[m]]), dfs[[m]])
      pa <- stats::p.adjust(pv, "holm")
      q <- stats::qt(1 - 0.05 / 6, dfs[[m]])
      null <- truth == 0
      acc["fwer", m] <- acc["fwer", m] + any(pa[null] < 0.05)
      acc["cover", m] <- acc["cover", m] + all(abs(est - truth) <= q * se[[m]])
      acc["pow21", m] <- acc["pow21", m] + (pa[1] < 0.05)
      acc["any", m] <- acc["any", m] + any(pa < 0.05)
    }
  }
  cbind(s, n = n_ok, as.data.frame(t(as.vector(acc / n_ok))), row.names = NULL) -> out
  names(out)[-(1:(ncol(s) + 1))] <- as.vector(outer(rownames(acc), meths, paste, sep = "_"))
  out
}

cl <- makeCluster(CORES)
invisible(clusterEvalQ(cl, {
  source("Numora/R/deps.R", encoding = "UTF-8")
  suppressMessages(load_app_sources("Numora/R"))
}))
clusterExport(cl, c("grid", "sim_data", "run_scen", "REPS"))
t0 <- Sys.time()
res <- do.call(rbind, parLapplyLB(cl, seq_len(nrow(grid)), run_scen))
stopCluster(cl)
utils::write.csv(res, file.path(here, "na8_sim.csv"), row.names = FALSE)

f <- function(v) sprintf("%.3f", v)
lines <- c("NA-8: bloques, tres tratamientos, pares con Holm (na8_sim.R)",
           sprintf("%d réplicas por escenario. FWER: algún par nulo con p de Holm < 0,05; cobertura:", REPS),
           "los tres IC de Bonferroni contienen la diferencia; potencia: T2 − T1 (delta = 1).", "",
           "## Bajo la nula: error de familia (FWER) y cobertura",
           sprintf("%-26s %8s %8s %8s %8s | %8s %8s %8s %8s", "b r sb het", "ols", "hc3", "hc2", "hc2bm",
                   "c:ols", "c:hc3", "c:hc2", "c:hc2bm"))
H0 <- res[res$delta == 0, ]
for (k in seq_len(nrow(H0))) {
  x <- H0[k, ]
  lines <- c(lines, sprintf("%-26s %8s %8s %8s %8s | %8s %8s %8s %8s",
                            paste(x$b, x$r, x$sb, x$het), f(x$fwer_ols), f(x$fwer_hc3), f(x$fwer_hc2),
                            f(x$fwer_hc2bm), f(x$cover_ols), f(x$cover_hc3), f(x$cover_hc2), f(x$cover_hc2bm)))
}
lines <- c(lines, "", "## Con efecto (delta = 1 en T2 y T3): potencia de T2 − T1 y cobertura",
           sprintf("%-26s %8s %8s %8s %8s | %8s %8s %8s %8s", "b r sb het", "ols", "hc3", "hc2", "hc2bm",
                   "c:ols", "c:hc3", "c:hc2", "c:hc2bm"))
H1 <- res[res$delta > 0, ]
for (k in seq_len(nrow(H1))) {
  x <- H1[k, ]
  lines <- c(lines, sprintf("%-26s %8s %8s %8s %8s | %8s %8s %8s %8s",
                            paste(x$b, x$r, x$sb, x$het), f(x$pow21_ols), f(x$pow21_hc3), f(x$pow21_hc2),
                            f(x$pow21_hc2bm), f(x$cover_ols), f(x$cover_hc3), f(x$cover_hc2), f(x$cover_hc2bm)))
}
sm <- function(sel, col) sprintf("%.3f", max(res[sel, col]))
lines <- c(lines, "", "## Resumen (máximo del FWER bajo la nula, por r)",
           vapply(1:3, function(r) sprintf("r = %d: ols %s, hc3 %s, hc2 %s, hc2bm %s", r,
                                           sm(res$delta == 0 & res$r == r, "fwer_ols"),
                                           sm(res$delta == 0 & res$r == r, "fwer_hc3"),
                                           sm(res$delta == 0 & res$r == r, "fwer_hc2"),
                                           sm(res$delta == 0 & res$r == r, "fwer_hc2bm")), ""),
           "", sprintf("Tiempo: %.1f min", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
writeLines(lines, file.path(here, "na8_sim_out.txt"), useBytes = TRUE)
cat(lines, sep = "\n")

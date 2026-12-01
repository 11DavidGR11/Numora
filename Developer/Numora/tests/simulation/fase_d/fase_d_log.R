## ---------------------------------------------------------------------------
## fase_d_log.R -- fase D, escala logarítmica del pareado (Numora 3.1.0):
## ¿qué gana analizar log(después / antes) cuando el cambio es proporcional?
##
##   Rscript Developer/Numora/tests/simulation/fase_d/fase_d_log.R
##       [--reps=10000] [--cores=N] [--out=fase_d_log.csv]
##
## Los datos: n unidades con un tamaño propio L_i (lognormal, sigma_L = 0,3 o
## 1: unidades parecidas o muy distintas). Antes = L_i * exp(u), después =
## L_i * exp(theta + e_i + u'), con u, u' ruido de medida (DE 0,05 en log) y
## el cambio propio e_i:
##   normal  e ~ N(0, 0,2)
##   t3      e ~ 0,2 * t3 / sqrt(3)
##   asim    e ~ 0,2 * (lognormal(0, 1) centrada, DE 1): asimétrico en log
## theta = 0 (el cociente de medias geométricas vale 1) o log(1,15).
## Métodos:
##   t_dif   t pareado sobre después − antes (otra hipótesis: media de las
##           diferencias; se da para ver qué pasa si se ignora la escala)
##   t_log   t pareado sobre log(después / antes): cociente de medias
##           geométricas, exp(media) con su IC
##   w_log   Wilcoxon sobre log(después / antes): cociente mediano (HL)
## Objetivos: error de tipo I y cobertura del cociente con theta = 0 y
## potencia con un 15 %.
## ---------------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
opt <- function(name, default) {
  hit <- grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[1]) else default
}
REPS <- as.integer(opt("reps", "10000"))
CORES <- as.integer(opt("cores", as.character(max(1L, parallel::detectCores() - 1L))))
here <- {
  a <- commandArgs(FALSE); f <- sub("^--file=", "", a[grepl("^--file=", a)])
  if (length(f)) dirname(normalizePath(f)) else getwd()
}
OUT <- opt("out", file.path(here, "fase_d_log.csv"))

grid <- expand.grid(n = c(3L, 4L, 5L, 6L, 8L, 10L, 15L), sl = c(0.3, 1),
                    dist = c("normal", "t3", "asim"), theta = c(0, log(1.15)),
                    stringsAsFactors = FALSE)
grid$id <- sprintf("L%03d", seq_len(nrow(grid)))

rchange <- function(m, dist) {
  0.2 * switch(dist,
    normal = stats::rnorm(m),
    t3     = stats::rt(m, 3) / sqrt(3),
    asim   = (stats::rlnorm(m) - exp(0.5)) / sqrt((exp(1) - 1) * exp(1)))
}

run_scenario <- function(i, grid, reps) {
  s <- grid[i, ]
  set.seed(20261002 + 7919 * i)
  r <- t(vapply(seq_len(reps), function(j) {
    L <- stats::rlnorm(s$n, 3, s$sl)
    a <- L * exp(stats::rnorm(s$n, 0, 0.05))
    b <- L * exp(s$theta + rchange(s$n, s$dist) + stats::rnorm(s$n, 0, 0.05))
    d <- b - a; ld <- log(b) - log(a)
    td <- stats::t.test(d)
    tl <- stats::t.test(ld)
    ex <- !anyDuplicated(abs(ld)) && s$n >= 6
    wl <- if (s$n >= 6) suppressWarnings(stats::wilcox.test(ld, exact = ex, conf.int = TRUE)) else NULL
    c(t_dif = td$p.value < 0.05,
      t_log = tl$p.value < 0.05,
      t_log_cov = tl$conf.int[1] <= s$theta && s$theta <= tl$conf.int[2],
      w_log = if (is.null(wl)) NA else wl$p.value < 0.05,
      w_log_cov = if (is.null(wl)) NA else wl$conf.int[1] <= s$theta && s$theta <= wl$conf.int[2])
  }, numeric(5)))
  data.frame(s, as.list(colMeans(r, na.rm = TRUE)), reps = reps)
}

t0 <- Sys.time()
cl <- parallel::makeCluster(CORES)
parallel::clusterExport(cl, "rchange")
res <- do.call(rbind, parallel::parLapplyLB(cl, seq_len(nrow(grid)), run_scenario,
                                            grid = grid, reps = REPS))
parallel::stopCluster(cl)
res <- res[order(res$id), ]
utils::write.csv(res, OUT, row.names = FALSE)

sink(sub("[.]csv$", "_out.txt", OUT))
cat("fase_d_log.R:", REPS, "réplicas por escenario,", CORES, "núcleos,",
    format(round(difftime(Sys.time(), t0, units = "mins"), 1)), "\n")
cat("(con theta = 0 la media de después − antes NO es 0: la columna t_dif",
    "no es error de tipo I, sino lo que daría ignorar la escala; el asim es",
    "asimétrico en log y su pseudomediana no es 0)\n\n")
for (th in unique(grid$theta)) {
  cat("== theta =", format(round(exp(th), 2)), "(cociente) ==\n")
  print(format(res[res$theta == th, c("n", "sl", "dist", "t_dif", "t_log",
                                      "t_log_cov", "w_log", "w_log_cov")],
               digits = 3), row.names = FALSE)
  cat("\n")
}
sink()
cat(readLines(sub("[.]csv$", "_out.txt", OUT)), sep = "\n")

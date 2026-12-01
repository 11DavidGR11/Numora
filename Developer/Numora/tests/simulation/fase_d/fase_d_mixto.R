## ---------------------------------------------------------------------------
## fase_d_mixto.R -- fase D, entrega 2: ¿aguanta un modelo mixto con las
## unidades que hay en el laboratorio? (Numora 1.0.1)
##
##   Rscript Developer/Numora/tests/simulation/fase_d/fase_d_mixto.R
##       [--reps=2000] [--cores=N] [--out=fase_d_mixto.csv]
##
## Los datos: dos grupos de k unidades (reactores, botellas), cada una medida
## en T tiempos igualmente espaciados (t de 0 a 1). Cada unidad tiene su nivel
## (DE 1) y su pendiente (DE sb = 0 o 1); el ruido de cada muestreo tiene DE
## 0,5 y autocorrelación rho entre muestreos seguidos (AR(1)).
##   y = b0_i + (b1_i + delta_t * g) * t + delta_g * g + e
## Con delta_g = delta_t = 0, error de tipo I; con 1, potencia.
## Las dos preguntas: ¿difieren los grupos en el nivel medio del curso
## (efecto de grupo con t centrado)? ¿Difieren en la tendencia (grupo × t)?
## Métodos:
##   ri      lme, unidad aleatoria (ordenada) + corCAR1, gl de nlme
##   rs      lme, ordenada y pendiente aleatorias + corCAR1, gl de nlme
##   rs_btw  el mismo ajuste, con gl entre unidades (2k − 2) para las dos
##           pruebas (conservador: lo que se plantea para la app)
##   sum     valor de cada unidad: media y pendiente MCO de cada unidad, y
##           Welch entre grupos (la ruta actual de Numora)
## ---------------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
opt <- function(name, default) {
  hit <- grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[1]) else default
}
REPS <- as.integer(opt("reps", "2000"))
CORES <- as.integer(opt("cores", as.character(max(1L, parallel::detectCores() - 1L))))
here <- {
  a <- commandArgs(FALSE); f <- sub("^--file=", "", a[grepl("^--file=", a)])
  if (length(f)) dirname(normalizePath(f)) else getwd()
}
OUT <- opt("out", file.path(here, "fase_d_mixto.csv"))

grid <- expand.grid(k = c(2L, 3L, 4L, 6L), nt = c(5L, 8L), rho = c(0.3, 0.7),
                    sb = c(0, 1), eff = c(0, 1), stringsAsFactors = FALSE)
grid$id <- sprintf("M%03d", seq_len(nrow(grid)))

sim_one <- function(s) {
  n <- 2 * s$k
  t <- seq(0, 1, length.out = s$nt)
  g <- rep(0:1, each = s$k)
  d <- do.call(rbind, lapply(seq_len(n), function(i) {
    e <- as.numeric(stats::arima.sim(list(ar = s$rho), s$nt, sd = 0.5 * sqrt(1 - s$rho^2)))
    b0 <- stats::rnorm(1, 0, 1); b1 <- stats::rnorm(1, 0, s$sb)
    data.frame(u = factor(i), g = factor(g[i]), t = t,
               y = b0 + (b1 + s$eff * g[i]) * t + s$eff * g[i] + e)
  }))
  d$tc <- d$t - mean(t)
  d
}

p_of <- function(fit, df_btw = NULL) {
  tt <- summary(fit)$tTable
  rows <- c("g1", "g1:tc")
  if (is.null(df_btw)) return(tt[rows, "p-value"])
  2 * stats::pt(-abs(tt[rows, "t-value"]), df_btw)
}

run_scenario <- function(i, grid, reps) {
  s <- grid[i, ]
  set.seed(20261002 + 104729 * i)
  ctl <- nlme::lmeControl(returnObject = TRUE, msMaxIter = 200, opt = "optim")
  r <- t(vapply(seq_len(reps), function(j) {
    d <- sim_one(s)
    ri <- tryCatch(nlme::lme(y ~ g * tc, random = ~ 1 | u, data = d, method = "REML",
                             correlation = nlme::corCAR1(form = ~ t | u), control = ctl),
                   error = function(e) NULL)
    rs <- tryCatch(nlme::lme(y ~ g * tc, random = ~ tc | u, data = d, method = "REML",
                             correlation = nlme::corCAR1(form = ~ t | u), control = ctl),
                   error = function(e) NULL)
    um <- tapply(d$y, d$u, mean)
    us <- sapply(split(d, d$u), function(x) stats::coef(stats::lm(y ~ t, x))[2])
    gu <- rep(0:1, each = s$k)
    pw <- function(v) stats::t.test(v[gu == 1], v[gu == 0])$p.value
    c(ri = if (is.null(ri)) c(NA, NA) else p_of(ri),
      rs = if (is.null(rs)) c(NA, NA) else p_of(rs),
      rs_btw = if (is.null(rs)) c(NA, NA) else p_of(rs, 2 * s$k - 2),
      sum = c(pw(um), pw(us)),
      fail = c(is.null(ri), is.null(rs)))
  }, numeric(10)))
  rej <- colMeans(r[, 1:8] < 0.05, na.rm = TRUE)
  names(rej) <- c("ri_g", "ri_gt", "rs_g", "rs_gt", "rsb_g", "rsb_gt", "sum_g", "sum_gt")
  data.frame(s, as.list(rej), fail_ri = mean(r[, 9]), fail_rs = mean(r[, 10]), reps = reps)
}

t0 <- Sys.time()
cl <- parallel::makeCluster(CORES)
parallel::clusterExport(cl, c("sim_one", "p_of"))
res <- do.call(rbind, parallel::parLapplyLB(cl, seq_len(nrow(grid)), run_scenario,
                                            grid = grid, reps = REPS))
parallel::stopCluster(cl)
res <- res[order(res$id), ]
utils::write.csv(res, OUT, row.names = FALSE)

sink(sub("[.]csv$", "_out.txt", OUT))
cat("fase_d_mixto.R:", REPS, "réplicas por escenario,", CORES, "núcleos,",
    format(round(difftime(Sys.time(), t0, units = "mins"), 1)), "\n")
cat("columnas: proporción de p < 0,05; _g = efecto de grupo, _gt = grupo × tiempo\n\n")
for (e in unique(grid$eff)) {
  cat(if (e == 0) "== ERROR DE TIPO I (sin efecto) ==\n" else "== POTENCIA (efecto 1 en nivel y en pendiente) ==\n")
  print(format(res[res$eff == e, c("k", "nt", "rho", "sb", "ri_g", "ri_gt", "rs_g", "rs_gt",
                                   "rsb_g", "rsb_gt", "sum_g", "sum_gt", "fail_rs")],
               digits = 3), row.names = FALSE)
  cat("\n")
}
sink()
cat(readLines(sub("[.]csv$", "_out.txt", OUT)), sep = "\n")

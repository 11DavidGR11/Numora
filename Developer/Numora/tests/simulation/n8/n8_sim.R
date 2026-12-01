## N8, parte estadística (Numora 2.4.0, pendiente N8): antes y
## después de cada cambio.
##
## «Antes» es el código anterior a N8, copiado en antes/ (stats_robust,
## stats_effectsize y stats_assumptions tal como estaban) y cargado en un
## entorno aparte; «después» es Numora/R de ahora.
##
##   A  IC de Hodges-Lehmann con empates: cobertura del desplazamiento
##      verdadero y discordancias entre el IC y la p (el IC excluye el 0 y
##      p >= 0,05, o al revés).
##   B  ε² de rangos: media con y sin efecto y % que la etiqueta de magnitud
##      llamaba «grande».
##   C  Probabilidad de superioridad: cobertura del IC con muy pocas unidades.
##   D  Shapiro-Wilk de los residuos: % de rechazos al 5 % con grupos normales
##      de DE distintas (debe ser 5 %) y potencia con datos lognormales.
##   E  Valores censurados con un LD común: error de tipo I y potencia de
##      Mann-Whitney declarándolos ausentes (lo único posible antes) y como
##      empate por debajo (ahora).
##
## Uso, desde la raíz del repositorio:
##   Rscript Developer/Numora/tests/simulation/n8/n8_sim.R
## Salida: n8_sim_out.txt (en esta carpeta). 12 núcleos.

suppressMessages(library(parallel))
CORES <- 12L

args <- commandArgs(trailingOnly = FALSE)
script <- sub("^--file=", "", args[grepl("^--file=", args)])
here <- if (length(script)) dirname(normalizePath(script)) else getwd()
root <- normalizePath(file.path(here, "..", "..", "..", "..", ".."),
                      winslash = "/")

init <- function(root, here) {
  setwd(root)
  suppressMessages({
    source("Numora/R/deps.R", encoding = "UTF-8")
    load_app_sources("Numora/R")
  })
  old <- new.env(parent = globalenv())
  for (f in list.files(file.path(here, "antes"), full.names = TRUE)) {
    sys.source(f, envir = old, keep.source = FALSE)
  }
  assign("old", old, envir = globalenv())
  invisible(TRUE)
}

cl <- makeCluster(CORES)
on.exit(stopCluster(cl), add = TRUE)
invisible(clusterCall(cl, init, root, here))
RNGkind("L'Ecuyer-CMRG")
out_file <- file.path(here, "n8_sim_out.txt")
sink(out_file, split = TRUE)
cat("N8, parte estadística. ", format(Sys.time(), "%Y-%m-%d %H:%M"), "\n\n")
t_all <- Sys.time()

run <- function(reps, f, s) {
  res <- parLapply(cl, seq_len(reps), f, s = s)
  do.call(rbind, res)
}
covers <- function(lo, hi, lo_open, hi_open, v) {
  (lo < v || (lo == v && !lo_open)) && (v < hi || (v == hi && !hi_open))
}

## --- A: Hodges-Lehmann con empates ------------------------------------------------
cat("A. IC de Hodges-Lehmann (95 %) con empates\n")
cat("   cob = cobertura del desplazamiento verdadero; disc = % de réplicas en",
    "que el IC y la p discrepan sobre el 0;\n   vacío = % en que la prueba",
    "rechaza todos los desplazamientos (sin IC; cuenta como no cubierto)\n\n")
hl_one <- function(i, s) {
  set.seed(80000 + i)
  draw <- function(n) switch(s$dist,
    u04 = sample(0:4, n, TRUE),
    u02 = sample(0:2, n, TRUE),
    rnorm = round(rnorm(n, 0, 1.2)))
  x1 <- draw(s$n1); x2 <- draw(s$n2) + s$delta
  a <- old$hodges_lehmann(x1, x2)
  b <- hodges_lehmann(x1, x2)
  f <- function(h, open) {
    # an empty confidence set (the test rejects every shift, N8) covers
    # nothing and agrees with p < 0.05
    if (identical(h$ci_status, "empty")) return(c(FALSE, FALSE, NA, TRUE))
    if (!identical(h$ci_status, "ok") || any(!is.finite(h$ci))) {
      return(c(NA, NA, NA, FALSE))
    }
    lo_o <- open && isTRUE(h$ci_open[1]); hi_o <- open && isTRUE(h$ci_open[2])
    excl <- !covers(h$ci[1], h$ci[2], lo_o, hi_o, 0)
    c(cov = covers(h$ci[1], h$ci[2], lo_o, hi_o, s$delta),
      disc = excl != (h$p.value < 0.05), width = diff(h$ci), empty = FALSE)
  }
  c(f(a, FALSE), f(b, TRUE))
}
clusterExport(cl, c("covers"))
hl_sc <- list(
  list(lab = "0:4, 8+8, δ=0",        dist = "u04", n1 = 8,   n2 = 8,   delta = 0),
  list(lab = "0:4, 11+11, δ=0",      dist = "u04", n1 = 11,  n2 = 11,  delta = 0),
  list(lab = "0:4, 11+11, δ=1",      dist = "u04", n1 = 11,  n2 = 11,  delta = 1),
  list(lab = "0:2, 10+12, δ=0",      dist = "u02", n1 = 10,  n2 = 12,  delta = 0),
  list(lab = "0:2, 15+15, δ=1",      dist = "u02", n1 = 15,  n2 = 15,  delta = 1),
  list(lab = "normal red., 12+12, δ=0", dist = "rnorm", n1 = 12, n2 = 12, delta = 0),
  list(lab = "normal red., 12+12, δ=1", dist = "rnorm", n1 = 12, n2 = 12, delta = 1),
  list(lab = "0:4, 60+60, δ=0 (asint.)",  dist = "u04", n1 = 60, n2 = 60, delta = 0),
  list(lab = "0:2, 200+150, δ=0 (asint.)", dist = "u02", n1 = 200, n2 = 150, delta = 0),
  list(lab = "0:2, 200+150, δ=1 (asint.)", dist = "u02", n1 = 200, n2 = 150, delta = 1))
REPS_A <- 2000
tab <- do.call(rbind, lapply(hl_sc, function(s) {
  m <- run(REPS_A, hl_one, s)
  data.frame(escenario = s$lab,
             cob_antes = mean(m[, 1], na.rm = TRUE),
             disc_antes = 100 * mean(m[, 2], na.rm = TRUE),
             ancho_antes = mean(m[, 3], na.rm = TRUE),
             cob_ahora = mean(m[, 5], na.rm = TRUE),
             disc_ahora = 100 * mean(m[, 6], na.rm = TRUE),
             ancho_ahora = mean(m[, 7], na.rm = TRUE),
             pct_vacio_ahora = 100 * mean(m[, 8]),
             stringsAsFactors = FALSE)
}))
print(format(tab, digits = 3), row.names = FALSE)
cat("   réplicas por escenario:", REPS_A, "\n\n")

## --- B: ε² de rangos --------------------------------------------------------------
cat("B. ε² de rangos, k = 3\n\n")
eps_one <- function(i, s) {
  set.seed(81000 + i)
  g <- factor(rep(1:3, each = s$n))
  y <- rnorm(3 * s$n, rep(c(0, 0, s$delta), each = s$n))
  a <- old$epsilon2_rank(y, g); b <- epsilon2_rank(y, g)
  c(a = a, grande = identical(old$effect_magnitude(a, "epsilon2_rank"), "large"),
    b = b, b_raw = epsilon2_rank(y, g, adjust = FALSE) * (3 * s$n - 1) / (3 * s$n - 3) -
      2 / (3 * s$n - 3))
}
eps_sc <- list(list(n = 3, delta = 0), list(n = 5, delta = 0),
               list(n = 10, delta = 0), list(n = 3, delta = 1.5),
               list(n = 10, delta = 1))
REPS_B <- 4000
tab <- do.call(rbind, lapply(eps_sc, function(s) {
  m <- run(REPS_B, eps_one, s)
  data.frame(n_por_grupo = s$n, delta = s$delta,
             media_antes = mean(m[, 1]), pct_grande_antes = 100 * mean(m[, 2]),
             media_ahora = mean(m[, 3]), media_sin_truncar = mean(m[, 4]))
}))
print(format(tab, digits = 3), row.names = FALSE)
cat("   réplicas por escenario:", REPS_B, "; ahora no hay etiqueta de magnitud\n\n")

## --- C: probabilidad de superioridad ------------------------------------------------
cat("C. IC 95 % de la probabilidad de superioridad (normales, desplazamiento δ)\n\n")
ps_one <- function(i, s) {
  set.seed(82000 + i)
  x1 <- rnorm(s$n1); x2 <- rnorm(s$n2, s$delta)
  th <- pnorm(s$delta / sqrt(2))
  a <- old$prob_superiority(x1, x2); b <- prob_superiority(x1, x2)
  c(a = a$ci[1] <= th && th <= a$ci[2], b = b$ci[1] <= th && th <= b$ci[2])
}
ps_sc <- list(list(n1 = 3, n2 = 3, delta = 0), list(n1 = 3, n2 = 4, delta = 0),
              list(n1 = 4, n2 = 4, delta = 0), list(n1 = 5, n2 = 5, delta = 0),
              list(n1 = 6, n2 = 6, delta = 0), list(n1 = 10, n2 = 10, delta = 0),
              list(n1 = 3, n2 = 3, delta = 1), list(n1 = 3, n2 = 3, delta = 3),
              list(n1 = 5, n2 = 5, delta = 1.5))
REPS_C <- 10000
tab <- do.call(rbind, lapply(ps_sc, function(s) {
  m <- run(REPS_C, ps_one, s)
  data.frame(n = paste0(s$n1, "+", s$n2), delta = s$delta,
             theta = round(pnorm(s$delta / sqrt(2)), 3),
             cob_antes = mean(m[, 1]), cob_ahora = mean(m[, 2]))
}))
print(format(tab, digits = 3), row.names = FALSE)
cat("   réplicas por escenario:", REPS_C, "\n\n")

## --- D: Shapiro-Wilk --------------------------------------------------------------
cat("D. Shapiro-Wilk de los residuos, % de p < 0,05\n\n")
sw_one <- function(i, s) {
  set.seed(83000 + i)
  k <- length(s$sd)
  g <- factor(rep(seq_len(k), each = s$n))
  y <- if (identical(s$dist, "lnorm")) {
    exp(rnorm(k * s$n)) * rep(s$sd, each = s$n)
  } else rnorm(k * s$n, 0, rep(s$sd, each = s$n))
  c(a = old$shapiro_residuals(y, g)$p < 0.05,
    b = shapiro_residuals(y, g)$p < 0.05)
}
sw_sc <- list(
  list(n = 3,  sd = c(1, 1, 1)), list(n = 3,  sd = c(1, 3, 5)),
  list(n = 4,  sd = c(1, 3, 5)), list(n = 5,  sd = c(1, 3, 5)),
  list(n = 6,  sd = c(1, 3, 5)), list(n = 10, sd = c(1, 1, 1)),
  list(n = 10, sd = c(1, 3, 5)), list(n = 20, sd = c(1, 3, 5)),
  list(n = 3,  sd = c(1, 10)),   list(n = 3,  sd = rep(1, 6)),
  list(n = 5,  sd = c(1, 1, 1), dist = "lnorm"),
  list(n = 10, sd = c(1, 1, 1), dist = "lnorm"),
  list(n = 10, sd = c(1, 3, 5), dist = "lnorm"))
REPS_D <- 3000
tab <- do.call(rbind, lapply(sw_sc, function(s) {
  m <- run(REPS_D, sw_one, s)
  data.frame(n_por_grupo = s$n, grupos = length(s$sd),
             DE = paste(s$sd[!duplicated(s$sd)], collapse = "/"),
             datos = s$dist %||% "normal",
             pct_antes = 100 * mean(m[, 1], na.rm = TRUE),
             pct_ahora = 100 * mean(m[, 2], na.rm = TRUE))
}))
print(format(tab, digits = 3), row.names = FALSE)
cat("   réplicas por escenario:", REPS_D, "\n\n")

## --- E: censurados con LD común ----------------------------------------------------
cat("E. Mann-Whitney con valores < LD (lognormales; LD en el cuantil q de la\n",
    "   distribución sin efecto), % de p < 0,05\n\n")
cens_one <- function(i, s) {
  set.seed(84000 + i)
  ld <- exp(qnorm(s$q))
  x1 <- exp(rnorm(s$n)); x2 <- exp(rnorm(s$n, s$delta))
  cell <- function(x) ifelse(x < ld, "<LD", format(x, digits = 6))
  d <- data.frame(g = rep(c("A", "B"), each = s$n), y = c(cell(x1), cell(x2)),
                  stringsAsFactors = FALSE)
  # antes: declarados ausentes
  y_na <- suppressWarnings(as.numeric(d$y))
  ok <- !is.na(y_na)
  a <- if (length(unique(d$g[ok])) == 2 && min(table(d$g[ok])) >= 2) {
    hodges_lehmann(y_na[ok & d$g == "A"], y_na[ok & d$g == "B"])$p.value
  } else NA
  # ahora: empate por debajo del LD
  y_t <- as.numeric(apply_censored_rank(d, "y")$data$y)
  if (!any(d$y == "<LD")) y_t <- as.numeric(d$y)
  b <- hodges_lehmann(y_t[d$g == "A"], y_t[d$g == "B"])$p.value
  c(a = a < 0.05, b = b < 0.05)
}
cens_sc <- list(list(n = 8,  q = 0.3, delta = 0), list(n = 8,  q = 0.5, delta = 0),
                list(n = 15, q = 0.3, delta = 0), list(n = 8,  q = 0.3, delta = 1.2),
                list(n = 8,  q = 0.5, delta = 1.2), list(n = 15, q = 0.3, delta = 1))
REPS_E <- 3000
tab <- do.call(rbind, lapply(cens_sc, function(s) {
  m <- run(REPS_E, cens_one, s)
  data.frame(n_por_grupo = s$n, q = s$q, delta = s$delta,
             pct_antes_NA = 100 * mean(m[, 1], na.rm = TRUE),
             pct_ahora_empate = 100 * mean(m[, 2], na.rm = TRUE))
}))
print(format(tab, digits = 3), row.names = FALSE)
cat("   réplicas por escenario:", REPS_E, "\n\n")

cat("Tiempo total:", format(round(difftime(Sys.time(), t_all, units = "mins"), 1)), "\n")
sink()

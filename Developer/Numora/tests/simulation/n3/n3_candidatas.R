## N3: ¿con qué grados de libertad se corrige d_av, y qué pasa con el IC si
## los límites se multiplican por J? Sin código de Numora: todas las variantes
## se calculan aquí, sobre los mismos datos.
##
## Estimación puntual de d_av = (m2 - m1) / sqrt((s1^2 + s2^2) / 2), sin
## corregir y con la J exacta de Hedges (1981) evaluada en:
##   pool  n1 + n2 - 2 (los gl de la DE combinada)
##   welch los gl de Welch de la t (los de la 2.3.0)
##   satt  los gl de Satterthwaite (1946) de la media de las dos varianzas,
##         nu = (n1-1)(n2-1)(s1^2+s2^2)^2 / ((n2-1) s1^4 + (n1-1) s2^4)
##         (los de la g*_s de Delacre et al., 2021)
##   true  los mismos de Satterthwaite con las varianzas verdaderas (oráculo,
##         solo como referencia: en la práctica no se conocen)
##   sattu Satterthwaite con los dos momentos estimados sin sesgo,
##         nu = S^2 / D - 2, S = s1^2 + s2^2, D = s1^4/(n1+1) + s2^4/(n2+1),
##         acotada a [min(n) - 1, n1 + n2 - 2]
##   sattu_sintope  la misma, acotada solo por debajo (max(., min(n) - 1, 2));
##         es la que usa la 2.4.0 (d_av_df())
## IC del 95 %: t no central en la t y los gl de Welch, reescalado por
## se / s_av, con y sin multiplicar los límites por J.
## g de Hedges (DE combinada): IC por la t no central, con y sin J.
##
## Uso, desde la raíz del repositorio:
##   Rscript Developer/Numora/tests/simulation/n3/n3_candidatas.R
## Salida: n3_candidatas_out.txt (en esta carpeta).

suppressMessages(library(parallel))
REPS <- 24000

scen <- list(
  list(n1 = 3,  n2 = 3,  s1 = 1, s2 = 1, d = 0),
  list(n1 = 3,  n2 = 3,  s1 = 1, s2 = 1, d = 0.5),
  list(n1 = 3,  n2 = 3,  s1 = 1, s2 = 1, d = 1),
  list(n1 = 3,  n2 = 3,  s1 = 1, s2 = 1, d = 2),
  list(n1 = 3,  n2 = 3,  s1 = 1, s2 = 1, d = 3),
  list(n1 = 4,  n2 = 4,  s1 = 1, s2 = 1, d = 2),
  list(n1 = 5,  n2 = 5,  s1 = 1, s2 = 1, d = 1),
  list(n1 = 6,  n2 = 3,  s1 = 1, s2 = 2, d = 1),
  list(n1 = 3,  n2 = 6,  s1 = 1, s2 = 2, d = 1),
  list(n1 = 3,  n2 = 3,  s1 = 1, s2 = 3, d = 1),
  list(n1 = 5,  n2 = 5,  s1 = 1, s2 = 2, d = 1),
  list(n1 = 10, n2 = 10, s1 = 1, s2 = 1, d = 1),
  list(n1 = 10, n2 = 10, s1 = 1, s2 = 2, d = 2)
)

## ---- una tanda de réplicas (se ejecuta en cada núcleo) ----
run_chunk <- function(s, reps, seed) {
  Jx <- function(m) exp(lgamma(m / 2) - lgamma((m - 1) / 2)) / sqrt(m / 2)
  ncp_ci <- function(t, df, conf = 0.95) {
    a <- (1 - conf) / 2
    f <- function(ncp, target) suppressWarnings(pt(t, df, ncp)) - target
    b <- function(target) tryCatch(uniroot(f, c(t - 5, t + 5), target = target,
                                           extendInt = "downX", tol = 1e-8)$root,
                                   error = function(e) NA_real_)
    c(b(1 - a), b(a))
  }
  set.seed(seed)
  n1 <- s$n1; n2 <- s$n2
  mu2 <- s$d * sqrt((s$s1^2 + s$s2^2) / 2)
  nu_true <- (n1 - 1) * (n2 - 1) * (s$s1^2 + s$s2^2)^2 /
    ((n2 - 1) * s$s1^4 + (n1 - 1) * s$s2^4)
  # delta de la g de Hedges: diferencia en DE combinada verdadera
  sp_true <- sqrt(((n1 - 1) * s$s1^2 + (n2 - 1) * s$s2^2) / (n1 + n2 - 2))
  dg <- mu2 / sp_true
  out <- matrix(NA_real_, reps, 12)
  for (r in seq_len(reps)) {
    a <- rnorm(n1, 0, s$s1); b <- rnorm(n2, mu2, s$s2)
    v1 <- var(a); v2 <- var(b)
    sav <- sqrt((v1 + v2) / 2); se <- sqrt(v1 / n1 + v2 / n2)
    dfw <- se^4 / ((v1 / n1)^2 / (n1 - 1) + (v2 / n2)^2 / (n2 - 1))
    nus <- (n1 - 1) * (n2 - 1) * (v1 + v2)^2 / ((n2 - 1) * v1^2 + (n1 - 1) * v2^2)
    # Satterthwaite con estimadores insesgados de sigma^4 y de (s1^2+s2^2)^2,
    # sattu: acotada a [min(n) - 1, n1 + n2 - 2]; sattu_sintope: solo por debajo
    # (la que usa la 2.4.0)
    D <- v1^2 / (n1 + 1) + v2^2 / (n2 + 1)
    nuu <- min(max((v1 + v2)^2 / D - 2, min(n1, n2) - 1), n1 + n2 - 2)
    t <- (mean(b) - mean(a)) / se
    raw <- t * se / sav
    ci <- ncp_ci(t, dfw) * se / sav
    Jw <- 1 - 3 / (4 * dfw - 1)                    # la J de la 2.3.0
    sp <- sqrt(((n1 - 1) * v1 + (n2 - 1) * v2) / (n1 + n2 - 2))
    dd <- (mean(b) - mean(a)) / sp; sc <- sqrt(1 / n1 + 1 / n2)
    cig <- ncp_ci(dd / sc, n1 + n2 - 2) * sc
    Jp <- 1 - 3 / (4 * (n1 + n2 - 2) - 1)
    out[r, ] <- c(raw, raw * Jx(n1 + n2 - 2), raw * Jx(dfw), raw * Jx(nus),
                  raw * Jx(nu_true),
                  ci[1] * Jw <= s$d & s$d <= ci[2] * Jw,
                  ci[1] <= s$d & s$d <= ci[2],
                  cig[1] * Jp <= dg & dg <= cig[2] * Jp,
                  cig[1] <= dg & dg <= cig[2],
                  dd * Jx(n1 + n2 - 2), raw * Jx(nuu),
                  raw * Jx(max((v1 + v2)^2 / D - 2, min(n1, n2) - 1, 2)))
  }
  out
}

cl <- makeCluster(24L)
jobs <- expand.grid(i = seq_along(scen), k = 1:24)
res <- parLapply(cl, seq_len(nrow(jobs)), function(j, jobs, scen, run_chunk, REPS) {
  i <- jobs$i[j]; k <- jobs$k[j]
  reps <- ceiling(REPS / 24)
  run_chunk(scen[[i]], reps, 1000 * i + k)
}, jobs = jobs, scen = scen, run_chunk = run_chunk, REPS = REPS)
stopCluster(cl)

sink("Developer/Numora/tests/simulation/n3/n3_candidatas_out.txt")
cat("N3 -- candidatas. Réplicas por escenario:", 24 * ceiling(REPS / 24), "\n")
cat("sesgo = media(estimación) / delta - 1 (con delta = 0, media absoluta)\n\n")
tab <- do.call(rbind, lapply(seq_along(scen), function(i) {
  m <- do.call(rbind, res[jobs$i == i])
  s <- scen[[i]]
  rel <- function(x) if (s$d == 0) mean(x) else mean(x) / s$d - 1
  sp_true <- sqrt(((s$n1 - 1) * s$s1^2 + (s$n2 - 1) * s$s2^2) / (s$n1 + s$n2 - 2))
  dg <- s$d * sqrt((s$s1^2 + s$s2^2) / 2) / sp_true
  data.frame(n = paste0(s$n1, "+", s$n2), DE = paste0(s$s1, ",", s$s2), delta = s$d,
             b_raw = rel(m[, 1]), b_pool = rel(m[, 2]), b_welch = rel(m[, 3]),
             b_satt = rel(m[, 4]), b_true = rel(m[, 5]), b_sattu = rel(m[, 11]),
             cov_dav_J = mean(m[, 6]), cov_dav = mean(m[, 7]),
             cov_g_J = mean(m[, 8]), cov_g = mean(m[, 9]),
             b_g = if (dg == 0) mean(m[, 10]) else mean(m[, 10]) / dg - 1,
             b_sattu_sintope = rel(m[, 12]))
}))
print(format(tab, digits = 3), row.names = FALSE)
cat("\nb_*: sesgo relativo de d_av sin corregir (raw) y con J en pool / welch /",
    "satt / true.\ncov_dav_J: IC de d_av con los límites por J (2.3.0);",
    "cov_dav: sin J.\ncov_g_J, cov_g: lo mismo para la g de Hedges;",
    "b_g: sesgo de g con J(n1+n2-2).\n")
sink()
cat(readLines("Developer/Numora/tests/simulation/n3/n3_candidatas_out.txt"), sep = "\n")

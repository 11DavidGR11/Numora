## N3: d_av y g de Hedges antes (2.3.0) y después (2.4.0), con las funciones
## de la app. Las de la 2.3.0 se copian aquí tal como eran (J aproximada a los
## gl de Welch, y los límites del IC multiplicados por J); las de la 2.4.0 son
## d_av_ci() y hedges_g_ci() de Numora/R/stats_effectsize.R.
##
## Uso, desde la raíz del repositorio:
##   Rscript Developer/Numora/tests/simulation/n3/n3_app.R
## Salida: n3_app_out.txt (en esta carpeta).

suppressMessages(library(parallel))
REPS <- 24000   # 1000 por núcleo

scen <- list(
  list(n1 = 3,  n2 = 3,  s1 = 1, s2 = 1, d = 0.5),
  list(n1 = 3,  n2 = 3,  s1 = 1, s2 = 1, d = 1),
  list(n1 = 3,  n2 = 3,  s1 = 1, s2 = 1, d = 2),
  list(n1 = 3,  n2 = 3,  s1 = 1, s2 = 1, d = 3),
  list(n1 = 4,  n2 = 4,  s1 = 1, s2 = 1, d = 2),
  list(n1 = 6,  n2 = 3,  s1 = 1, s2 = 2, d = 1),
  list(n1 = 10, n2 = 10, s1 = 1, s2 = 1, d = 1),
  # además de los de la lista de pendientes
  list(n1 = 3,  n2 = 3,  s1 = 1, s2 = 1, d = 0),
  list(n1 = 3,  n2 = 6,  s1 = 1, s2 = 2, d = 1),
  list(n1 = 3,  n2 = 3,  s1 = 1, s2 = 2, d = 2),
  list(n1 = 3,  n2 = 3,  s1 = 1, s2 = 3, d = 1),
  list(n1 = 4,  n2 = 4,  s1 = 1, s2 = 3, d = 2),
  list(n1 = 8,  n2 = 4,  s1 = 2, s2 = 1, d = 1),
  list(n1 = 5,  n2 = 5,  s1 = 1, s2 = 1, d = 1),
  list(n1 = 10, n2 = 10, s1 = 1, s2 = 2, d = 2)
)

## ---- 2.3.0 ----
old_d_av_ci <- function(x1, x2, conf = 0.95) {
  n1 <- length(x1); n2 <- length(x2)
  v1 <- stats::var(x1); v2 <- stats::var(x2)
  s_av <- sqrt((v1 + v2) / 2)
  se <- sqrt(v1 / n1 + v2 / n2)
  df <- se^4 / ((v1 / n1)^2 / (n1 - 1) + (v2 / n2)^2 / (n2 - 1))
  t  <- (mean(x2) - mean(x1)) / se
  J  <- 1 - 3 / (4 * df - 1)
  scale <- se / s_av
  list(estimate = t * scale * J, ci = ncp_t_ci(t, df, conf) * scale * J)
}
old_hedges_g_ci <- function(x1, x2, conf = 0.95) {
  n1 <- length(x1); n2 <- length(x2)
  sp <- sqrt(((n1 - 1) * stats::var(x1) + (n2 - 1) * stats::var(x2)) /
               (n1 + n2 - 2))
  df <- n1 + n2 - 2
  d  <- (mean(x2) - mean(x1)) / sp
  J  <- 1 - 3 / (4 * df - 1)
  scale <- sqrt(1 / n1 + 1 / n2)
  list(estimate = d * J, ci = ncp_t_ci(d / scale, df, conf) * scale * J)
}

run_chunk <- function(s, reps, seed) {
  set.seed(seed)
  mu2 <- s$d * sqrt((s$s1^2 + s$s2^2) / 2)
  sp_true <- sqrt(((s$n1 - 1) * s$s1^2 + (s$n2 - 1) * s$s2^2) / (s$n1 + s$n2 - 2))
  dg <- mu2 / sp_true
  inside <- function(ci, x) ci[1] <= x && x <= ci[2]
  out <- matrix(NA_real_, reps, 8)
  for (r in seq_len(reps)) {
    a <- rnorm(s$n1, 0, s$s1); b <- rnorm(s$n2, mu2, s$s2)
    o <- old_d_av_ci(a, b); w <- d_av_ci(a, b)
    og <- old_hedges_g_ci(a, b); wg <- hedges_g_ci(a, b)
    out[r, ] <- c(o$estimate, w$estimate, inside(o$ci, s$d), inside(w$ci, s$d),
                  og$estimate, wg$estimate, inside(og$ci, dg), inside(wg$ci, dg))
  }
  out
}

cl <- makeCluster(24L)
invisible(clusterEvalQ(cl, suppressMessages({
  source("Numora/R/deps.R", encoding = "UTF-8")
  load_app_sources("Numora/R")
})))
clusterExport(cl, c("old_d_av_ci", "old_hedges_g_ci", "run_chunk", "scen", "REPS"))
jobs <- expand.grid(i = seq_along(scen), k = 1:24)
res <- parLapply(cl, seq_len(nrow(jobs)), function(j, jobs) {
  run_chunk(scen[[jobs$i[j]]], REPS / 24, 2000 * jobs$i[j] + jobs$k[j])
}, jobs = jobs)
stopCluster(cl)

tab <- do.call(rbind, lapply(seq_along(scen), function(i) {
  m <- do.call(rbind, res[jobs$i == i]); s <- scen[[i]]
  sp_true <- sqrt(((s$n1 - 1) * s$s1^2 + (s$n2 - 1) * s$s2^2) / (s$n1 + s$n2 - 2))
  dg <- s$d * sqrt((s$s1^2 + s$s2^2) / 2) / sp_true
  rel <- function(x, target) if (target == 0) mean(x) else mean(x) / target - 1
  data.frame(n = paste0(s$n1, "+", s$n2), DE = paste0(s$s1, ",", s$s2),
             delta = s$d,
             dav_sesgo_antes = rel(m[, 1], s$d), dav_sesgo_ahora = rel(m[, 2], s$d),
             dav_cob_antes = mean(m[, 3]), dav_cob_ahora = mean(m[, 4]),
             g_sesgo_antes = rel(m[, 5], dg), g_sesgo_ahora = rel(m[, 6], dg),
             g_cob_antes = mean(m[, 7]), g_cob_ahora = mean(m[, 8]))
}))

sink("Developer/Numora/tests/simulation/n3/n3_app_out.txt")
cat("N3 -- la app antes (2.3.0) y ahora (2.4.0).", REPS, "réplicas por escenario.\n")
cat("sesgo = media(estimación) / delta - 1 (con delta = 0, la media);",
    "cob = cobertura del IC del 95 %\n")
cat("(de 0,947 a 0,953 es compatible con 0,95). Para g, delta es la diferencia",
    "en DE combinada verdadera.\n\n")
print(format(tab, digits = 3), row.names = FALSE)
sink()
cat(readLines("Developer/Numora/tests/simulation/n3/n3_app_out.txt"), sep = "\n")

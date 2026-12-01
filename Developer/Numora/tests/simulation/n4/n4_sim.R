## N4: el IC del tamaño del efecto de cada par con el ajuste de su comparación.
##
## Antes (2.4.0 hasta N3): el IC de d_av, de la d robusta de AKP y de la
## probabilidad de superioridad era el individual del 95 %, al lado de la p
## ajustada (Games-Howell o Holm) y del IC ajustado de la diferencia. Ahora:
##   Games-Howell  d_av se invierte al nivel individual 1 - 2 pt(-q, gl), con
##                 q = qtukey(0,95, k, gl) / sqrt(2) y los gl de Welch del par
##   Holm          el IC del tamaño del efecto al nivel de Bonferroni 1 - α/m,
##                 el mismo que el de la diferencia
## El «antes» se calcula aquí con las mismas funciones de la app al 95 %; el
## «ahora» es lo que devuelve posthoc_for().
##
## Para cada escenario se cuentan, sobre todos los pares:
##   sig        pares significativos (p ajustada < 0,05)
##   ES_sin0_ns el IC del tamaño del efecto excluye el 0 y el par NO es
##              significativo
##   ES_con0_s  el par es significativo y el IC del tamaño del efecto incluye 0
## y la cobertura del valor verdadero: individual (por par) y simultánea (todos
## los pares de la réplica a la vez).
##
## Uso, desde la raíz del repositorio:
##   Rscript Developer/Numora/tests/simulation/n4/n4_sim.R
## Salida: n4_sim_out.txt (en esta carpeta).

suppressMessages(library(parallel))
REPS  <- 2400   # 100 por núcleo; 4800 en los de Games-Howell de la lista de pendientes
CORES <- 24L

## est: estimando; k grupos de n; delta: diferencia entre el primer grupo y el
## segundo (los demás en delta / 2), en DE; sd: DE de cada grupo.
scen <- list(
  list(est = "mean",    k = 3, n = 3, delta = 1.5, sd = c(1, 1, 1),    reps = 4800),
  list(est = "mean",    k = 3, n = 3, delta = 2.5, sd = c(1, 1, 1),    reps = 4800),
  list(est = "mean",    k = 4, n = 4, delta = 1.5, sd = c(1, 1, 1, 1), reps = 4800),
  list(est = "mean",    k = 5, n = 6, delta = 1,   sd = rep(1, 5),     reps = 4800),
  list(est = "mean",    k = 4, n = 3, delta = 2.5, sd = rep(1, 4),     reps = REPS),
  list(est = "mean",    k = 4, n = 4, delta = 0,   sd = rep(1, 4),     reps = REPS),
  list(est = "mean",    k = 4, n = 4, delta = 1.5, sd = c(1, 1, 2, 2), reps = REPS),
  list(est = "mean",    k = 4, n = 10, delta = 1,  sd = rep(1, 4),     reps = REPS),
  list(est = "control", k = 4, n = 4, delta = 1.5, sd = rep(1, 4),     reps = REPS),
  list(est = "rank",    k = 4, n = 6, delta = 1.5, sd = rep(1, 4),     reps = REPS),
  list(est = "rank",    k = 3, n = 10, delta = 1,  sd = rep(1, 3),     reps = REPS),
  list(est = "trimmed", k = 3, n = 10, delta = 1,  sd = rep(1, 3),     reps = REPS)
)

## Valor verdadero del tamaño del efecto de cada par (datos normales).
true_es <- function(est, m1, m2, s1, s2) {
  if (est == "rank") return(stats::pnorm((m2 - m1) / sqrt(s1^2 + s2^2)))
  (m2 - m1) / sqrt((s1^2 + s2^2) / 2)   # d_av; la AKP estima lo mismo
}

run_chunk <- function(s, reps, seed) {
  set.seed(seed)
  k <- s$k
  mu <- c(0, s$delta, rep(s$delta / 2, max(0, k - 2)))[seq_len(k)]
  lv <- LETTERS[seq_len(k)]
  comp <- if (s$est == "control") "control" else "all"
  estimand <- if (s$est == "control") "mean" else s$est
  acc <- NULL
  for (r in seq_len(reps)) {
    y <- rnorm(k * s$n, rep(mu, each = s$n), rep(s$sd, each = s$n))
    d <- data.frame(g = factor(rep(lv, each = s$n), levels = lv), y = y)
    ph <- posthoc_for(estimand, d, 0.95, 1234, comp)
    parts <- split(d$y, d$g)
    i1 <- match(ph$Group_1, lv); i2 <- match(ph$Group_2, lv)
    tv <- true_es(estimand, mu[i1], mu[i2], s$sd[i1], s$sd[i2])
    ## antes: el IC individual del 95 %
    old <- t(vapply(seq_len(nrow(ph)), function(j) {
      x1 <- parts[[ph$Group_1[j]]]; x2 <- parts[[ph$Group_2[j]]]
      switch(estimand,
        # frente al control ya iba al nivel de Bonferroni: no cambia
        mean    = d_av_ci(x1, x2, if (comp == "control") ph$ES_conf[j]
                                  else 0.95)$ci,
        trimmed = akp_d_ci(x1, x2, 0.95, seed = 1234)$ci,
        rank    = prob_superiority(x1, x2, 0.95)$ci)
    }, numeric(2)))
    null <- if (estimand == "rank") 0.5 else 0
    sig <- ph$P_adjusted < 0.05
    ex_old <- old[, 1] > null | old[, 2] < null
    ex_new <- ph$ES_low > null | ph$ES_high < null
    cov_old <- old[, 1] <= tv & tv <= old[, 2]
    cov_new <- ph$ES_low <= tv & tv <= ph$ES_high
    acc <- rbind(acc, c(
      pairs = nrow(ph), sig = sum(sig, na.rm = TRUE),
      na_old = sum(is.na(ex_old)), na_new = sum(is.na(ex_new)),
      a_old = sum(ex_old & !sig, na.rm = TRUE),
      b_old = sum(!ex_old & sig, na.rm = TRUE),
      a_new = sum(ex_new & !sig, na.rm = TRUE),
      b_new = sum(!ex_new & sig, na.rm = TRUE),
      ind_old = sum(cov_old, na.rm = TRUE), ind_new = sum(cov_new, na.rm = TRUE),
      sim_old = all(cov_old), sim_new = all(cov_new),
      # IC de la diferencia (el de la app): simultáneo o de Bonferroni
      diff_ex_ns = sum((ph$CI_low > 0 | ph$CI_high < 0) & !sig, na.rm = TRUE),
      diff_in_s = sum(!(ph$CI_low > 0 | ph$CI_high < 0) & sig, na.rm = TRUE),
      conf_min = min(ph$ES_conf), conf_max = max(ph$ES_conf)))
  }
  acc
}

t0 <- Sys.time()
cl <- makeCluster(CORES)
invisible(clusterEvalQ(cl, suppressMessages({
  source("Numora/R/deps.R", encoding = "UTF-8")
  load_app_sources("Numora/R")
})))
clusterExport(cl, c("run_chunk", "scen", "true_es"))
jobs <- expand.grid(k = seq_len(CORES), i = seq_along(scen))
# Con reparto dinámico: los escenarios con bootstrap cuestan mucho más.
res <- parLapplyLB(cl, seq_len(nrow(jobs)), function(j, jobs) {
  s <- scen[[jobs$i[j]]]
  run_chunk(s, s$reps / 24, 4000 * jobs$i[j] + jobs$k[j])
}, jobs = jobs)
stopCluster(cl)
el <- as.numeric(difftime(Sys.time(), t0, units = "secs"))

tab <- do.call(rbind, lapply(seq_along(scen), function(i) {
  m <- do.call(rbind, res[jobs$i == i]); s <- scen[[i]]
  S <- colSums(m); R <- nrow(m)
  data.frame(
    familia = switch(s$est, mean = "GH d_av", control = "control d_av",
                     rank = "MW PS", trimmed = "Yuen AKP"),
    k = s$k, n = s$n, delta = s$delta,
    DE = paste(unique(s$sd), collapse = "/"), reps = R,
    pares = S[["pairs"]], sig = S[["sig"]],
    sin_IC = S[["na_new"]],
    ES_sin0_ns_antes = S[["a_old"]], ES_sin0_ns_ahora = S[["a_new"]],
    ES_con0_s_antes = S[["b_old"]], ES_con0_s_ahora = S[["b_new"]],
    dif_con0_s = S[["diff_in_s"]],
    cob_ind_antes = S[["ind_old"]] / (S[["pairs"]] - S[["na_old"]]),
    cob_ind_ahora = S[["ind_new"]] / (S[["pairs"]] - S[["na_new"]]),
    cob_sim_antes = mean(m[, "sim_old"], na.rm = TRUE),
    cob_sim_ahora = mean(m[, "sim_new"], na.rm = TRUE),
    nivel_tabla_min = min(m[, "conf_min"]), nivel_tabla_max = max(m[, "conf_max"]),
    stringsAsFactors = FALSE)
}))

## El nivel individual equivalente de Games-Howell (lo que hace la app por par).
lev <- expand.grid(k = 3:6, gl = c(2, 3, 4, 6, 10, 30))
lev$nivel <- with(lev, 1 - 2 * pt(-qtukey(0.95, k, gl) / sqrt(2), gl))
lev_w <- reshape(lev, idvar = "gl", timevar = "k", direction = "wide")

out <- "Developer/Numora/tests/simulation/n4/n4_sim_out.txt"
sink(out)
cat("N4 -- IC del tamaño del efecto de cada par: antes (95 % individual) y ahora",
    "(el ajuste de su comparación).\n")
cat(sprintf("Tiempo: %.0f s con %d núcleos.\n", el, CORES))
cat("ES_sin0_ns: IC del tamaño del efecto sin el 0 y par no significativo;",
    "ES_con0_s: par significativo con el 0 en el IC.\n")
cat("dif_con0_s: par significativo (Holm) con el 0 en el IC de la diferencia",
    "(Bonferroni).\n")
cat("cob_ind: cobertura por par; cob_sim: todos los pares de la réplica a la vez.\n")
cat("nivel_tabla: el nivel que la tabla da al IC del tamaño del efecto",
    "(Games-Howell: el de familia, simultáneo; Holm: el de Bonferroni).\n")
cat("dif_con0_s cuenta también los pares de Games-Howell: ahí es 0 por",
    "construcción.\n")
cat("sin_IC: pares sin IC del tamaño del efecto (bootstrap con n < 10).\n\n")
print(format(tab, digits = 3), row.names = FALSE)
cat("\nNivel individual equivalente de Games-Howell (confianza de familia 0,95):\n")
print(format(lev_w, digits = 4), row.names = FALSE)
sink()
cat(readLines(out), sep = "\n")

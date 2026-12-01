## ---------------------------------------------------------------------------
## na12_sim.R -- NA-12 (auditoría del 04-10-2026): Wilcoxon de rangos con
## signo con empates o ceros. Numora 1.2 usaba la aproximación normal de
## wilcox.test (corrección de continuidad) para el p y para el intervalo de
## Hodges-Lehmann, con el nivel nominal; la propuesta usa la distribución
## exacta condicionada (permutación de los signos de los rangos medios) para
## el p, invierte esa prueba para el intervalo y declara su nivel real
## (paired_inference(), stats_paired.R).
##
## Datos: diferencias discretas (redondeadas a la unidad, o a pasos de 0,5)
## de una normal o una t3 centrada en 0 (bajo H0) o en 1 (potencia), n de 6 a
## 30 pares. Mide, a alfa = 0,05 e intervalos al 95 % y al 98,33 %
## (Bonferroni con 3 pares): rechazo, cobertura del intervalo (el centro
## verdadero, 0, es un valor posible de los datos: el caso difícil) y el
## nivel declarado (medio, mínimo y máximo).
##
## Uso: Rscript Developer/Numora/tests/simulation/na12/na12_sim.R [réplicas] [núcleos]
## Por defecto 4000 réplicas y 6 núcleos. Salida: na12_sim_out.txt.
## ---------------------------------------------------------------------------

suppressMessages(library(parallel))
args <- commandArgs(trailingOnly = TRUE)
REPS <- if (length(args) >= 1) as.integer(args[1]) else 4000L
CORES <- if (length(args) >= 2) as.integer(args[2]) else 6L
here <- "Developer/Numora/tests/simulation/na12"

grid <- expand.grid(n = c(6L, 8L, 10L, 15L, 20L, 30L), sd = c(0.7, 1.5),
                    dist = c("normal", "t3"), theta = c(0, 1), conf = c(0.95, 1 - 0.05 / 3),
                    stringsAsFactors = FALSE)
grid <- grid[!(grid$theta == 1 & grid$conf < 0.95), ]

run_scen <- function(i) {
  s <- grid[i, ]
  set.seed(20261005 + 7919 * i)
  acc <- c(rej_old = 0, rej_new = 0, cov_old = 0, cov_new = 0, lvl_new = 0,
           lvl_min = 1, lvl_max = 0, ties = 0, n = 0)
  for (j in seq_len(REPS)) {
    e <- if (s$dist == "normal") stats::rnorm(s$n, 0, s$sd) else s$sd * stats::rt(s$n, 3)
    d <- s$theta + round(e)
    if (all(d == 0)) next
    has_ties <- anyDuplicated(abs(d)) || any(d == 0)
    old <- tryCatch(suppressWarnings(stats::wilcox.test(
      d, exact = !has_ties, correct = has_ties, conf.int = TRUE, conf.level = s$conf)),
      error = function(e) NULL)
    new <- paired_inference(d, "rank", s$conf)
    if (is.null(old) || is.na(new$p)) next
    acc["n"] <- acc["n"] + 1
    acc["ties"] <- acc["ties"] + has_ties
    acc["rej_old"] <- acc["rej_old"] + (old$p.value < 0.05)
    acc["rej_new"] <- acc["rej_new"] + (new$p < 0.05)
    ci_o <- as.numeric(old$conf.int)
    acc["cov_old"] <- acc["cov_old"] + isTRUE(ci_o[1] <= s$theta && s$theta <= ci_o[2])
    acc["cov_new"] <- acc["cov_new"] + isTRUE(new$ci[1] <= s$theta && s$theta <= new$ci[2])
    acc["lvl_new"] <- acc["lvl_new"] + new$conf
    acc["lvl_min"] <- min(acc["lvl_min"], new$conf)
    acc["lvl_max"] <- max(acc["lvl_max"], new$conf)
  }
  out <- acc
  out[c("rej_old", "rej_new", "cov_old", "cov_new", "lvl_new", "ties")] <-
    acc[c("rej_old", "rej_new", "cov_old", "cov_new", "lvl_new", "ties")] / acc["n"]
  cbind(s, as.data.frame(t(out)), row.names = NULL)
}

cl <- makeCluster(CORES)
invisible(clusterEvalQ(cl, {
  source("Numora/R/deps.R", encoding = "UTF-8")
  suppressMessages(load_app_sources("Numora/R"))
}))
clusterExport(cl, c("grid", "run_scen", "REPS"))
t0 <- Sys.time()
res <- do.call(rbind, parLapplyLB(cl, seq_len(nrow(grid)), run_scen))
stopCluster(cl)
utils::write.csv(res, file.path(here, "na12_sim.csv"), row.names = FALSE)

lines <- c("NA-12: Wilcoxon de rangos con signo con datos discretos (na12_sim.R)",
           sprintf("%d réplicas por escenario. «antes»: aproximación normal de wilcox.test (Numora 1.2);", REPS),
           "«ahora»: distribución exacta condicionada. rechazo a alfa = 0,05; cob.: cobertura del",
           "intervalo; nivel: el declarado por «ahora» (medio, mín.–máx.); «antes» declara el nominal.",
           "empates: réplicas con empates o ceros.", "",
           sprintf("%-4s %-4s %-7s %-5s %-6s %7s %7s %7s %7s %7s %13s %7s", "n", "DE", "dist", "theta",
                   "conf", "rech.a", "rech.n", "cob.a", "cob.n", "nivel", "mín-máx", "empat."))
for (k in seq_len(nrow(res))) {
  x <- res[k, ]
  lines <- c(lines, sprintf("%-4d %-4.1f %-7s %-5g %-6.4f %7.3f %7.3f %7.3f %7.3f %7.3f %6.3f-%6.3f %7.3f",
                            x$n, x$sd, x$dist, x$theta, x$conf, x$rej_old, x$rej_new, x$cov_old,
                            x$cov_new, x$lvl_new, x$lvl_min, x$lvl_max, x$ties))
}
h0 <- res$theta == 0
lines <- c(lines, "",
           sprintf("Bajo H0 (alfa = 0,05): rechazo antes %.3f–%.3f, ahora %.3f–%.3f.",
                   min(res$rej_old[h0]), max(res$rej_old[h0]), min(res$rej_new[h0]), max(res$rej_new[h0])),
           sprintf("Cobertura al 95 %%: antes %.3f–%.3f, ahora %.3f–%.3f (nivel declarado %.3f–%.3f).",
                   min(res$cov_old[res$conf == 0.95]), max(res$cov_old[res$conf == 0.95]),
                   min(res$cov_new[res$conf == 0.95]), max(res$cov_new[res$conf == 0.95]),
                   min(res$lvl_min[res$conf == 0.95]), max(res$lvl_max[res$conf == 0.95])),
           sprintf("Cobertura al 98,33 %%: antes %.3f–%.3f, ahora %.3f–%.3f.",
                   min(res$cov_old[res$conf < 0.95 | res$conf > 0.951]), max(res$cov_old[res$conf > 0.951]),
                   min(res$cov_new[res$conf > 0.951]), max(res$cov_new[res$conf > 0.951])),
           sprintf("Potencia (theta = 1): antes %.3f–%.3f, ahora %.3f–%.3f.",
                   min(res$rej_old[!h0]), max(res$rej_old[!h0]), min(res$rej_new[!h0]), max(res$rej_new[!h0])),
           "", sprintf("Tiempo: %.1f min", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
writeLines(lines, file.path(here, "na12_sim_out.txt"), useBytes = TRUE)
cat(lines, sep = "\n")

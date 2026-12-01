## ---------------------------------------------------------------------------
## nb10_sim.R -- NB-10 (auditoría del 04-10-2026): un reactor con una
## correlación entre muestreos seguidos de 0,85 a 0,95, por encima de lo
## validado en la fase A (0 a 0,8). Compara, con lo que hace la app
## (reactor_analysis(), stats_reactor.R, sus reglas incluidas):
##
##   p75    el perfil del 75 % siempre (Numora 1.2)
##   p90    el perfil del 90 % siempre
##   regla  el 90 % si la correlación estimada es >= 0,85,
##          el 75 % si no (la propuesta de la auditoría)
##   rU85   el 90 % si la correlación usada con el 75 % (el límite superior de
##          su perfil) es >= 0,85; rU90 lo mismo con 0,90
##
## Primera vuelta (nb10_sim_r1_out.txt): la «regla» daba lo mismo que p75,
## porque los rechazos de más vienen de las muestras en que la correlación
## se subestima (< 0,85), justo las que la regla no toca; de ahí rU85 y rU90.
##
## Las series son las de fase_a_sim.R / fase_a_app.R (dos etapas, muestreos
## cada 3 días o irregulares de 1 a 5, AR(1) en tiempo continuo). Un contraste
## sin p (correlación estimada > 0,95, modelo sin converger, etapa corta)
## cuenta como «no rechaza»; la tabla da cuántas veces no hubo p.
##
## Uso: Rscript Developer/Numora/tests/simulation/nb10/nb10_sim.R [réplicas] [núcleos]
## Por defecto 500 réplicas y 6 núcleos (~1 h). Salida: nb10_sim_out.txt.
## Semilla de cada escenario: 20261005 + 7919 * escenario.
## ---------------------------------------------------------------------------

suppressMessages(library(parallel))
args <- commandArgs(trailingOnly = TRUE)
REPS <- if (length(args) >= 1) as.integer(args[1]) else 500L
CORES <- if (length(args) >= 2) as.integer(args[2]) else 6L
here <- "Developer/Numora/tests/simulation/nb10"

grid <- rbind(
  expand.grid(k = 2L, n = c(6L, 8L, 12L, 20L), rho = c(0.6, 0.8, 0.85, 0.9, 0.95),
              spacing = c("reg", "irr"), delta = 0, stringsAsFactors = FALSE),
  expand.grid(k = 2L, n = c(12L, 20L), rho = c(0.6, 0.85, 0.9), spacing = "irr",
              delta = 1, stringsAsFactors = FALSE))

# fase_a_sim.R, sim_series() (una DE por etapa igual, sin deriva)
sim_series <- function(s) {
  times <- numeric(0); stage <- integer(0); t0 <- 0
  for (j in seq_len(s$k)) {
    gaps <- if (s$spacing == "reg") rep(3, s$n - 1) else stats::runif(s$n - 1, 1, 5)
    tt <- t0 + c(0, cumsum(gaps))
    times <- c(times, tt); stage <- c(stage, rep(j, s$n))
    t0 <- max(tt) + 10
  }
  phi_day <- if (s$rho > 0) s$rho^(1 / 3) else 0
  e <- numeric(length(times)); e[1] <- stats::rnorm(1)
  for (i in seq_along(times)[-1]) {
    a <- phi_day^(times[i] - times[i - 1])
    e[i] <- a * e[i - 1] + sqrt(1 - a^2) * stats::rnorm(1)
  }
  data.frame(y = c(0, s$delta, 0)[stage] + e, etapa = paste("Etapa", stage),
             dia = times, stringsAsFactors = FALSE)
}

run_scen <- function(i) {
  s <- grid[i, ]
  set.seed(20261005 + 7919 * i)
  acc <- matrix(0, 5, 3, dimnames = list(c("p75", "p90", "regla", "rU85", "rU90"),
                                         c("rej", "cov", "nop")))
  hi <- 0
  for (j in seq_len(REPS)) {
    d <- sim_series(s)
    tm <- list(t = d$dia, col = "dia", kind = "days")
    r75 <- reactor_analysis(d, "y", "etapa", tm, phi_level = 0.75)
    r90 <- reactor_analysis(d, "y", "etapa", tm, phi_level = 0.90)
    use90 <- isTRUE(r75$model$Rho[1] >= 0.85)
    hi <- hi + use90
    one <- function(rx) {
      ct <- rx$contrasts[1, ]
      has <- !is.na(ct$P_adj)
      c(rej = has && ct$P_adj < 0.05,
        cov = has && ct$CI_low <= s$delta && s$delta <= ct$CI_high, nop = !has)
    }
    a75 <- one(r75); a90 <- one(r90)
    acc["p75", ] <- acc["p75", ] + a75
    acc["p90", ] <- acc["p90", ] + a90
    acc["regla", ] <- acc["regla", ] + if (use90) a90 else a75
    ru <- r75$model$Rho_used[1]
    acc["rU85", ] <- acc["rU85", ] + if (isTRUE(ru >= 0.85)) a90 else a75
    acc["rU90", ] <- acc["rU90", ] + if (isTRUE(ru >= 0.90)) a90 else a75
  }
  out <- acc / REPS
  # la cobertura, sobre las réplicas con p
  out[, "cov"] <- acc[, "cov"] / pmax(1, REPS - acc[, "nop"])
  cbind(s, p75_rej = out["p75", "rej"], p90_rej = out["p90", "rej"], regla_rej = out["regla", "rej"],
        rU85_rej = out["rU85", "rej"], rU90_rej = out["rU90", "rej"],
        p75_cov = out["p75", "cov"], p90_cov = out["p90", "cov"], regla_cov = out["regla", "cov"],
        nop = out["p75", "nop"], alta = hi / REPS, row.names = NULL)
}

cl <- makeCluster(CORES)
invisible(clusterEvalQ(cl, {
  source("Numora/R/deps.R", encoding = "UTF-8")
  suppressMessages(load_app_sources("Numora/R"))
}))
clusterExport(cl, c("grid", "sim_series", "run_scen", "REPS"))
t0 <- Sys.time()
res <- do.call(rbind, parLapplyLB(cl, rev(seq_len(nrow(grid))), run_scen))
stopCluster(cl)
res <- res[order(res$delta, res$spacing, res$rho, res$n), ]
utils::write.csv(res, file.path(here, "nb10_sim.csv"), row.names = FALSE)

lines <- c("NB-10: un reactor con correlación alta entre muestreos (nb10_sim.R)",
           sprintf("%d réplicas por escenario, dos etapas. Rechazo del contraste (p de Holm < 0,05; sin p", REPS),
           "cuenta como no rechazo), cobertura del IC (sobre las réplicas con p), «sin p» y «alta»: la",
           "parte de las réplicas con correlación estimada >= 0,85 (donde la regla usa el 90 %).", "",
           sprintf("%-3s %-4s %-4s %-5s %-5s | %7s %7s %7s %7s %7s | %7s %7s %7s | %6s %6s", "k", "n", "rho", "esp.",
                   "delta", "p75", "p90", "regla", "rU85", "rU90", "c:p75", "c:p90", "c:regla", "sin p", "alta"))
for (k in seq_len(nrow(res))) {
  x <- res[k, ]
  lines <- c(lines, sprintf("%-3d %-4d %-4.2f %-5s %-5g | %7.3f %7.3f %7.3f %7.3f %7.3f | %7.3f %7.3f %7.3f | %6.3f %6.3f",
                            x$k, x$n, x$rho, x$spacing, x$delta, x$p75_rej, x$p90_rej, x$regla_rej,
                            x$rU85_rej, x$rU90_rej,
                            x$p75_cov, x$p90_cov, x$regla_cov, x$nop, x$alta))
}
h0 <- res$delta == 0
band <- h0 & res$rho >= 0.85
lines <- c(lines, "",
           sprintf("Sin efecto, rho de 0,85 a 0,95: p75 %.3f–%.3f; p90 %.3f–%.3f; regla %.3f–%.3f.",
                   min(res$p75_rej[band]), max(res$p75_rej[band]), min(res$p90_rej[band]),
                   max(res$p90_rej[band]), min(res$regla_rej[band]), max(res$regla_rej[band])),
           sprintf("Sin efecto, rho de 0,6 y 0,8: p75 %.3f–%.3f; regla %.3f–%.3f.",
                   min(res$p75_rej[h0 & !band]), max(res$p75_rej[h0 & !band]),
                   min(res$regla_rej[h0 & !band]), max(res$regla_rej[h0 & !band])),
           sprintf("Sin efecto, todo rho: rU85 %.3f–%.3f; rU90 %.3f–%.3f.",
                   min(res$rU85_rej[h0]), max(res$rU85_rej[h0]), min(res$rU90_rej[h0]), max(res$rU90_rej[h0])),
           sprintf("Potencia (delta = 1): p75 %.3f–%.3f; p90 %.3f–%.3f; rU85 %.3f–%.3f; rU90 %.3f–%.3f.",
                   min(res$p75_rej[!h0]), max(res$p75_rej[!h0]), min(res$p90_rej[!h0]), max(res$p90_rej[!h0]),
                   min(res$rU85_rej[!h0]), max(res$rU85_rej[!h0]), min(res$rU90_rej[!h0]), max(res$rU90_rej[!h0])),
           "", sprintf("Tiempo: %.1f min", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
writeLines(lines, file.path(here, "nb10_sim_out.txt"), useBytes = TRUE)
cat(lines, sep = "\n")

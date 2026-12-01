## ---------------------------------------------------------------------------
## fase_a_app.R -- validación de lo que hace la app con un solo reactor
## (reactor_analysis(), stats_reactor.R), con sus reglas: etapas con menos
## de REACTOR_MIN_N muestreos fuera de los contrastes, sin p si el modelo no
## converge o la correlación entre muestreos seguidos pasa de
## REACTOR_RHO_MAX. Un contraste sin p cuenta como «no rechaza»; la tabla da
## también cuántas veces no hubo p.
##
##   Rscript Developer/Numora/tests/simulation/fase_a/fase_a_app.R
##       [--reps=1000] [--cores=N] [--out=fase_a_app.csv]
##
## Las series son las de fase_a_sim.R (sim_series(), mismas semillas).
## ---------------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
opt <- function(name, default) {
  hit <- grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[1]) else default
}
REPS <- as.integer(opt("reps", "1000"))
CORES <- as.integer(opt("cores", as.character(max(1L, parallel::detectCores() - 1L))))
here <- {
  a <- commandArgs(FALSE); f <- sub("^--file=", "", a[grepl("^--file=", a)])
  if (length(f)) dirname(normalizePath(f)) else getwd()
}
OUT <- opt("out", file.path(here, "fase_a_app.csv"))
ROOT <- normalizePath(file.path(here, "..", "..", "..", "..", "..", "Numora"), winslash = "/")

grid <- rbind(
  expand.grid(k = 2L, n = c(6L, 8L, 12L, 20L), rho = c(0, 0.3, 0.6, 0.8),
              spacing = c("reg", "irr"), sdr = c(1, 2), delta = 0, drift = 0,
              stringsAsFactors = FALSE),
  expand.grid(k = 3L, n = c(6L, 12L), rho = c(0.3, 0.6), spacing = "irr",
              sdr = 1, delta = 0, drift = 0, stringsAsFactors = FALSE),
  expand.grid(k = 2L, n = c(6L, 8L, 12L, 20L), rho = c(0.3, 0.6), spacing = "irr",
              sdr = 1, delta = 1, drift = 0, stringsAsFactors = FALSE))
grid$id <- sprintf("P%03d", seq_len(nrow(grid)))

# The series of fase_a_sim.R.
sim_series <- function(s) {
  k <- s$k; n <- s$n
  times <- numeric(0); stage <- integer(0); t0 <- 0
  for (j in seq_len(k)) {
    gaps <- if (s$spacing == "reg") rep(3, n - 1) else stats::runif(n - 1, 1, 5)
    tt <- t0 + c(0, cumsum(gaps))
    times <- c(times, tt); stage <- c(stage, rep(j, n))
    t0 <- max(tt) + 10
  }
  phi_day <- if (s$rho > 0) s$rho^(1 / 3) else 0
  e <- numeric(length(times)); e[1] <- stats::rnorm(1)
  for (i in seq_along(times)[-1]) {
    a <- phi_day^(times[i] - times[i - 1])
    e[i] <- a * e[i - 1] + sqrt(1 - a^2) * stats::rnorm(1)
  }
  sd_stage <- c(1, s$sdr, 1)[stage]
  mu <- c(0, s$delta, 0)[stage]
  data.frame(y = mu + sd_stage * e + s$drift * times,
             etapa = paste("Etapa", stage), dia = times,
             stringsAsFactors = FALSE)
}

run_scenario <- function(i, grid, reps, root) {
  if (!exists("reactor_analysis", mode = "function")) {
    owd <- setwd(root); on.exit(setwd(owd))
    source(file.path("R", "deps.R"), encoding = "UTF-8")
    suppressMessages(load_app_sources("R"))
  }
  s <- grid[i, ]
  set.seed(20261001 + 7919 * i)
  rows <- lapply(seq_len(reps), function(j) {
    d <- sim_series(s)
    rx <- reactor_analysis(d, "y", "etapa", list(t = d$dia, col = "dia", kind = "days"))
    ct <- rx$contrasts
    truth <- c(0, s$delta, 0)[match(ct$Stage_b, paste("Etapa", 1:3))] -
      c(0, s$delta, 0)[match(ct$Stage_a, paste("Etapa", 1:3))]
    has_p <- !is.na(ct$P_adj)
    data.frame(rep = j, pair = seq_len(nrow(ct)), has_p = has_p,
               reject = has_p & ct$P_adj < 0.05,
               cover = has_p & ct$CI_low <= truth & truth <= ct$CI_high)
  })
  r <- do.call(rbind, rows)
  first <- r[r$pair == 1, ]
  cbind(s, reject = mean(first$reject), fwer = mean(tapply(r$reject, r$rep, any)),
        cover = sum(first$cover) / max(1, sum(first$has_p)),
        no_p = mean(!first$has_p), row.names = NULL)
}

t0 <- Sys.time()
cl <- parallel::makePSOCKcluster(CORES)
parallel::clusterExport(cl, "sim_series")
res <- parallel::parLapplyLB(cl, seq_len(nrow(grid)), run_scenario, grid = grid,
                             reps = REPS, root = ROOT)
parallel::stopCluster(cl)
res <- do.call(rbind, res)
utils::write.csv(res, OUT, row.names = FALSE)
cat(sprintf("%d escenarios x %d réplicas, %.1f min -> %s\n", nrow(grid), REPS,
            as.numeric(difftime(Sys.time(), t0, units = "mins")), OUT))
num <- vapply(res, is.numeric, TRUE)
show <- res[c("k", "n", "rho", "spacing", "sdr", "delta", "reject", "fwer", "cover", "no_p")]
show[c("reject", "fwer", "cover", "no_p")] <- lapply(show[c("reject", "fwer", "cover", "no_p")],
                                                     function(v) sprintf("%.3f", v))
print(show, row.names = FALSE)

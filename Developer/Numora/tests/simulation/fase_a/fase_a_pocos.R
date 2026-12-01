## ¿Aguanta «Un solo reactor» de Numora con 3, 4 o 5 muestreos por etapa?
## Las series de fase_a_app.R (Developer/Numora/tests/simulation/fase_a/),
## con reactor_analysis() tal cual y REACTOR_MIN_N bajado al de cada escenario.
## Separaciones: "irr" (1 a 5 d, la de la fase A) y "dense" (1 a 2 d, como un
## muestreo cada día o día y medio). rho = correlación entre dos muestreos a 3 d.
##   Rscript Developer/Numora/tests/simulation/fase_a/fase_a_pocos.R --reps=400 --cores=6 [--quick=1]
args <- commandArgs(trailingOnly = TRUE)
opt <- function(name, default) {
  hit <- grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[1]) else default
}
REPS <- as.integer(opt("reps", "400"))
CORES <- as.integer(opt("cores", "6"))
QUICK <- opt("quick", "0") == "1"
here <- {
  a <- commandArgs(FALSE); f <- sub("^--file=", "", a[grepl("^--file=", a)])
  if (length(f)) dirname(normalizePath(f)) else getwd()
}
OUT <- opt("out", file.path(here, "fase_a_pocos.csv"))
ROOT <- normalizePath(file.path(here, "..", "..", "..", "..", "..", "Numora"), winslash = "/")

g1 <- expand.grid(k = 2L, n = c("3", "4", "5", "6"), rho = c(0, 0.3, 0.6, 0.8),
                  spacing = c("irr", "dense"), sdr = c(1, 2), delta = 0, stringsAsFactors = FALSE)
g2 <- expand.grid(k = 3L, n = c("3", "4", "5"), rho = c(0.3, 0.6, 0.8),
                  spacing = "dense", sdr = 1, delta = 0, stringsAsFactors = FALSE)
g3 <- expand.grid(k = 3L, n = "5,4,7", rho = c(0, 0.3, 0.6, 0.8),
                  spacing = "dense", sdr = 1, delta = 0, stringsAsFactors = FALSE)
g4 <- expand.grid(k = 2L, n = c("4", "5", "6", "8"), rho = c(0.3, 0.6),
                  spacing = "dense", sdr = 1, delta = c(1, 2), stringsAsFactors = FALSE)
grid <- rbind(g1, g2, g3, g4)
grid$minn <- vapply(strsplit(grid$n, ","), function(v) min(as.integer(v)), 0L)
if (QUICK) grid <- grid[c(1, 20, 70, 90), ]

sim_series <- function(s) {
  ns <- as.integer(strsplit(s$n, ",")[[1]]); k <- s$k
  if (length(ns) == 1) ns <- rep(ns, k)
  times <- numeric(0); stage <- integer(0); t0 <- 0
  for (j in seq_len(k)) {
    n <- ns[j]
    gaps <- if (s$spacing == "irr") stats::runif(n - 1, 1, 5) else stats::runif(n - 1, 1, 2)
    tt <- t0 + c(0, cumsum(gaps))
    times <- c(times, tt); stage <- c(stage, rep(j, n))
    t0 <- max(tt) + 7
  }
  phi_day <- if (s$rho > 0) s$rho^(1 / 3) else 0
  e <- numeric(length(times)); e[1] <- stats::rnorm(1)
  for (i in seq_along(times)[-1]) {
    a <- phi_day^(times[i] - times[i - 1])
    e[i] <- a * e[i - 1] + sqrt(1 - a^2) * stats::rnorm(1)
  }
  sd_stage <- c(1, s$sdr, 1)[stage]
  mu <- c(0, s$delta, 0)[stage]
  data.frame(y = mu + sd_stage * e, etapa = paste("Etapa", stage), dia = times, stringsAsFactors = FALSE)
}

run_scenario <- function(i, grid, reps, root) {
  if (!exists("reactor_analysis", mode = "function")) {
    owd <- setwd(root); on.exit(setwd(owd))
    source(file.path("R", "deps.R"), encoding = "UTF-8")
    suppressMessages(load_app_sources("R"))
  }
  s <- grid[i, ]
  assign("REACTOR_MIN_N", as.integer(s$minn), envir = globalenv())
  set.seed(20261104 + 7919 * i)
  t0 <- Sys.time()
  rows <- lapply(seq_len(reps), function(j) {
    d <- sim_series(s)
    rx <- reactor_analysis(d, "y", "etapa", list(t = d$dia, col = "dia", kind = "days"))
    ct <- rx$contrasts
    truth <- c(0, s$delta, 0)[match(ct$Stage_b, paste("Etapa", 1:3))] -
      c(0, s$delta, 0)[match(ct$Stage_a, paste("Etapa", 1:3))]
    has_p <- !is.na(ct$P_adj)
    data.frame(rep = j, pair = seq_len(nrow(ct)), has_p = has_p,
               reject = has_p & ct$P_adj < 0.05,
               cover = has_p & ct$CI_low <= truth & truth <= ct$CI_high,
               naive = if ("Naive_p" %in% names(ct)) ct$Naive_p < 0.05 else NA)
  })
  r <- do.call(rbind, rows)
  first <- r[r$pair == 1, ]
  cbind(s, reject = mean(first$reject), fwer = mean(tapply(r$reject, r$rep, any)),
        cover = sum(first$cover) / max(1, sum(first$has_p)), no_p = mean(!first$has_p),
        naive = mean(first$naive), secs = as.numeric(difftime(Sys.time(), t0, units = "secs")), row.names = NULL)
}

t0 <- Sys.time()
cl <- parallel::makePSOCKcluster(CORES)
parallel::clusterExport(cl, "sim_series")
res <- parallel::parLapplyLB(cl, seq_len(nrow(grid)), run_scenario, grid = grid, reps = REPS, root = ROOT)
parallel::stopCluster(cl)
res <- do.call(rbind, res)
utils::write.csv(res, OUT, row.names = FALSE)
cat(sprintf("%d escenarios x %d réplicas, %.1f min -> %s\n", nrow(grid), REPS,
            as.numeric(difftime(Sys.time(), t0, units = "mins")), OUT))
show <- res[c("k", "n", "rho", "spacing", "sdr", "delta", "reject", "fwer", "cover", "no_p", "naive", "secs")]
for (v in c("reject", "fwer", "cover", "no_p", "naive")) show[[v]] <- sprintf("%.3f", show[[v]])
print(show, row.names = FALSE)

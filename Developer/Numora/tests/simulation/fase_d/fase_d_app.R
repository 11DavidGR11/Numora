## ---------------------------------------------------------------------------
## fase_d_app.R -- validación de lo que hace la app con la misma unidad en
## dos o más condiciones (paired_analysis() y paired_issues(),
## stats_paired.R), tal cual.
##
##   Rscript Developer/Numora/tests/simulation/fase_d/fase_d_app.R
##       [--reps=5000] [--cores=N] [--out=fase_d_app.csv]
##
## Los datos son los de fase_d_sim.R (n unidades, cada una con su nivel y su
## cambio d_i en cada condición distinta de la primera), más una asimetría
## moderada (asim05: lognormal con sigma 0,5, centrada, DE 1). Se mide, por
## estimando (media, rangos, recortada):
##   rech     P ajustada < 0,05 (con k = 3, en alguno de los tres pares)
##   cob      el intervalo de la app contiene el valor verdadero del estimando
##   asim     la app avisa de asimetría (val_paired_skew)
##   rech_ok  rechazo de la media entre las réplicas SIN ese aviso
##   ing      rechazo de la comparación ingenua (Welch) que la app enseña
## ---------------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
opt <- function(name, default) {
  hit <- grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[1]) else default
}
REPS <- as.integer(opt("reps", "5000"))
CORES <- as.integer(opt("cores", as.character(max(1L, parallel::detectCores() - 1L))))
here <- {
  a <- commandArgs(FALSE); f <- sub("^--file=", "", a[grepl("^--file=", a)])
  if (length(f)) dirname(normalizePath(f)) else getwd()
}
OUT <- opt("out", file.path(here, "fase_d_app.csv"))
ROOT <- normalizePath(file.path(here, "..", "..", "..", "..", "..", "Numora"), winslash = "/")

NS <- c(3L, 4L, 5L, 6L, 8L, 10L, 15L)
DISTS <- c("normal", "t3", "asim05", "asim", "contam")
grid <- rbind(
  expand.grid(n = NS, k = 2L, dist = DISTS, delta = 0,
              estimand = c("mean", "rank", "trimmed"), stringsAsFactors = FALSE),
  expand.grid(n = NS, k = 2L, dist = "normal", delta = 1,
              estimand = c("mean", "rank", "trimmed"), stringsAsFactors = FALSE),
  expand.grid(n = NS, k = 3L, dist = DISTS, delta = 0, estimand = "mean",
              stringsAsFactors = FALSE))
grid$id <- sprintf("A%03d", seq_len(nrow(grid)))

rchange <- function(m, dist) {
  switch(dist,
    normal = stats::rnorm(m),
    t3     = stats::rt(m, 3) / sqrt(3),
    asim05 = (stats::rlnorm(m, 0, 0.5) - exp(0.125)) / sqrt((exp(0.25) - 1) * exp(0.25)),
    asim   = (stats::rlnorm(m) - exp(0.5)) / sqrt((exp(1) - 1) * exp(1)),
    contam = stats::rnorm(m, 0, ifelse(stats::runif(m) < 0.1, 5, 1)))
}

# The true value of each estimand of the change (delta 0): mean 0, the
# pseudomedian for the ranks, the 20 % trimmed mean.
truths <- function() {
  set.seed(1)
  out <- lapply(DISTS, function(ds) {
    x <- rchange(2e6, ds)
    s <- sort(x); n <- length(s); g <- floor(0.2 * n)
    c(mean = 0, rank = stats::median((x[1:1e6] + x[1e6 + 1:1e6]) / 2),
      trimmed = mean(s[(g + 1):(n - g)]))
  })
  names(out) <- DISTS
  out
}

run_scenario <- function(i, grid, reps, root, truth) {
  if (!exists("paired_analysis", mode = "function")) {
    owd <- setwd(root); on.exit(setwd(owd))
    source(file.path("R", "deps.R"), encoding = "UTF-8")
    suppressMessages(load_app_sources("R"))
  }
  s <- grid[i, ]
  set.seed(20261001 + 7919 * i)
  tv <- truth[[s$dist]][[s$estimand]] + s$delta
  conds <- c("antes", "c2", "c3")[seq_len(s$k)]
  r <- t(vapply(seq_len(reps), function(j) {
    lvl <- stats::rnorm(s$n, 0, 2)
    y <- c(lvl, unlist(lapply(seq_len(s$k - 1), function(q) lvl + s$delta + rchange(s$n, s$dist))))
    d <- data.frame(u = rep(seq_len(s$n), s$k), g = rep(conds, each = s$n), y = y)
    px <- paired_analysis(d, "y", "g", "u", estimand = s$estimand)
    ct <- px$contrasts
    keys <- vapply(paired_issues(px), `[[`, "", "key")
    first <- ct[ct$Group_a == "antes" & ct$Group_b == "c2", ]
    skew <- "val_paired_skew" %in% keys
    rej <- any(ct$P_adj < 0.05, na.rm = TRUE)
    c(rech = rej,
      cob = if (is.na(first$CI_low)) NA else first$CI_low <= tv && tv <= first$CI_high,
      asim = skew, rech_ok = if (skew) NA else rej,
      ing = isTRUE(first$Naive_p < 0.05))
  }, numeric(5)))
  data.frame(s, rech = mean(r[, "rech"]), cob = mean(r[, "cob"], na.rm = TRUE),
             asim = mean(r[, "asim"]), rech_ok = mean(r[, "rech_ok"], na.rm = TRUE),
             ing = mean(r[, "ing"]), reps = reps)
}

t0 <- Sys.time()
truth <- truths()
cl <- parallel::makeCluster(CORES)
parallel::clusterExport(cl, c("rchange", "DISTS"))
res <- do.call(rbind, parallel::parLapplyLB(cl, seq_len(nrow(grid)), run_scenario,
                                            grid = grid, reps = REPS, root = ROOT,
                                            truth = truth))
parallel::stopCluster(cl)
res <- res[order(res$id), ]
utils::write.csv(res, OUT, row.names = FALSE)

sink(sub("[.]csv$", "_out.txt", OUT))
cat("fase_d_app.R:", REPS, "réplicas por escenario,", CORES, "núcleos,",
    format(round(difftime(Sys.time(), t0, units = "mins"), 1)), "\n\n")
show <- function(x) print(format(x, digits = 3), row.names = FALSE)
cat("== Error de tipo I (delta 0, k = 2), por estimando: rech y cob ==\n")
for (e in c("mean", "rank", "trimmed")) {
  cat("\n--", e, "--\n")
  x <- res[res$k == 2 & res$delta == 0 & res$estimand == e, ]
  w <- stats::reshape(x[, c("n", "dist", "rech")], idvar = "n", timevar = "dist",
                      direction = "wide")
  show(w)
  w <- stats::reshape(x[, c("n", "dist", "cob")], idvar = "n", timevar = "dist",
                      direction = "wide")
  show(w)
}
cat("\n== Media: aviso de asimetría y rechazo sin aviso (delta 0, k = 2) ==\n")
x <- res[res$k == 2 & res$delta == 0 & res$estimand == "mean", ]
show(stats::reshape(x[, c("n", "dist", "asim")], idvar = "n", timevar = "dist", direction = "wide"))
show(stats::reshape(x[, c("n", "dist", "rech_ok")], idvar = "n", timevar = "dist", direction = "wide"))
cat("\n== Potencia (normal, delta 1, k = 2) y la comparación ingenua ==\n")
show(res[res$delta == 1, c("n", "estimand", "rech", "cob", "ing")])
cat("\n== Error por familia con tres condiciones (Holm, media) ==\n")
x <- res[res$k == 3, ]
show(stats::reshape(x[, c("n", "dist", "rech")], idvar = "n", timevar = "dist", direction = "wide"))
sink()
cat(readLines(sub("[.]csv$", "_out.txt", OUT)), sep = "\n")

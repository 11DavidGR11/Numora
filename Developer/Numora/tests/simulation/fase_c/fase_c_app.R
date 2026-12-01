## ---------------------------------------------------------------------------
## fase_c_app.R -- validación de lo que hace la app con una dosis numérica y
## con la correlación entre respuestas (dose_analysis() y
## correlation_analysis(), stats_dose.R), tal cual.
##
##   Rscript Developer/Numora/tests/simulation/fase_c/fase_c_app.R
##       [--reps=5000] [--cores=N] [--out=fase_c_app.csv]
##
## Los datos son los de fase_c_sim.R (mismas semillas).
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
OUT <- opt("out", file.path(here, "fase_c_app.csv"))
ROOT <- normalizePath(file.path(here, "..", "..", "..", "..", "..", "Numora"), winslash = "/")

DOSES <- list("4" = c(0, 1, 2, 4), "5" = c(0, 0.5, 1, 2, 4))
grid <- rbind(
  expand.grid(part = "A", doses = c("4", "5"), r = c(2L, 3L, 5L),
              het = c("none", "grow", "zero"), shape = c("null", "linear", "sat"),
              n = NA_integer_, rho = NA_real_, dist = NA_character_, stringsAsFactors = FALSE),
  expand.grid(part = "B", doses = NA_character_, r = NA_integer_, het = NA_character_,
              shape = NA_character_, n = c(5L, 8L, 12L, 20L), rho = c(0, 0.5),
              dist = c("normal", "lognormal"), stringsAsFactors = FALSE))

run_scenario <- function(i, grid, reps, root) {
  if (!exists("dose_analysis", mode = "function")) {
    owd <- setwd(root); on.exit(setwd(owd))
    source(file.path("R", "deps.R"), encoding = "UTF-8")
    suppressMessages(load_app_sources("R"))
  }
  s <- grid[i, ]
  set.seed(20261003 + 7919 * i)
  if (s$part == "A") {
    dz <- DOSES[[s$doses]]
    tb <- if (s$shape == "null") 0 else if (s$shape == "linear") 0.5 else {
      mu <- 2 * (1 - exp(-dz)); unname(stats::coef(stats::lm(mu ~ dz))[2]) }
    r <- t(vapply(seq_len(reps), function(j) {
      x <- rep(dz, each = s$r)
      mu <- switch(s$shape, null = 0, linear = 0.5 * x, sat = 2 * (1 - exp(-x)))
      sd <- switch(s$het, none = 1, grow = 1 + x, zero = ifelse(x == 0, 3, 1))
      d <- data.frame(g = as.character(x), y = mu + stats::rnorm(length(x), 0, sd))
      sl <- dose_analysis(d, "y", "g")$slopes
      c(reject = sl$P_adj < 0.05, cover = sl$CI_low <= tb && tb <= sl$CI_high,
        lof = isTRUE(sl$LOF_p < 0.05))
    }, numeric(3)))
  } else {
    sp <- if (s$rho == 0) 0 else {
      set.seed(1); z1 <- stats::rnorm(2e5); z2 <- s$rho * z1 + sqrt(1 - s$rho^2) * stats::rnorm(2e5)
      stats::cor(z1, z2, method = "spearman") }
    set.seed(20261003 + 7919 * i)
    r <- t(vapply(seq_len(reps), function(j) {
      z1 <- stats::rnorm(s$n); z2 <- s$rho * z1 + sqrt(1 - s$rho^2) * stats::rnorm(s$n)
      if (s$dist == "lognormal") { z1 <- exp(z1); z2 <- exp(z2) }
      cx <- correlation_analysis(data.frame(a = z1, b = z2), c("a", "b"))
      c(reject = cx$S_p_adj < 0.05, cover = cx$S_low <= sp && sp <= cx$S_high, lof = NA)
    }, numeric(3)))
  }
  cbind(s, reject = mean(r[, "reject"]), cover = mean(r[, "cover"]),
        lof = mean(r[, "lof"]), row.names = NULL)
}

t0 <- Sys.time()
cl <- parallel::makePSOCKcluster(CORES)
parallel::clusterExport(cl, "DOSES")
res <- parallel::parLapplyLB(cl, seq_len(nrow(grid)), run_scenario, grid = grid,
                             reps = REPS, root = ROOT)
parallel::stopCluster(cl)
res <- do.call(rbind, res)
utils::write.csv(res, OUT, row.names = FALSE)
cat(sprintf("%d escenarios x %d réplicas, %.1f min -> %s\n", nrow(grid), REPS,
            as.numeric(difftime(Sys.time(), t0, units = "mins")), OUT))
show <- res[c("part", "doses", "r", "het", "shape", "n", "rho", "dist", "reject", "cover", "lof")]
show[c("reject", "cover", "lof")] <- lapply(show[c("reject", "cover", "lof")], function(v) sprintf("%.3f", v))
print(show, row.names = FALSE)

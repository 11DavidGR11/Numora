## ---------------------------------------------------------------------------
## fase_b_app.R -- validación de lo que hace la app con un bloque
## (block_analysis(), stats_block.R), con sus reglas: modelo aditivo con
## errores HC3, todos los pares con Holm o cada tratamiento frente al control.
##
##   Rscript Developer/Numora/tests/simulation/fase_b/fase_b_app.R
##       [--reps=1000] [--cores=N] [--out=fase_b_app.csv]
##
## Los datos son los de fase_b_sim.R (sim_data(), mismas semillas).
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
OUT <- opt("out", file.path(here, "fase_b_app.csv"))
ROOT <- normalizePath(file.path(here, "..", "..", "..", "..", "..", "Numora"), winslash = "/")

grid <- rbind(
  expand.grid(b = c(2L, 3L, 4L), r = c(1L, 2L, 3L), sb = c(0, 3),
              het = c("none", "trt", "block"), delta = 0, comp = c("all", "control"),
              stringsAsFactors = FALSE),
  expand.grid(b = c(2L, 3L, 4L), r = c(1L, 2L, 3L), sb = 1, het = "none",
              delta = 1, comp = "all", stringsAsFactors = FALSE))
grid$id <- sprintf("Q%03d", seq_len(nrow(grid)))

sim_data <- function(s) {
  trt <- factor(rep(c("T1", "T2", "T3"), each = s$b * s$r))
  blk <- factor(rep(rep(paste0("B", seq_len(s$b)), each = s$r), 3))
  be <- stats::rnorm(s$b, 0, s$sb)[as.integer(blk)]
  sd <- switch(s$het, none = 1,
               trt = c(1, 1, 3)[as.integer(trt)],
               block = ifelse(as.integer(blk) == s$b, 3, 1))
  mu <- c(0, s$delta, s$delta)[as.integer(trt)]
  data.frame(y = mu + be + stats::rnorm(length(trt), 0, sd), trt = trt, blk = blk)
}

run_scenario <- function(i, grid, reps, root) {
  if (!exists("block_analysis", mode = "function")) {
    owd <- setwd(root); on.exit(setwd(owd))
    source(file.path("R", "deps.R"), encoding = "UTF-8")
    suppressMessages(load_app_sources("R"))
  }
  s <- grid[i, ]
  set.seed(20261002 + 7919 * i)
  r <- do.call(rbind, lapply(seq_len(reps), function(j) {
    d <- sim_data(s)
    bx <- block_analysis(d, "y", "trt", "blk", comparisons = s$comp, reference = "T1")
    ct <- bx$contrasts
    truth <- c(T1 = 0, T2 = s$delta, T3 = s$delta)
    tr <- truth[ct$Group_b] - truth[ct$Group_a]
    data.frame(rep = j, pair = seq_len(nrow(ct)), has_p = !is.na(ct$P_adj),
               reject = !is.na(ct$P_adj) & ct$P_adj < 0.05,
               cover = ct$CI_low <= tr & tr <= ct$CI_high)
  }))
  first <- r[r$pair == 1, ]
  cbind(s, reject_first = mean(first$reject), fwer = mean(tapply(r$reject, r$rep, any)),
        cover_first = mean(first$cover, na.rm = TRUE),
        sim_cover = mean(tapply(r$cover, r$rep, all), na.rm = TRUE),
        no_p = mean(!first$has_p), row.names = NULL)
}

t0 <- Sys.time()
cl <- parallel::makePSOCKcluster(CORES)
parallel::clusterExport(cl, "sim_data")
res <- parallel::parLapplyLB(cl, seq_len(nrow(grid)), run_scenario, grid = grid,
                             reps = REPS, root = ROOT)
parallel::stopCluster(cl)
res <- do.call(rbind, res)
utils::write.csv(res, OUT, row.names = FALSE)
cat(sprintf("%d escenarios x %d réplicas, %.1f min -> %s\n", nrow(grid), REPS,
            as.numeric(difftime(Sys.time(), t0, units = "mins")), OUT))
show <- res[c("b", "r", "sb", "het", "delta", "comp", "reject_first", "fwer",
              "cover_first", "sim_cover", "no_p")]
num <- c("reject_first", "fwer", "cover_first", "sim_cover", "no_p")
show[num] <- lapply(show[num], function(v) sprintf("%.3f", v))
print(show, row.names = FALSE)

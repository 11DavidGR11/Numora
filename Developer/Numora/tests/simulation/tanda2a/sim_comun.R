## ---------------------------------------------------------------------------
## sim_comun.R -- lo que comparten las simulaciones de la tanda 2a: opciones de
## la línea de órdenes, el clúster (parallel::makeCluster, un proceso por
## núcleo menos dos) y la carga de la app en cada proceso.
## ---------------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
opt <- function(name, default) {
  hit <- grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[1]) else default
}
CORES <- as.integer(opt("cores", as.character(max(1L, parallel::detectCores() - 2L))))
ROOT <- normalizePath(file.path(HERE, "..", "..", "..", "..", "..", "Numora"), winslash = "/")

#' Load the app in this process (once).
load_numora <- function(root) {
  if (!exists("categorical_analysis", mode = "function")) {
    owd <- setwd(root); on.exit(setwd(owd))
    source(file.path("R", "deps.R"), encoding = "UTF-8")
    suppressMessages(load_app_sources("R"))
  }
  invisible(TRUE)
}

#' Run fun(scenario, reps, seed) for every row of the grid on the cluster;
#' returns the rbind of what it returns.
run_grid <- function(grid, fun, reps, seed0 = 20261002L, export = character(0)) {
  cl <- parallel::makeCluster(CORES)
  on.exit(parallel::stopCluster(cl))
  parallel::clusterExport(cl, c("load_numora", "ROOT", export), envir = globalenv())
  parallel::clusterEvalQ(cl, load_numora(ROOT))
  ## each scenario split in chunks so that every core works
  chunks <- max(1L, ceiling(CORES * 2 / nrow(grid)))
  per <- ceiling(reps / chunks)
  jobs <- expand.grid(i = seq_len(nrow(grid)), k = seq_len(chunks))
  t0 <- Sys.time()
  res <- parallel::parLapplyLB(cl, seq_len(nrow(jobs)), function(j, jobs, grid, sim, per, seed0) {
    i <- jobs$i[j]; k <- jobs$k[j]
    set.seed(seed0 + 1000L * i + k)
    out <- sim(grid[i, , drop = FALSE], per)
    out$scenario <- i
    out
  }, jobs = jobs, grid = grid, sim = fun, per = per, seed0 = seed0)
  message(sprintf("%d escenarios x %d repeticiones en %.0f s con %d procesos",
                  nrow(grid), per * chunks, as.numeric(difftime(Sys.time(), t0, units = "secs")),
                  CORES))
  do.call(rbind, res)
}

#' Monte Carlo standard error of a proportion, for the tables.
mcse <- function(p, n) sqrt(p * (1 - p) / n)

## Tanda 3 (N20, N22): calibration of the new methods with the app's own code.
##
##   A. Peto-Peto on censored data (cens_peto(), stats_censored_surv.R): type I
##      error and power with lognormal data, 2 and 3 groups, n = 5, 8 and 15
##      per group, about 20 % and 50 % censored, one detection limit (KM) or
##      two limits assigned at random (Turnbull), and two limits that differ
##      BY GROUP (the case where substituting the limit is most biased).
##   B. The Kaplan-Meier mean (cens_km_mean()) and the median
##      (cens_quantile()): bias and coverage of the 95 % interval of the mean
##      for the true lognormal mean.
##   C. power_plan() (stats_power.R): the n it returns for the simulated
##      designs (Welch, Yuen, two factors), checked with NEW data (another
##      seed, 10000 replicates): the power reached must be the target.
##
## Expected: type I error 0.05 (with 4000 replicates the Monte Carlo SE is
## 0.0034, so 0.043-0.057 is compatible); in C, power >= 0.80 - 2 SE.
##
##   Rscript Developer/Numora/tests/simulation/tanda3/tanda3_sim.R
##   (from the root of the repository; writes tanda3_sim_out.txt next to it)
library(parallel)
args <- commandArgs(trailingOnly = FALSE)
here <- dirname(normalizePath(sub("^--file=", "", args[grepl("^--file=", args)])))
app <- normalizePath(file.path(here, "..", "..", "..", "..", "..", "Numora"))
out_file <- file.path(here, "tanda3_sim_out.txt")

R_A <- 4000L
grid_a <- expand.grid(k = c(2L, 3L), n = c(5L, 8L, 15L), cens = c(0.2, 0.5),
                      lds = c("one", "two_random", "two_by_group"),
                      shift = c(0, 0.8), stringsAsFactors = FALSE)
grid_b <- expand.grid(n = c(8L, 15L, 30L), cens = c(0.2, 0.5),
                      lds = c("one", "two_random"), stringsAsFactors = FALSE)
grid_c <- list(
  list(design = "welch", p = list(delta = 1, sd1 = 1, sd2 = 2, ratio = 1)),
  list(design = "welch", p = list(delta = 1, sd1 = 1, sd2 = 3, ratio = 2)),
  list(design = "yuen", p = list(d = 0.8, dist = "normal")),
  list(design = "yuen", p = list(d = 0.8, dist = "t3")),
  list(design = "twoway", p = list(f = 0.4, a = 2, b = 3, effect = "A")),
  list(design = "twoway", p = list(f = 0.4, a = 2, b = 3, effect = "AB")),
  list(design = "twoway", p = list(f = 0.25, a = 3, b = 3, effect = "B")))

## the detection limits: quantiles of the null distribution (lognormal 0, 1)
lds_for <- function(cens, kind, g) {
  q <- stats::qlnorm(cens)
  switch(kind,
    one = rep(q, length(g)),
    two_random = sample(c(stats::qlnorm(cens * 0.5), stats::qlnorm(min(0.95, cens * 1.5))),
                        length(g), TRUE),
    two_by_group = ifelse(as.integer(g) %% 2 == 1, stats::qlnorm(cens * 0.5),
                          stats::qlnorm(min(0.95, cens * 1.5))))
}

task_a <- function(i) {
  x <- grid_a[i, ]
  set.seed(20261002 + i)
  g <- factor(rep(seq_len(x$k), each = x$n))
  rej <- logical(R_A); used <- 0L; pc <- numeric(R_A)
  for (r in seq_len(R_A)) {
    mu <- c(0, rep(x$shift, x$k - 1))[as.integer(g)]
    y <- stats::rlnorm(length(g), mu, 1)
    ld <- lds_for(x$cens, x$lds, g)
    cen <- y < ld
    obs <- ifelse(cen, ld, y)
    pc[r] <- mean(cen)
    if (sum(!cen) < 2) { rej[r] <- NA; next }
    p <- tryCatch(cens_peto(obs, cen, g)[3], error = function(e) NA_real_)
    rej[r] <- isTRUE(p < 0.05)
    used <- used + 1L
  }
  data.frame(x, censored = round(mean(pc), 2), reps = used,
             rejection = round(mean(rej, na.rm = TRUE), 4))
}

task_b <- function(i) {
  x <- grid_b[i, ]
  set.seed(30261002 + i)
  R <- 3000L
  true_mean <- exp(0.5); true_med <- 1
  m <- se <- md <- cover <- rep(NA_real_, R); bound <- logical(R)
  g <- factor(rep(1, x$n))
  for (r in seq_len(R)) {
    y <- stats::rlnorm(x$n, 0, 1)
    ld <- lds_for(x$cens, x$lds, g)
    cen <- y < ld
    if (sum(!cen) < 2) next
    obs <- ifelse(cen, ld, y)
    fit <- cens_km_fit(obs, cen)
    mm <- cens_km_mean(fit)
    m[r] <- mm[1]; se[r] <- mm[2]
    meth <- if (length(unique(obs[cen])) > 1) "turnbull" else "km"
    md[r] <- cens_quantile(cens_distribution(obs, cen, meth), 0.5)
    tq <- stats::qt(0.975, x$n - 1)
    cover[r] <- abs(m[r] - true_mean) <= tq * se[r]
    bound[r] <- cen[which.min(obs)]
  }
  data.frame(x, reps = sum(!is.na(m)),
             mean_bias = round(mean(m, na.rm = TRUE) - true_mean, 3),
             coverage_mean = round(mean(cover, na.rm = TRUE), 3),
             median_bias = round(mean(md, na.rm = TRUE) - true_med, 3),
             median_na = round(mean(is.na(md[!is.na(m)])), 3),
             lowest_censored = round(mean(bound[!is.na(m)]), 3))
}

task_c <- function(i) {
  x <- grid_c[[i]]
  plan <- power_plan(x$design, x$p, alpha = 0.05, power = 0.8, nsim = 2000L, seed = 1234L)
  check <- power_at(x$design, plan$n, x$p, alpha = 0.05, nsim = 10000L, seed = 98765L + i)
  below <- power_at(x$design, plan$n - 1L, x$p, alpha = 0.05, nsim = 10000L, seed = 98765L + i)
  data.frame(design = x$design,
             params = paste(names(x$p), unlist(x$p), sep = "=", collapse = " "),
             n = plan$n, power_plan = round(plan$power, 3),
             power_new_data = round(check[["power"]], 3), mcse = round(check[["mcse"]], 4),
             power_at_n_minus_1 = round(below[["power"]], 3))
}

ncores <- min(24L, max(1L, parallel::detectCores() - 1L))
cl <- makeCluster(ncores)
clusterExport(cl, c("app", "R_A", "grid_a", "grid_b", "grid_c", "lds_for"))
invisible(clusterEvalQ(cl, {
  source(file.path(app, "R", "deps.R"), encoding = "UTF-8")
  load_app_sources(file.path(app, "R"))
  NULL
}))
t0 <- Sys.time()
ra <- do.call(rbind, parLapplyLB(cl, seq_len(nrow(grid_a)), task_a))
rb <- do.call(rbind, parLapplyLB(cl, seq_len(nrow(grid_b)), task_b))
rc <- do.call(rbind, parLapplyLB(cl, seq_along(grid_c), task_c))
stopCluster(cl)

sink(out_file)
cat("Tanda 3: calibration of N20 (censored values) and N22 (power).", "\n")
cat("Run:", format(Sys.time()), "with", ncores, "cores,",
    round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), "min\n\n")
cat("A. Peto-Peto, rejection rate at alpha = 0.05 (shift 0: type I error; 0.8: power)\n")
options(width = 160)
print(ra[order(ra$shift, ra$lds, ra$k, ra$n, ra$cens), ], row.names = FALSE)
cat("\nType I error over all null scenarios: range",
    paste(range(ra$rejection[ra$shift == 0]), collapse = " - "), "\n\n")
cat("B. Kaplan-Meier mean and median of one group (true mean exp(0.5) = 1.649, median 1)\n")
print(rb, row.names = FALSE)
cat("\nC. power_plan(): n for 80 % power, checked with 10000 new replicates\n")
print(rc, row.names = FALSE)
sink()
cat(readLines(out_file), sep = "\n")

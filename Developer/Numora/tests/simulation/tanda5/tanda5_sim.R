## Tanda 5: calibración de los análisis complementarios, con las funciones de
## la propia aplicación (Numora/R) en 24 procesos.
##
##   A  Bland-Altman: cobertura del IC del sesgo y del IC exacto (t no central)
##      de los límites; con medidas repetidas, del IC MOVER (Zou, 2013).
##   B  Correlación parcial: error de tipo I (Pearson y Spearman) y cobertura
##      del IC de Fisher con gl corregidos, con 1 y 2 variables de control.
##   C  Friedman: error de tipo I del global y error de familia de Conover y de
##      Wilcoxon por pares con Holm.
##   D  ART y ATS: error de tipo I de A, B y AB, normal y exponencial,
##      equilibrado y desequilibrado.
##   E  Factor de Bayes JZS: proporción de BF10 > 3 y de BF01 > 3 sin efecto y
##      con efecto, según n (consistencia).
##
## Nominal 0,05 (o 0,95 de cobertura). Con R réplicas el error de Monte Carlo
## es sqrt(p (1 - p) / R): 0,0031 para 0,05 con 5000; 0,0049 con 2000.
##
##   Rscript Developer/Numora/tests/simulation/tanda5/tanda5_sim.R
library(parallel)
args <- commandArgs(trailingOnly = FALSE)
script <- sub("^--file=", "", args[grepl("^--file=", args)])
here <- if (length(script)) dirname(normalizePath(script)) else getwd()
app <- normalizePath(file.path(here, "..", "..", "..", "..", "..", "Numora"), winslash = "/")
out_file <- file.path(here, "tanda5_sim_out.txt")
t0 <- Sys.time()

cl <- makeCluster(24)
clusterExport(cl, "app")
invisible(clusterEvalQ(cl, {
  suppressMessages(source(file.path(app, "R", "deps.R"), encoding = "UTF-8"))
  suppressMessages(load_app_sources(file.path(app, "R")))
  NULL
}))

## --- A: Bland-Altman ----------------------------------------------------------------------
gA <- expand.grid(n = c(8, 15, 30, 60), dist = c("normal", "t5"), stringsAsFactors = FALSE)
simA <- function(i, g, R) {
  set.seed(20261002 + i)
  n <- g$n[i]; z <- stats::qnorm(0.975)
  hit <- matrix(FALSE, R, 3)
  for (r in seq_len(R)) {
    e <- if (g$dist[i] == "normal") stats::rnorm(n) else stats::rt(n, 5) / sqrt(5 / 3)
    d <- data.frame(a = 10 + 0.5 + e, b = 10)
    ag <- agreement_analysis(d, "a", "b")
    hit[r, ] <- c(ag$bias_ci[1] <= 0.5 && 0.5 <= ag$bias_ci[2],
                  ag$loa_low_ci[1] <= 0.5 - z && 0.5 - z <= ag$loa_low_ci[2],
                  ag$loa_high_ci[1] <= 0.5 + z && 0.5 + z <= ag$loa_high_ci[2])
  }
  data.frame(g[i, ], cov_bias = mean(hit[, 1]), cov_loa_low = mean(hit[, 2]),
             cov_loa_high = mean(hit[, 3]), R = R)
}
resA <- do.call(rbind, parLapply(cl, seq_len(nrow(gA)), simA, g = gA, R = 5000))

## repeated pairs: k units with m pairs each (or 1 to 6, "unb"); between-unit
## SD sb, within 0.4. The interval of the limits is MOVER (Zou 2013). A
## first version used a cluster bootstrap (percentile, B = 500): it covered
## 0.80-0.90 with 8 to 30 units (0.83-0.91 with the expanded percentile),
## and was replaced.
gA2 <- expand.grid(k = c(8, 15, 30), m = c("2", "4", "unb"), sb = c(0.6, 0.2),
                   stringsAsFactors = FALSE)
simA2 <- function(i, g, R) {
  set.seed(20261102 + i)
  k <- g$k[i]; z <- stats::qnorm(0.975)
  sdt <- sqrt(g$sb[i]^2 + 0.4^2)
  hit <- matrix(FALSE, R, 3)
  for (r in seq_len(R)) {
    mi <- if (g$m[i] == "unb") sample(1:6, k, replace = TRUE) else rep(as.integer(g$m[i]), k)
    if (all(mi == 1)) mi[1] <- 2
    u <- rep(seq_len(k), mi)
    e <- stats::rnorm(k, 0, g$sb[i])[u] + stats::rnorm(length(u), 0, 0.4)
    d <- data.frame(u = u, a = 10 + 0.5 + e, b = 10)
    ag <- agreement_analysis(d, "a", "b", id = "u")
    hit[r, ] <- c(ag$bias_ci[1] <= 0.5 && 0.5 <= ag$bias_ci[2],
                  ag$loa_low_ci[1] <= 0.5 - z * sdt && 0.5 - z * sdt <= ag$loa_low_ci[2],
                  ag$loa_high_ci[1] <= 0.5 + z * sdt && 0.5 + z * sdt <= ag$loa_high_ci[2])
  }
  data.frame(g[i, ], cov_bias = mean(hit[, 1]), cov_loa_low = mean(hit[, 2]),
             cov_loa_high = mean(hit[, 3]), R = R)
}
resA2 <- do.call(rbind, parLapply(cl, seq_len(nrow(gA2)), simA2, g = gA2, R = 5000))


## --- B: partial correlation -----------------------------------------------------------------
gB <- expand.grid(n = c(10, 20, 40), k = c(1, 2), rho = c(0, 0.5), stringsAsFactors = FALSE)
simB <- function(i, g, R) {
  set.seed(20261202 + i)
  n <- g$n[i]; k <- g$k[i]; rho <- g$rho[i]
  rejP <- rejS <- covP <- logical(R)
  for (r in seq_len(R)) {
    W <- matrix(stats::rnorm(n * k), n, k)
    e <- MASS_mvr(n, rho)
    x <- drop(W %*% rep(0.8, k)) + e[, 1]; y <- drop(W %*% rep(-0.6, k)) + e[, 2]
    d <- data.frame(x = x, y = y, W)
    pc <- partial_correlation(d, c("x", "y"), names(d)[-(1:2)])
    rejP[r] <- isTRUE(pc$P_p < 0.05); rejS[r] <- isTRUE(pc$S_p < 0.05)
    covP[r] <- isTRUE(pc$P_low <= rho && rho <= pc$P_high)
  }
  data.frame(g[i, ], rej_pearson = mean(rejP), rej_spearman = mean(rejS),
             cov_pearson = mean(covP), R = R)
}
invisible(clusterEvalQ(cl, MASS_mvr <- function(n, rho) {
  z1 <- stats::rnorm(n); z2 <- rho * z1 + sqrt(1 - rho^2) * stats::rnorm(n)
  cbind(z1, z2)
}))
resB <- do.call(rbind, parLapply(cl, seq_len(nrow(gB)), simB, g = gB, R = 5000))

## --- C: Friedman ----------------------------------------------------------------------------
gC <- expand.grid(n = c(6, 10, 20), k = c(3, 4), dist = c("normal", "exp"), stringsAsFactors = FALSE)
simC <- function(i, g, R) {
  set.seed(20261302 + i)
  n <- g$n[i]; k <- g$k[i]
  glob <- fwC <- fwW <- logical(R)
  for (r in seq_len(R)) {
    base <- stats::rnorm(n, 0, 2)
    e <- if (g$dist[i] == "normal") stats::rnorm(n * k) else stats::rexp(n * k)
    d <- data.frame(u = rep(seq_len(n), k), c = rep(paste0("c", seq_len(k)), each = n),
                    y = rep(base, k) + e)
    fc <- friedman_one(d, "y", "c", "u", "conover")
    fw <- friedman_one(d, "y", "c", "u", "wilcoxon")
    glob[r] <- fc$p < 0.05
    fwC[r] <- any(fc$pairs$P_adj < 0.05, na.rm = TRUE)
    fwW[r] <- any(fw$pairs$P_adj < 0.05, na.rm = TRUE)
  }
  data.frame(g[i, ], friedman = mean(glob), fwer_conover = mean(fwC),
             fwer_wilcoxon = mean(fwW), R = R)
}
resC <- do.call(rbind, parLapply(cl, seq_len(nrow(gC)), simC, g = gC, R = 4000))

## --- D: ART and ATS -----------------------------------------------------------------------------
gD <- expand.grid(n = c(3, 5, 10), dist = c("normal", "exp"), design = c("balanced", "unbalanced"),
                  stringsAsFactors = FALSE)
simD <- function(i, g, R) {
  set.seed(20261402 + i)
  n <- g$n[i]
  rej <- matrix(FALSE, R, 6)
  for (r in seq_len(R)) {
    cells <- expand.grid(A = c("a1", "a2", "a3"), B = c("b1", "b2"))
    ns <- if (g$design[i] == "balanced") rep(n, 6) else n + c(0, 0, 1, 2, 0, 3)
    d <- cells[rep(seq_len(6), ns), ]
    d$y <- if (g$dist[i] == "normal") stats::rnorm(nrow(d)) else stats::rexp(nrow(d))
    rd <- rank2_data(d, "y", "A", "B")
    art <- art_anova(rd); ats <- ats_anova(rd)
    rej[r, ] <- c(art$P_value < 0.05, ats$P_value < 0.05)
  }
  data.frame(g[i, ], ART_A = mean(rej[, 1]), ART_B = mean(rej[, 2]), ART_AB = mean(rej[, 3]),
             ATS_A = mean(rej[, 4]), ATS_B = mean(rej[, 5]), ATS_AB = mean(rej[, 6]), R = R)
}
resD <- do.call(rbind, parLapply(cl, seq_len(nrow(gD)), simD, g = gD, R = 4000))

## --- E: Bayes factor -----------------------------------------------------------------------------
gE <- expand.grid(n = c(5, 10, 20, 50, 100), delta = c(0, 0.5, 0.8), stringsAsFactors = FALSE)
simE <- function(i, g, R) {
  set.seed(20261502 + i)
  n <- g$n[i]
  h1 <- h0 <- p05 <- logical(R)
  for (r in seq_len(R)) {
    x <- stats::rnorm(n); y <- stats::rnorm(n, g$delta[i])
    tt <- stats::t.test(y, x, var.equal = TRUE)
    bf <- bf_jzs_t(unname(tt$statistic), n, n)
    h1[r] <- bf > 3; h0[r] <- bf < 1 / 3; p05[r] <- tt$p.value < 0.05
  }
  data.frame(g[i, ], bf10_gt3 = mean(h1), bf01_gt3 = mean(h0), p_lt_05 = mean(p05), R = R)
}
resE <- do.call(rbind, parLapply(cl, seq_len(nrow(gE)), simE, g = gE, R = 2000))
stopCluster(cl)

## --- output --------------------------------------------------------------------------------------
sink(out_file)
cat("Tanda 5: calibración de los análisis complementarios (", format(Sys.time()), ")\n", sep = "")
cat("R ", R.version$major, ".", R.version$minor, "; 24 procesos; ",
    round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), " min\n\n", sep = "")
cat("A. Bland-Altman, un par por fila: cobertura de los IC al 95 % (5000 réplicas)\n")
print(resA, row.names = FALSE, digits = 3)
cat("\nA2. Bland-Altman con medidas repetidas (k unidades x m pares, o de 1 a 6 en «unb»;\n",
    "    DE entre unidades sb, dentro 0,4; IC de los límites por MOVER, Zou 2013; 5000 réplicas).\n",
    "    Una primera versión con bootstrap de unidades (percentil, B = 500) cubría solo 0,80-0,90\n",
    "    con 8 a 30 unidades (0,83-0,91 con el percentil ampliado) y se sustituyó.\n", sep = "")
print(resA2, row.names = FALSE, digits = 3)
cat("\nB. Correlación parcial: rechazo con rho parcial = 0 (tipo I) y cobertura del IC de Pearson (5000)\n")
print(resB, row.names = FALSE, digits = 3)
cat("\nC. Friedman sin efecto: tipo I del global y error de familia de los pares con Holm (4000)\n")
print(resC, row.names = FALSE, digits = 3)
cat("\nD. ART y ATS sin efecto (3 x 2): tipo I de cada efecto (4000)\n")
print(resD, row.names = FALSE, digits = 3)
cat("\nE. Factor de Bayes JZS (r = 0,707), dos grupos de n: proporción de BF10 > 3, BF01 > 3 y p < 0,05 (2000)\n")
print(resE, row.names = FALSE, digits = 3)
sink()
cat(readLines(out_file), sep = "\n")

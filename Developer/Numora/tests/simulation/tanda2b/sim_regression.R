## Tanda 2b (N19): calibración de la regresión múltiple de Numora
## (regression_analysis(), tal cual la llama la app). Tres predictoras
## continuas, y = 1 x1 + 0 x2 + 0,5 x3 + error. Mide:
##   * error de tipo I de x2 (coeficiente nulo): p sin ajustar y p ajustado
##     (Holm entre los términos de la respuesta, como la app);
##   * cobertura del IC de x1 y de x3 al nivel que da la app (Bonferroni entre
##     los términos: se espera >= ese nivel) y al 95 % sin ajustar;
##   * cobertura del IC estandarizado de x1 (respecto del valor estandarizado
##     de la población);
##   * cuántas veces avisa de colinealidad (VIF > 5).
## Escenarios: n de 12 a 40, predictoras independientes o con correlación
## 0,8 o 0,95, un factor de tres niveles incluido, y error heterocedástico
## (DE proporcional a |x1| + 0,5).
##
## Uso, desde la raíz:
##   Rscript Developer/Numora/tests/simulation/tanda2b/sim_regression.R
## Salida: sim_regression_out.txt.

suppressMessages(library(parallel))
REPS <- 4000
here <- "Developer/Numora/tests/simulation/tanda2b"

scen <- list(
  list(id = "n12 independientes", n = 12, rho = 0),
  list(id = "n20 independientes", n = 20, rho = 0),
  list(id = "n40 independientes", n = 40, rho = 0),
  list(id = "n20 rho 0,8", n = 20, rho = 0.8),
  list(id = "n20 rho 0,95", n = 20, rho = 0.95),
  list(id = "n40 rho 0,95", n = 40, rho = 0.95),
  list(id = "n18 con factor de 3 niveles", n = 18, rho = 0, fac = TRUE),
  list(id = "n20 heterocedástico", n = 20, rho = 0, het = TRUE),
  list(id = "n40 heterocedástico", n = 40, rho = 0, het = TRUE)
)

one_scen <- function(s, reps, seed) {
  set.seed(seed)
  out <- c(t1 = 0, t1_adj = 0, cov1 = 0, cov1_95 = 0, cov3 = 0, std1 = 0, vif = 0, n = 0)
  S <- matrix(s$rho, 3, 3); diag(S) <- 1
  R <- chol(S)
  for (r in seq_len(reps)) {
    X <- matrix(stats::rnorm(3 * s$n), s$n) %*% R
    d <- data.frame(x1 = X[, 1], x2 = X[, 2], x3 = X[, 3])
    sd_e <- if (isTRUE(s$het)) abs(d$x1) + 0.5 else 1
    d$y <- d$x1 + 0.5 * d$x3 + stats::rnorm(s$n, 0, sd_e)
    fac <- character(0)
    if (isTRUE(s$fac)) { d$g <- rep(c("a", "b", "c"), length.out = s$n); fac <- "g" }
    a <- regression_analysis(d, "y", c("x1", "x2", "x3"), factors = fac)
    if (!identical(a$results$y$status, "ok")) next
    cf <- a$coefs
    i1 <- which(cf$Term == "x1"); i2 <- which(cf$Term == "x2"); i3 <- which(cf$Term == "x3")
    out["t1"] <- out["t1"] + (cf$P_value[i2] < 0.05)
    out["t1_adj"] <- out["t1_adj"] + (cf$P_adj[i2] < 0.05)
    out["cov1"] <- out["cov1"] + (cf$CI_low[i1] <= 1 && cf$CI_high[i1] >= 1)
    q <- stats::qt(0.975, cf$df[i1])
    out["cov1_95"] <- out["cov1_95"] + (abs(cf$Estimate[i1] - 1) <= q * cf$SE[i1])
    out["cov3"] <- out["cov3"] + (cf$CI_low[i3] <= 0.5 && cf$CI_high[i3] >= 0.5)
    # population standardized slope of x1: 1 * sd(x1) / sd(y); var(y) from S
    b <- c(1, 0, 0.5)
    vy <- drop(t(b) %*% S %*% b) + if (isTRUE(s$het)) mean((abs(d$x1) + 0.5)^2) else 1
    beta_std <- 1 / sqrt(vy)
    out["std1"] <- out["std1"] + (cf$Std_low[i1] <= beta_std && cf$Std_high[i1] >= beta_std)
    out["vif"] <- out["vif"] + any(a$terms$VIF > VIF_WARN, na.rm = TRUE)
    out["n"] <- out["n"] + 1
  }
  out
}

tasks <- list()
for (i in seq_along(scen)) for (ch in 1:8) tasks[[length(tasks) + 1]] <- c(i, ch)
cl <- makeCluster(min(24, detectCores()))
invisible(clusterEvalQ(cl, {
  source("Numora/R/deps.R", encoding = "UTF-8")
  load_app_sources("Numora/R")
}))
clusterExport(cl, c("scen", "one_scen", "REPS"))
t0 <- Sys.time()
res <- parLapply(cl, tasks, function(tk) one_scen(scen[[tk[1]]], REPS / 8, 2000 * tk[1] + tk[2]))
stopCluster(cl)

agg <- lapply(seq_along(scen), function(i) Reduce(`+`, res[vapply(tasks, `[`, 0, 1) == i]))
lines <- c("Tanda 2b - regresión múltiple (regression_analysis), alfa = 0,05",
           sprintf("%d réplicas por escenario.", REPS),
           "tipo I: p de x2 (nulo) < 0,05, sin ajustar y ajustado (Holm entre términos);",
           "cob. x1/x3: el IC de la app (nivel de Bonferroni 1 - 0,05/3) contiene el valor;",
           "cob. x1 95: IC al 95 % sin ajustar; est. x1: IC estandarizado de la app",
           "(condicionado a las DE de la muestra: aproximado); VIF>5: avisos de colinealidad.", "",
           sprintf("%-30s %7s %7s %8s %9s %8s %8s %7s", "Escenario", "tipo I", "ajust.",
                   "cob. x1", "cob.x1 95", "cob. x3", "est. x1", "VIF>5"))
for (i in seq_along(scen)) {
  a <- agg[[i]]; n <- a["n"]
  lines <- c(lines, sprintf("%-30s %7.3f %7.3f %8.3f %9.3f %8.3f %8.3f %7.3f", scen[[i]]$id,
                            a["t1"] / n, a["t1_adj"] / n, a["cov1"] / n, a["cov1_95"] / n,
                            a["cov3"] / n, a["std1"] / n, a["vif"] / n))
}
lines <- c(lines, "", sprintf("Tiempo: %.1f min", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
writeLines(lines, file.path(here, "sim_regression_out.txt"), useBytes = TRUE)
cat(lines, sep = "\n")

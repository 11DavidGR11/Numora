## ---------------------------------------------------------------------------
## sim_categorical.R -- calibración de las respuestas categóricas
## (categorical_analysis(), stats_categorical.R, tipo "categorical").
##
##   Rscript Developer/Numora/tests/simulation/tanda2a/sim_categorical.R
##       [--reps=4000] [--cores=N]
##
## Bajo la hipótesis nula (la misma proporción en todas las condiciones):
##   global   error de tipo I de la prueba global (χ² o Fisher si E < 5)
##   pares    error por familia (FWER) de los pares con Holm
## y, con una diferencia real entre dos condiciones, la cobertura del IC 95 %
## de Newcombe para la diferencia, del de Wilson para cada proporción y la de
## la razón de riesgos (Katz) y de la razón de odds (Woolf).
## Salida: sim_categorical_out.txt (tabla) y sim_categorical.csv.
## ---------------------------------------------------------------------------

HERE <- {
  a <- commandArgs(FALSE); f <- sub("^--file=", "", a[grepl("^--file=", a)])
  if (length(f)) dirname(normalizePath(f)) else getwd()
}
source(file.path(HERE, "sim_comun.R"))
REPS <- as.integer(opt("reps", "4000"))

## --- 1. Error de tipo I (3 condiciones, 2 o 3 categorías) -------------------
null_grid <- expand.grid(n = c(5L, 10L, 20L, 40L), p = c(0.1, 0.3, 0.5),
                         k = c(2L, 3L), stringsAsFactors = FALSE)
null_fun <- function(s, reps) {
  out <- data.frame(global = logical(reps), pairs = logical(reps), fisher = logical(reps))
  g <- rep(c("Control", "A", "B"), each = s$n)
  probs <- if (s$k == 2) c(1 - s$p, s$p) else c(1 - s$p, s$p / 2, s$p / 2)
  for (r in seq_len(reps)) {
    y <- sample(c("no", "sí", "otro")[seq_len(s$k)], 3 * s$n, TRUE, probs)
    if (length(unique(y)) < 2) { out$global[r] <- FALSE; out$pairs[r] <- FALSE; next }
    cx <- categorical_analysis(data.frame(g = g, y = y), "y", "g", type = "categorical")
    out$global[r] <- isTRUE(cx$global$P_value < 0.05)
    out$fisher[r] <- isTRUE(cx$global$Test %in% c("fisher", "fisher_mc"))
    out$pairs[r] <- any(cx$contrasts$P_adj < 0.05, na.rm = TRUE)
  }
  out
}

## --- 2. Cobertura (2 condiciones, una diferencia real) ----------------------
cov_grid <- expand.grid(n = c(5L, 10L, 20L, 40L), pa = c(0.1, 0.3),
                        d = c(0, 0.2, 0.4), stringsAsFactors = FALSE)
cov_fun <- function(s, reps) {
  pb <- s$pa + s$d
  out <- data.frame(diff = logical(reps), wilson = logical(reps), rr = logical(reps),
                    or = logical(reps), diff_wald = logical(reps), width = numeric(reps))
  for (r in seq_len(reps)) {
    xa <- stats::rbinom(1, s$n, s$pa); xb <- stats::rbinom(1, s$n, pb)
    ci <- newcombe_diff_ci(xa, s$n, xb, s$n, 0.95)
    out$diff[r] <- ci[1] <= s$d && s$d <= ci[2]
    out$width[r] <- ci[2] - ci[1]
    w <- wilson_ci(xa, s$n, 0.95)
    out$wilson[r] <- w[1] <= s$pa && s$pa <= w[2]
    rr <- risk_ratio_ci(xa, s$n, xb, s$n, 0.95)
    out$rr[r] <- isTRUE(rr[2] <= pb / s$pa && pb / s$pa <= rr[3])
    or_true <- (pb / (1 - pb)) / (s$pa / (1 - s$pa))
    or <- woolf_or_ci(xa, s$n, xb, s$n, 0.95)
    out$or[r] <- isTRUE(or[2] <= or_true && or_true <= or[3])
    ## el IC de Wald, como referencia de lo que se evita
    pa_ <- xa / s$n; pb_ <- xb / s$n
    se <- sqrt(pa_ * (1 - pa_) / s$n + pb_ * (1 - pb_) / s$n)
    out$diff_wald[r] <- (pb_ - pa_ - 1.96 * se) <= s$d && s$d <= (pb_ - pa_ + 1.96 * se)
  }
  out
}

res_null <- run_grid(null_grid, null_fun, REPS)
res_cov <- run_grid(cov_grid, cov_fun, REPS)

summ <- function(res, grid, cols) {
  a <- stats::aggregate(res[cols], list(scenario = res$scenario), mean)
  cbind(grid[a$scenario, , drop = FALSE], round(a[cols], 4), reps = as.vector(table(res$scenario)))
}
t1 <- summ(res_null, null_grid, c("global", "pairs", "fisher"))
t2 <- summ(res_cov, cov_grid, c("diff", "diff_wald", "wilson", "rr", "or", "width"))
utils::write.csv(rbind(cbind(part = "tipoI", t1[, c("n", "p", "k", "global", "pairs", "fisher")]),
                       NULL), file.path(HERE, "sim_categorical.csv"), row.names = FALSE)
sink(file.path(HERE, "sim_categorical_out.txt"))
cat("sim_categorical.R --", format(Sys.time()), "-- R", R.version.string, "\n\n")
cat("1. Error de tipo I (alfa = 0.05; 3 condiciones con n unidades cada una)\n")
cat("   global = prueba global (chi2 o Fisher); pairs = FWER de los pares con Holm;\n")
cat("   fisher = fracción de réplicas en que respondió Fisher (algún E < 5).\n")
cat("   Error Monte Carlo de 0.05:", round(mcse(0.05, REPS), 4), "\n\n")
print(t1, row.names = FALSE)
cat("\n2. Cobertura de los IC 95 % (2 condiciones, diferencia real d = pb - pa)\n")
cat("   diff = Newcombe; diff_wald = Wald (referencia); wilson = proporción de a;\n")
cat("   rr = Katz; or = Woolf (Haldane); width = anchura media de Newcombe.\n\n")
print(t2, row.names = FALSE)
cat("\nResumen: tipo I global máx =", max(t1$global), "; FWER pares máx =", max(t1$pairs),
    "\n         cobertura Newcombe mín =", min(t2$diff), "; Wald mín =", min(t2$diff_wald),
    "; Wilson mín =", min(t2$wilson), "\n")
sink()
utils::write.csv(t2, file.path(HERE, "sim_categorical_cobertura.csv"), row.names = FALSE)
cat(readLines(file.path(HERE, "sim_categorical_out.txt")), sep = "\n")

## ---------------------------------------------------------------------------
## sim_glm.R -- calibración de los modelos binomial y de Poisson
## (categorical_analysis(), tipos "binomial" y "count") y elección de la regla
## de dispersión (GLM_DISPERSION_RULE en stats_categorical.R).
##
##   Rscript Developer/Numora/tests/simulation/tanda2a/sim_glm.R
##       [--reps=3000] [--cores=N]
##
## Tres condiciones con k unidades cada una. Bajo la nula, los datos son
## binomiales o beta-binomiales (correlación intraclase rho) con 20 ensayos por
## unidad, o de Poisson o binomiales negativos (tamaño "size") con media mu. Se
## compara, para las tres reglas (none = modelo sin dispersión; test =
## cuasi-verosimilitud solo si la prueba de Pearson da p < 0.05; floor =
## cuasi-verosimilitud siempre con la dispersión acotada por abajo en 1):
##   global   error de tipo I de la prueba global
##   pares    FWER de los pares con Holm
##   cob      cobertura del IC 95 % de la razón (OR o RR) entre dos condiciones
##            con una razón real (2 en Poisson, 2.33 en binomial).
## Salida: sim_glm_out.txt y sim_glm.csv.
## ---------------------------------------------------------------------------

HERE <- {
  a <- commandArgs(FALSE); f <- sub("^--file=", "", a[grepl("^--file=", a)])
  if (length(f)) dirname(normalizePath(f)) else getwd()
}
source(file.path(HERE, "sim_comun.R"))
REPS <- as.integer(opt("reps", "3000"))

grid <- rbind(
  expand.grid(family = "binomial", k = c(3L, 4L, 6L), disp = c(0, 0.05, 0.2),
              level = 0.3, stringsAsFactors = FALSE),
  expand.grid(family = "poisson", k = c(3L, 4L, 6L), disp = c(Inf, 20, 5),
              level = 10, stringsAsFactors = FALSE))

draw <- function(s, means) {
  k <- s$k
  if (s$family == "binomial") {
    p <- rep(means, each = k)
    if (s$disp > 0) {
      ab <- (1 - s$disp) / s$disp
      p <- stats::rbeta(length(p), p * ab, (1 - p) * ab)
    }
    stats::rbinom(length(p), 20, p)
  } else {
    mu <- rep(means, each = k)
    if (is.finite(s$disp)) stats::rnbinom(length(mu), size = s$disp, mu = mu)
    else stats::rpois(length(mu), mu)
  }
}

fun <- function(s, reps) {
  rules <- c("none", "test", "floor")
  out <- data.frame(matrix(FALSE, reps, 9, dimnames = list(NULL,
    c(paste0("global_", rules), paste0("pairs_", rules), paste0("cob_", rules)))))
  out$phi_hat <- NA_real_
  g <- rep(c("Control", "A", "B"), each = s$k)
  type <- if (s$family == "binomial") "binomial" else "count"
  if (s$family == "binomial") {
    p0 <- s$level; pb <- 0.5
    alt <- c(p0, p0, pb); ratio <- (pb / (1 - pb)) / (p0 / (1 - p0))
  } else {
    alt <- c(s$level, s$level, 2 * s$level); ratio <- 2
  }
  for (r in seq_len(reps)) {
    d0 <- data.frame(g = g, y = draw(s, rep(s$level, 3)), n = 20)
    d1 <- data.frame(g = g, y = draw(s, alt), n = 20)
    for (ru in rules) {
      cx <- categorical_analysis(d0, "y", "g", type = type,
                                 trials = if (type == "binomial") "n", rule = ru)
      out[[paste0("global_", ru)]][r] <- isTRUE(cx$global$P_value < 0.05)
      out[[paste0("pairs_", ru)]][r] <- any(cx$contrasts$P_adj < 0.05, na.rm = TRUE)
      if (ru == "floor") out$phi_hat[r] <- cx$global$Dispersion
      c1 <- categorical_analysis(d1, "y", "g", type = type,
                                 trials = if (type == "binomial") "n", rule = ru,
                                 comparisons = "control")
      i <- which(c1$contrasts$Group_b == "B")
      ## the interval at 95 % (single pair, not the family level)
      gr <- glm_response(d1$y, d1$g, c1$levels, if (type == "binomial") "binomial" else "poisson",
                         trials = if (type == "binomial") d1$n, rule = ru)
      pr <- glm_pair(gr, "Control", "B", 0.95)
      out[[paste0("cob_", ru)]][r] <- isTRUE(pr$CI_low <= ratio && ratio <= pr$CI_high)
    }
  }
  out
}

res <- run_grid(grid, fun, REPS, export = "draw")
cols <- setdiff(names(res), c("scenario", "phi_hat"))
a <- stats::aggregate(res[cols], list(scenario = res$scenario), mean)
ph <- stats::aggregate(list(phi_medio = res$phi_hat), list(scenario = res$scenario), mean, na.rm = TRUE)
tab <- cbind(grid[a$scenario, ], round(a[cols], 4), phi_medio = round(ph$phi_medio, 2),
             reps = as.vector(table(res$scenario)))
utils::write.csv(tab, file.path(HERE, "sim_glm.csv"), row.names = FALSE)
sink(file.path(HERE, "sim_glm_out.txt"))
cat("sim_glm.R --", format(Sys.time()), "--", R.version.string, "\n\n")
cat("disp: binomial = rho (0 = binomial pura); poisson = size de la binomial negativa (Inf = Poisson).\n")
cat("Error Monte Carlo de 0.05:", round(mcse(0.05, REPS), 4), "; de 0.95:", round(mcse(0.95, REPS), 4), "\n\n")
cat("Error de tipo I global (alfa = 0.05)\n")
print(tab[, c("family", "k", "disp", "phi_medio", "global_none", "global_test", "global_floor")], row.names = FALSE)
cat("\nFWER de los pares (Holm)\n")
print(tab[, c("family", "k", "disp", "pairs_none", "pairs_test", "pairs_floor")], row.names = FALSE)
cat("\nCobertura del IC 95 % de la razón Control-B\n")
print(tab[, c("family", "k", "disp", "cob_none", "cob_test", "cob_floor")], row.names = FALSE)
cat("\nMáximos del error global: none =", max(tab$global_none), "; test =", max(tab$global_test),
    "; floor =", max(tab$global_floor), "\n")
cat("Mínimos de cobertura: none =", min(tab$cob_none), "; test =", min(tab$cob_test),
    "; floor =", min(tab$cob_floor), "\n")
sink()
cat(readLines(file.path(HERE, "sim_glm_out.txt")), sep = "\n")

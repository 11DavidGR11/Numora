suppressMessages({
  source("Numora/R/deps.R", encoding = "UTF-8")
  load_app_sources("Numora/R")
})
options(width = 150, digits = 4)
## Shapiro sobre residuos crudos agrupados (lo que hace shapiro_residuals)
sw <- function(n, sds, reps = 4000) {
  set.seed(3); k <- length(sds); rej <- 0; rej_std <- 0
  for (r in 1:reps) {
    g <- factor(rep(1:k, each = n)); y <- rnorm(n*k, 0, rep(sds, each = n))
    rej <- rej + (shapiro_residuals(y, g)$p < 0.05)
    z <- (y - ave(y, g)) / ave(y, g, FUN = sd)
    rej_std <- rej_std + (shapiro.test(z)$p.value < 0.05)
  }
  c(n = n, sd = paste(sds, collapse = "/"), rechazo_app = rej/reps, rechazo_estandarizados = rej_std/reps)
}
cat("== Shapiro-Wilk sobre residuos (datos normales) ==\n")
print(rbind(sw(3, c(1, 1, 1)), sw(3, c(1, 2, 3)), sw(10, c(1, 1, 1)), sw(10, c(1, 3, 5)), sw(20, c(1, 3, 5))))
## epsilon2 bajo H0
set.seed(4); e <- replicate(4000, { y <- rnorm(9); epsilon2_rank(y, factor(rep(1:3, each = 3))) })
cat("\neps2 (KW) bajo H0, k=3, n=3: media =", mean(e), " mediana =", median(e), " P(>=0.14, 'grande') =", mean(e >= 0.14), "\n")
set.seed(4); o <- replicate(4000, { y <- rnorm(9); g <- factor(rep(1:3, each = 3)); ow <- oneway.test(y ~ g); omega2_from_f(ow$statistic, 2, 9) })
cat("omega2 (Welch) bajo H0, k=3, n=3: media =", mean(o), " P(>=0.14) =", mean(o >= 0.14), "\n")
## estado de sensibilidad: la conclusión cambia pero la etiqueta es 'coherente'
cat("\nsens_status(est=1.5, IC=(-1,4); principal 2, IC=(0.5,3.5)):", sens_status(1.5, -1, 4, 2, 0.5, 3.5), "\n")
## permutación exacta 3+3: p mínimo
set.seed(5); d <- data.frame(g = factor(rep(c("a", "b"), each = 3)), y = c(1, 2, 3, 7, 8, 9))
pt_ <- permutation_test(d$y, d$g, "mean", n_perm = 4999, seed = 1)
cat("permutación 3+3 separación total: p =", pt_$p.value, " exacta =", pt_$exact, "\n")
str(pt_[setdiff(names(pt_), "dist")])

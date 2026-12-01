## Coherencia IC / p ajustada; control positivo; letras
suppressMessages({
  source("Numora/R/deps.R", encoding = "UTF-8")
  load_app_sources("Numora/R")
})
options(width = 160, digits = 5)

## (a) Games-Howell: d_av (IC nominal) excluye 0 pero p GH >= 0.05
sim_gh <- function(k, n, delta, reps = 2000, seed = 1) {
  set.seed(seed)
  cnt <- c(pairs = 0, es_excl_gh_ns = 0, diffci_excl_gh_ns = 0, gh_sig = 0)
  for (r in seq_len(reps)) {
    mu <- c(0, delta, rep(delta/2, k - 2))[seq_len(k)]
    d <- data.frame(g = factor(rep(LETTERS[1:k], each = n)),
                    y = rnorm(k * n, rep(mu, each = n), 1))
    ph <- posthoc_games_howell(d, 0.95)
    es_ex <- (ph$ES_low > 0 | ph$ES_high < 0)
    ci_ex <- (ph$CI_low > 0 | ph$CI_high < 0)
    sig <- ph$P_adjusted < 0.05
    cnt <- cnt + c(nrow(ph), sum(es_ex & !sig), sum(ci_ex & !sig), sum(sig))
  }
  cnt
}
cat("== (a) GH: pares con IC de d_av que excluye 0 y p_GH >= 0.05 ==\n")
for (s in list(c(3, 3, 1.5), c(3, 3, 2.5), c(4, 4, 1.5), c(4, 3, 2.5), c(5, 6, 1))) {
  cat(sprintf("k=%d n=%d delta=%.1f : ", s[1], s[2], s[3])); print(sim_gh(s[1], s[2], s[3]))
}
# un ejemplo concreto
set.seed(7)
repeat {
  d <- data.frame(g = factor(rep(LETTERS[1:4], each = 4)), y = rnorm(16, rep(c(0, 1.6, 0.8, 0.8), each = 4)))
  ph <- posthoc_games_howell(d, 0.95)
  i <- which((ph$ES_low > 0 | ph$ES_high < 0) & ph$P_adjusted >= 0.05)
  if (length(i)) break
}
cat("\nEjemplo (k=4, n=4):\n"); print(ph[i, c("Contrast", "Estimate", "CI_low", "CI_high", "P_adjusted", "Effect_size", "ES_low", "ES_high")])

## (b) k = 2 con varias respuestas: IC 95 % sin ajustar frente a P_adj (Holm)
cat("\n== (b) k=2, 3 respuestas primarias ==\n")
found <- FALSE
for (s in 1:500) {
  set.seed(s)
  d <- data.frame(g = factor(rep(c("ctl", "trt"), each = 4)),
                  y1 = rnorm(8, rep(c(0, 1.8), each = 4)),
                  y2 = rnorm(8), y3 = rnorm(8))
  fam <- analyse_family(d, c("y1", "y2", "y3"), "g", n_perm = 0)
  gl <- fam$global
  j <- which((gl$CI_low > 0 | gl$CI_high < 0) & gl$P_adj >= 0.05)
  if (length(j)) { found <- TRUE; break }
}
if (found) {
  cat("semilla", s, "\n")
  print(gl[, c("Parameter", "Estimate", "CI_low", "CI_high", "Conf_level", "P_value", "P_adj", "Family_size")])
  r <- gl[j[1], ]
  cat("interpretation_text():", interpretation_text(r, "es"), "\n")
  cat("letras y1:\n"); print(fam$results[[gl$Parameter[j[1]]]]$desc[, c("Group", "Mean", "Letter")])
}
# frecuencia en simulación
set.seed(99); nb <- 0; tot <- 0
for (r in 1:1000) {
  d <- data.frame(g = factor(rep(c("ctl", "trt"), each = 3)),
                  y1 = rnorm(6, rep(c(0, 2), each = 3)), y2 = rnorm(6, rep(c(0, 2), each = 3)), y3 = rnorm(6))
  gl <- analyse_family(d, c("y1", "y2", "y3"), "g", n_perm = 0)$global
  ex <- gl$CI_low > 0 | gl$CI_high < 0
  tot <- tot + sum(ex); nb <- nb + sum(ex & gl$P_adj >= 0.05)
}
cat("n=3+3, 3 respuestas: IC excluye 0 en", tot, "casos; de ellos P_adj >= 0.05 en", nb, "(", round(100*nb/tot, 1), "% )\n")

## (c) control positivo (celulosa) en el ejemplo BMP
cat("\n== (c) BMP de ejemplo, con y sin celulosa ==\n")
pk <- open_bt_package("Numora/ejemplos/biotracker-v1/bmp")
ap <- pk$applied
cat("estado:", pk$check$status, " referencia:", ap$manifest$design$reference_level, " pos:", unlist(ap$manifest$numora$positive_controls), "\n")
run1 <- function(dat) {
  st <- run_analysis(dat, ap$vars, analysis_options(reference_level = ap$manifest$design$reference_level, n_perm = 0))
  st$oneway
}
o1 <- run1(ap$data)
o2 <- run1(ap$data[ap$data$treatment != "Celulosa", ])
show <- function(o) {
  print(o$global[, c("Parameter", "k", "Test", "Statistic", "P_value", "P_adj", "Estimate", "CI_low", "CI_high")])
  if (!is.null(o$posthoc)) print(o$posthoc[, c("Parameter", "Contrast", "Estimate", "CI_low", "CI_high", "P_adjusted", "Method")])
}
cat("-- con celulosa --\n"); show(o1)
cat("-- sin celulosa --\n"); show(o2)
cat("\nqtukey(0.95,k,df)/sqrt(2) frente a qt(0.975,df):\n")
for (df in c(2.5, 4, 6, 10)) cat(sprintf("df=%4.1f  k=2 %.3f  k=3 %.3f  k=4 %.3f  (k=3/k=2 = %.3f, k=4/k=3 = %.3f)\n", df,
  qt(0.975, df), qtukey(0.95, 3, df)/sqrt(2), qtukey(0.95, 4, df)/sqrt(2),
  qtukey(0.95, 3, df)/sqrt(2)/qt(0.975, df), qtukey(0.95, 4, df)/qtukey(0.95, 3, df)))

## Varios: simulación HC3 como la app (con retroceso), cobertura de g de Hedges, HL con empates, unidades sin ID
suppressMessages({
  source("Numora/R/deps.R", encoding = "UTF-8")
  load_app_sources("Numora/R")
})
options(width = 160, digits = 5)

## 1. g de Hedges (IC multiplicado por J) a n = 3+3
cov_g <- function(n, delta, reps = 4000) {
  set.seed(5); hit <- hitnoJ <- 0; J <- 1 - 3/(4*(2*n - 2) - 1)
  for (r in 1:reps) { ci <- hedges_g_ci(rnorm(n), rnorm(n, delta))$ci
    hit <- hit + (ci[1] <= delta & ci[2] >= delta); hitnoJ <- hitnoJ + (ci[1]/J <= delta & ci[2]/J >= delta) }
  c(n = n, delta = delta, cov_g_Jci = hit/reps, cov_noJ = hitnoJ/reps)
}
cat("== cobertura IC de g de Hedges (IC x J) ==\n")
print(t(sapply(list(c(3, 1), c(3, 2), c(4, 2), c(10, 2)), function(s) cov_g(s[1], s[2]))))

## 2. HL exacto con empates: p < 0.05 y un límite del IC exactamente en 0
cat("\n== HL con empates: límite en 0 con p < 0.05 ==\n")
set.seed(9); found <- 0
for (r in 1:3000) {
  n1 <- sample(8:15, 1); x1 <- sample(0:4, n1, TRUE); x2 <- sample(0:4, n1, TRUE, prob = c(.05, .1, .2, .3, .35))
  a <- hodges_lehmann(x1, x2)
  if (is.finite(a$ci[1]) && a$p.value < 0.05 && (a$ci[1] == 0 || a$ci[2] == 0)) {
    found <- found + 1
    if (found <= 2) cat("n =", n1, "+", n1, " est =", a$estimate, " IC =", a$ci, " p =", a$p.value, " método =", a$method, "\n")
  }
}
cat("casos en 3000:", found, "\n")
x1 <- round(rnorm(200, 10, 2)); x2 <- round(rnorm(150, 10.6, 2)); set.seed(6)

## 3. filas sin ID: ¿se avisa?
cat("\n== filas sin ID ==\n")
d <- data.frame(id = c("A1", "A1", "A2", "A2", "A3", "", "B1", "B1", "B2", "B2", "B3", "B3"),
                g = rep(c("ctl", "trt"), each = 6), y = c(10, 10.2, 11, 11.1, 9.5, 9.6, 12, 12.3, 13, 12.8, 12.1, 12.2))
v <- list(responses = "y", group = "g", factor2 = NULL, id_col = "id", order_col = NULL, unit_class = "technical")
st <- run_analysis(d, v, analysis_options(n_perm = 0))
cat("N por grupo:", st$oneway$desc$n, "\n")
print(st$unit$structure[c("status", "n_ids", "n_missing_id")])
cat("avisos:\n"); for (i in st$issues) cat(" -", paste(head(unlist(i), 3), collapse = " | "), "\n")

## 4. serie temporal dentro de un ID: bloqueo
cat("\n== serie temporal por botella ==\n")
d2 <- data.frame(id = rep(c("A1", "A2", "A3", "B1", "B2", "B3"), each = 4), g = rep(c("ctl", "trt"), each = 12),
                 day = rep(1:4, 6), y = rnorm(24))
v2 <- list(responses = "y", group = "g", factor2 = NULL, id_col = "id", order_col = NULL, unit_class = "biological")
res <- tryCatch(run_analysis(d2, v2, analysis_options(n_perm = 0)), error = function(e) conditionMessage(e))
cat(if (is.character(res)) paste("BLOQUEO:", res) else "sin bloqueo", "\n")
v3 <- v2; v3$unit_class <- "rows_independent"
res <- tryCatch(run_analysis(d2, v3, analysis_options(n_perm = 0)), error = function(e) conditionMessage(e))
cat("rows_independent:", if (is.character(res)) paste("BLOQUEO:", res) else paste("sin bloqueo, N =", sum(res$oneway$desc$n)), "\n")

## 5. censurados declarados NA
cat("\n== censurados declarados NA ==\n")
d3 <- data.frame(g = rep(c("ctl", "trt"), each = 4), y = c("<0.5", "0.6", "0.9", "<0.5", "1.1", "1.4", "0.9", "1.3"))
v4 <- list(responses = "y", group = "g", factor2 = NULL, id_col = NULL, order_col = NULL, unit_class = NULL)
res <- tryCatch(run_analysis(d3, v4, analysis_options(n_perm = 0)), error = function(e) conditionMessage(e))
cat("por defecto:", if (is.character(res)) paste("BLOQUEO:", res) else "sin bloqueo", "\n")
v4$censored_na <- "y"
res <- run_analysis(d3, v4, analysis_options(n_perm = 0))
print(res$oneway$global[, c("Test", "N", "n_min", "Estimate", "CI_low", "CI_high", "P_value")])

## 6. dos factores: simulación que reproduce la app (HC3 y, si falla, clásico)
library(parallel)
scen <- list(
  list(id = "2x2 n=2",         a = 2, b = 2, n = rep(2, 4), sd = rep(1, 4), eff = 0),
  list(id = "2x2 n=3",         a = 2, b = 2, n = rep(3, 4), sd = rep(1, 4), eff = 0),
  list(id = "2x3 n=3",         a = 2, b = 3, n = rep(3, 6), sd = rep(1, 6), eff = 0),
  list(id = "2x2 n=5",         a = 2, b = 2, n = rep(5, 4), sd = rep(1, 4), eff = 0),
  list(id = "2x2 n=10",        a = 2, b = 2, n = rep(10, 4), sd = rep(1, 4), eff = 0),
  list(id = "2x2 desq homo",   a = 2, b = 2, n = c(2, 3, 4, 6), sd = rep(1, 4), eff = 0),
  list(id = "2x2 desq hetero", a = 2, b = 2, n = c(2, 3, 4, 6), sd = c(3, 1, 1, 1), eff = 0),
  list(id = "2x2 desq hetero inv", a = 2, b = 2, n = c(2, 3, 4, 6), sd = c(1, 1, 1, 3), eff = 0),
  list(id = "2x2 n=3 hetero",  a = 2, b = 2, n = rep(3, 4), sd = c(3, 1, 1, 1), eff = 0),
  list(id = "2x2 n=3 POT",     a = 2, b = 2, n = rep(3, 4), sd = rep(1, 4), eff = 1.5),
  list(id = "2x3 n=3 POT",     a = 2, b = 3, n = rep(3, 6), sd = rep(1, 6), eff = 1.5),
  list(id = "2x2 n=5 POT",     a = 2, b = 2, n = rep(5, 4), sd = rep(1, 4), eff = 1.2)
)
run_scen <- function(s, reps = 2000) {
  suppressMessages(library(car))
  set.seed(1)
  g <- expand.grid(A = paste0("a", 1:s$a), B = paste0("b", 1:s$b))
  A <- factor(rep(g$A, s$n)); B <- factor(rep(g$B, s$n))
  mu <- rep(0, nrow(g))
  if (s$eff > 0) { mu <- ifelse(g$A == "a2", s$eff, 0); mu[nrow(g)] <- mu[nrow(g)] + s$eff }
  rej <- matrix(0, 2, 3, dimnames = list(c("clasico", "app(HC3)"), c("A", "B", "A:B"))); fb <- 0
  for (r in seq_len(reps)) {
    y <- rnorm(sum(s$n), rep(mu, s$n), rep(s$sd, s$n))
    fit <- lm(y ~ A * B)
    cl <- car::Anova(fit, type = "II")
    hc <- tryCatch(suppressMessages(suppressWarnings(car::Anova(fit, type = "II", white.adjust = "hc3"))), error = function(e) NULL)
    if (is.null(hc) || any(!is.finite(hc[["F"]][-nrow(hc)]))) { hc <- cl; names(hc)[names(hc) == "F value"] <- "F"; fb <- fb + 1 }
    rej[1, ] <- rej[1, ] + (cl[c("A", "B", "A:B"), "Pr(>F)"] < 0.05)
    rej[2, ] <- rej[2, ] + (hc[c("A", "B", "A:B"), "Pr(>F)"] < 0.05)
  }
  list(id = s$id, rate = rej / reps, fallback = fb / reps)
}
cl <- makeCluster(12)
res <- parLapply(cl, scen, run_scen)
stopCluster(cl)
cat("\n== dos factores: tasa de rechazo (alfa 0.05, 2000 réplicas; H0 salvo POT) ==\n")
for (r in res) { cat("--", r$id, "-- retroceso al clásico:", r$fallback, "\n"); print(round(r$rate, 3)) }

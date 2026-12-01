## Tanda 2b (N19): calibración del ANCOVA de Numora (ancova_analysis(), tal
## cual la llama la app). Datos normales, tres grupos, una covariable con
## pendiente 1 y SIN efecto del grupo. Mide:
##   * error de tipo I de la F de tipo II del grupo (la de la app) y, al lado,
##     la misma F con errores HC3 (car::Anova(white.adjust = "hc3"));
##   * error de familia de las comparaciones por pares (Holm) y cobertura
##     simultánea de sus intervalos (nivel de Bonferroni);
##   * error de tipo I de la prueba de pendientes paralelas;
##   * potencia del grupo con un efecto de 1 DE en un grupo (escenarios "pot").
##
## Uso, desde la raíz del worktree o del repositorio:
##   Rscript Developer/Numora/tests/simulation/tanda2b/sim_ancova.R
## Salida: sim_ancova_out.txt (en esta carpeta).

suppressMessages(library(parallel))
REPS <- 4000
here <- "Developer/Numora/tests/simulation/tanda2b"

scen <- list(
  list(id = "n4 iguales", n = c(4, 4, 4), sd = c(1, 1, 1), shift = 0),
  list(id = "n6 iguales", n = c(6, 6, 6), sd = c(1, 1, 1), shift = 0),
  list(id = "n10 iguales", n = c(10, 10, 10), sd = c(1, 1, 1), shift = 0),
  list(id = "n6 covariable desequilibrada (1 DE)", n = c(6, 6, 6), sd = c(1, 1, 1), shift = 1),
  list(id = "n4-6-10 iguales", n = c(4, 6, 10), sd = c(1, 1, 1), shift = 0),
  list(id = "n6 DE3 en un grupo", n = c(6, 6, 6), sd = c(1, 1, 3), shift = 0),
  list(id = "n4-6-10 DE3 en el de 4", n = c(4, 6, 10), sd = c(3, 1, 1), shift = 0),
  list(id = "n4-6-10 DE3 en el de 10", n = c(4, 6, 10), sd = c(1, 1, 3), shift = 0),
  list(id = "n6 dos covariables", n = c(6, 6, 6), sd = c(1, 1, 1), shift = 0, k = 2),
  list(id = "n6 dos factores 3x2", n = c(6, 6, 6), sd = c(1, 1, 1), shift = 0, f2 = TRUE),
  list(id = "pot n6 efecto 1 DE", n = c(6, 6, 6), sd = c(1, 1, 1), shift = 0, eff = 1),
  list(id = "pot n10 efecto 1 DE", n = c(10, 10, 10), sd = c(1, 1, 1), shift = 0, eff = 1)
)

one_scen <- function(s, reps, seed) {
  set.seed(seed)
  g <- rep(c("C", "T1", "T2"), s$n)
  k <- s$k %||% 1
  mu <- if (!is.null(s$eff)) ifelse(g == "T2", s$eff, 0) else rep(0, length(g))
  out <- c(F = 0, F_hc3 = 0, fwer = 0, cover = 0, par = 0, n = 0)
  for (r in seq_len(reps)) {
    d <- data.frame(g = g)
    shift <- ifelse(g == "T2", s$shift, 0)
    covs <- character(0)
    lin <- 0
    for (j in seq_len(k)) {
      nm <- paste0("x", j)
      d[[nm]] <- stats::rnorm(length(g), shift, 1)
      lin <- lin + d[[nm]]
      covs <- c(covs, nm)
    }
    if (isTRUE(s$f2)) d$f2 <- rep(c("a", "b"), length.out = length(g))
    d$y <- mu + lin + stats::rnorm(length(g), 0, rep(s$sd, s$n))
    a <- ancova_analysis(d, "y", "g", covs, factor2 = if (isTRUE(s$f2)) "f2")
    if (!identical(a$results$y$status, "ok")) next
    t <- a$terms
    out["F"] <- out["F"] + (t$P_value[t$Term_key == "main1"] < 0.05)
    fit <- a$results$y$fit
    hc <- tryCatch(car::Anova(fit, type = "II", white.adjust = "hc3"),
                   error = function(e) NULL)
    if (!is.null(hc)) out["F_hc3"] <- out["F_hc3"] + (hc[1, "Pr(>F)"] < 0.05)
    ct <- a$contrasts
    out["fwer"] <- out["fwer"] + any(ct$P_adj < 0.05)
    true <- c(0, 0, 0)
    if (!is.null(s$eff)) true <- c(0, s$eff, s$eff)  # T1-C, T2-C, T2-T1
    out["cover"] <- out["cover"] + all(ct$CI_low <= true & ct$CI_high >= true)
    out["par"] <- out["par"] + isTRUE(a$parallel$P_value < 0.05)
    out["n"] <- out["n"] + 1
  }
  out
}
`%||%` <- function(a, b) if (is.null(a)) b else a

tasks <- list()
for (i in seq_along(scen)) for (ch in 1:8) tasks[[length(tasks) + 1]] <- c(i, ch)
cl <- makeCluster(min(24, detectCores()))
invisible(clusterEvalQ(cl, {
  source("Numora/R/deps.R", encoding = "UTF-8")
  load_app_sources("Numora/R")
}))
clusterExport(cl, c("scen", "one_scen", "REPS", "%||%"))
t0 <- Sys.time()
res <- parLapply(cl, tasks, function(tk) one_scen(scen[[tk[1]]], REPS / 8, 1000 * tk[1] + tk[2]))
stopCluster(cl)

agg <- lapply(seq_along(scen), function(i) Reduce(`+`, res[vapply(tasks, `[`, 0, 1) == i]))
lines <- c("Tanda 2b - ANCOVA (ancova_analysis), datos normales, alfa = 0,05",
           sprintf("%d réplicas por escenario; de 0,043 a 0,057 es compatible con 0,05.", REPS),
           "F: F de tipo II del grupo (la de la app); F_hc3: la misma con HC3;",
           "FWER: alguna comparación por pares con p de Holm < 0,05 (sin efecto) o",
           "potencia de alguna (escenarios pot); cobertura: todos los IC de la familia",
           "contienen la diferencia verdadera (nivel de Bonferroni, >= 0,95 esperado);",
           "paralelas: rechazo de la prueba de pendientes paralelas (son paralelas).", "",
           sprintf("%-38s %6s %6s %6s %8s %9s", "Escenario", "F", "F_hc3", "FWER", "cobert.", "paralelas"))
for (i in seq_along(scen)) {
  a <- agg[[i]]; n <- a["n"]
  lines <- c(lines, sprintf("%-38s %6.3f %6.3f %6.3f %8.3f %9.3f", scen[[i]]$id,
                            a["F"] / n, a["F_hc3"] / n, a["fwer"] / n, a["cover"] / n, a["par"] / n))
}
lines <- c(lines, "", sprintf("Tiempo: %.1f min", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
writeLines(lines, file.path(here, "sim_ancova_out.txt"), useBytes = TRUE)
cat(lines, sep = "\n")

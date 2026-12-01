## N2 (pendientes de Numora): pruebas de dos factores candidatas a sustituir el
## tipo II con HC3. Mide el error de tipo I (sin ningún efecto) y la potencia
## en los diseños de la evaluación del 28-09, con 4000 réplicas por escenario.
##
## Candidatas (todas sobre las medias de celda; sin código de Numora):
##   clasica  : F clásica de tipo II (car::Anova), supone varianzas iguales
##   hc3_II   : tipo II con HC3 (car), lo que hacía Numora hasta la 2.3.0
##   hc3_III  : tipo III con contrastes de suma cero y HC3 (car)
##   wj       : Welch-James (Johansen, 1980; Keselman, Wilcox y Lix, 2003)
##   ats      : estadístico de tipo ANOVA con la aproximación de Box
##              (Brunner, Dette y Munk, 1997; Brown-Forsythe modificado)
##
## Uso, desde la raíz del repositorio:
##   Rscript Developer/Numora/tests/simulation/n2/n2_candidatas.R
## Salida: n2_candidatas_out.txt (en esta carpeta).

suppressMessages(library(parallel))

REPS <- 4000

scen <- list(
  ## sin efecto, varianzas iguales
  list(id = "2x2 n=2",               a = 2, b = 2, n = rep(2, 4),  sd = rep(1, 4)),
  list(id = "2x2 n=3",               a = 2, b = 2, n = rep(3, 4),  sd = rep(1, 4)),
  list(id = "2x2 n=5",               a = 2, b = 2, n = rep(5, 4),  sd = rep(1, 4)),
  list(id = "2x2 n=10",              a = 2, b = 2, n = rep(10, 4), sd = rep(1, 4)),
  list(id = "2x2 n=2,3,4,6",         a = 2, b = 2, n = c(2, 3, 4, 6), sd = rep(1, 4)),
  list(id = "2x3 n=3",               a = 2, b = 3, n = rep(3, 6),  sd = rep(1, 6)),
  list(id = "2x3 n=4",               a = 2, b = 3, n = rep(4, 6),  sd = rep(1, 6)),
  list(id = "3x3 n=3",               a = 3, b = 3, n = rep(3, 9),  sd = rep(1, 9)),
  list(id = "3x3 n=5",               a = 3, b = 3, n = rep(5, 9),  sd = rep(1, 9)),
  ## sin efecto, una celda con el triple de DE
  list(id = "2x2 n=2 DE3",           a = 2, b = 2, n = rep(2, 4),  sd = c(3, 1, 1, 1)),
  list(id = "2x2 n=3 DE3",           a = 2, b = 2, n = rep(3, 4),  sd = c(3, 1, 1, 1)),
  list(id = "2x2 n=2,3,4,6 DE3 en 2", a = 2, b = 2, n = c(2, 3, 4, 6), sd = c(3, 1, 1, 1)),
  list(id = "2x2 n=2,3,4,6 DE3 en 6", a = 2, b = 2, n = c(2, 3, 4, 6), sd = c(1, 1, 1, 3)),
  list(id = "2x3 n=3 DE3",           a = 2, b = 3, n = rep(3, 6),  sd = c(3, rep(1, 5))),
  list(id = "3x3 n=3 DE3",           a = 3, b = 3, n = rep(3, 9),  sd = c(3, rep(1, 8))),
  list(id = "2x2 n=6 DE3",           a = 2, b = 2, n = rep(6, 4),  sd = c(3, 1, 1, 1)),
  ## celdas de 2 (punto 4 de N2)
  list(id = "2x3 n=2",               a = 2, b = 3, n = rep(2, 6),  sd = rep(1, 6)),
  list(id = "3x3 n=2",               a = 3, b = 3, n = rep(2, 9),  sd = rep(1, 9)),
  list(id = "2x2 n=2,2,3,3",         a = 2, b = 2, n = c(2, 2, 3, 3), sd = rep(1, 4)),
  list(id = "2x3 n=2 DE3",           a = 2, b = 3, n = rep(2, 6),  sd = c(3, rep(1, 5))),
  list(id = "POT 2x3 n=2 (1,5)",     a = 2, b = 3, n = rep(2, 6),  sd = rep(1, 6), eff = 1.5),
  ## potencia: efecto de A (a2) más una interacción en la última celda
  list(id = "POT 2x2 n=2 (1,5)",     a = 2, b = 2, n = rep(2, 4),  sd = rep(1, 4), eff = 1.5),
  list(id = "POT 2x2 n=3 (1,5)",     a = 2, b = 2, n = rep(3, 4),  sd = rep(1, 4), eff = 1.5),
  list(id = "POT 2x3 n=3 (1,5)",     a = 2, b = 3, n = rep(3, 6),  sd = rep(1, 6), eff = 1.5),
  list(id = "POT 2x2 n=5 (1,2)",     a = 2, b = 2, n = rep(5, 4),  sd = rep(1, 4), eff = 1.2),
  list(id = "POT 3x3 n=3 (1,5)",     a = 3, b = 3, n = rep(3, 9),  sd = rep(1, 9), eff = 1.5),
  ## potencia de la interacción sola (efecto cruzado, sin efectos principales)
  list(id = "POT-AB 2x2 n=3 (2)",    a = 2, b = 2, n = rep(3, 4),  sd = rep(1, 4), cross = 2),
  list(id = "POT-AB 2x3 n=3 (2)",    a = 2, b = 3, n = rep(3, 6),  sd = rep(1, 6), cross = 2)
)

## ---- las pruebas, sobre medias (m), varianzas (v) y tamaños (n) de celda,
## ---- con las celdas en el orden de expand.grid(A, B): A varía más deprisa
hyp_mats <- function(a, b) {
  ca <- cbind(diag(a - 1), -1); cb <- cbind(diag(b - 1), -1)
  list(A = kronecker(matrix(1, 1, b), ca), B = kronecker(cb, matrix(1, 1, a)),
       AB = kronecker(cb, ca))
}

welch_james <- function(m, v, n, C) {
  S <- as.numeric(v) / n; m <- as.numeric(m)
  r <- nrow(C)
  CSC <- C %*% (S * t(C))
  est <- C %*% m
  stat <- drop(crossprod(est, solve(CSC, est)))
  M <- (S * t(C)) %*% solve(CSC, C)
  A <- sum(diag(M)^2 / (n - 1))
  cc <- r + 2 * A - 6 * A / (r + 2)
  df2 <- r * (r + 2) / (3 * A)
  stats::pf(stat / cc, r, df2, lower.tail = FALSE)
}

ats_box <- function(m, v, n, C) {
  S <- as.numeric(v) / n; m <- as.numeric(m)
  Tm <- t(C) %*% solve(C %*% t(C), C)
  TS <- Tm * rep(S, each = nrow(Tm))          # T %*% diag(S)
  tr1 <- sum(diag(TS))
  stat <- drop(crossprod(m, Tm %*% m)) / tr1
  f <- tr1^2 / sum(TS * t(TS))
  f0 <- tr1^2 / sum(diag(Tm)^2 * S^2 / (n - 1))
  stats::pf(stat, f, f0, lower.tail = FALSE)
}

run_scen <- function(s, reps, seed) {
  suppressMessages(library(car))
  set.seed(seed)
  g <- expand.grid(A = paste0("a", 1:s$a), B = paste0("b", 1:s$b))
  A <- factor(rep(g$A, s$n)); B <- factor(rep(g$B, s$n))
  cell <- factor(rep(seq_len(nrow(g)), s$n))
  mu <- rep(0, nrow(g))
  if (!is.null(s$eff)) {
    mu <- ifelse(g$A == "a2", s$eff, 0); mu[nrow(g)] <- mu[nrow(g)] + s$eff
  }
  if (!is.null(s$cross)) {
    # a1b1 y a2b2 suben, a2b1 y a1b2 bajan: interacción pura en la tabla 2x2
    # de la esquina; el resto de celdas a 0 (con 3 niveles la marginal no es
    # exactamente 0, pero casi)
    mu <- rep(0, nrow(g))
    k <- function(i, j) which(g$A == paste0("a", i) & g$B == paste0("b", j))
    mu[k(1, 1)] <- s$cross / 2; mu[k(2, 2)] <- s$cross / 2
    mu[k(2, 1)] <- -s$cross / 2; mu[k(1, 2)] <- -s$cross / 2
  }
  H <- hyp_mats(s$a, s$b)
  meth <- c("clasica", "hc3_II", "hc3_III", "wj", "ats")
  rej <- matrix(0, length(meth), 3, dimnames = list(meth, c("A", "B", "A:B")))
  nas <- setNames(numeric(length(meth)), meth)
  old <- options(contrasts = c("contr.sum", "contr.poly"))
  on.exit(options(old))
  for (r in seq_len(reps)) {
    y <- stats::rnorm(sum(s$n), rep(mu, s$n), rep(s$sd, s$n))
    m <- as.numeric(tapply(y, cell, mean)); v <- as.numeric(tapply(y, cell, var))
    fit <- stats::lm(y ~ A * B)
    p <- matrix(NA_real_, length(meth), 3, dimnames = dimnames(rej))
    p["clasica", ] <- car::Anova(fit, type = "II")[c("A", "B", "A:B"), "Pr(>F)"]
    h2 <- tryCatch(suppressMessages(suppressWarnings(
      car::Anova(fit, type = "II", white.adjust = "hc3"))), error = function(e) NULL)
    if (!is.null(h2)) p["hc3_II", ] <- h2[c("A", "B", "A:B"), "Pr(>F)"]
    h3 <- tryCatch(suppressMessages(suppressWarnings(
      car::Anova(fit, type = "III", white.adjust = "hc3"))), error = function(e) NULL)
    if (!is.null(h3)) p["hc3_III", ] <- h3[c("A", "B", "A:B"), "Pr(>F)"]
    p["wj", ] <- vapply(H, function(C) welch_james(m, v, s$n, C), numeric(1))
    p["ats", ] <- vapply(H, function(C) ats_box(m, v, s$n, C), numeric(1))
    bad <- !is.finite(p)
    nas <- nas + rowSums(bad) / 3
    p[bad] <- 1
    rej <- rej + (p < 0.05)
  }
  list(rej = rej, nas = nas)
}

tasks <- list()
for (i in seq_along(scen)) for (ch in 1:4) {
  tasks[[length(tasks) + 1]] <- list(i = i, ch = ch)
}
cl <- makeCluster(24)
clusterExport(cl, c("scen", "hyp_mats", "welch_james", "ats_box", "run_scen", "REPS"))
t0 <- Sys.time()
res <- parLapply(cl, tasks, function(t) {
  run_scen(scen[[t$i]], REPS / 4, 20260929 + 100 * t$i + t$ch)
})
stopCluster(cl)

out <- file.path("Developer/Numora/tests/simulation/n2", "n2_candidatas_out.txt")
sink(out, split = TRUE)
cat("N2: tasa de rechazo con alfa = 0,05,", REPS, "réplicas por escenario\n")
cat("(sin efecto: error de tipo I, de 0,043 a 0,057 es compatible con 0,05;",
    "POT: potencia)\n\n")
for (i in seq_along(scen)) {
  k <- which(vapply(tasks, `[[`, numeric(1), "i") == i)
  rej <- Reduce(`+`, lapply(res[k], `[[`, "rej")) / REPS
  nas <- Reduce(`+`, lapply(res[k], `[[`, "nas"))
  cat("--", scen[[i]]$id, "--\n")
  print(round(rej, 3))
  if (any(nas > 0)) cat("   no calculable (cuenta como no rechazo):",
                        paste(names(nas)[nas > 0], nas[nas > 0], collapse = ", "), "\n")
}
cat("\nTiempo:", format(round(Sys.time() - t0, 1)), "\n")
sink()

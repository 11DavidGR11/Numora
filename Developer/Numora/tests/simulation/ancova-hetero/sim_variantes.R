## ---------------------------------------------------------------------------
## sim_variantes.R -- segunda ronda (05-10-2026): variantes del bootstrap
## salvaje para la prueba del grupo del ANCOVA en los escenarios difíciles de
## sim_candidatos_out.txt (el grupo pequeño, el más variable). Sobre los
## mismos datos:
##
##   HTZ     Hotelling T^2 aproximada con HC2 (lo mejor de la ronda 1)
##   WB3     bootstrap salvaje del Wald HC3, residuos restringidos tal cual
##           (el WB de la ronda 1)
##   WB3s    igual, con los residuos restringidos divididos por sqrt(1 - h)
##   WB2s    bootstrap salvaje del Wald HC2, residuos divididos por sqrt(1 - h)
##   WBH     bootstrap salvaje de la F de HTZ (HC2), residuos divididos por
##           sqrt(1 - h)
##   WB3m    WB3s con pesos de Mammen (1993) en vez de Rademacher
##
## Uso: Rscript Developer/Numora/tests/simulation/ancova-hetero/sim_variantes.R [réplicas] [núcleos]
## Por defecto 4000 réplicas, 6 núcleos, B = 399. Salida: sim_variantes_out.txt.
## ---------------------------------------------------------------------------

suppressMessages(library(parallel))
args <- commandArgs(trailingOnly = TRUE)
REPS <- if (length(args) >= 1) as.integer(args[1]) else 4000L
CORES <- if (length(args) >= 2) as.integer(args[2]) else 6L
CHUNKS <- 12L
B <- 399L
here <- "Developer/Numora/tests/simulation/ancova-hetero"

scen <- list(
  list(id = "n4 iguales", n = c(4, 4, 4), sd = c(1, 1, 1)),
  list(id = "n4-6-10 iguales", n = c(4, 6, 10), sd = c(1, 1, 1)),
  list(id = "n6 DE3 en un grupo", n = c(6, 6, 6), sd = c(1, 1, 3)),
  list(id = "n4-6-10 DE3 en el de 4", n = c(4, 6, 10), sd = c(3, 1, 1)),
  list(id = "n4-6-10 DE2 en el de 4", n = c(4, 6, 10), sd = c(2, 1, 1)),
  list(id = "n3-6-12 DE3 en el de 3", n = c(3, 6, 12), sd = c(3, 1, 1)),
  list(id = "n5-10-15 DE3 en el de 5", n = c(5, 10, 15), sd = c(3, 1, 1)),
  list(id = "n4-6-10 DE3 en el de 10", n = c(4, 6, 10), sd = c(1, 1, 3)),
  list(id = "n6 dos factores 3x2", n = c(6, 6, 6), sd = c(1, 1, 1), f2 = TRUE),
  list(id = "pot n6 efecto 1 DE", n = c(6, 6, 6), sd = c(1, 1, 1), eff = 1),
  list(id = "pot n4-6-10 efecto 1 DE", n = c(4, 6, 10), sd = c(1, 1, 1), eff = 1),
  list(id = "pot n4-6-10 DE3 en el de 4, efecto 1,5", n = c(4, 6, 10), sd = c(3, 1, 1), eff = 1.5)
)
`%||%` <- function(a, b) if (is.null(a)) b else a

## Bootstrap salvaje con el estadístico y los residuos de cada variante.
wild_variant <- function(p, L, Vw, stat = c("HC3", "HC2", "HTZ"), scale = TRUE) {
  stat <- match.arg(stat)
  L <- L[, names(p$beta), drop = FALSE]
  LXL <- L %*% p$XtXi %*% t(L)
  br <- p$beta - drop(p$XtXi %*% t(L) %*% solve(LXL, L %*% p$beta))
  yr <- drop(p$X %*% br); er <- p$y - yr
  if (scale) er <- er / sqrt(1 - p$h)
  Ys <- yr + er * Vw
  st <- function(y) {
    pp <- p; pp$y <- y
    pp$beta <- drop(p$XtXi %*% crossprod(p$X, y)); names(pp$beta) <- names(p$beta)
    pp$fitted <- drop(p$X %*% pp$beta); pp$e <- y - pp$fitted
    if (stat == "HTZ") return(lmr_htz_test(pp, L)$stat)
    b <- L %*% pp$beta
    V <- L %*% lmr_vcov(pp, stat) %*% t(L)
    drop(t(b) %*% solve(V, b))
  }
  W <- st(p$y)
  Ws <- apply(Ys, 2, st)
  (1 + sum(Ws >= W * (1 - 1e-10), na.rm = TRUE)) / (sum(is.finite(Ws)) + 1)
}

one_rep <- function(s) {
  g <- factor(rep(c("C", "T1", "T2"), s$n), levels = c("C", "T1", "T2"))
  N <- length(g)
  x <- stats::rnorm(N)
  mu <- if (!is.null(s$eff)) ifelse(g == "T2", s$eff, 0) else rep(0, N)
  y <- mu + x + stats::rnorm(N, 0, rep(s$sd, s$n))
  d <- data.frame(y = y, A = g, x1 = x)
  if (isTRUE(s$f2)) d$B <- factor(rep(c("a", "b"), length.out = N))
  op <- options(contrasts = c("contr.sum", "contr.poly")); on.exit(options(op))
  fit <- stats::lm(if (isTRUE(s$f2)) y ~ A * B + x1 else y ~ A + x1, d)
  X <- stats::model.matrix(fit)
  p <- lmr_fit(X, y)
  if (is.null(p)) return(NULL)
  L <- matrix(0, 2, ncol(X), dimnames = list(NULL, colnames(X)))
  L[1, "A1"] <- 1; L[2, "A2"] <- 1
  Vr <- matrix(sample(c(-1, 1), N * B, TRUE), N, B)
  gold <- (1 + sqrt(5)) / 2
  Vm <- matrix(ifelse(stats::runif(N * B) < gold / sqrt(5), -(gold - 1), gold), N, B)
  c(HTZ = isTRUE(lmr_htz_test(p, L)$p < 0.05),
    WB3 = wild_variant(p, L, Vr, "HC3", FALSE) < 0.05,
    WB3s = wild_variant(p, L, Vr, "HC3", TRUE) < 0.05,
    WB2s = wild_variant(p, L, Vr, "HC2", TRUE) < 0.05,
    WBH = wild_variant(p, L, Vr, "HTZ", TRUE) < 0.05,
    WB3m = wild_variant(p, L, Vm, "HC3", TRUE) < 0.05)
}

run_chunk <- function(i, ch, reps) {
  set.seed(20261005 + 1000 * i + ch)
  r <- lapply(seq_len(reps), function(j) one_rep(scen[[i]]))
  r <- do.call(rbind, r[!vapply(r, is.null, TRUE)])
  c(colSums(r, na.rm = TRUE), n = nrow(r))
}

tasks <- expand.grid(ch = seq_len(CHUNKS), i = seq_along(scen))
cl <- makeCluster(CORES)
invisible(clusterEvalQ(cl, {
  source("Numora/R/deps.R", encoding = "UTF-8")
  suppressMessages(load_app_sources("Numora/R"))
}))
clusterExport(cl, c("scen", "one_rep", "wild_variant", "run_chunk", "REPS", "CHUNKS", "B", "%||%", "tasks"))
t0 <- Sys.time()
res <- parLapplyLB(cl, seq_len(nrow(tasks)), function(t) run_chunk(tasks$i[t], tasks$ch[t], REPS / CHUNKS))
stopCluster(cl)

cols <- c("HTZ", "WB3", "WB3s", "WB2s", "WBH", "WB3m")
lines <- c("ANCOVA con varianzas distintas: variantes del bootstrap salvaje (sim_variantes.R)",
           sprintf("%d réplicas por escenario; B = %d; rechazo de la prueba del grupo a alfa = 0,05.", REPS, B), "",
           sprintf("%-40s %s", "Escenario", paste(sprintf("%7s", cols), collapse = "")))
for (i in seq_along(scen)) {
  a <- Reduce(`+`, res[tasks$i == i]); n <- a["n"]
  lines <- c(lines, sprintf("%-40s %s", scen[[i]]$id, paste(sprintf("%7.3f", a[cols] / n), collapse = "")))
}
lines <- c(lines, "", sprintf("Tiempo: %.1f min", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
writeLines(lines, file.path(here, "sim_variantes_out.txt"), useBytes = TRUE)
cat(lines, sep = "\n")

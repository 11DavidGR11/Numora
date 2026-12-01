## ---------------------------------------------------------------------------
## sim_candidatos.R -- ANCOVA con grupos de tamaño distinto y varianzas
## distintas (pendiente 4; cierre de Numora 2.0.0, 05-10-2026). Compara,
## sobre los mismos datos, los candidatos para la prueba del grupo, los pares
## y la prueba de pendientes paralelas:
##
##   Prueba del grupo (A; con dos factores, tipo III con contr.sum)
##     F2     F clásica de tipo II (car::Anova): lo que hacía Numora 1.2
##     F3     F clásica de tipo III (contr.sum)
##     HC3    Wald con HC3 / q frente a F(q, gl residuales)
##     HC4    Wald con HC4 / q frente a F(q, gl residuales)
##     WB     bootstrap salvaje (Rademacher, residuos del modelo restringido)
##            del Wald con HC3, B = 399
##     HTZ    Hotelling T^2 aproximada con HC2 (Pustejovsky y Tipton, 2018;
##            cada unidad, su propio conglomerado)
##     WJ     Welch-James: una recta por grupo, medias ajustadas a la media
##            de la covariable, independientes entre grupos; prueba de
##            Johansen con gl n_j - 1 - p (solo un factor)
##   Pares (Holm sobre los tres pares)
##     cl     t clásica con los gl residuales
##     hc3    HC3 con los gl residuales
##     bm     HC2 con los gl de Bell-McCaffrey
##     wbt    bootstrap salvaje t (residuos sin restringir, escalados con
##            1/sqrt(1-h)), B = 399
##   Pendientes paralelas: F clásica (Numora 1.2), bootstrap salvaje (WB) y HTZ.
##
## Uso, desde la raíz del repositorio (o del worktree):
##   Rscript Developer/Numora/tests/simulation/ancova-hetero/sim_candidatos.R [réplicas] [núcleos]
## Por defecto 4000 réplicas y 6 núcleos. Salida: sim_candidatos_out.txt.
## Semilla de cada trozo: 20261005 + 1000 * escenario + trozo.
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
  list(id = "n6 iguales", n = c(6, 6, 6), sd = c(1, 1, 1)),
  list(id = "n10 iguales", n = c(10, 10, 10), sd = c(1, 1, 1)),
  list(id = "n6 covariable desequilibrada", n = c(6, 6, 6), sd = c(1, 1, 1), shift = 1),
  list(id = "n4-6-10 iguales", n = c(4, 6, 10), sd = c(1, 1, 1)),
  list(id = "n6 DE3 en un grupo", n = c(6, 6, 6), sd = c(1, 1, 3)),
  list(id = "n4-6-10 DE3 en el de 4", n = c(4, 6, 10), sd = c(3, 1, 1)),
  list(id = "n4-6-10 DE2 en el de 4", n = c(4, 6, 10), sd = c(2, 1, 1)),
  list(id = "n4-6-10 DE3 en el de 10", n = c(4, 6, 10), sd = c(1, 1, 3)),
  list(id = "n3-6-12 DE3 en el de 3", n = c(3, 6, 12), sd = c(3, 1, 1)),
  list(id = "n5-10-15 DE3 en el de 5", n = c(5, 10, 15), sd = c(3, 1, 1)),
  list(id = "n6 dos covariables", n = c(6, 6, 6), sd = c(1, 1, 1), k = 2),
  list(id = "n6 dos factores 3x2", n = c(6, 6, 6), sd = c(1, 1, 1), f2 = TRUE),
  list(id = "n8-8-16 3x2 DE3 en el de 8", n = c(8, 8, 16), sd = c(3, 1, 1), f2 = TRUE),
  list(id = "pot n6 efecto 1 DE", n = c(6, 6, 6), sd = c(1, 1, 1), eff = 1),
  list(id = "pot n10 efecto 1 DE", n = c(10, 10, 10), sd = c(1, 1, 1), eff = 1),
  list(id = "pot n4-6-10 efecto 1 DE", n = c(4, 6, 10), sd = c(1, 1, 1), eff = 1),
  list(id = "pot n4-6-10 DE3 en el de 4, efecto 1,5", n = c(4, 6, 10), sd = c(3, 1, 1), eff = 1.5)
)
`%||%` <- function(a, b) if (is.null(a)) b else a

## Welch-James sobre medias ajustadas de rectas por grupo (un factor).
wj_ancova <- function(y, g, Xc) {
  lv <- levels(g); xbar <- colMeans(Xc)
  m <- v <- f <- numeric(length(lv))
  for (j in seq_along(lv)) {
    i <- g == lv[j]
    Xj <- cbind(1, sweep(Xc[i, , drop = FALSE], 2, xbar))
    if (nrow(Xj) <= ncol(Xj)) return(NA_real_)
    fj <- stats::lm.fit(Xj, y[i])
    dfj <- nrow(Xj) - ncol(Xj)
    s2 <- sum(fj$residuals^2) / dfj
    XtXi <- tryCatch(solve(crossprod(Xj)), error = function(e) NULL)
    if (is.null(XtXi)) return(NA_real_)
    m[j] <- fj$coefficients[1]; v[j] <- s2 * XtXi[1, 1]; f[j] <- dfj
  }
  C <- cbind(diag(length(lv) - 1), -1)
  S <- v
  CSC <- C %*% (S * t(C)); inv <- solve(CSC)
  est <- C %*% m; stat <- drop(crossprod(est, inv %*% est))
  M <- (S * t(C)) %*% inv %*% C
  A <- sum(diag(M)^2 / f); r <- nrow(C)
  cc <- r + 2 * A - 6 * A / (r + 2); df2 <- r * (r + 2) / (3 * A)
  stats::pf(stat / cc, r, df2, lower.tail = FALSE)
}

one_rep <- function(s) {
  g <- factor(rep(c("C", "T1", "T2"), s$n), levels = c("C", "T1", "T2"))
  N <- length(g); k <- s$k %||% 1
  shift <- ifelse(g == "T2", s$shift %||% 0, 0)
  Xc <- sapply(seq_len(k), function(j) stats::rnorm(N, shift, 1))
  Xc <- matrix(Xc, N, k); colnames(Xc) <- paste0("x", seq_len(k))
  mu <- if (!is.null(s$eff)) ifelse(g == "T2", s$eff, 0) else rep(0, N)
  y <- mu + rowSums(Xc) + stats::rnorm(N, 0, rep(s$sd, s$n))
  d <- data.frame(y = y, A = g, Xc)
  if (isTRUE(s$f2)) d$B <- factor(rep(c("a", "b"), length.out = N))
  op <- options(contrasts = c("contr.sum", "contr.poly")); on.exit(options(op))
  rhs <- paste(c(if (isTRUE(s$f2)) "A * B" else "A", colnames(Xc)), collapse = " + ")
  fit <- stats::lm(stats::as.formula(paste("y ~", rhs)), d)
  X <- stats::model.matrix(fit)
  p <- lmr_fit(X, y)
  if (is.null(p)) return(NULL)
  out <- c()
  # --- omnibus A
  a2 <- car::Anova(fit, type = "II")
  out["F2"] <- a2["A", "Pr(>F)"] < 0.05
  L <- matrix(0, 2, ncol(X), dimnames = list(NULL, colnames(X)))
  L[1, "A1"] <- 1; L[2, "A2"] <- 1
  b <- L %*% p$beta
  s2 <- sum(p$e^2) / p$df
  wald <- function(V) drop(t(b) %*% solve(L %*% V %*% t(L), b)) / 2
  out["F3"] <- stats::pf(wald(s2 * p$XtXi), 2, p$df, lower.tail = FALSE) < 0.05
  out["HC3"] <- stats::pf(wald(lmr_vcov(p, "HC3")), 2, p$df, lower.tail = FALSE) < 0.05
  out["HC4"] <- stats::pf(wald(lmr_vcov(p, "HC4")), 2, p$df, lower.tail = FALSE) < 0.05
  out["WB"] <- lmr_wild_wald(p, L, B = B, seed = sample.int(1e8, 1))$p < 0.05
  out["HTZ"] <- isTRUE(lmr_htz_test(p, L)$p < 0.05)
  out["WJ"] <- if (isTRUE(s$f2)) NA else isTRUE(wj_ancova(y, g, Xc) < 0.05)
  # --- pairs (marginal means of A; with B, averaged over B)
  key <- c("T1 - C", "T2 - C", "T2 - T1")
  Cm <- matrix(0, 3, ncol(X), dimnames = list(key, colnames(X)))
  # contr.sum: effect of C = A1, T1 = A2, T2 = -A1 - A2
  eff <- rbind(C = c(1, 0), T1 = c(0, 1), T2 = c(-1, -1))
  Cm[1, c("A1", "A2")] <- eff["T1", ] - eff["C", ]
  Cm[2, c("A1", "A2")] <- eff["T2", ] - eff["C", ]
  Cm[3, c("A1", "A2")] <- eff["T2", ] - eff["T1", ]
  truth <- if (!is.null(s$eff)) c(0, s$eff, s$eff) else c(0, 0, 0)
  est <- drop(Cm %*% p$beta)
  pair_res <- function(se, df, pv = NULL, qfun = NULL) {
    pv <- pv %||% (2 * stats::pt(-abs(est / se), df))
    padj <- stats::p.adjust(pv, "holm")
    q <- if (is.null(qfun)) stats::qt(1 - 0.05 / 6, df) else qfun
    c(fwer = any(padj < 0.05), cover = all(abs(est - truth) <= q * se),
      any = any(padj < 0.05))
  }
  se_cl <- sqrt(rowSums((Cm %*% (s2 * p$XtXi)) * Cm))
  se_h3 <- sqrt(rowSums((Cm %*% lmr_vcov(p, "HC3")) * Cm))
  bm <- lmr_contrasts_bm(p, Cm)
  r_cl <- pair_res(se_cl, p$df); r_h3 <- pair_res(se_h3, p$df)
  r_bm <- pair_res(bm$SE, bm$df)
  # wild bootstrap-t, unrestricted
  V <- matrix(sample(c(-1, 1), p$n * B, TRUE), p$n, B)
  Ys <- p$fitted + (p$e / sqrt(1 - p$h)) * V
  Bs <- p$XtXi %*% crossprod(p$X, Ys)
  Es <- Ys - p$X %*% Bs
  sc <- lmr_hc_scale(p$h, p$n, p$k, "HC3")
  G <- Cm %*% p$XtXi %*% t(p$X)
  ses <- sqrt((G^2) %*% (Es^2 * sc))
  ts <- (Cm %*% Bs - est) / ses
  t_obs <- est / se_h3
  pv_w <- vapply(1:3, function(i) (1 + sum(abs(ts[i, ]) >= abs(t_obs[i]))) / (B + 1), 0)
  qmax <- vapply(1:3, function(i) stats::quantile(abs(ts[i, ]), 1 - 0.05 / 3), 0)
  r_wb <- pair_res(se_h3, p$df, pv = pv_w, qfun = qmax)
  out[paste0(c("fwer_", "cov_"), "cl")] <- r_cl[1:2]
  out[paste0(c("fwer_", "cov_"), "hc3")] <- r_h3[1:2]
  out[paste0(c("fwer_", "cov_"), "bm")] <- r_bm[1:2]
  out[paste0(c("fwer_", "cov_"), "wbt")] <- r_wb[1:2]
  # --- parallel slopes
  if (!isTRUE(s$f2)) {
    rhs_sep <- paste(c("A", colnames(Xc), paste0("A:", colnames(Xc))), collapse = " + ")
    fs <- stats::lm(stats::as.formula(paste("y ~", rhs_sep)), d)
    out["par_F"] <- stats::anova(fit, fs)[["Pr(>F)"]][2] < 0.05
    ps <- lmr_fit(stats::model.matrix(fs), y)
    if (!is.null(ps)) {
      Ls <- diag(length(ps$beta))[grepl("^A[0-9]+:", names(ps$beta)), , drop = FALSE]
      colnames(Ls) <- names(ps$beta)
      out["par_WB"] <- lmr_wild_wald(ps, Ls, B = B, seed = sample.int(1e8, 1))$p < 0.05
      out["par_HTZ"] <- isTRUE(lmr_htz_test(ps, Ls)$p < 0.05)
    } else out[c("par_WB", "par_HTZ")] <- NA
  } else out[c("par_F", "par_WB", "par_HTZ")] <- NA
  out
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
clusterExport(cl, c("scen", "one_rep", "wj_ancova", "run_chunk", "REPS", "CHUNKS", "B", "%||%", "tasks"))
t0 <- Sys.time()
res <- parLapplyLB(cl, seq_len(nrow(tasks)), function(t) run_chunk(tasks$i[t], tasks$ch[t], REPS / CHUNKS))
stopCluster(cl)

cols <- c("F2", "F3", "HC3", "HC4", "WB", "HTZ", "WJ", "fwer_cl", "fwer_hc3", "fwer_bm", "fwer_wbt",
          "cov_cl", "cov_hc3", "cov_bm", "cov_wbt", "par_F", "par_WB", "par_HTZ")
lines <- c("ANCOVA con varianzas distintas: candidatos (sim_candidatos.R), alfa = 0,05",
           sprintf("%d réplicas por escenario (de 0,043 a 0,057 es compatible con 0,05); B = %d.", REPS, B),
           "Prueba del grupo: F2 (Numora 1.2), F3, HC3, HC4, WB (bootstrap salvaje), HTZ (HC2 + T2 aprox.), WJ (Welch-James).",
           "Pares (Holm): error de familia (o potencia de algún par en «pot») y cobertura simultánea",
           "de Bonferroni: cl (clásica), hc3, bm (HC2 + Bell-McCaffrey), wbt (bootstrap salvaje t).",
           "Paralelas: rechazo de la prueba de pendientes paralelas (lo son): F clásica, WB y HTZ.", "",
           sprintf("%-38s %s", "Escenario", paste(sprintf("%7s", c(cols[1:7], "P:cl", "P:hc3", "P:bm", "P:wbt",
                                                               "C:cl", "C:hc3", "C:bm", "C:wbt", "par:F", "par:WB", "par:HTZ")), collapse = "")))
for (i in seq_along(scen)) {
  a <- Reduce(`+`, res[tasks$i == i]); n <- a["n"]
  v <- a[cols] / n
  if (isTRUE(scen[[i]]$f2)) v[c("WJ", "par_F", "par_WB", "par_HTZ")] <- NA
  lines <- c(lines, sprintf("%-38s %s", scen[[i]]$id,
                            paste(ifelse(is.na(v), "      -", sprintf("%7.3f", v)), collapse = "")))
}
lines <- c(lines, "", sprintf("Tiempo: %.1f min", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
writeLines(lines, file.path(here, "sim_candidatos_out.txt"), useBytes = TRUE)
cat(lines, sep = "\n")

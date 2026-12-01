## NA-14 (Numora 2.0.0): cada tratamiento frente al control, con un IC que
## coincida siempre con la decisión. (AUDITORIA_04-10-2026, decisión del
## 05-10-2026.)
##
## Control y m = k − 1 tratamientos (k = 3, 4, 5), n unidades por grupo
## (n = 3, 5, 8), datos normales. t de Welch por tratamiento. Métodos:
##   holm_bonf  lo de la 1.2.1: p de Holm (bilateral) e IC de Bonferroni
##              (1 − α/m); pueden no coincidir
##   bonf       p e IC de Bonferroni: coinciden, menos potencia
##   sb         Holm direccional sobre las 2m hipótesis unilaterales con los
##              intervalos compatibles de Strassburger y Bretz (2008): los
##              tratamientos no rechazados, IC de Bonferroni a 1 − 2α/(2m − r)
##              (r rechazadas); los rechazados, el lado decidido acotado en 0
##   dunnett    máximo de |t| de Welch con su distribución por bootstrap
##              paramétrico (varianzas observadas; 4000 remuestras): un solo
##              paso, IC simultáneos informativos (un solo valor crítico para todos)
##   dun_eq     lo mismo en forma equilibrada sobre el bootstrap: cada |t|
##              en la escala de su propia distribución bootstrap (su p*), el
##              mínimo de los p* da la familia (min-p de Westfall y Young), y el
##              IC de cada tratamiento usa el cuantil de sus propias |t*|
##   dun_w      equilibrado en la escala de la t de Welch: en cada réplica, el p
##              de Welch de cada tratamiento con sus propios gl; el mínimo de
##              esos p da la familia y el IC es el de Welch al nivel 1 − c
##              (lo que usa Numora 2.0.0: posthoc_welch_maxt())
##
## Escenarios (medias del control y de los tratamientos; DE 1 salvo HV):
##   H0    todos 0: P(algún tratamiento significativo) y cobertura simultánea
##   HV    todos 0, los tratamientos con DE 3: lo mismo
##   HV2   todos 0, tratamientos con DE 0,5; 3; 1; 2 (los m primeros): lo mismo
##   HET   todos los tratamientos con +1,5 y esas DE: proporción media detectada
##   ONE   un tratamiento con +2, el resto 0: potencia de ese tratamiento
##   ALL   todos los tratamientos con +1,5: proporción media detectada
##   STEP  tratamientos 0,75; 1,5; 2,25; 3 (los m primeros): proporción media
## En cada escenario: P(algún nulo significativo), discordancias (IC sin el 0 y
## p ≥ α, o al revés), cobertura simultánea del IC y anchura media relativa
## al IC de Bonferroni.
##
## Uso, desde la raíz del repositorio:
##   Rscript Developer/Numora/tests/simulation/na14/na14_sim.R [réplicas] [núcleos]
## (por defecto 2000 réplicas y 6 núcleos). Semilla por réplica:
## 20261005 + réplica. Salida: na14_sim_out.txt.

suppressMessages(library(parallel))
a <- commandArgs(trailingOnly = TRUE)
REPS  <- if (length(a) >= 1) as.integer(a[1]) else 2000L
CORES <- if (length(a) >= 2) as.integer(a[2]) else 6L
args <- commandArgs(trailingOnly = FALSE)
script <- sub("^--file=", "", args[grepl("^--file=", args)])
here <- if (length(script)) dirname(normalizePath(script)) else getwd()
root <- normalizePath(file.path(here, "..", "..", "..", "..", "..", "Numora"),
                      winslash = "/")
ALPHA <- 0.05
SCEN <- c("H0", "HV", "HV2", "HET", "ONE", "ALL", "STEP")
METHODS <- c("holm_bonf", "bonf", "sb", "dunnett", "dun_eq", "dun_w")

scen_mu <- function(id, m) {
  switch(id, H0 = rep(0, m), HV = rep(0, m), HV2 = rep(0, m), HET = rep(1.5, m),
         ONE = c(2, rep(0, m - 1)),
         ALL = rep(1.5, m), STEP = c(0.75, 1.5, 2.25, 3)[seq_len(m)])
}
scen_sd <- function(id, m) {
  switch(id, HV = c(1, rep(3, m)), HV2 = , HET = c(1, c(0.5, 3, 1, 2)[seq_len(m)]),
         rep(1, m + 1))
}

## Directional Holm with Strassburger-Bretz bounds (the app's function when it
## exists; this copy only to compare before it did).
sb_local <- function(est, se, df, alpha) {
  m <- length(est)
  p1 <- stats::pt(-abs(est / se), df)            # one-sided p of the observed side
  o <- order(p1)
  rej <- logical(m)
  for (j in seq_len(m)) {
    i <- o[j]
    if (p1[i] < alpha / (2 * m - j + 1)) rej[i] <- TRUE else break
  }
  r <- sum(rej)
  q <- stats::qt(1 - alpha / (2 * m - r), df)
  lo <- est - q * se; hi <- est + q * se
  lo[rej & est > 0] <- 0
  hi[rej & est < 0] <- 0
  list(rej = rej, lo = lo, hi = hi)
}

one_rep <- function(i, id, m, n) {
  set.seed(20261005 + i)
  mu <- c(0, scen_mu(id, m))
  sdv <- scen_sd(id, m)
  x <- lapply(seq_len(m + 1), function(j) stats::rnorm(n, mu[j], sdv[j]))
  xc <- x[[1]]
  est <- vapply(2:(m + 1), function(j) mean(x[[j]]) - mean(xc), 0)
  v <- vapply(x, stats::var, 0) / n
  se <- sqrt(v[-1] + v[1])
  df <- (v[-1] + v[1])^2 / (v[-1]^2 / (n - 1) + v[1]^2 / (n - 1))
  p <- 2 * stats::pt(-abs(est / se), df)
  theta <- mu[-1]
  qb <- stats::qt(1 - ALPHA / (2 * m), df)
  bl <- est - qb * se; bh <- est + qb * se
  # holm_bonf
  rh <- stats::p.adjust(p, "holm") < ALPHA
  # bonf
  rb <- pmin(1, m * p) < ALPHA
  # sb
  sb <- if (exists("holm_compatible_ci", mode = "function")) {
    h <- holm_compatible_ci(est, se, df, ALPHA)
    list(rej = h$reject, lo = h$lo, hi = h$hi)
  } else sb_local(est, se, df, ALPHA)
  # dunnett (parametric bootstrap of max |t|)
  B <- 4000
  sdo <- sqrt(v * n)
  # means and variances of normal samples: N(0, s^2 / n) and s^2 chi2 / (n - 1)
  mb <- sapply(seq_len(m + 1), function(j) stats::rnorm(B, 0, sdo[j] / sqrt(n)))
  vb <- sapply(seq_len(m + 1), function(j) sdo[j]^2 * stats::rchisq(B, n - 1) / (n - 1) / n)
  tb <- abs((mb[, -1, drop = FALSE] - mb[, 1]) / sqrt(vb[, -1, drop = FALSE] + vb[, 1]))
  mx <- apply(tb, 1, max)
  cd <- stats::quantile(mx, 1 - ALPHA, names = FALSE)
  rd <- abs(est / se) > cd
  dl <- est - cd * se; dh <- est + cd * se
  # dun_eq: balanced, the minimum of the bootstrap p* of each treatment
  pb <- apply(tb, 2, function(a) (B - rank(a, ties.method = "min") + 1) / B)
  # (rejected: liberal with unequal variances; the app uses dun_w below)
  mn <- sort(apply(matrix(pb, nrow = B), 1, min))
  r <- sum((1 + 0:B) / (B + 1) < ALPHA) - 1
  ce <- if (r < 0) 0 else mn[r + 1]
  i_star <- sum(seq_len(B) / (B + 1) < ce)
  qe <- apply(tb, 2, function(a) if (i_star > 0) sort(a, decreasing = TRUE)[i_star] else Inf)
  pe <- vapply(seq_len(m), function(j) (1 + sum(tb[, j] >= abs(est[j] / se[j]))) / (B + 1), 0)
  re <- (1 + findInterval(pe, mn)) / (B + 1) < ALPHA
  el <- est - qe * se; eh <- est + qe * se
  # dun_w: balanced on the scale of Welch's t of each replicate (its own df):
  # the minimum of the Welch p*
  vt <- vb[, -1, drop = FALSE]
  dfb <- (vt + vb[, 1])^2 / (vt^2 / (n - 1) + vb[, 1]^2 / (n - 1))
  tbs <- (mb[, -1, drop = FALSE] - mb[, 1]) / sqrt(vt + vb[, 1])
  mw <- sort(apply(2 * stats::pt(-abs(tbs), dfb), 1, min))
  cw <- if (r < 0) 0 else mw[r + 1]
  rw <- (1 + findInterval(p, mw)) / (B + 1) < ALPHA
  qw <- if (cw > 0) stats::qt(1 - cw / 2, df) else Inf
  wl <- est - qw * se; wh <- est + qw * se
  nul <- theta == 0
  res <- list(
    holm_bonf = c(rh, bl, bh), bonf = c(rb, bl, bh), sb = c(sb$rej, sb$lo, sb$hi),
    dunnett = c(rd, dl, dh), dun_eq = c(re, el, eh), dun_w = c(rw, wl, wh))
  out <- unlist(lapply(res, function(z) {
    rej <- as.logical(z[1:m]); lo <- z[m + 1:m]; hi <- z[2 * m + 1:m]
    excl <- lo > 0 | hi < 0 | (lo == 0 & hi > 0 & rej) | (hi == 0 & lo < 0 & rej)
    c(any_null = any(rej[nul]), power = if (any(!nul)) mean(rej[!nul]) else NA,
      discord = any(excl != rej),
      cover = all(theta >= lo & theta <= hi & !(rej & theta == 0)),
      width = mean(pmin(hi - lo, 1e6) / (bh - bl)),
      noninf = mean(rej & (lo == 0 | hi == 0)))
  }))
  out
}

cl <- makeCluster(CORES)
on.exit(stopCluster(cl), add = TRUE)
clusterExport(cl, c("root", "scen_mu", "scen_sd", "one_rep", "sb_local", "ALPHA"))
invisible(clusterEvalQ(cl, {
  f <- file.path(root, "R", "stats_control.R")
  e <- new.env()
  sys.source(f, envir = e, keep.source = FALSE)
  if (exists("holm_compatible_ci", envir = e)) holm_compatible_ci <- e$holm_compatible_ci
  NULL
}))

grid <- expand.grid(n = c(3L, 5L, 8L), m = 2:4, id = SCEN, stringsAsFactors = FALSE)
t0 <- Sys.time()
out <- NULL
for (r in seq_len(nrow(grid))) {
  gk <- grid[r, ]
  mm <- rowMeans(parSapply(cl, seq_len(REPS), one_rep, id = gk$id, m = gk$m, n = gk$n),
                 na.rm = TRUE)
  for (meth in METHODS) {
    g <- function(s) mm[[paste0(meth, ".", s)]]
    out <- rbind(out, data.frame(id = gk$id, m = gk$m, n = gk$n, method = meth,
      any_null = g("any_null"), power = g("power"), discord = g("discord"),
      cover = g("cover"), width = g("width"), noninf = g("noninf")))
  }
}
elapsed <- difftime(Sys.time(), t0, units = "mins")

fmt <- function(x) formatC(x, format = "f", digits = 3)
sink(file.path(here, "na14_sim_out.txt"))
cat("NA-14: cada tratamiento frente al control (t de Welch por par)\n")
cat("Réplicas por celda:", REPS, " núcleos:", CORES, " minutos:",
    round(as.numeric(elapsed), 1), "\n\n")
show <- function(id, col, title) {
  cat(title, "\n")
  s <- out[out$id == id, ]
  w <- reshape(s[, c("m", "n", "method", col)], idvar = c("m", "n"),
               timevar = "method", direction = "wide")
  names(w) <- sub(paste0("^", col, "[.]"), "", names(w))
  w <- w[order(w$m, w$n), ]
  for (cc in METHODS) w[[cc]] <- fmt(w[[cc]])
  print(w, row.names = FALSE)
  cat("\n")
}
for (id in c("H0", "HV", "HV2")) {
  show(id, "any_null", paste(id, ": P(algún tratamiento significativo)"))
  show(id, "cover", paste(id, ": cobertura simultánea de los IC"))
}
for (id in c("ONE", "ALL", "STEP", "HET")) {
  show(id, "power", paste(id, ": potencia (proporción de tratamientos con efecto detectados)"))
  show(id, "discord", paste(id, ": P(algún IC que no coincide con su decisión)"))
  show(id, "cover", paste(id, ": cobertura simultánea"))
  show(id, "width", paste(id, ": anchura media del IC / la de Bonferroni"))
  show(id, "noninf", paste(id, ": proporción de IC con un límite en 0 (rechazados)"))
}
show("ONE", "any_null", "ONE: P(algún nulo significativo)")
sink()
cat("Hecho en", round(as.numeric(elapsed), 1), "min\n")

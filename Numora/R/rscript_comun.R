## ---------------------------------------------------------------------------
## rscript_comun.R -- helpers of the reproducible R script shared by several
## designs (NC-14 of the audit of 04-10-2026). (UTF-8)
##
## The linear model with errors of different variance (stats_lm_robust.R):
## the HC2 and HC3 covariances, the Bell-McCaffrey degrees of freedom of a
## contrast, the HTZ test of Pustejovsky and Tipton (2018) and the wild
## bootstrap of a Wald test. The blocks (rscript_disenos.R) and the ANCOVA
## (rscript_t2b.R) call them. Written in Spanish, like every helper of the
## script; the same arithmetic as stats_lm_robust.R.
## ---------------------------------------------------------------------------

rscript_helper("mc_robusto", r"-{
## Mínimos cuadrados con errores de varianza distinta (Long y Ervin, 2000):
## las piezas del ajuste que necesita la inferencia robusta; NULL si la matriz
## del diseño no tiene rango completo o alguna unidad tiene palanca 1.
mc_robusto <- function(X, y) {
  X <- as.matrix(X)
  if (qr(X)$rank < ncol(X)) return(NULL)
  XtXi <- tryCatch(solve(crossprod(X)), error = function(e) NULL)
  if (is.null(XtXi)) return(NULL)
  dimnames(XtXi) <- list(colnames(X), colnames(X))
  beta <- drop(XtXi %*% crossprod(X, y)); names(beta) <- colnames(X)
  ajustado <- drop(X %*% beta)
  h <- rowSums((X %*% XtXi) * X)
  if (any(h > 1 - 1e-8)) return(NULL)
  list(X = X, y = y, XtXi = XtXi, beta = beta, e = y - ajustado, h = h,
       n = nrow(X), k = ncol(X), gl = nrow(X) - ncol(X))
}
## Peso de cada residuo al cuadrado: HC2 divide por 1 - h y HC3 por (1 - h)^2
## (MacKinnon y White, 1985).
peso_hc <- function(p, tipo) {
  switch(tipo, HC0 = rep(1, length(p$h)), HC2 = 1 / (1 - p$h), HC3 = 1 / (1 - p$h)^2)
}
## Covarianza de los coeficientes consistente con la heterocedasticidad.
cov_hc <- function(p, tipo = "HC2") {
  V <- p$XtXi %*% crossprod(p$X, p$X * (p$e^2 * peso_hc(p, tipo))) %*% p$XtXi
  dimnames(V) <- list(names(p$beta), names(p$beta))
  V
}
## Grados de libertad de Bell y McCaffrey (2002) de la varianza HC2 del
## contraste c' beta: tr(D M)^2 / tr(D M D M), con M = I - H y
## D = diag(a^2 / (1 - h)), a = X (X'X)^-1 c; nunca más que los residuales.
gl_bell_mccaffrey <- function(p, cvec) {
  if (p$n > 2000) return(p$gl)
  a <- drop(p$X %*% (p$XtXi %*% cvec))
  M <- diag(p$n) - p$X %*% p$XtXi %*% t(p$X)
  DM <- (a^2 / (1 - p$h)) * M
  den <- sum(DM * t(DM))
  if (!is.finite(den) || den <= 0) return(p$gl)
  min(p$gl, sum(diag(DM))^2 / den)
}
## Contrastes (una fila de C cada uno) con error HC2 y gl de Bell-McCaffrey.
contrastes_hc2 <- function(p, C) {
  C <- C[, names(p$beta), drop = FALSE]
  V <- cov_hc(p, "HC2")
  est <- drop(C %*% p$beta)
  ee <- sqrt(pmax(0, rowSums((C %*% V) * C)))
  gl <- vapply(seq_len(nrow(C)), function(i) gl_bell_mccaffrey(p, C[i, ]), numeric(1))
  data.frame(Estimate = est, SE = ee, df = gl, t = est / ee,
             P_value = 2 * pt(-abs(est / ee), gl), row.names = NULL)
}
}-")

rscript_helper("prueba_htz", r"-{
## Prueba de L beta = 0 con la covarianza HC2 y la T² de Hotelling aproximada
## de Pustejovsky y Tipton (2018), la prueba HTZ con cada unidad como su propio
## conglomerado: la varianza HC2 de L b, tipificada por su esperanza, se
## iguala a una Wishart de eta grados de libertad, y
## (eta - q + 1) / (eta q) W sigue una F(q, eta - q + 1).
prueba_htz <- function(p, L) {
  L <- L[, names(p$beta), drop = FALSE]
  q <- nrow(L)
  nada <- list(F = NA_real_, gl1 = q, gl2 = NA_real_, p = NA_real_)
  G <- L %*% p$XtXi %*% t(p$X)
  Om <- G %*% t(G)
  ev <- eigen(Om, symmetric = TRUE)
  if (any(ev$values <= 1e-12 * max(ev$values))) return(nada)
  Wh <- ev$vectors %*% (t(ev$vectors) / sqrt(ev$values))
  Gt <- Wh %*% G
  b <- drop(L %*% p$beta)
  V <- G %*% (t(G) * (p$e^2 / (1 - p$h)))
  W <- tryCatch(drop(t(b) %*% solve(V, b)), error = function(e) NA_real_)
  if (!is.finite(W)) return(nada)
  if (p$n > 2000) {
    eta <- p$gl
  } else {
    M <- diag(p$n) - p$X %*% p$XtXi %*% t(p$X)
    tot <- 0
    for (s in seq_len(q)) for (t in seq_len(q)) {
      CM <- (Gt[s, ] * Gt[t, ] / (1 - p$h)) * M
      tot <- tot + 2 * sum(CM * t(CM))
    }
    eta <- q * (q + 1) / tot
  }
  if (!is.finite(eta) || eta <= q - 1) return(nada)
  f <- (eta - q + 1) / (eta * q) * W
  list(F = f, gl1 = q, gl2 = eta - q + 1, p = pf(f, q, eta - q + 1, lower.tail = FALSE))
}
}-", needs = "mc_robusto")

rscript_helper("wald_salvaje", r"-{
## Bootstrap salvaje (Wu, 1986; Davidson y Flachaire, 2008) de la prueba de
## Wald HC3 de L beta = 0: los datos se rehacen desde el ajuste RESTRINGIDO a
## la hipótesis más sus residuos, cada uno con un signo al azar (Rademacher,
## con la semilla), así que cada unidad conserva su varianza; el p es la
## fracción de réplicas con un estadístico al menos como el observado.
wald_salvaje <- function(p, L, B = 1999, sem = 20261005, tipo = "HC3") {
  L <- L[, names(p$beta), drop = FALSE]
  q <- nrow(L)
  sc <- peso_hc(p, tipo)
  G <- L %*% p$XtXi %*% t(p$X)
  idx <- which(upper.tri(diag(q), diag = TRUE), arr.ind = TRUE)
  GG <- t(vapply(seq_len(nrow(idx)), function(i) G[idx[i, 1], ] * G[idx[i, 2], ],
                 numeric(p$n)))
  if (nrow(idx) == 1) GG <- matrix(GG, nrow = 1)
  cuadratica <- function(num, S) {
    if (q == 1) return(drop(num)^2 / drop(S))
    vapply(seq_len(ncol(num)), function(b) {
      m <- matrix(0, q, q)
      m[idx] <- S[, b]; m[idx[, 2:1, drop = FALSE]] <- S[, b]
      v <- tryCatch(solve(m, num[, b]), error = function(e) NULL)
      if (is.null(v)) NA_real_ else sum(num[, b] * v)
    }, numeric(1))
  }
  estad <- function(Y, E) cuadratica(G %*% Y, GG %*% (E^2 * sc))
  W <- estad(matrix(p$y), matrix(p$e))
  if (!is.finite(W)) return(list(F = NA_real_, gl1 = q, p = NA_real_, B = B))
  LXL <- L %*% p$XtXi %*% t(L)
  br <- p$beta - drop(p$XtXi %*% t(L) %*% solve(LXL, L %*% p$beta))
  yr <- drop(p$X %*% br); er <- p$y - yr
  set.seed(sem)
  signos <- matrix(sample(c(-1, 1), p$n * B, replace = TRUE), p$n, B)
  Ys <- yr + er * signos
  Es <- Ys - p$X %*% (p$XtXi %*% crossprod(p$X, Ys))
  Ws <- estad(Ys, Es)
  Ws <- Ws[is.finite(Ws)]
  list(F = W / q, gl1 = q, p = (1 + sum(Ws >= W * (1 - 1e-10))) / (length(Ws) + 1),
       B = length(Ws))
}
}-", needs = "mc_robusto")

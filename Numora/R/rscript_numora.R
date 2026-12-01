## ---------------------------------------------------------------------------
## rscript_numora.R -- the sections of the reproducible R script for the
## analyses of Numora 1.0.1: one factor, two factors, the same units under
## several conditions, and curves of several units over time. (UTF-8)
##
## Each section is registered with rscript_register() (rscript.R) and writes
## R code that repeats, with base R, stats, car and nlme, the arithmetic of
## stats_oneway.R, stats_posthoc.R, stats_robust.R, stats_control.R,
## stats_twoway.R, stats_paired.R and stats_curves.R. The helpers are written
## in Spanish, for the lab that will read them; the numbers they give are
## checked against the app by Developer/Numora/tests/testthat/test-guion-r.R,
## which runs the script in a separate R process.
##
## The helper code is kept in raw strings, r"-{ ... }-", so that it reads as
## the R it is.
## ---------------------------------------------------------------------------

## ---------------------------------------------------------------------------
## Helpers shared by the sections
## ---------------------------------------------------------------------------

rscript_helper("ajuste_familia", r"-{
## Ajuste de multiplicidad dentro de cada familia de hipótesis (primaria,
## secundaria, exploratoria): Holm en las confirmatorias y Benjamini-Hochberg
## en la exploratoria, salvo que se haya elegido otro. Una familia con un solo
## p no se ajusta. Cuenta también la prueba que se hizo sin dar p (un grupo
## sin variación): la familia mantiene su m.
ajuste_familia <- function(p, familia, metodos = metodos_ajuste,
                           probadas = !is.na(p)) {
  p_adj <- p
  metodo <- character(length(p))
  m <- integer(length(p))
  for (f in unique(familia)) {
    i <- which(familia == f)
    met <- if (f == "exploratory") metodos[["exploratory"]] else metodos[["confirmatory"]]
    ok <- i[!is.na(p[i])]
    m[i] <- sum(probadas[i] | !is.na(p[i]))
    metodo[i] <- if (m[i[1]] > 1) met else "none"
    if (length(ok) && m[i[1]] > 1 && met != "none") p_adj[ok] <- p.adjust(p[ok], method = met, n = m[i[1]])
  }
  list(p_adj = p_adj, metodo = metodo, m = m)
}
}-")

rscript_helper("nivel_ic_familia", r"-{
## Nivel del intervalo que acompaña a un p ajustado en su familia:
## Bonferroni (1 - alpha/m) con Holm o Bonferroni, y el nivel FCR de
## Benjamini y Yekutieli (1 - R alpha/m, R = respuestas seleccionadas) con BH.
## Sin ajuste (familia de uno, o "none"), el nivel sin ajustar.
nivel_ic_familia <- function(alpha, metodo, m, n_sel = 0) {
  if (!isTRUE(m > 1) || is.na(metodo) || metodo %in% c("none", "")) {
    return(list(conf = 1 - alpha, tipo = NA_character_))
  }
  if (identical(metodo, "BH")) {
    return(list(conf = 1 - max(1, n_sel) * alpha / m, tipo = "fcr"))
  }
  list(conf = 1 - alpha / m, tipo = "bonferroni")
}
}-")

rscript_helper("estadisticos_recortados", r"-{
## Media recortada al 20 % por cada cola y cuadrado de su error estándar
## (varianza winsorizada), como en Yuen (1974) y Wilcox.
estadisticos_recortados <- function(x, tr = 0.2) {
  x <- sort(x)
  n <- length(x)
  g <- floor(tr * n)
  h <- n - 2 * g
  w <- x
  if (g > 0) {
    w[seq_len(g)] <- x[g + 1]
    w[(n - g + 1):n] <- x[n - g]
  }
  vw <- if (n > 1) var(w) else NA_real_
  list(n = n, h = h,
       media = if (g > 0) mean(x[(g + 1):(n - g)]) else mean(x),
       d = if (h > 1) (n - 1) * vw / (h * (h - 1)) else NA_real_)
}
}-")

rscript_helper("yuen", r"-{
## Prueba de Yuen: diferencia de medias recortadas x2 - x1, con su intervalo.
yuen <- function(x1, x2, conf) {
  a <- estadisticos_recortados(x1)
  b <- estadisticos_recortados(x2)
  if (anyNA(c(a$d, b$d)) || a$d + b$d <= 0) {
    return(list(est = NA_real_, ic = c(NA_real_, NA_real_), estad = NA_real_,
                gl = NA_real_, p = NA_real_))
  }
  est <- b$media - a$media
  ee <- sqrt(a$d + b$d)
  gl <- (a$d + b$d)^2 / (a$d^2 / (a$h - 1) + b$d^2 / (b$h - 1))
  q <- qt(1 - (1 - conf) / 2, gl)
  list(est = est, ic = est + c(-1, 1) * q * ee, estad = est / ee, gl = gl,
       p = 2 * pt(-abs(est / ee), gl))
}
}-", needs = "estadisticos_recortados")

rscript_helper("anova_recortada", r"-{
## ANOVA de Welch sobre medias recortadas (t1way de Wilcox).
anova_recortada <- function(y, g) {
  e <- lapply(split(y, g), estadisticos_recortados)
  m <- sapply(e, `[[`, "media"); d <- sapply(e, `[[`, "d"); h <- sapply(e, `[[`, "h")
  J <- length(m)
  w <- 1 / d
  U <- sum(w)
  xt <- sum(w * m) / U
  A <- sum(w * (m - xt)^2) / (J - 1)
  s <- sum((1 - w / U)^2 / (h - 1))
  f <- A / (1 + 2 * (J - 2) * s / (J^2 - 1))
  gl2 <- 1 / (3 * s / (J^2 - 1))
  list(estad = f, gl1 = J - 1, gl2 = gl2, p = pf(f, J - 1, gl2, lower.tail = FALSE))
}
}-", needs = "estadisticos_recortados")

rscript_helper("p_mann_whitney", r"-{
## p bilateral de la prueba de Mann-Whitney de x2 frente a x1: exacta si
## n1*n2 <= 2500 (con empates, la distribución exacta de la suma de rangos
## medios, contada por programación dinámica; sin ellos, pwilcox) y, por
## encima, la aproximación normal con corrección de continuidad y de empates.
p_mann_whitney_normal <- function(r, n) {
  N <- length(r)
  mn <- n * (N - n)
  w <- sum(r[seq_len(n)]) - n * (n + 1) / 2
  dz <- w - mn / 2
  t <- as.numeric(rle(sort(r))$lengths)
  s <- sqrt(mn / 12 * ((N + 1) - sum(t^3 - t) / (N * (N - 1))))
  if (s > 0) 2 * pnorm(-abs(dz - sign(dz) * 0.5) / s) else 1
}
p_suma_rangos_exacta <- function(r, n) {
  s <- as.integer(round(2 * r))
  tope <- sum(sort(s, decreasing = TRUE)[seq_len(n)])
  cuenta <- matrix(0, n + 1, tope + 1)
  cuenta[1, 1] <- 1
  for (v in s) {
    a <- (v + 1):(tope + 1)
    cuenta[-1, a] <- cuenta[-1, a, drop = FALSE] +
      cuenta[-(n + 1), seq_len(tope + 1 - v), drop = FALSE]
  }
  prob <- cuenta[n + 1, ] / sum(cuenta[n + 1, ])
  obs <- sum(s[seq_len(n)])
  tot <- 0:tope
  min(1, 2 * sum(prob[tot <= obs]), 2 * sum(prob[tot >= obs]))
}
p_mann_whitney <- function(x1, x2) {
  n1 <- length(x1); n2 <- length(x2)
  r <- rank(c(x2, x1))
  if (as.numeric(n1) * n2 > 2500) return(p_mann_whitney_normal(r, n2))
  if (anyDuplicated(r) > 0) {
    if (n2 <= n1) return(p_suma_rangos_exacta(r, n2))
    return(p_suma_rangos_exacta(rank(c(x1, x2)), n1))
  }
  w <- sum(r[seq_len(n2)]) - n2 * (n2 + 1) / 2
  min(1, 2 * pwilcox(w, n2, n1), 2 * pwilcox(w - 1, n2, n1, lower.tail = FALSE))
}
}-")

rscript_helper("hodges_lehmann", r"-{
## Desplazamiento de Hodges-Lehmann (mediana de las diferencias x2 - x1) y su
## intervalo: exacto de Bauer (1972) si n1*n2 <= 2500, con el nivel que de
## verdad alcanza (nivel); por encima, la aproximación normal al nivel pedido.
## CON EMPATES Numora invierte la prueba con empates para el intervalo; este
## guion no lo rehace y lo deja en NA (el estimador y el p sí coinciden).
hodges_lehmann <- function(x1, x2, conf) {
  n1 <- length(x1); n2 <- length(x2)
  mn <- as.numeric(n1) * n2
  r <- rank(c(x2, x1))
  w <- sum(r[seq_len(n2)]) - n2 * (n2 + 1) / 2
  p <- p_mann_whitney(x1, x2)
  d <- sort(outer(x2, x1, "-"))
  est <- median(d)
  if (mn <= 2500) {
    cdf <- pwilcox(0:floor(mn / 2), n1, n2)
    q <- sum(cdf <= (1 - conf) / 2 + 10 * .Machine$double.eps)
    nivel <- if (q > 0) 1 - 2 * pwilcox(q - 1, n1, n2) else NA_real_
  } else {
    empates_en <- function(x) { t <- as.numeric(rle(sort(x))$lengths); sum(t^3 - t) }
    N <- n1 + n2
    s <- sqrt(mn / 12 * ((N + 1) - (empates_en(x1) + empates_en(x2)) / (N * (N - 1))))
    q <- floor(mn / 2 + 0.5 - qnorm((1 + conf) / 2) * s)
    nivel <- if (q >= 1) conf else NA_real_
  }
  ic <- if (q >= 1) c(d[q], d[mn - q + 1]) else c(NA_real_, NA_real_)
  if (anyDuplicated(c(x2, x1)) > 0) {
    ic <- c(NA_real_, NA_real_); nivel <- NA_real_
  }
  list(est = est, ic = ic, estad = w, gl = NA_real_, p = p, nivel = nivel)
}
}-", needs = "p_mann_whitney")

rscript_helper("dos_grupos", r"-{
## Un contraste entre dos grupos (x2 - x1) para el estimando elegido:
## mean = t de Welch; trimmed = Yuen; rank = Mann-Whitney con Hodges-Lehmann.
dos_grupos <- function(x1, x2, estimando, conf) {
  if (estimando == "mean") {
    tt <- t.test(x2, x1, var.equal = FALSE, conf.level = conf)
    return(list(prueba = "welch_t", est = mean(x2) - mean(x1),
                ic = as.numeric(tt$conf.int), estad = unname(tt$statistic),
                gl = unname(tt$parameter), p = tt$p.value, nivel = conf))
  }
  if (estimando == "trimmed") {
    y <- yuen(x1, x2, conf)
    return(c(list(prueba = "yuen", nivel = conf), y))
  }
  c(list(prueba = "mann_whitney"), hodges_lehmann(x1, x2, conf))
}
}-", needs = c("yuen", "hodges_lehmann"))

rscript_helper("k_grupos", r"-{
## Prueba global con más de dos grupos: ANOVA de Welch (mean), ANOVA de Welch
## sobre medias recortadas (trimmed) o Kruskal-Wallis (rank).
k_grupos <- function(y, g, estimando) {
  if (estimando == "mean") {
    o <- oneway.test(y ~ g, var.equal = FALSE)
    return(list(prueba = "welch_anova", estad = unname(o$statistic),
                gl1 = unname(o$parameter[1]), gl2 = unname(o$parameter[2]), p = o$p.value))
  }
  if (estimando == "trimmed") return(c(list(prueba = "trimmed_anova"), anova_recortada(y, g)))
  k <- kruskal.test(y ~ g)
  list(prueba = "kruskal", estad = unname(k$statistic), gl1 = unname(k$parameter),
       gl2 = NA_real_, p = k$p.value)
}
}-", needs = "anova_recortada")

rscript_helper("maximo_t_control", r"-{
## Cada tratamiento frente al control con medias y más de un tratamiento
## (Numora 2.0.0): t de Welch por par y el máximo de las |t| (Dunnett con
## varianzas distintas), en su forma equilibrada: cada |t| en la escala de su
## propia t de Welch (su p), así que el máximo de las |t| es el mínimo de los
## p (Westfall y Young, 1993). Su distribución sin diferencias sale de un
## bootstrap paramétrico con las varianzas observadas (medias normales,
## varianzas chi cuadrado, gl de Welch en cada réplica), B = 20000 con la
## semilla de Numora; el p ajustado es (1 + #{mín* <= p}) / (B + 1) y el
## intervalo, el de Welch al nivel 1 - c, con c el nivel crítico que coincide
## con ese p: excluye el cero exactamente cuando el p ajustado es menor que
## 1 - conf.
maximo_t_control <- function(partes, conf, sem, B = 20000) {
  xc <- partes[[1]]; xs <- partes[-1]
  n <- c(length(xc), lengths(xs))
  v <- sapply(c(list(xc), xs), function(x) if (length(x) > 1) var(x) else NA_real_)
  vm <- v / n
  ee <- sqrt(vm[-1] + vm[1])
  gl <- (vm[-1] + vm[1])^2 / (vm[-1]^2 / (n[-1] - 1) + vm[1]^2 / (n[1] - 1))
  est <- sapply(xs, mean) - mean(xc)
  ok <- is.finite(ee) & ee > 0 & is.finite(gl)
  t <- ifelse(ok, est / ee, NA_real_)
  p_ind <- ifelse(ok, 2 * pt(-abs(t), gl), NA_real_)
  set.seed(sem)
  mb <- matrix(sapply(seq_along(v), function(j) rnorm(B, 0, sqrt(v[j] / n[j]))), nrow = B)
  vb <- matrix(sapply(seq_along(v), function(j)
    v[j] * rchisq(B, n[j] - 1) / (n[j] - 1) / n[j]), nrow = B)
  tr <- which(ok) + 1
  vt <- vb[, tr, drop = FALSE]
  tb <- (mb[, tr, drop = FALSE] - mb[, 1]) / sqrt(vt + vb[, 1])
  glb <- (vt + vb[, 1])^2 / (sweep(vt^2, 2, n[tr] - 1, "/") + vb[, 1]^2 / (n[1] - 1))
  minimos <- sort(apply(2 * pt(-abs(tb), glb), 1, min))
  r <- sum((1 + 0:B) / (B + 1) < 1 - conf) - 1
  crit <- if (r < 0) 0 else minimos[r + 1]
  q <- if (crit > 0) qt(1 - crit / 2, gl) else Inf
  p <- rep(NA_real_, length(xs))
  p[ok] <- (1 + findInterval(p_ind[ok], minimos)) / (B + 1)
  data.frame(est = est, ic_inf = ifelse(ok, est - q * ee, NA_real_),
             ic_sup = ifelse(ok, est + q * ee, NA_real_), estad = t,
             gl = ifelse(ok, gl, NA_real_), p_aj = p, p = p_ind,
             nivel_ind = if (crit > 0) 1 - crit else NA_real_)
}
}-")

rscript_helper("dunn_permutacion", r"-{
## Prueba de Dunn por pares (Numora 2.0.0): diferencia de los rangos medios
## sobre los rangos de TODAS las unidades (los de Kruskal-Wallis), con su p
## exacto de permutación, contado por programación dinámica sobre los rangos
## (cada uno va al grupo 1, al 2 o a ninguno); si la tabla pasa de 4e6
## celdas, p de Monte Carlo con 19999 permutaciones y la semilla.
## Numora la usa en lugar de Mann-Whitney solo cuando, por el tamaño de los
## grupos, ningún par de Mann-Whitney podría salir significativo tras la
## corrección (m por el p mínimo 2 / choose(n1 + n2, n1) no menor que alfa).
mcd <- function(x) {
  x <- abs(round(x[x != 0]))
  if (!length(x)) return(1)
  g <- x[1]
  for (v in x[-1]) { a <- g; b <- v; while (b > 0) { t <- a %% b; a <- b; b <- t }; g <- a }
  max(1, g)
}
p_min_mann_whitney <- function(n1, n2) {
  mn <- as.numeric(n1) * n2
  if (mn > 2500) min(1, 2 * pnorm(-(mn / 2 - 0.5) / sqrt(mn * (n1 + n2 + 1) / 12)))
  else min(1, 2 / choose(n1 + n2, n1))
}
p_min_dunn <- function(N, ni, nj) {
  min(1, 2 * exp(lfactorial(ni) + lfactorial(nj) + lfactorial(N - ni - nj) - lfactorial(N)))
}
distribucion_dunn <- function(r, ni, nj) {
  r2 <- round(2 * r); gr <- mcd(r2); ri <- r2 / gr
  g <- mcd(c(ni, nj)); wi <- nj / g; wj <- ni / g
  s <- sort(ri, decreasing = TRUE)
  lo <- -wi * sum(s[seq_len(ni)]); hi <- wj * sum(s[seq_len(nj)])
  L <- hi - lo + 1
  if ((ni + 1) * (nj + 1) * L > 4e6) return(NULL)
  A <- array(0, c(ni + 1, nj + 1, L)); A[1, 1, 1 - lo] <- 1
  ci <- 0; cj <- 0
  for (v in ri) {
    B <- A; si <- wi * v; sj <- wj * v
    if (si < L) {
      a <- seq_len(min(ci, ni - 1) + 1)
      B[a + 1, , 1:(L - si)] <- B[a + 1, , 1:(L - si), drop = FALSE] + A[a, , (si + 1):L, drop = FALSE]
    }
    if (sj < L) {
      b <- seq_len(min(cj, nj - 1) + 1)
      B[, b + 1, (sj + 1):L] <- B[, b + 1, (sj + 1):L, drop = FALSE] + A[, b, 1:(L - sj), drop = FALSE]
    }
    ci <- min(ni, ci + 1); cj <- min(nj, cj + 1); A <- B
  }
  cuenta <- A[ni + 1, nj + 1, ]
  si <- cuenta > 0
  list(valores = (lo:hi)[si], prob = cuenta[si] / sum(cuenta[si]), escala = gr * g / 2)
}
## partes: todos los grupos de la respuesta; pares: matriz de 2 filas.
pares_dunn <- function(partes, pares, sem) {
  y <- unlist(partes, use.names = FALSE)
  g <- rep(names(partes), lengths(partes))
  r <- rank(y); N <- length(r)
  emp <- table(r)
  s2 <- N * (N + 1) / 12 - sum(emp^3 - emp) / (12 * (N - 1))
  do.call(rbind, lapply(seq_len(ncol(pares)), function(i) {
    ia <- which(g == pares[1, i]); ib <- which(g == pares[2, i])
    na <- length(ia); nb <- length(ib)
    dr <- mean(r[ib]) - mean(r[ia])
    z <- if (s2 > 0) dr / sqrt(s2 * (1 / na + 1 / nb)) else NA_real_
    d <- distribucion_dunn(r, na, nb)
    if (!is.null(d)) {
      p <- sum(d$prob[abs(d$valores) >= abs(dr * na * nb / d$escala) - 1e-6])
    } else {
      set.seed(sem)
      sims <- vapply(seq_len(19999), function(k) {
        sh <- sample.int(N, na + nb)
        mean(r[sh[(na + 1):(na + nb)]]) - mean(r[sh[seq_len(na)]])
      }, numeric(1))
      p <- (1 + sum(abs(sims) >= abs(dr) - 1e-9)) / 20000
    }
    data.frame(z = z, p = min(1, p), p_min = p_min_dunn(N, na, nb))
  }))
}
}-")

rscript_helper("comparaciones_pares", r"-{
## Comparaciones por pares (contraste = segundo nivel - primero):
##   todos los pares, mean     Games-Howell (rango estudentizado; IC simultáneos)
##   frente al control, mean   t de Welch por par con el máximo de las |t|
##                             (Dunnett, IC simultáneos; maximo_t_control())
##   trimmed                   Yuen por par, p de Holm, IC de Bonferroni
##   rank                      Mann-Whitney por par, p de Holm, IC de Bonferroni;
##                             Dunn (pares_dunn()) si ningún par de
##                             Mann-Whitney puede salir significativo
## Con ajustar = FALSE (los pares de medias recortadas o rangos de una familia
## de varias respuestas, que se corrigen todos juntos): cada par con su
## prueba, su p sin ajustar en P_adjusted y su intervalo al nivel conf.
comparaciones_pares <- function(partes, estimando, modo, conf, ajustar = TRUE,
                                sem = semilla) {
  lv <- names(partes)
  k <- length(lv)
  pares <- if (modo == "control") rbind(lv[1], lv[-1]) else combn(lv, 2)
  m <- ncol(pares)
  conf_b <- if (ajustar) 1 - (1 - conf) / m else conf
  if (estimando == "mean" && modo == "control" && ajustar && m > 1) {
    mt <- maximo_t_control(partes, conf, sem)
    out <- data.frame(Group_1 = pares[1, ], Group_2 = pares[2, ],
                      Contrast = paste(pares[2, ], "−", pares[1, ]),
                      Estimate = mt$est, CI_low = mt$ic_inf, CI_high = mt$ic_sup,
                      Statistic = mt$estad, df = mt$gl, P_value = mt$p,
                      Method = "Welch (Dunnett)", P_adjusted = mt$p_aj,
                      stringsAsFactors = FALSE)
    return(out)
  }
  filas <- lapply(seq_len(m), function(i) {
    x1 <- partes[[pares[1, i]]]; x2 <- partes[[pares[2, i]]]
    if (estimando == "mean" && modo != "control" && ajustar) {
      n1 <- length(x1); n2 <- length(x2)
      v1 <- var(x1) / n1; v2 <- var(x2) / n2
      est <- mean(x2) - mean(x1)
      ee <- sqrt(v1 + v2)
      gl <- (v1 + v2)^2 / (v1^2 / (n1 - 1) + v2^2 / (n2 - 1))
      ok <- is.finite(ee) && ee > 0 && gl >= 2   # el rango estudentizado pide 2 gl
      q <- if (ok) qtukey(conf, k, gl) / sqrt(2) else NA_real_
      r <- list(est = est, ic = est + c(-1, 1) * q * ee, estad = est / ee, gl = gl,
                p = if (ok) ptukey(abs(est / ee) * sqrt(2), k, gl, lower.tail = FALSE) else NA_real_)
      metodo <- "Games-Howell"
    } else {
      r <- tryCatch(dos_grupos(x1, x2, estimando, conf_b), error = function(e) NULL)
      if (is.null(r)) r <- list(est = mean(x2) - mean(x1), ic = c(NA_real_, NA_real_),
                                estad = NA_real_, gl = NA_real_, p = NA_real_)
      metodo <- c(mean = "Welch (Holm)", trimmed = "Yuen (Holm)",
                  rank = "Mann-Whitney (Holm)")[[estimando]]
    }
    data.frame(Group_1 = pares[1, i], Group_2 = pares[2, i],
               Contrast = paste(pares[2, i], "−", pares[1, i]),
               Estimate = r$est, CI_low = r$ic[1], CI_high = r$ic[2],
               Statistic = r$estad, df = r$gl, P_value = r$p, Method = metodo,
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, filas)
  out$P_adjusted <- if (!ajustar || (estimando == "mean" && modo != "control")) out$P_value
                    else p.adjust(out$P_value, method = "holm", n = m)   # uno sin p cuenta en m
  # rangos: Dunn si m por el p mínimo de Mann-Whitney no baja de alfa
  if (estimando == "rank" && ajustar && k > 2) {
    n <- lengths(partes)
    pmin_mw <- min(1, m * min(apply(pares, 2, function(p) p_min_mann_whitney(n[[p[1]]], n[[p[2]]]))))
    if (pmin_mw >= alpha) out <- a_dunn(out, partes, pares, sem, ajustar = TRUE)
  }
  out
}
## Los pares de rangos pasados a Dunn: z de Dunn, su p de permutación y Holm
## (o el p sin ajustar, ajustar = FALSE, para la corrección de la familia).
a_dunn <- function(out, partes, pares, sem, ajustar) {
  dn <- pares_dunn(partes, pares, sem)
  out$Statistic <- dn$z; out$df <- NA_real_; out$P_value <- dn$p
  out$P_adjusted <- if (ajustar) p.adjust(dn$p, method = "holm") else dn$p
  out$Method <- "Dunn (Holm)"
  attr(out, "p_min") <- dn$p_min
  out
}
}-", needs = c("dos_grupos", "maximo_t_control", "dunn_permutacion"))

rscript_helper("welch_simple", r"-{
## Diferencia de medias b - a como si fueran grupos independientes (Welch):
## estimación, intervalo y p.
welch_simple <- function(a, b, conf) {
  a <- a[!is.na(a)]; b <- b[!is.na(b)]
  if (length(a) < 2 || length(b) < 2) return(rep(NA_real_, 4))
  va <- var(a) / length(a); vb <- var(b) / length(b)
  ee <- sqrt(va + vb)
  if (!is.finite(ee) || ee <= 0) return(rep(NA_real_, 4))
  gl <- (va + vb)^2 / (va^2 / (length(a) - 1) + vb^2 / (length(b) - 1))
  q <- qt(1 - (1 - conf) / 2, gl); e <- mean(b) - mean(a)
  c(e, e - q * ee, e + q * ee, 2 * pt(-abs(e / ee), gl))
}
}-")

rscript_helper("welch_james", r"-{
## Prueba de Welch-James (Johansen, 1980) de la hipótesis lineal C mu = 0
## sobre las medias de las celdas, cada celda con su propia varianza.
welch_james <- function(m, v, n, C) {
  S <- v / n
  if (any(n < 2) || any(!is.finite(S))) return(NULL)
  r <- nrow(C)
  CSC <- C %*% (S * t(C))
  inv <- tryCatch(solve(CSC), error = function(e) NULL)
  if (is.null(inv)) return(NULL)
  est <- C %*% m
  estad <- drop(crossprod(est, inv %*% est))
  M <- (S * t(C)) %*% inv %*% C
  A <- sum(diag(M)^2 / (n - 1))
  if (!is.finite(estad) || !is.finite(A) || A <= 0) return(NULL)
  f <- estad / (r + 2 * A - 6 * A / (r + 2))
  gl2 <- r * (r + 2) / (3 * A)
  list(F = f, gl1 = r, gl2 = gl2, p = pf(f, r, gl2, lower.tail = FALSE))
}
## Matrices de hipótesis (contrastes que suman cero) de los efectos
## principales y de la interacción; celdas en el orden de expand.grid(A, B).
hipotesis_dos_factores <- function(a, b) {
  ca <- cbind(diag(a - 1), -1)
  cb <- cbind(diag(b - 1), -1)
  list(A = kronecker(matrix(1, 1, b), ca), B = kronecker(cb, matrix(1, 1, a)),
       `A:B` = kronecker(cb, ca))
}
}-")

rscript_helper("contraste_celdas", r"-{
## Un contraste lineal de medias de celda con error estándar de tipo Welch
## (las varianzas de las celdas implicadas) y gl de Satterthwaite; si alguna
## celda tiene una sola observación, la varianza residual del modelo.
contraste_celdas <- function(coef, rejilla, mse, gl_res, conf) {
  i <- match(names(coef), rejilla$clave)
  n <- rejilla$n[i]; m <- rejilla$media[i]; v <- rejilla$var[i]
  est <- sum(coef * m)
  if (all(n >= 2) && all(is.finite(v))) {
    tr <- coef^2 * v / n
    ee <- sqrt(sum(tr)); gl <- sum(tr)^2 / sum(tr^2 / (n - 1))
  } else {
    ee <- sqrt(mse * sum(coef^2 / n)); gl <- gl_res
  }
  if (!is.finite(ee) || ee <= 0) {
    return(data.frame(Estimate = est, SE = NA_real_, df = NA_real_, t = NA_real_,
                      P_value = NA_real_, CI_low = NA_real_, CI_high = NA_real_))
  }
  q <- qt(1 - (1 - conf) / 2, gl)
  data.frame(Estimate = est, SE = ee, df = gl, t = est / ee,
             P_value = 2 * pt(-abs(est / ee), gl),
             CI_low = est - q * ee, CI_high = est + q * ee)
}
## Efectos simples de cada factor en cada nivel del otro, y contrastes de
## interacción (diferencia de diferencias); Holm dentro de cada familia, con
## intervalos de Bonferroni. Con varias respuestas en una familia, se corrigen
## después entre todas ellas (más abajo).
contrastes_dos_factores <- function(la, lb, rejilla, mse, gl_res, f1, f2, alpha) {
  clave <- function(a, b) paste(a, b, sep = " | ")
  etiqueta <- function(x1, x2) paste(x2, "−", x1)
  familia <- function(nombre, specs) {
    if (!length(specs)) return(NULL)
    m <- length(specs)
    filas <- lapply(specs, function(s) {
      cbind(data.frame(Family = nombre, At = s$en, Contrast = s$etiqueta,
                       stringsAsFactors = FALSE),
            contraste_celdas(s$coef, rejilla, mse, gl_res, 1 - alpha / m))
    })
    out <- do.call(rbind, filas)
    out$P_adj <- p.adjust(out$P_value, method = "holm", n = m)   # uno sin p cuenta en m
    out$Family_size <- m
    out
  }
  pa <- if (length(la) > 1) combn(la, 2) else matrix(character(0), 2)
  pb <- if (length(lb) > 1) combn(lb, 2) else matrix(character(0), 2)
  s <- list()
  for (b in lb) for (j in seq_len(ncol(pa))) s[[length(s) + 1]] <- list(
    en = paste(f2, "=", b), etiqueta = etiqueta(pa[1, j], pa[2, j]),
    coef = setNames(c(1, -1), c(clave(pa[2, j], b), clave(pa[1, j], b))))
  efectos_A <- familia("simple_A", s)
  s <- list()
  for (a in la) for (j in seq_len(ncol(pb))) s[[length(s) + 1]] <- list(
    en = paste(f1, "=", a), etiqueta = etiqueta(pb[1, j], pb[2, j]),
    coef = setNames(c(1, -1), c(clave(a, pb[2, j]), clave(a, pb[1, j]))))
  efectos_B <- familia("simple_B", s)
  s <- list()
  for (i in seq_len(ncol(pa))) for (j in seq_len(ncol(pb))) {
    a1 <- pa[1, i]; a2 <- pa[2, i]; b1 <- pb[1, j]; b2 <- pb[2, j]
    s[[length(s) + 1]] <- list(
      en = "", etiqueta = paste0("(", etiqueta(a1, a2), ") × (", etiqueta(b1, b2), ")"),
      coef = setNames(c(1, -1, -1, 1),
                      c(clave(a2, b2), clave(a1, b2), clave(a2, b1), clave(a1, b1))))
  }
  out <- rbind(efectos_A, efectos_B, familia("interaction", s))
  rownames(out) <- NULL
  out
}
}-")

rscript_helper("diferencias_exactas", r"-{
## Diferencias sin el ruido de la coma flotante: 1,2 − 0,9 y 0,5 − 0,2 son el
## mismo 0,3 sobre el papel pero no en binario. Redondeadas a `cifras` cifras
## significativas de la mayor (`s`).
sin_ruido <- function(d, s = max(abs(d)), cifras = 10) {
  if (!length(d) || !is.finite(s) || s <= 0) return(d)
  round(d, cifras - floor(log10(s)))
}
}-")

rscript_helper("rangos_signo_condicional", r"-{
## Wilcoxon de rangos con signo con empates o ceros: distribución exacta
## condicionada (todas las combinaciones de signos de los rangos medios,
## igual de probables); ceros fuera, como wilcox.test. Devuelve el p bilateral
## y el tamaño real de la prueba a nivel alfa.
rangos_signo_test <- function(d, theta = 0, alfa = NULL) {
  z <- sin_ruido(d - theta, max(abs(d)), 12)
  z <- z[z != 0]
  n <- length(z)
  if (!n) return(list(p = 1, tam = 0))
  r <- rank(abs(z)); w <- sum(r[z > 0])
  r2 <- as.integer(round(2 * r)); tot <- sum(r2)
  f <- c(1, numeric(tot))
  for (x in r2) if (x > 0) f <- (f + c(numeric(x), f[seq_len(tot + 1 - x)])) / 2
  v <- (0:tot) / 2
  p <- min(1, 2 * min(sum(f[v <= w + 1e-9]), sum(f[v >= w - 1e-9])))
  tam <- NA_real_
  if (!is.null(alfa)) { cdf <- cumsum(f); tam <- 2 * max(c(0, cdf[2 * cdf <= alfa + 1e-12])) }
  list(p = p, tam = tam)
}
## Intervalo de Hodges-Lehmann invirtiendo esa prueba (los desplazamientos
## que no rechaza); su nivel real, el de la prueba junto a la estimación.
rangos_signo_ic <- function(d, conf, est) {
  n <- length(d)
  wa <- sort(unique(sin_ruido(outer(d, d, "+")[upper.tri(diag(n), diag = TRUE)] / 2,
                              max(abs(d)), 12)))
  K <- length(wa)
  cand <- if (K > 1) sort(c(wa, (wa[-1] + wa[-K]) / 2)) else wa
  acepta <- function(th) rangos_signo_test(d, th)$p > 1 - conf + 1e-12
  lo <- hi <- NA_real_
  for (i in seq_along(cand)) if (acepta(cand[i])) {
    lo <- if (i > 1 && !(cand[i] %in% wa)) cand[i - 1] else cand[i]; break
  }
  for (i in rev(seq_along(cand))) if (acepta(cand[i])) {
    hi <- if (i < length(cand) && !(cand[i] %in% wa)) cand[i + 1] else cand[i]; break
  }
  if (2 / 2^n > 1 - conf + 1e-12 || is.na(lo)) return(list(ic = range(d), nivel = 1 - 2 / 2^n))
  paso <- if (K > 1) min(diff(wa)) else 1
  list(ic = c(lo, hi),
       nivel = 1 - rangos_signo_test(d, est + min(paso, 1) * 1e-3, 1 - conf)$tam)
}
}-", needs = "diferencias_exactas")

rscript_helper("inferencia_pareada", r"-{
## Inferencia sobre las diferencias dentro de cada unidad (d = b - a):
##   mean     t pareada
##   trimmed  media recortada al 20 % de las diferencias (con menos de 6
##            pares, la t pareada)
##   rank     Wilcoxon de rangos con signo y Hodges-Lehmann (wilcox.test),
##            exacta sin empates ni ceros; con empates o ceros (y menos de 50
##            pares), la distribución exacta condicionada
## Con todas las diferencias iguales, la media y la recortada no tienen p.
inferencia_pareada <- function(d, estimando, conf) {
  n <- length(d)
  out <- list(est = NA_real_, ic = c(NA_real_, NA_real_), p = NA_real_, nivel = conf)
  if (n < 2) return(out)
  if (estimando == "rank") {
    d <- sin_ruido(d)
    out$est <- median(outer(d, d, "+")[upper.tri(diag(n), diag = TRUE)] / 2)
    if (n < 3 || all(d == 0)) return(out)
    exacta <- n < 50 && !anyDuplicated(abs(d)) && !any(d == 0)
    if (!exacta && n < 50) {
      # empates o ceros: distribución exacta condicionada
      out$p <- rangos_signo_test(d)$p
      ic <- rangos_signo_ic(d, conf, out$est)
      out$ic <- ic$ic; out$nivel <- ic$nivel
      return(out)
    }
    w <- tryCatch(suppressWarnings(wilcox.test(d, exact = exacta, correct = !exacta,
                                               conf.int = TRUE, conf.level = conf)),
                  error = function(e) NULL)
    if (is.null(w)) return(out)
    out$p <- w$p.value
    out$ic <- as.numeric(w$conf.int)
    out$nivel <- if (is.null(attr(w$conf.int, "conf.level"))) conf else attr(w$conf.int, "conf.level")
    if (exacta && !all(is.finite(out$ic))) {
      out$ic <- range(d); out$nivel <- 1 - 2 / 2^n
    }
    out$est <- unname(w$estimate)
    return(out)
  }
  if (estimando == "trimmed" && n >= 6) {
    e <- estadisticos_recortados(d)
    est <- e$media; ee <- sqrt(e$d); gl <- e$h - 1
  } else {
    est <- mean(d); ee <- sd(d) / sqrt(n); gl <- n - 1
  }
  out$est <- est
  if (n < 3 || !is.finite(ee) || ee <= 0 || length(unique(sin_ruido(d))) == 1) return(out)
  q <- qt(1 - (1 - conf) / 2, gl)
  out$ic <- c(est - q * ee, est + q * ee)
  out$p <- 2 * pt(-abs(est / ee), gl)
  out
}
}-", needs = c("estadisticos_recortados", "diferencias_exactas", "rangos_signo_condicional"))

rscript_helper("ajuste_curvas", r"-{
## Modelo mixto de las curvas: nivel y pendiente propios de cada unidad y
## autocorrelación en tiempo continuo entre muestreos de una unidad,
##   y ~ 0 + g + g:tc,  random = ~ tc | u,  corCAR1(~ t | u)
## (sin la autocorrelación si no converge; NULL si tampoco).
ajuste_curvas <- function(d) {
  if (nlevels(d$g) < 2 || nlevels(d$u) <= nlevels(d$g)) return(NULL)
  ctl <- nlme::lmeControl(returnObject = TRUE, msMaxIter = 200, opt = "optim")
  probar <- function(cor) {
    f <- tryCatch(suppressWarnings(nlme::lme(
      y ~ 0 + g + g:tc, random = ~ tc | u, data = d, method = "REML",
      correlation = cor, control = ctl)), error = function(e) NULL)
    if (is.null(f)) return(NULL)
    v <- tryCatch(vcov(f), error = function(e) NULL)
    if (is.null(v) || any(!is.finite(v)) || any(diag(v) <= 0)) return(NULL)
    f
  }
  f <- probar(nlme::corCAR1(form = ~ t | u))
  if (!is.null(f)) return(list(fit = f, metodo = "lme_car1"))
  f <- probar(NULL)
  if (!is.null(f)) return(list(fit = f, metodo = "lme"))
  NULL
}
## ¿Se curvan las curvas? Coeficiente cuadrático de cada unidad con tres
## tiempos o más, contrastado frente a cero con una t entre unidades.
p_curvatura <- function(d) {
  q <- unlist(lapply(split(d, d$u, drop = TRUE), function(x) {
    if (length(unique(x$t)) < 3) return(NULL)
    unname(coef(lm(y ~ tc + I(tc^2), data = x))[3])
  }))
  q <- q[is.finite(q)]
  if (length(q) < 3 || sd(q) == 0) return(NA_real_)
  t.test(q)$p.value
}
## Valor de cada unidad: nivel en el tiempo central y pendiente (mínimos
## cuadrados sobre sus propios muestreos).
valores_unidad <- function(d, t_centro) {
  do.call(rbind, lapply(split(d, d$u, drop = TRUE), function(x) {
    if (nrow(x) >= 2 && var(x$t) > 0) {
      cf <- coef(lm(y ~ I(t - t_centro), data = x)); niv <- unname(cf[1]); pen <- unname(cf[2])
    } else {
      niv <- mean(x$y); pen <- NA_real_
    }
    data.frame(Unit = as.character(x$u[1]), Group = as.character(x$g[1]),
               Level = niv, Slope = pen, stringsAsFactors = FALSE)
  }))
}
## Contraste b - a del modelo, en nivel o en tendencia, con los grados de
## libertad de las unidades (unidades - grupos).
contraste_curvas <- function(fm, a, b, pregunta, gl, conf) {
  nm <- function(l) if (pregunta == "level") paste0("g", l) else paste0("g", l, ":tc")
  be <- nlme::fixef(fm$fit); v <- vcov(fm$fit)
  k <- setNames(numeric(length(be)), names(be))
  if (!all(c(nm(a), nm(b)) %in% names(k)) || !is.finite(gl) || gl < 1) return(rep(NA_real_, 4))
  k[nm(b)] <- 1; k[nm(a)] <- -1
  est <- sum(k * be); ee <- sqrt(drop(t(k) %*% v %*% k))
  if (!is.finite(ee) || ee <= 0) return(rep(NA_real_, 4))
  q <- qt(1 - (1 - conf) / 2, gl)
  c(est, est - q * ee, est + q * ee, 2 * pt(-abs(est / ee), gl))
}
}-")

## ---------------------------------------------------------------------------
## Constants of a section, as R source
## ---------------------------------------------------------------------------

#' The family (role) of each response, as Numora used it.
rs_roles <- function(responses, roles) {
  r <- stats::setNames(rep("primary", length(responses)), responses)
  hit <- intersect(names(roles %||% list()), responses)
  if (length(hit)) r[hit] <- unlist(roles)[hit]
  r
}

## ---------------------------------------------------------------------------
## One factor
## ---------------------------------------------------------------------------

rscript_oneway_code <- function(state) {
  ow <- state$oneway
  o <- state$options %||% analysis_options()
  lv <- lapply(ow$results, function(r) {
    g <- r$data$g
    if (is.null(g)) character(0) else levels(g)
  })
  modes <- vapply(ow$results, function(r) r$comparisons %||% ow$comparisons %||% "all",
                  character(1))
  fam <- rs_roles(ow$responses, ow$roles %||% o$roles)
  est_txt <- c(mean = "la diferencia de medias (t de Welch; con más de dos grupos, ANOVA de Welch y Games-Howell)",
               trimmed = "la diferencia de medias recortadas al 20 % (Yuen; con más de dos grupos, ANOVA de Welch sobre medias recortadas y Yuen por pares con Holm)",
               rank = "el desplazamiento de Hodges-Lehmann (Mann-Whitney; con más de dos grupos, Kruskal-Wallis y Mann-Whitney por pares con Holm)")[[ow$estimand]]
  c(
    "## ===========================================================================",
    paste0("## UN FACTOR: las respuestas frente a «", rs_inline(ow$group), "»"),
    "## ===========================================================================",
    rs_comment(c(
      paste0("Estimando: ", est_txt, ". Contraste = segundo nivel - primero (tratamiento - referencia)."),
      "Con dos grupos el p de cada respuesta se ajusta en su familia y su intervalo lleva el mismo ajuste; con más, la familia ajusta la prueba global y los pares llevan el ajuste de su método dentro de la respuesta y, en una familia de varias respuestas con Holm o Bonferroni, además el de entre respuestas: con medias, cada respuesta a alpha/m (p por m e intervalos a 1 - alpha/m); con medias recortadas y rangos, la corrección de la familia sobre los M pares de todas sus respuestas juntos (cada par con su prueba e intervalos de Bonferroni a 1 - alpha/M).",
      "Los niveles de cada respuesta, en el orden de Numora: la referencia primero, y fuera los grupos con menos de 2 unidades.")),
    paste0("grupo <- ", rs_chr(ow$group)),
    paste0("niveles <- ", rs_named_list(lv)),
    paste0("modo_pares <- ", rs_named_chr(modes), "   # all = todos los pares; control = frente a la referencia"),
    paste0("familia <- ", rs_named_chr(fam)),
    r"-{global <- NULL; pares <- NULL; control <- NULL
for (resp in names(niveles)) {
  y <- numero(datos[[resp]])
  g <- factor(datos[[grupo]], levels = niveles[[resp]])
  ok <- !is.na(y) & !is.na(g)
  y <- y[ok]; g <- droplevels(g[ok])
  partes <- split(y, g)
  k <- nlevels(g)
  fila <- data.frame(Parameter = resp, k = k, N = length(y), Test = NA_character_,
                     Statistic = NA_real_, df1 = NA_real_, df2 = NA_real_,
                     P_value = NA_real_, Contrast = NA_character_, Estimate = NA_real_,
                     CI_low = NA_real_, CI_high = NA_real_, Conf_level = NA_real_,
                     Family = familia[[resp]], stringsAsFactors = FALSE)
  ## (sin varianza dentro de ningún grupo, Numora la da por no aplicable)
  vg <- sapply(partes, var)
  if (k >= 2 && length(y) >= 3 && sd(y) > 0 &&
      (estimando == "rank" || !all(is.finite(vg) & vg == 0))) {
    if (k == 2) {
      r <- dos_grupos(partes[[1]], partes[[2]], estimando, conf)
      fila$Test <- r$prueba; fila$Statistic <- r$estad; fila$df1 <- r$gl
      fila$P_value <- r$p; fila$Estimate <- r$est
      fila$Contrast <- paste(levels(g)[2], "−", levels(g)[1])
      fila$CI_low <- r$ic[1]; fila$CI_high <- r$ic[2]
      fila$Conf_level <- if (is.finite(r$nivel)) r$nivel else conf
    } else {
      r <- k_grupos(y, g, estimando)
      fila$Test <- r$prueba; fila$Statistic <- r$estad
      fila$df1 <- r$gl1; fila$df2 <- r$gl2; fila$P_value <- r$p
      fila$Conf_level <- conf
      pares <- rbind(pares, data.frame(Parameter = resp,
        comparaciones_pares(partes, estimando, modo_pares[[resp]], conf),
        stringsAsFactors = FALSE))
    }
    if (modo_pares[[resp]] == "control" && estimando == "mean") {
      cc <- comparaciones_pares(partes, "mean", "control", conf)
      control <- rbind(control, data.frame(Parameter = resp,
        Contrast = cc$Contrast, Estimate = cc$Estimate, CI_low = cc$CI_low,
        CI_high = cc$CI_high, Conf_level = conf,
        P_value = cc$P_value, P_adjusted = cc$P_adjusted, stringsAsFactors = FALSE))
    }
  }
  global <- rbind(global, fila)
}
## Ajuste en cada familia de respuestas, junto a las censuradas de la misma
## familia (la sección de los censurados, si la hay, va antes): una sola
## corrección por familia
ext <- resultados$censurados$global
ig <- seq_len(nrow(global))
aj <- ajuste_familia(c(global$P_value, ext$P_value), c(global$Family, ext$Family),
                     probadas = c(!is.na(global$Test), !is.na(ext$P_value)))
global$P_adj <- aj$p_adj[ig]
global$P_adjust_method <- aj$metodo[ig]
global$Family_size <- aj$m[ig]
if (!is.null(ext)) {
  resultados$censurados$global$P_adj <- aj$p_adj[-ig]
  resultados$censurados$global$P_adjust_method <- aj$metodo[-ig]
  resultados$censurados$global$m <- aj$m[-ig]
}
global$CI_type <- NA_character_
## Con dos grupos, el intervalo al nivel de su familia
n_sel <- tapply(c(global$P_adj, resultados$censurados$global$P_adj) < alpha,
                c(global$Family, ext$Family), sum, na.rm = TRUE)
for (i in seq_len(nrow(global))) {
  if (global$k[i] != 2 || is.na(global$Test[i])) next
  nv <- nivel_ic_familia(alpha, global$P_adjust_method[i], global$Family_size[i],
                         n_sel[[global$Family[i]]])
  if (is.na(nv$tipo)) next
  resp <- global$Parameter[i]
  y <- numero(datos[[resp]])
  g <- factor(datos[[grupo]], levels = niveles[[resp]])
  ok <- !is.na(y) & !is.na(g)
  partes <- split(y[ok], droplevels(g[ok]))
  r <- dos_grupos(partes[[1]], partes[[2]], estimando, nv$conf)
  global$CI_low[i] <- r$ic[1]; global$CI_high[i] <- r$ic[2]
  global$Conf_level[i] <- if (estimando == "rank" && is.finite(r$nivel)) r$nivel else nv$conf
  global$CI_type[i] <- nv$tipo
  j <- which(control$Parameter == resp)
  if (length(j) == 1) {
    cc <- dos_grupos(partes[[1]], partes[[2]], "mean", nv$conf)
    control$CI_low[j] <- cc$ic[1]; control$CI_high[j] <- cc$ic[2]
    control$Conf_level[j] <- nv$conf
    control$P_adjusted[j] <- global$P_adj[i]
  }
}
## En una familia de varias respuestas con Holm o Bonferroni, los pares se
## corrigen además entre las respuestas. Con medias, cada respuesta a alpha/m:
## su p (Games-Howell, o el máximo de las |t| frente al control) por m y sus
## intervalos a 1 - alpha/m (Bonferroni entre las m respuestas)
for (f in unique(global$Family)) {
  i_f <- which(global$Family == f & !is.na(global$Test) & global$Family_size > 1 &
                 global$P_adjust_method %in% c("holm", "bonferroni"))
  if (estimando != "mean" || !length(i_f)) next
  for (i in i_f[global$k[i_f] > 2]) {
    fm <- global$Family_size[i]
    resp <- global$Parameter[i]
    y <- numero(datos[[resp]])
    g <- factor(datos[[grupo]], levels = niveles[[resp]])
    ok <- !is.na(y) & !is.na(g)
    partes <- split(y[ok], droplevels(g[ok]))
    pp <- comparaciones_pares(partes, estimando, modo_pares[[resp]], 1 - alpha / fm)
    pp$P_adjusted <- pmin(1, fm * pp$P_adjusted)
    pares[pares$Parameter == resp, names(pp)] <- pp
    j <- which(control$Parameter == resp)
    if (length(j)) {
      cc <- comparaciones_pares(partes, "mean", "control", 1 - alpha / fm)
      control$CI_low[j] <- cc$CI_low; control$CI_high[j] <- cc$CI_high
      control$Conf_level[j] <- 1 - alpha / fm
      control$P_adjusted[j] <- pmin(1, fm * cc$P_adjusted)
    }
  }
}
## Con medias recortadas y rangos, los pares de todas sus respuestas se
## corrigen juntos: cada par con su prueba, su p sin ajustar, y la corrección
## de la familia sobre los M pares de todas sus respuestas a la vez (una
## respuesta con dos grupos aporta su único contraste); los intervalos, de
## Bonferroni a 1 - alpha/M
for (f in unique(global$Family)) {
  i_f <- which(global$Family == f & !is.na(global$Test) & global$Family_size > 1 &
                 global$P_adjust_method %in% c("holm", "bonferroni"))
  if (estimando == "mean" || !length(i_f) || all(global$k[i_f] <= 2)) next
  n_par <- ifelse(global$k[i_f] <= 2, 1,
                  ifelse(modo_pares[global$Parameter[i_f]] == "control",
                         global$k[i_f] - 1, choose(global$k[i_f], 2)))
  # y los pares de las censuradas de la familia
  M <- sum(n_par) + sum(resultados$censurados$pares$Parameter %in%
                          ext$Parameter[ext$Family %in% f])
  bloques <- vector("list", length(i_f)); p_min <- NULL
  for (j in seq_along(i_f)) {
    i <- i_f[j]; resp <- global$Parameter[i]
    y <- numero(datos[[resp]])
    g <- factor(datos[[grupo]], levels = niveles[[resp]])
    ok <- !is.na(y) & !is.na(g)
    partes <- split(y[ok], droplevels(g[ok]))
    lv <- names(partes)
    pr <- if (length(lv) > 2 && modo_pares[[resp]] == "control") rbind(lv[1], lv[-1])
          else combn(lv, 2)
    n <- lengths(partes)
    p_min <- c(p_min, apply(pr, 2, function(p) p_min_mann_whitney(n[[p[1]]], n[[p[2]]])))
    if (global$k[i] <= 2) next
    pp <- comparaciones_pares(partes, estimando, modo_pares[[resp]], 1 - alpha / M,
                              ajustar = FALSE)
    bloques[[j]] <- list(resp = resp, pp = pp, partes = partes, pares = pr)
  }
  ## Con rangos, si ningún par de Mann-Whitney de la familia puede pasar el
  ## primer paso de la corrección (M por su p mínimo no menor que alfa), los
  ## pares de las respuestas con más de dos grupos pasan a Dunn
  if (estimando == "rank" && min(1, M * min(p_min)) >= alpha) {
    for (j in seq_along(i_f)) if (!is.null(bloques[[j]])) {
      bloques[[j]]$pp <- a_dunn(bloques[[j]]$pp, bloques[[j]]$partes,
                                bloques[[j]]$pares, semilla, ajustar = FALSE)
    }
  }
  p_todos <- unlist(lapply(seq_along(i_f), function(j) {
    if (is.null(bloques[[j]])) global$P_value[i_f[j]] else bloques[[j]]$pp$P_value
  }))
  p_aj <- p.adjust(p_todos, method = global$P_adjust_method[i_f[1]],
                   n = max(M, sum(!is.na(p_todos))))
  pos <- 0
  for (j in seq_along(i_f)) {
    aj <- p_aj[pos + seq_len(n_par[j])]; pos <- pos + n_par[j]
    if (is.null(bloques[[j]])) next
    resp <- bloques[[j]]$resp; pp <- bloques[[j]]$pp
    pp$P_adjusted <- aj
    pares[pares$Parameter == resp, names(pp)] <- pp
  }
}
if (estimando == "rank" && any(is.na(c(global$CI_low[global$k == 2], pares$CI_low)) &
                               is.finite(c(global$Estimate[global$k == 2], pares$Estimate))))
  message("Aviso: algún intervalo de Hodges-Lehmann no se rehace (hay empates, o no existe a ese nivel con tan pocas unidades); está en las tablas de Numora.")
## Los pares de las censuradas, como los de las demás respuestas de su familia
if (!is.null(resultados$censurados$pares)) {
  i_o <- which(!is.na(global$Test) & global$Family_size > 1 &
                 global$P_adjust_method %in% c("holm", "bonferroni"))
  n_o <- ifelse(global$k[i_o] <= 2, 1,
                ifelse(modo_pares[global$Parameter[i_o]] == "control",
                       global$k[i_o] - 1, choose(global$k[i_o], 2)))
  resultados$censurados$pares <- pares_familia_cs(resultados$censurados$pares,
    resultados$censurados$global, estimando, tapply(n_o, global$Family[i_o], sum))
}
resultados$un_factor <- list(global = global, pares = pares, control = control)
}-")
}

rscript_register(
  id = "oneway", covers = "oneway", order = 10,
  title = "Un factor: prueba global, contraste o pares, intervalo, p y ajuste por familias",
  applies = function(state) {
    !is.null(state$oneway) &&
      !length(intersect(state$vars$censored_rank %||% character(0),
                        state$vars$responses))
  },
  code = rscript_oneway_code,
  helpers = c("ajuste_familia", "nivel_ic_familia", "dos_grupos", "k_grupos",
              "comparaciones_pares"),
  limits = function(state) {
    out <- character(0)
    if (identical(state$oneway$estimand, "rank")) {
      out <- c(out, rs_lim_hl = "con empates, el intervalo de Hodges-Lehmann (Numora invierte la prueba con empates; el guion da el desplazamiento y el p, y deja el intervalo en NA)")
    }
    if (isTRUE(state$oneway$tost)) out <- c(out, rs_lim_tost = "la prueba de equivalencia (TOST) y el cambio porcentual frente al control (Fieller)")
    else if (identical(state$oneway$comparisons, "control")) out <- c(out, rs_lim_fieller = "el cambio porcentual frente al control (Fieller)")
    c(out, rs_lim_mde = "la planificación del siguiente ensayo (diferencia mínima detectable)")
  })

## Censored values ranked below a common limit: the one-way section does not
## know how Numora ranked them, so it says so.
rscript_register(
  id = "oneway_censored", covers = "oneway", order = 11,
  title = "Un factor con censurados ordenados como empate: no se rehace",
  applies = function(state) {
    !is.null(state$oneway) &&
      length(intersect(state$vars$censored_rank %||% character(0),
                       state$vars$responses)) > 0
  },
  code = function(state) c(
    "## UN FACTOR: no se rehace. Hay respuestas con valores censurados («<LD»)",
    "## ordenados como un empate bajo el límite; esa sustitución es de Numora y",
    "## sus números están en sus tablas.",
    "message(\"Un factor: no se rehace (valores censurados ordenados por Numora).\")"),
  limits = function(state) c(rs_lim_censored = "el análisis de un factor con valores censurados ordenados como empate"))

## ---------------------------------------------------------------------------
## Two factors
## ---------------------------------------------------------------------------

rscript_twoway_code <- function(state) {
  tw <- state$twoway
  o <- state$options %||% analysis_options()
  la <- lapply(tw$results, function(r) if (is.null(r$data$A)) character(0) else levels(r$data$A))
  lb <- lapply(tw$results, function(r) if (is.null(r$data$B)) character(0) else levels(r$data$B))
  fam <- rs_roles(tw$responses, o$roles)
  c(
    "## ===========================================================================",
    paste0("## DOS FACTORES: «", rs_inline(tw$factor1), "» × «", rs_inline(tw$factor2), "», con interacción"),
    "## ===========================================================================",
    rs_comment(c(
      "Pruebas de Welch-James (Johansen, 1980) de los efectos principales y la interacción sobre las medias de celda, cada celda con su varianza. Si alguna celda tiene una sola unidad, o ninguna más de dos, o Welch-James no está definida, la F clásica de tipo III con contrastes de suma cero (car::Anova), la misma hipótesis sobre las medias de celda sin ponderar, como Numora.",
      "Cada término se ajusta entre las respuestas de su familia. Efectos simples y contrastes de interacción: Holm dentro de cada familia de contrastes, con intervalos de Bonferroni; con varias respuestas en una familia corregida con Holm o Bonferroni, cada tipo de contraste se corrige entre todas ellas, con intervalos a 1 − α/M.")),
    paste0("factor_1 <- ", rs_chr(tw$factor1)),
    paste0("factor_2 <- ", rs_chr(tw$factor2)),
    paste0("niveles_1 <- ", rs_named_list(la)),
    paste0("niveles_2 <- ", rs_named_list(lb)),
    paste0("familia_2f <- ", rs_named_chr(fam)),
    r"-{terminos <- NULL; contrastes <- NULL
for (resp in names(niveles_1)) {
  d <- data.frame(y = numero(datos[[resp]]),
                  A = factor(datos[[factor_1]], levels = niveles_1[[resp]]),
                  B = factor(datos[[factor_2]], levels = niveles_2[[resp]]))
  d <- d[complete.cases(d), , drop = FALSE]
  d$A <- droplevels(d$A); d$B <- droplevels(d$B)
  a <- nlevels(d$A); b <- nlevels(d$B)
  if (a < 2 || b < 2) next
  celdas <- table(d$A, d$B)
  if (any(celdas == 0) || nrow(d) <= a * b) next
  # tipo III con contrastes de suma cero: la misma hipótesis (medias de celda
  # sin ponderar) que Welch-James
  clasica <- tryCatch(car::Anova(lm(y ~ A * B, data = d,
                                    contrasts = list(A = "contr.sum", B = "contr.sum")),
                                 type = "III"),
                      error = function(e) NULL)
  if (is.null(clasica)) next
  rejilla <- expand.grid(A = levels(d$A), B = levels(d$B), stringsAsFactors = FALSE)
  rejilla$clave <- paste(rejilla$A, rejilla$B, sep = " | ")
  celda <- factor(paste(d$A, d$B, sep = " | "), levels = rejilla$clave)
  rejilla$n <- as.integer(tapply(d$y, celda, length))
  rejilla$media <- as.numeric(tapply(d$y, celda, mean))
  rejilla$var <- as.numeric(tapply(d$y, celda, function(v) if (length(v) > 1) var(v) else NA_real_))
  fina <- any(celdas == 1)
  solo_pares <- !fina && max(rejilla$n) <= 2
  wj <- NULL
  if (!fina && !solo_pares) {
    wj <- lapply(hipotesis_dos_factores(a, b), function(C)
      welch_james(rejilla$media, rejilla$var, rejilla$n, C))
    if (any(vapply(wj, function(x) is.null(x) || !is.finite(x$p), logical(1)))) wj <- NULL
  }
  gl_res <- clasica["Residuals", "Df"]
  mse <- clasica["Residuals", "Sum Sq"] / gl_res
  tt <- intersect(c("A", "B", "A:B"), rownames(clasica))
  terminos <- rbind(terminos, data.frame(
    Parameter = resp, Term_key = c(A = "main1", B = "main2", `A:B` = "interaction")[tt],
    Df = clasica[tt, "Df"],
    Df_res = if (is.null(wj)) gl_res else sapply(wj[tt], `[[`, "gl2"),
    F_value = if (is.null(wj)) clasica[tt, "F value"] else sapply(wj[tt], `[[`, "F"),
    P_value = if (is.null(wj)) clasica[tt, "Pr(>F)"] else sapply(wj[tt], `[[`, "p"),
    Test_type = if (is.null(wj)) "classical" else "welch_james",
    Family = familia_2f[[resp]], row.names = NULL, stringsAsFactors = FALSE))
  ct <- contrastes_dos_factores(levels(d$A), levels(d$B), rejilla, mse, gl_res,
                                factor_1, factor_2, alpha)
  if (!is.null(ct)) contrastes <- rbind(contrastes, data.frame(Parameter = resp, ct,
                                                               stringsAsFactors = FALSE))
}
## Cada término, ajustado entre las respuestas de su familia
if (!is.null(terminos)) {
  terminos$P_adj <- terminos$P_value
  terminos$P_adjust_method <- "none"
  for (tk in unique(terminos$Term_key)) {
    i <- which(terminos$Term_key == tk)
    aj <- ajuste_familia(terminos$P_value[i], terminos$Family[i])
    terminos$P_adj[i] <- aj$p_adj
    terminos$P_adjust_method[i] <- aj$metodo
  }
}
## Efectos simples y contrastes de interacción: con varias respuestas en una
## familia corregida con Holm o Bonferroni, cada tipo de contraste se corrige
## entre todas ellas (M = sus contrastes de ese tipo), con intervalos a 1 − α/M
if (!is.null(contrastes)) {
  contrastes$P_adjust_method <- ifelse(contrastes$Family_size > 1, "holm", "none")
  familia_c <- unname(familia_2f[contrastes$Parameter])
  for (f in unique(familia_c)) {
    met <- if (f == "exploratory") metodos_ajuste[["exploratory"]] else metodos_ajuste[["confirmatory"]]
    if (!met %in% c("holm", "bonferroni")) next
    for (tipo in unique(contrastes$Family)) {
      i <- which(familia_c == f & contrastes$Family == tipo)
      if (length(unique(contrastes$Parameter[i])) < 2) next
      M <- length(i)
      ok <- i[!is.na(contrastes$P_value[i])]
      contrastes$P_adj[i] <- NA_real_
      contrastes$P_adj[ok] <- p.adjust(contrastes$P_value[ok], method = met, n = M)
      q <- qt(1 - alpha / (2 * M), contrastes$df[i])
      contrastes$CI_low[i] <- contrastes$Estimate[i] - q * contrastes$SE[i]
      contrastes$CI_high[i] <- contrastes$Estimate[i] + q * contrastes$SE[i]
      contrastes$Family_size[i] <- M
      contrastes$P_adjust_method[i] <- met
    }
  }
}
resultados$dos_factores <- list(terminos = terminos, contrastes = contrastes)
}-")
}

rscript_register(
  id = "twoway", covers = "twoway", order = 20,
  title = "Dos factores: Welch-James (o F clásica), efectos simples e interacción",
  code = rscript_twoway_code,
  helpers = c("ajuste_familia", "welch_james", "contraste_celdas"),
  packages = "car",
  limits = function(state) c(rs_lim_twoway = "en dos factores, la eta² parcial (descriptiva), los intervalos de las medias de celda y los diagnósticos"))

## ---------------------------------------------------------------------------
## The same units under several conditions
## ---------------------------------------------------------------------------

rscript_paired_code <- function(state) {
  px <- state$paired
  o <- state$options %||% analysis_options()
  ct <- px$contrasts
  pairs_ab <- unique(ct[, c("Group_a", "Group_b")])
  c(
    "## ===========================================================================",
    paste0("## MEDIDAS REPETIDAS: las mismas unidades («", rs_inline(px$id_col), "») en cada condición de «", rs_inline(px$group), "»"),
    "## ===========================================================================",
    rs_comment(c(
      "Cada contraste b - a usa las unidades medidas en las dos condiciones, sobre sus diferencias dentro de la unidad: t pareada (mean), media recortada de las diferencias (trimmed) o Wilcoxon de rangos con signo con Hodges-Lehmann (rank).",
      if (identical(px$scale, "log")) "Escala logarítmica: se analiza log(b/a) y la estimación y su intervalo se devuelven como cociente b/a.",
      "El p se ajusta en cada familia de respuestas sobre todos sus contrastes, y el intervalo lleva el nivel de ese ajuste.")),
    paste0("grupo_p <- ", rs_chr(px$group)),
    paste0("unidad <- ", rs_chr(px$id_col)),
    paste0("niveles_p <- ", rs_chr(px$levels), "   # la referencia primero"),
    paste0("pares_p <- data.frame(a = ", rs_chr(pairs_ab$Group_a), ", b = ",
           rs_chr(pairs_ab$Group_b), ", stringsAsFactors = FALSE)"),
    paste0("estimando_p <- ", rs_chr(px$estimand)),
    paste0("escala_log <- ", if (identical(px$scale, "log")) "TRUE" else "FALSE"),
    paste0("familia_p <- ", rs_named_chr(rs_roles(px$responses, px$roles))),
    r"-{filas <- list(); difs <- list()
for (resp in names(familia_p)) {
  y <- numero(datos[[resp]])
  id <- trimws(as.character(datos[[unidad]]))
  g <- as.character(datos[[grupo_p]])
  ok <- !is.na(y) & !is.na(g) & !is.na(id) & nzchar(id)
  ancho <- matrix(NA_real_, length(unique(id[ok])), length(niveles_p),
                  dimnames = list(unique(id[ok]), niveles_p))
  for (i in which(ok)) if (g[i] %in% niveles_p) ancho[id[i], g[i]] <- y[i]
  if (escala_log) ancho <- log(ancho)
  for (j in seq_len(nrow(pares_p))) {
    a <- ancho[, pares_p$a[j]]; b <- ancho[, pares_p$b[j]]
    ambos <- !is.na(a) & !is.na(b)
    d <- b[ambos] - a[ambos]
    r <- inferencia_pareada(d, estimando_p, 1 - alpha)
    clave <- paste(resp, j)
    difs[[clave]] <- d
    filas[[clave]] <- data.frame(Parameter = resp,
      Contrast = paste(pares_p$b[j], "−", pares_p$a[j]), n_pairs = sum(ambos),
      Estimate = r$est, P_value = r$p, Family = familia_p[[resp]],
      stringsAsFactors = FALSE)
  }
}
pareado <- do.call(rbind, filas)
aj <- ajuste_familia(pareado$P_value, pareado$Family)
pareado$P_adj <- aj$p_adj; pareado$P_adjust_method <- aj$metodo; pareado$m <- aj$m
pareado$CI_low <- NA_real_; pareado$CI_high <- NA_real_
pareado$Conf_level <- NA_real_; pareado$CI_type <- NA_character_
for (f in unique(pareado$Family)) {
  i <- which(pareado$Family == f & !is.na(pareado$P_value))
  if (!length(i)) next
  nv <- nivel_ic_familia(alpha, pareado$P_adjust_method[i[1]], pareado$m[i[1]],
                         sum(pareado$P_adj[i] < alpha))
  for (k in i) {
    r <- inferencia_pareada(difs[[k]], estimando_p, nv$conf)
    pareado$CI_low[k] <- r$ic[1]; pareado$CI_high[k] <- r$ic[2]
    pareado$Conf_level[k] <- r$nivel; pareado$CI_type[k] <- nv$tipo
  }
}
if (escala_log) for (v in c("Estimate", "CI_low", "CI_high")) pareado[[v]] <- exp(pareado[[v]])
rownames(pareado) <- NULL
resultados$pareado <- list(contrastes = pareado)
}-")
}

rscript_register(
  id = "paired", covers = "paired", order = 30,
  title = "Medidas repetidas: contrastes dentro de las unidades, intervalo, p y ajuste",
  code = rscript_paired_code,
  helpers = c("ajuste_familia", "nivel_ic_familia", "inferencia_pareada"),
  limits = function(state) c(rs_lim_paired = "en medidas repetidas, el método alternativo, la comparación ingenua (como grupos independientes) y la influencia de cada unidad"))

## ---------------------------------------------------------------------------
## Curves of several units over time
## ---------------------------------------------------------------------------

rscript_curves_code <- function(state) {
  cx <- state$curves
  ct <- cx$contrasts
  pairs_ab <- unique(ct[, c("Group_a", "Group_b")])
  c(
    "## ===========================================================================",
    paste0("## CURVAS: varias unidades («", rs_inline(cx$id_col), "») por condición de «", rs_inline(cx$group), "» a lo largo del tiempo"),
    "## ===========================================================================",
    rs_comment(c(
      paste0("El tiempo de cada fila es la columna «", RSCRIPT_TIME_COL, "» del CSV: el que calculó Numora (días desde el primer muestreo de cada unidad, o el orden)."),
      "Cada par de condiciones se compara en nivel (altura de la curva en el tiempo medio) y en tendencia (pendiente media) con un modelo mixto (nlme) y los grados de libertad de las unidades. Si las curvas se curvan (p < 0,05 del término cuadrático) o el modelo no converge, responde el valor de cada unidad, comparado con Welch.",
      "El p se ajusta en cada familia de respuestas y pregunta, y el intervalo lleva el nivel de ese ajuste.")),
    paste0("grupo_c <- ", rs_chr(cx$group)),
    paste0("unidad_c <- ", rs_chr(cx$id_col)),
    paste0("niveles_c <- ", rs_chr(cx$levels), "   # la referencia primero"),
    paste0("pares_c <- data.frame(a = ", rs_chr(pairs_ab$Group_a), ", b = ",
           rs_chr(pairs_ab$Group_b), ", stringsAsFactors = FALSE)"),
    paste0("familia_c <- ", rs_named_chr(rs_roles(cx$responses, cx$roles))),
    paste0("tiempo <- numero(datos[[", rs_chr(RSCRIPT_TIME_COL), "]])"),
    r"-{filas <- list(); guardado <- list()
for (resp in names(familia_c)) {
  y <- numero(datos[[resp]])
  g <- as.character(datos[[grupo_c]])
  u <- trimws(as.character(datos[[unidad_c]]))
  ok <- !is.na(y) & !is.na(g) & g %in% niveles_c & !is.na(u) & nzchar(u) & !is.na(tiempo)
  if (!any(ok)) next
  d <- aggregate(list(y = y[ok]), list(u = u[ok], g = g[ok], t = tiempo[ok]), mean)
  d$g <- droplevels(factor(d$g, levels = niveles_c))
  d$u <- factor(d$u)
  d <- d[order(d$g, d$u, d$t), ]
  t_centro <- mean(d$t)
  d$tc <- d$t - t_centro
  uv <- valores_unidad(d, t_centro)
  fm <- ajuste_curvas(d)
  if (isTRUE(p_curvatura(d) < 0.05)) fm <- NULL   # curvas curvadas: el valor de cada unidad
  gl <- nlevels(d$u) - nlevels(d$g)
  guardado[[resp]] <- list(fm = fm, gl = gl, uv = uv)
  for (q in c("level", "trend")) {
    col <- if (q == "level") "Level" else "Slope"
    for (j in seq_len(nrow(pares_c))) {
      a <- pares_c$a[j]; b <- pares_c$b[j]
      nv <- welch_simple(uv[[col]][uv$Group == a], uv[[col]][uv$Group == b], 1 - alpha)
      k <- if (is.null(fm)) rep(NA_real_, 4) else contraste_curvas(fm, a, b, q, gl, 1 - alpha)
      modelo <- !is.null(fm) && is.finite(k[4])
      filas[[length(filas) + 1]] <- data.frame(Parameter = resp, Question = q,
        Contrast = paste(b, "−", a), Group_a = a, Group_b = b,
        Method = if (modelo) fm$metodo else "units",
        Estimate = if (modelo) k[1] else nv[1], P_value = if (modelo) k[4] else nv[4],
        Family = familia_c[[resp]], stringsAsFactors = FALSE)
    }
  }
}
curvas <- do.call(rbind, filas)
curvas$P_adj <- NA_real_; curvas$P_adjust_method <- NA_character_; curvas$m <- NA_integer_
curvas$CI_low <- NA_real_; curvas$CI_high <- NA_real_
curvas$Conf_level <- NA_real_; curvas$CI_type <- NA_character_
for (q in unique(curvas$Question)) {
  iq <- which(curvas$Question == q)
  aj <- ajuste_familia(curvas$P_value[iq], curvas$Family[iq])
  curvas$P_adj[iq] <- aj$p_adj; curvas$P_adjust_method[iq] <- aj$metodo; curvas$m[iq] <- aj$m
  for (f in unique(curvas$Family[iq])) {
    i <- iq[curvas$Family[iq] == f & !is.na(curvas$P_value[iq])]
    if (!length(i)) next
    nv <- nivel_ic_familia(alpha, curvas$P_adjust_method[i[1]], curvas$m[i[1]],
                           sum(curvas$P_adj[i] < alpha))
    for (k in i) {
      s <- guardado[[curvas$Parameter[k]]]
      ic <- if (curvas$Method[k] == "units") {
        col <- if (q == "level") "Level" else "Slope"
        welch_simple(s$uv[[col]][s$uv$Group == curvas$Group_a[k]],
                     s$uv[[col]][s$uv$Group == curvas$Group_b[k]], nv$conf)[2:3]
      } else {
        contraste_curvas(s$fm, curvas$Group_a[k], curvas$Group_b[k], q, s$gl, nv$conf)[2:3]
      }
      curvas$CI_low[k] <- ic[1]; curvas$CI_high[k] <- ic[2]
      curvas$Conf_level[k] <- nv$conf; curvas$CI_type[k] <- nv$tipo
    }
  }
}
rownames(curvas) <- NULL
resultados$curvas <- list(contrastes = curvas)
}-")
}

rscript_register(
  id = "curves", covers = "curves", order = 40,
  title = "Curvas: nivel y tendencia con el modelo mixto (o el valor de cada unidad), p y ajuste",
  code = rscript_curves_code,
  helpers = c("ajuste_familia", "nivel_ic_familia", "welch_simple", "ajuste_curvas"),
  packages = "nlme",
  limits = function(state) c(rs_lim_curves = "en las curvas, las rectas ajustadas del gráfico, las desviaciones típicas del modelo y la comparación alternativa por el valor de cada unidad cuando responde el modelo"))

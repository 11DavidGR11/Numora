## ---------------------------------------------------------------------------
## rscript_nonlinear.R -- the sections of the reproducible R script for the
## non-linear curves of stats_nonlinear.R (tanda 2a, N18): the modified
## Gompertz of each unit over time, and the dose–response curves (4PL or
## Monod) of each condition. (UTF-8)
##
## Both sections write R code that repeats, with base R and stats only, the
## arithmetic of stats_nonlinear.R: the same curves, the same starting values
## (from the data, then the same small grid, ordered by their residual sum of
## squares), the same nls() control and the same choice of the fit with the
## smallest residual sum of squares among those that converge. So the script
## lands on the same optimum as the app.
##
## Why a tolerance, then: the script reads the analysed data from a CSV, where
## the numbers are written with 15 significant digits (and the time of every
## row, a difference of dates, may lose its last bits there). nls() is
## deterministic and its iterations depend smoothly on the data, so a change
## of 1e-15 in the data moves the fitted parameters by orders of magnitude
## less than the 1e-6 relative the tests allow; but nls() stops at its
## relative-offset criterion (1e-5 by default), not at the exact optimum, so a
## bit-for-bit equality is not promised. The p-values, adjusted p-values and
## (profile) intervals, smooth functions of the fits, are compared to the same
## tolerance.
##
## The helper code is kept in raw strings, r"-{ ... }-", so that it reads as
## the R it is; the helpers and the comments of the generated script are in
## Spanish, for the lab that will read them. Checked against the app by
## Developer/Numora/tests/testthat/test-guion-r-nonlinear.R.
## ---------------------------------------------------------------------------

#' The column with the numeric dose of every row (dose_values() of the dose
#' column, as Numora read it), added to the exported data.
RSCRIPT_DOSE_COL <- "numora_dosis"

## ---------------------------------------------------------------------------
## Helpers
## ---------------------------------------------------------------------------

rscript_helper("nl_curvas", r"-{
## Curvas no lineales (las de Numora):
##   4PL      y = c + (d - c) / (1 + (x / CE50)^b), con b = exp(lb) > 0 y
##            log CE50 = le; en la dosis 0 vale d
##   Monod    mu = mu_max S / (Ks + S), con Ks = exp(lk) > 0
##   Gompertz modificada de Zwietering et al. (1990),
##            y = P exp(-exp(Rm e / P (lambda - t) + 1)), con P = exp(lp) y
##            Rm = exp(lr)
curva_4pl <- function(x, c, d, lb, le) {
  z <- exp(exp(lb) * (log(pmax(x, .Machine$double.xmin)) - le))
  z[x <= 0] <- 0
  c + (d - c) / (1 + z)
}
curva_monod <- function(s, mu, lk) mu * s / (exp(lk) + s)
curva_gompertz <- function(t, lp, lr, lam) {
  P <- exp(lp)
  P * exp(-exp(exp(lr) * exp(1) / P * (lam - t) + 1))
}
## Suma de cuadrados residual de una curva en unos parámetros (Inf si no se
## puede evaluar).
sce_curva <- function(f, x, y, p) {
  v <- tryCatch(do.call(f, c(list(x), p)), error = function(e) NA_real_)
  r <- sum((y - v)^2)
  if (is.finite(r)) r else Inf
}
## Valores iniciales ordenados por su suma de cuadrados (a igualdad, el
## calculado de los datos primero); fuera los que no se pueden evaluar.
ordenar_inicios <- function(f, x, y, inicios) {
  inicios <- inicios[!vapply(inicios, function(s) any(!is.finite(unlist(s))), logical(1))]
  if (!length(inicios)) return(list())
  sce <- vapply(inicios, function(s) sce_curva(f, x, y, s), numeric(1))
  inicios[order(sce, seq_along(sce))][is.finite(sort(sce))]
}
## nls() desde los mejores valores iniciales (hasta `intentos`); se queda con
## el ajuste de menor suma de cuadrados entre los que convergen, NULL si no
## converge ninguno. Un ajuste con covarianza singular no cuenta.
ajuste_nls <- function(formula, datos_ajuste, inicios, intentos = 4L) {
  mejor <- NULL
  for (s in utils::head(inicios, intentos)) {
    f <- tryCatch(suppressWarnings(nls(
      formula, data = datos_ajuste, start = s,
      control = nls.control(maxiter = 200, minFactor = 1e-10, warnOnly = FALSE))),
      error = function(e) NULL)
    if (is.null(f)) next
    v <- tryCatch(vcov(f), error = function(e) NULL)
    if (is.null(v) || any(!is.finite(v)) || any(diag(v) <= 0)) next
    if (is.null(mejor) || deviance(f) < deviance(mejor) - 1e-12) mejor <- f
  }
  mejor
}
## Intervalo de verosimilitud perfilada de un parámetro (confint de nls); si el
## perfil falla, el de Wald con t y los gl residuales.
ic_nls <- function(fit, parm, conf) {
  pr <- tryCatch(suppressWarnings(suppressMessages(
    confint(fit, parm = parm, level = conf))), error = function(e) NULL)
  if (!is.null(pr) && length(pr) == 2 && any(is.finite(pr))) {
    return(structure(as.numeric(pr), metodo = "profile"))
  }
  est <- coef(fit)[[parm]]
  ee <- sqrt(vcov(fit)[parm, parm])
  q <- qt(1 - (1 - conf) / 2, df.residual(fit))
  structure(c(est - q * ee, est + q * ee), metodo = "wald")
}
}-")

rscript_helper("nl_dosis", r"-{
## Valores iniciales de la 4PL: las mesetas de las medias de la dosis menor y
## la mayor; pendiente y log CE50 de la recta de logit((m - c) / (d - c))
## frente a log dosis; luego una rejilla de pendientes y CE50.
inicios_4pl <- function(x, y) {
  m <- tapply(y, x, mean); xx <- as.numeric(names(m))
  d0 <- unname(m[which.min(xx)]); c0 <- unname(m[which.max(xx)])
  if (!is.finite(d0 - c0) || abs(d0 - c0) < 1e-10 * max(1, abs(d0))) return(list())
  pos <- xx > 0
  if (sum(pos) < 2) return(list())
  frac <- (m - c0) / (d0 - c0)
  usa <- pos & frac > 0.02 & frac < 0.98
  b0 <- NA_real_; le0 <- NA_real_
  if (sum(usa) >= 2) {
    cf <- coef(lm(log(1 / frac[usa] - 1) ~ log(xx[usa])))
    if (all(is.finite(cf)) && cf[2] > 0) { b0 <- cf[2]; le0 <- -cf[1] / cf[2] }
  }
  lx <- log(xx[pos])
  if (!is.finite(b0)) {
    b0 <- 1
    le0 <- lx[which.min(abs(frac[pos] - 0.5))]
  }
  inicio <- list(c = c0, d = d0, lb = log(b0), le = unname(le0))
  medios <- unique(c(lx, (utils::head(sort(lx), -1) + utils::tail(sort(lx), -1)) / 2))
  rejilla <- expand.grid(lb = log(c(0.5, 1, 2, 4)), le = medios)
  c(list(inicio), lapply(seq_len(nrow(rejilla)), function(i) {
    list(c = c0, d = d0, lb = rejilla$lb[i], le = rejilla$le[i])
  }))
}
## Valores iniciales de Monod: mu_max algo por encima de la mayor media, Ks
## donde las medias cruzan su mitad; luego una rejilla.
inicios_monod <- function(s, y) {
  m <- tapply(y, s, mean); ss <- as.numeric(names(m))
  tope <- max(m)
  if (!is.finite(tope) || tope <= 0) return(list())
  pos <- ss > 0
  if (sum(pos) < 2) return(list())
  mu0 <- 1.1 * tope
  mitad <- which(m >= mu0 / 2 & pos)
  ks0 <- if (length(mitad)) ss[min(mitad)] else median(ss[pos])
  inicio <- list(mu = mu0, lk = log(ks0))
  rejilla <- expand.grid(mu = tope * c(1, 1.5, 2, 4), lk = log(ss[pos]))
  c(list(inicio), lapply(seq_len(nrow(rejilla)), function(i) list(mu = rejilla$mu[i], lk = rejilla$lk[i])))
}
## Falta de ajuste de la curva frente a las medias de cada dosis (error puro),
## si alguna dosis tiene réplicas y hay más dosis que parámetros.
falta_ajuste <- function(fit, x, y) {
  k <- length(unique(x)); n <- length(y); p <- length(coef(fit))
  sspe <- sum(tapply(y, x, function(v) sum((v - mean(v))^2)))
  glpe <- n - k
  if (k <= p || glpe < 1 || sspe <= 0) return(NA_real_)
  sce <- deviance(fit)
  f <- ((sce - sspe) / (k - p)) / (sspe / glpe)
  pf(max(0, f), k - p, glpe, lower.tail = FALSE)
}
## Mínimo de dosis distintas: 5 para la 4PL, 4 para Monod.
MIN_DOSIS <- c("4pl" = 5L, monod = 4L)
## La curva de una condición: el ajuste y la tabla de sus parámetros.
ajuste_dosis <- function(x, y, modelo, conf) {
  ok <- is.finite(x) & is.finite(y)
  x <- x[ok]; y <- y[ok]
  nd <- length(unique(x))
  if (nd < MIN_DOSIS[[modelo]]) return(list(fit = NULL, motivo = "too_few", n = length(y), n_dosis = nd))
  dd <- data.frame(x = x, y = y)
  if (modelo == "4pl") {
    ini <- ordenar_inicios(curva_4pl, x, y, inicios_4pl(x, y))
    fit <- if (length(ini)) ajuste_nls(y ~ curva_4pl(x, c, d, lb, le), dd, ini)
  } else {
    ini <- ordenar_inicios(curva_monod, x, y, inicios_monod(x, y))
    fit <- if (length(ini)) ajuste_nls(y ~ curva_monod(x, mu, lk), dd, ini)
  }
  if (is.null(fit)) return(list(fit = NULL, motivo = "no_fit", n = length(y), n_dosis = nd))
  cf <- coef(fit); ee <- sqrt(diag(vcov(fit)))
  q <- qt(1 - (1 - conf) / 2, df.residual(fit))
  wald <- function(p) c(cf[[p]] - q * ee[[p]], cf[[p]] + q * ee[[p]])
  if (modelo == "4pl") {
    ic_le <- ic_nls(fit, "le", conf)
    tabla <- data.frame(
      Term = c("ec50", "top", "bottom", "hill"),
      Estimate = c(exp(cf[["le"]]), cf[["d"]], cf[["c"]], exp(cf[["lb"]])),
      SE = c(exp(cf[["le"]]) * ee[["le"]], ee[["d"]], ee[["c"]], exp(cf[["lb"]]) * ee[["lb"]]),
      CI_low = c(exp(ic_le[1]), wald("d")[1], wald("c")[1], exp(wald("lb")[1])),
      CI_high = c(exp(ic_le[2]), wald("d")[2], wald("c")[2], exp(wald("lb")[2])),
      CI_method = c(attr(ic_le, "metodo"), "wald", "wald", "wald"),
      stringsAsFactors = FALSE)
  } else {
    ic_lk <- ic_nls(fit, "lk", conf)
    ic_mu <- ic_nls(fit, "mu", conf)
    tabla <- data.frame(
      Term = c("mumax", "ks"),
      Estimate = c(cf[["mu"]], exp(cf[["lk"]])),
      SE = c(ee[["mu"]], exp(cf[["lk"]]) * ee[["lk"]]),
      CI_low = c(ic_mu[1], exp(ic_lk[1])), CI_high = c(ic_mu[2], exp(ic_lk[2])),
      CI_method = c(attr(ic_mu, "metodo"), attr(ic_lk, "metodo")),
      stringsAsFactors = FALSE)
  }
  list(fit = fit, tabla = tabla, n = length(y), n_dosis = nd,
       gl = df.residual(fit), sigma = summary(fit)$sigma,
       falta = falta_ajuste(fit, x, y),
       r2 = 1 - deviance(fit) / sum((y - mean(y))^2))
}
## Pregunta de cada par de condiciones: la CE50 de la 4PL (cociente), y mu_max
## (diferencia) y Ks (cociente) de Monod; su parámetro en la escala del ajuste.
PREGUNTAS_NL <- list("4pl" = "ec50", monod = c("mumax", "ks"))
parametro_pregunta <- function(q) switch(q, ec50 = "le", mumax = "mu", ks = "lk")
pregunta_cociente <- function(q) q %in% c("ec50", "ks")
## Dos condiciones ajustadas juntas: cada parámetro propio salvo el de la
## pregunta, que en b es el de a más delta. Prueba F de delta = 0 (modelos
## anidados, suma de cuadrados extra) y, con el mismo ajuste, el intervalo
## perfilado de delta.
ajuste_par <- function(xa, ya, xb, yb, fa, fb, modelo, pregunta) {
  dd <- data.frame(x = c(xa, xb), y = c(ya, yb),
                   k = rep(1:2, c(length(xa), length(xb))))
  dd$I <- as.numeric(dd$k == 2)
  ca <- coef(fa$fit); cb <- coef(fb$fit)
  parm <- parametro_pregunta(pregunta)
  otros <- setdiff(names(ca), parm)
  ini_otros <- lapply(setNames(otros, otros), function(p) c(ca[[p]], cb[[p]]))
  if (modelo == "4pl") {
    f1 <- y ~ curva_4pl(x, c[k], d[k], lb[k], le + delta * I)
    f0 <- y ~ curva_4pl(x, c[k], d[k], lb[k], le)
  } else if (pregunta == "mumax") {
    f1 <- y ~ curva_monod(x, mu + delta * I, lk[k])
    f0 <- y ~ curva_monod(x, mu, lk[k])
  } else {
    f1 <- y ~ curva_monod(x, mu[k], lk + delta * I)
    f0 <- y ~ curva_monod(x, mu[k], lk)
  }
  s1 <- c(ini_otros, setNames(list(ca[[parm]], cb[[parm]] - ca[[parm]]), c(parm, "delta")))
  s0a <- c(ini_otros, setNames(list(ca[[parm]]), parm))
  s0b <- c(ini_otros, setNames(list(cb[[parm]]), parm))
  s0m <- c(ini_otros, setNames(list((ca[[parm]] + cb[[parm]]) / 2), parm))
  completo <- ajuste_nls(f1, dd, list(s1), intentos = 1L)
  nulo <- ajuste_nls(f0, dd, list(s0m, s0a, s0b), intentos = 3L)
  if (is.null(completo) || is.null(nulo)) return(NULL)
  sce1 <- deviance(completo); sce0 <- max(deviance(nulo), sce1)
  gl1 <- df.residual(completo)
  f <- (sce0 - sce1) / (sce1 / gl1)
  list(completo = completo, F = f, gl = gl1, p = pf(f, 1, gl1, lower.tail = FALSE),
       est = coef(completo)[["delta"]])
}
}-", needs = "nl_curvas")

rscript_helper("nl_gompertz", r"-{
## Valores iniciales de la Gompertz de una unidad: P algo por encima del mayor
## valor, Rm el mayor paso entre muestreos seguidos, lambda donde la tangente
## en ese paso corta el cero; luego una rejilla.
inicios_gompertz <- function(t, y) {
  m <- tapply(y, t, mean); tt <- as.numeric(names(m))
  tope <- max(m)
  if (!is.finite(tope) || tope <= 0 || length(tt) < 3) return(list())
  pend <- diff(m) / diff(tt)
  j <- which.max(pend)
  r0 <- pend[j]
  if (!is.finite(r0) || r0 <= 0) return(list())
  tm <- (tt[j] + tt[j + 1]) / 2; ym <- (m[j] + m[j + 1]) / 2
  lam0 <- unname(tm - ym / r0)
  lam0 <- min(max(lam0, min(tt) - diff(range(tt))), max(tt))
  inicio <- list(lp = log(1.05 * tope), lr = log(unname(r0)), lam = lam0)
  rejilla <- expand.grid(P = tope * c(1, 1.3, 2), R = unname(r0) * c(0.5, 1, 2),
                         lam = unique(c(lam0, 0, min(tt), tm)))
  c(list(inicio), lapply(seq_len(nrow(rejilla)), function(i) {
    list(lp = log(rejilla$P[i]), lr = log(rejilla$R[i]), lam = rejilla$lam[i])
  }))
}
## La Gompertz de una unidad (al menos 5 tiempos distintos): c(P, Rm, lambda)
## o NULL si no converge.
ajuste_gompertz <- function(t, y) {
  ok <- is.finite(t) & is.finite(y)
  t <- t[ok]; y <- y[ok]
  if (length(unique(t)) < 5) return(NULL)
  ini <- ordenar_inicios(curva_gompertz, t, y, inicios_gompertz(t, y))
  if (!length(ini)) return(NULL)
  fit <- ajuste_nls(y ~ curva_gompertz(t, lp, lr, lam), data.frame(t = t, y = y), ini)
  if (is.null(fit)) return(NULL)
  cf <- coef(fit)
  c(P = exp(cf[["lp"]]), Rm = exp(cf[["lr"]]), lambda = cf[["lam"]])
}
## Unidades que no producen: su valor final (el del último muestreo) queda por
## debajo de pct % de la media final del grupo que más produce.
sin_produccion <- function(d, pct) {
  ok <- is.finite(d$t) & is.finite(d$y)
  x <- d[ok, , drop = FALSE]
  uds <- split(x, x$u, drop = TRUE)
  final <- vapply(uds, function(z) z$y[which.max(z$t)], numeric(1))
  grp <- vapply(uds, function(z) as.character(z$g[1]), character(1))
  medias <- tapply(final, grp, mean)
  tope <- if (length(medias)) max(medias) else NA_real_
  umbral <- if (is.finite(tope) && tope > 0 && pct > 0) pct / 100 * tope else NA_real_
  list(final = final, umbral = umbral,
       cero = if (is.finite(umbral)) names(final)[final < umbral] else character(0))
}
## Valores de un parámetro en un grupo que entran en la comparación: las
## unidades con curva y, para P, las que no producen con P = 0.
valores_gz <- function(u, termino, grupo) {
  x <- u[u$Group == grupo, , drop = FALSE]
  v <- x[[termino]][x$Status == "ok"]
  if (identical(termino, "P")) v <- c(v, rep(0, sum(x$Status == "no_production")))
  v
}
}-", needs = "nl_curvas")

## ---------------------------------------------------------------------------
## Gompertz of each unit over time
## ---------------------------------------------------------------------------

#' The time of every row (curves_time()) for the Gompertz curves, added to the
#' exported data under the name the curves section uses.
rscript_gompertz_data <- function(state, d) {
  v <- state$vars
  tm <- curves_time(state$data, v$group, v$id_col, state$unit$structure$time_cols,
                    v$order_col)
  if (is.null(tm)) return(d)
  d[[RSCRIPT_TIME_COL]] <- tm$t
  d
}

rscript_gompertz_code <- function(state) {
  nx <- state$nonlinear
  ct <- nx$contrasts
  pairs_ab <- if (!is.null(ct)) unique(ct[, c("Group_a", "Group_b")]) else
    data.frame(Group_a = character(0), Group_b = character(0))
  c(
    "## ===========================================================================",
    paste0("## GOMPERTZ: la curva de cada unidad («", rs_inline(nx$id_col), "») a lo largo del tiempo, por condición de «", rs_inline(nx$group), "»"),
    "## ===========================================================================",
    rs_comment(c(
      paste0("El tiempo de cada fila es la columna «", RSCRIPT_TIME_COL, "» del CSV: el que calculó Numora (días desde el primer muestreo de cada unidad, o el orden)."),
      "Cada unidad se ajusta con la Gompertz modificada (nls, los mismos valores iniciales y el mismo control que Numora). P, Rm y lambda se comparan entre condiciones con Welch sobre los valores de las unidades (b - a).",
      paste0("Una unidad cuyo valor final queda por debajo del ", format(nx$zero_pct), " % de la media final del grupo que más produce no produce: entra en P con P = 0 y queda fuera de Rm y lambda. Un par con un grupo que perdió unidades sin curva (nls no converge) no se prueba."),
      "Corrección conjunta: la familia de cada respuesta reúne los tres parámetros de todos los pares de todas sus respuestas, y su ajuste (Holm en las confirmatorias, BH en la exploratoria) los cubre a la vez; el intervalo lleva el nivel de ese ajuste.")),
    paste0("grupo_g <- ", rs_chr(nx$group)),
    paste0("unidad_g <- ", rs_chr(nx$id_col)),
    paste0("niveles_g <- ", rs_chr(nx$levels), "   # la referencia primero"),
    paste0("pares_g <- data.frame(a = ", rs_chr(pairs_ab$Group_a), ", b = ",
           rs_chr(pairs_ab$Group_b), ", stringsAsFactors = FALSE)"),
    paste0("familia_g <- ", rs_named_chr(rs_roles(nx$responses, nx$roles))),
    paste0("pct_cero <- ", rs_num(nx$zero_pct), "   # umbral de «no produce», en % (0 = sin la regla)"),
    paste0("tiempo_g <- numero(datos[[", rs_chr(RSCRIPT_TIME_COL), "]])"),
    r"-{unidades_g <- list(); resumen_g <- list(); filas <- list()
for (resp in names(familia_g)) {
  y <- numero(datos[[resp]])
  g <- as.character(datos[[grupo_g]])
  u <- trimws(as.character(datos[[unidad_g]]))
  ok <- !is.na(y) & !is.na(g) & g %in% niveles_g & !is.na(u) & nzchar(u) & !is.na(tiempo_g)
  if (!any(ok)) next
  d <- aggregate(list(y = y[ok]), list(u = u[ok], g = g[ok], t = tiempo_g[ok]), mean)
  d$g <- droplevels(factor(d$g, levels = niveles_g))
  d$u <- factor(d$u)
  d <- d[order(d$g, d$u, d$t), ]
  np <- sin_produccion(d, pct_cero)
  uv <- do.call(rbind, lapply(split(d, d$u, drop = TRUE), function(x) {
    id <- as.character(x$u[1])
    nada <- id %in% np$cero
    f <- if (nada) NULL else ajuste_gompertz(x$t, x$y)
    data.frame(Parameter = resp, Group = as.character(x$g[1]), Unit = id,
               n_points = nrow(x), Final = unname(np$final[id]),
               Status = if (nada) "no_production" else if (is.null(f)) {
                 if (length(unique(x$t)) < 5) "too_few" else "no_fit"
               } else "ok",
               P = if (nada) 0 else if (is.null(f)) NA_real_ else f[["P"]],
               Rm = if (is.null(f)) NA_real_ else f[["Rm"]],
               lambda = if (is.null(f)) NA_real_ else f[["lambda"]],
               stringsAsFactors = FALSE)
  }))
  rownames(uv) <- NULL
  unidades_g[[resp]] <- uv
  for (l in levels(d$g)) for (tm in c("P", "Rm", "lambda")) {
    v <- valores_gz(uv, tm, l)
    resumen_g[[length(resumen_g) + 1]] <- data.frame(Parameter = resp, Group = l, Term = tm,
      n = length(v), Mean = if (length(v)) mean(v) else NA_real_,
      SD = if (length(v) > 1) sd(v) else NA_real_, stringsAsFactors = FALSE)
  }
  perdidos <- unique(uv$Group[uv$Status == "no_fit"])
  for (tm in c("P", "Rm", "lambda")) for (j in seq_len(nrow(pares_g))) {
    a <- pares_g$a[j]; b <- pares_g$b[j]
    va <- valores_gz(uv, tm, a); vb <- valores_gz(uv, tm, b)
    bloqueado <- any(c(a, b) %in% perdidos)
    nv <- if (bloqueado) rep(NA_real_, 4) else welch_simple(va, vb, 1 - alpha)
    filas[[length(filas) + 1]] <- data.frame(Parameter = resp, Question = tm,
      Contrast = paste(b, "−", a), Group_a = a, Group_b = b,
      n_a = length(va), n_b = length(vb),
      Status = if (bloqueado) "units_lost" else "ok",
      Estimate = nv[1], P_value = nv[4], CI_low = nv[2], CI_high = nv[3],
      Family = familia_g[[resp]], stringsAsFactors = FALSE)
  }
}
gompertz <- do.call(rbind, filas)
if (!is.null(gompertz)) {
  ## los tres parámetros de todos los pares de todas las respuestas de una
  ## familia, corregidos juntos
  aj <- ajuste_familia(gompertz$P_value, gompertz$Family)
  gompertz$P_adj <- aj$p_adj; gompertz$P_adjust_method <- aj$metodo; gompertz$m <- aj$m
  gompertz$Conf_level <- 1 - alpha; gompertz$CI_type <- NA_character_
  for (f in unique(gompertz$Family)) {
    i <- which(gompertz$Family == f & !is.na(gompertz$P_value))
    if (!length(i)) next
    nv <- nivel_ic_familia(alpha, gompertz$P_adjust_method[i[1]], gompertz$m[i[1]],
                           sum(gompertz$P_adj[i] < alpha))
    for (k in i) {
      uv <- unidades_g[[gompertz$Parameter[k]]]
      ic <- welch_simple(valores_gz(uv, gompertz$Question[k], gompertz$Group_a[k]),
                         valores_gz(uv, gompertz$Question[k], gompertz$Group_b[k]), nv$conf)
      gompertz$CI_low[k] <- ic[2]; gompertz$CI_high[k] <- ic[3]
      gompertz$Conf_level[k] <- nv$conf; gompertz$CI_type[k] <- nv$tipo
    }
  }
  rownames(gompertz) <- NULL
}
unidades_g <- do.call(rbind, unidades_g); rownames(unidades_g) <- NULL
resumen_g <- do.call(rbind, resumen_g)
resultados$gompertz <- list(unidades = unidades_g, resumen = resumen_g,
                            contrastes = gompertz)
}-")
}

rscript_register(
  id = "gompertz", covers = "nonlinear", order = 110,
  title = "Gompertz de cada unidad: P, Rm y lambda, comparación de Welch, intervalo, p y ajuste conjunto",
  code = rscript_gompertz_code,
  applies = function(state) identical(state$nonlinear$kind, "gompertz"),
  helpers = c("ajuste_familia", "nivel_ic_familia", "welch_simple", "nl_curvas", "nl_gompertz"),
  data = rscript_gompertz_data,
  limits = function(state) c(rs_lim_gompertz = "en las curvas de Gompertz, las curvas medias del gráfico y los avisos (retardo negativo, pocas unidades, unidades sin curva)"))

## ---------------------------------------------------------------------------
## Dose–response curves (4PL or Monod) by condition
## ---------------------------------------------------------------------------

#' The numeric dose of every row, as Numora read it from the dose column.
rscript_nonlinear_dose_data <- function(state, d) {
  x <- state$nonlinear$x
  if (length(x) != nrow(d)) return(d)
  d[[RSCRIPT_DOSE_COL]] <- unname(x)
  d
}

rscript_nonlinear_dose_code <- function(state) {
  nx <- state$nonlinear
  model_txt <- c("4pl" = "la curva log-logística de 4 parámetros (4PL); la pregunta entre condiciones es el cociente de las CE50",
                 monod = "la curva de Monod; las preguntas entre condiciones son la diferencia de mu_max y el cociente de Ks")[[nx$model]]
  c(
    "## ===========================================================================",
    paste0("## CURVAS DOSIS-RESPUESTA: las respuestas frente a la dosis «", rs_inline(nx$group), "»",
           if (!is.null(nx$condition)) paste0(", por condición de «", rs_inline(nx$condition), "»")),
    "## ===========================================================================",
    rs_comment(c(
      paste0("Cada condición se ajusta con ", model_txt, " (nls, los mismos valores iniciales y el mismo control que Numora). La CE50 y Ks llevan el intervalo de verosimilitud perfilada (el de Wald si el perfil falla); los demás parámetros, el de Wald."),
      paste0("La dosis de cada fila es la columna «", RSCRIPT_DOSE_COL, "» del CSV: el número que Numora leyó de la columna de la dosis."),
      "Cada par de condiciones se ajusta junto, con el parámetro de la pregunta escrito como el de a más una diferencia en b: la prueba F de modelos anidados da el p, y el intervalo perfilado de esa diferencia, el intervalo. El p se ajusta en cada familia de respuestas y pregunta, y el intervalo lleva el nivel de ese ajuste.")),
    paste0("dosis_nl <- numero(datos[[", rs_chr(RSCRIPT_DOSE_COL), "]])"),
    paste0("condicion_nl <- ", rs_chr(nx$condition %||% NA_character_), "   # NA = una sola curva"),
    paste0("condiciones_nl <- ", rs_chr(nx$conditions), "   # la referencia primero"),
    paste0("modelo_nl <- ", rs_chr(nx$model)),
    paste0("familia_nl <- ", rs_named_chr(rs_roles(nx$responses, nx$roles))),
    r"-{cond <- if (is.na(condicion_nl)) rep("", nrow(datos)) else as.character(datos[[condicion_nl]])
parametros <- list(); ajustes <- list(); guardado <- list()
for (resp in names(familia_nl)) {
  y <- numero(datos[[resp]])
  for (cl in condiciones_nl) {
    i <- cond == cl & is.finite(dosis_nl) & is.finite(y)
    f <- ajuste_dosis(dosis_nl[i], y[i], modelo_nl, conf)
    guardado[[paste(resp, cl, sep = "\r")]] <- list(fit = f, x = dosis_nl[i], y = y[i])
    ajustes[[length(ajustes) + 1]] <- data.frame(Parameter = resp, Condition = cl,
      Status = if (is.null(f$fit)) f$motivo else "ok", n = f$n, n_doses = f$n_dosis,
      df = if (is.null(f$fit)) NA_real_ else f$gl,
      Sigma = if (is.null(f$fit)) NA_real_ else f$sigma,
      R2 = if (is.null(f$fit)) NA_real_ else f$r2,
      LOF_p = if (is.null(f$fit)) NA_real_ else f$falta,
      Family = familia_nl[[resp]], stringsAsFactors = FALSE)
    if (is.null(f$fit)) next
    parametros[[length(parametros) + 1]] <- cbind(Parameter = resp, Condition = cl, f$tabla,
                                                  Conf_level = conf, stringsAsFactors = FALSE)
  }
}
parametros <- do.call(rbind, parametros); ajustes <- do.call(rbind, ajustes)
## Las condiciones comparadas, pregunta a pregunta (b frente a a)
contrastes_nl <- NULL
if (length(condiciones_nl) > 1) {
  pares <- combn(condiciones_nl, 2)
  filas <- list(); conjuntos <- list()
  for (resp in names(familia_nl)) for (q in PREGUNTAS_NL[[modelo_nl]]) for (j in seq_len(ncol(pares))) {
    a <- pares[1, j]; b <- pares[2, j]
    sa <- guardado[[paste(resp, a, sep = "\r")]]; sb <- guardado[[paste(resp, b, sep = "\r")]]
    pj <- if (!is.null(sa$fit$fit) && !is.null(sb$fit$fit)) {
      ajuste_par(sa$x, sa$y, sb$x, sb$y, sa$fit, sb$fit, modelo_nl, q)
    }
    conjuntos[[length(conjuntos) + 1]] <- pj
    filas[[length(filas) + 1]] <- data.frame(Parameter = resp, Question = q,
      Contrast = paste(b, if (pregunta_cociente(q)) "/" else "−", a),
      Group_a = a, Group_b = b, Status = if (is.null(pj)) "no_fit" else "ok",
      Estimate = if (is.null(pj)) NA_real_ else if (pregunta_cociente(q)) exp(pj$est) else pj$est,
      F = if (is.null(pj)) NA_real_ else pj$F, df = if (is.null(pj)) NA_real_ else pj$gl,
      P_value = if (is.null(pj)) NA_real_ else pj$p,
      Family = familia_nl[[resp]], stringsAsFactors = FALSE)
  }
  contrastes_nl <- do.call(rbind, filas)
  contrastes_nl$P_adj <- NA_real_; contrastes_nl$P_adjust_method <- NA_character_
  contrastes_nl$m <- NA_integer_; contrastes_nl$Conf_level <- NA_real_
  contrastes_nl$CI_type <- NA_character_; contrastes_nl$CI_method <- NA_character_
  contrastes_nl$CI_low <- NA_real_; contrastes_nl$CI_high <- NA_real_
  for (q in unique(contrastes_nl$Question)) {
    iq <- which(contrastes_nl$Question == q)
    aj <- ajuste_familia(contrastes_nl$P_value[iq], contrastes_nl$Family[iq])
    contrastes_nl$P_adj[iq] <- aj$p_adj; contrastes_nl$P_adjust_method[iq] <- aj$metodo
    contrastes_nl$m[iq] <- aj$m
    for (f in unique(contrastes_nl$Family[iq])) {
      i <- iq[contrastes_nl$Family[iq] == f & !is.na(contrastes_nl$P_value[iq])]
      if (!length(i)) next
      nv <- nivel_ic_familia(alpha, contrastes_nl$P_adjust_method[i[1]], contrastes_nl$m[i[1]],
                             sum(contrastes_nl$P_adj[i] < alpha))
      for (k in i) {
        ic <- ic_nls(conjuntos[[k]]$completo, "delta", nv$conf)
        met <- attr(ic, "metodo")
        if (pregunta_cociente(contrastes_nl$Question[k])) ic <- exp(ic)
        contrastes_nl$CI_low[k] <- ic[1]; contrastes_nl$CI_high[k] <- ic[2]
        contrastes_nl$CI_method[k] <- met
        contrastes_nl$Conf_level[k] <- nv$conf; contrastes_nl$CI_type[k] <- nv$tipo
      }
    }
  }
  rownames(contrastes_nl) <- NULL
}
resultados$curvas_dosis <- list(parametros = parametros, ajustes = ajustes,
                                contrastes = contrastes_nl)
}-")
}

rscript_register(
  id = "nonlinear_dose", covers = "nonlinear", order = 111,
  title = "Curvas dosis-respuesta (4PL o Monod) por condición: parámetros, comparación de condiciones, intervalo, p y ajuste",
  code = rscript_nonlinear_dose_code,
  applies = function(state) {
    nx <- state$nonlinear
    !is.null(nx) && !identical(nx$kind, "gompertz")
  },
  helpers = c("ajuste_familia", "nivel_ic_familia", "nl_curvas", "nl_dosis"),
  data = rscript_nonlinear_dose_data,
  limits = function(state) c(rs_lim_nonlinear_dose = "en las curvas dosis-respuesta, las curvas ajustadas del gráfico, los avisos (CE50 fuera de las dosis ensayadas, intervalos abiertos) y la lectura de la dosis desde el texto de su columna (el guion usa la dosis numérica que leyó Numora)"))

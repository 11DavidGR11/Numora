## ---------------------------------------------------------------------------
## rscript_tanda5.R -- the sections of the reproducible R script for the
## complementary analyses of tanda 5 (stats_tanda5.R): Bland-Altman agreement,
## partial correlation, Friedman with its pairs, ART and ATS of two factors,
## and the default Bayes factors. (UTF-8)
##
## Each part of state$tanda5 counts as its own component ("tanda5.agreement",
## "tanda5.partial"...; rscript_components()), so each section covers one. The
## helpers repeat, in Spanish and with base R, stats and car only, the
## arithmetic of stats_agreement.R, stats_dose.R (correlation_analysis()),
## stats_friedman.R and stats_bayes.R; Developer/Numora/tests/testthat/
## test-guion-r-complementarios.R runs the script in a separate R process and compares
## its numbers with the app's.
##
## The CSV the script reads holds state$data, the analysed units. Bland-Altman
## and the partial correlation read the rows BEFORE the averaging to units
## (t5_attach(): `rows`). When those rows give the same input as the CSV (no
## repeated rows of a unit, no validation control set aside), the script reads
## the CSV; otherwise Bland-Altman writes into the script the mean and the
## difference of every pair Numora used, and the partial correlation, whose
## averaged controls are nowhere in the result, is not redone (its limit says
## so).
## ---------------------------------------------------------------------------

## ---------------------------------------------------------------------------
## Generator helpers (run in Numora, not written into the script)
## ---------------------------------------------------------------------------

#' The levels of a grouping column that an engine of tanda 5 uses for one
#' response: as_ordered_factor() of the rows with a value (and a unit, when
#' `unit` is given), unused levels dropped.
rs_t5_levels <- function(data, response, group, unit = NULL) {
  if (is.null(data) || !group %in% names(data) || !response %in% names(data)) {
    return(character(0))
  }
  y <- as_numeric_response(data[[response]])
  g <- as_ordered_factor(data[[group]])
  ok <- !is.na(y) & !is.na(g)
  if (!is.null(unit) && unit %in% names(data)) ok <- ok & !is.na(as.character(data[[unit]]))
  levels(droplevels(g[ok]))
}

#' Whether the analysed data (the CSV of the script) give exactly the pairs of
#' the Bland-Altman analysis that Numora ran on the rows before averaging.
rs_t5_ba_from_data <- function(state) {
  ag <- state$tanda5$agreement
  re <- tryCatch(agreement_analysis(state$data, ag$a, ag$b, id = state$vars$id_col,
                                    scale = ag$scale, conf = ag$conf),
                 error = function(e) NULL)
  !is.null(re) && identical(re$status, ag$status) && identical(re$points, ag$points) &&
    identical(re$n_units, ag$n_units)
}

#' Whether the analysed data give exactly the partial correlations (and the
#' plain ones beside them) that Numora computed on its own units.
rs_t5_pcor_from_data <- function(state) {
  t5 <- state$tanda5
  px <- t5$partial
  if (is.null(px) || !nrow(px)) return(FALSE)
  ctrl <- strsplit(px$Controls[1], ", ", fixed = TRUE)[[1]]
  vc <- unique(c(px$Var1, px$Var2))
  vc <- intersect(setdiff(state$vars$responses, ctrl), vc)
  if (!all(c(ctrl, vc) %in% names(state$data))) return(FALSE)
  alpha <- (state$options %||% list())$alpha %||% 0.05
  a <- tryCatch(partial_correlation(state$data, vc, ctrl, alpha), error = function(e) NULL)
  b <- tryCatch(correlation_analysis(state$data, vc, alpha), error = function(e) NULL)
  isTRUE(all.equal(a, px, tolerance = 0)) &&
    isTRUE(all.equal(b, t5$partial_full, tolerance = 0))
}

## ---------------------------------------------------------------------------
## Bland-Altman
## ---------------------------------------------------------------------------

rscript_helper("t5_bland_altman", r"-{
## Bland-Altman (1986, 1999) de dos métodos medidos en las mismas muestras, a
## partir de la media m y la diferencia d de cada par (u = la unidad de cada
## par, o NULL). Con un solo par por unidad: sesgo con su t, DE de las
## diferencias, límites sesgo ± 1,96 DE y el intervalo EXACTO de cada límite
## (t no central, Carkeet 2015). Con varios pares por unidad: ANOVA de un
## factor de las diferencias sobre las unidades (Bland y Altman 1999, 5.2;
## 2007), sesgo con k - 1 gl e intervalo MOVER de los límites (Zou 2013).
## Sesgo proporcional: regresión de la diferencia sobre la media (con varios
## pares por unidad, sobre las medias de cada unidad). Los límites dejan dentro
## el 95 % de las diferencias (z = 1,96) sea cual sea el nivel de los IC.
limite_ba_exacto <- function(media, de, n, z, conf) {
  a <- (1 - conf) / 2
  q <- suppressWarnings(qt(c(a, 1 - a), df = n - 1, ncp = abs(z) * sqrt(n))) / sqrt(n)
  if (z >= 0) media + de * q else media - de * rev(q)
}
limites_ba_mover <- function(sesgo, ic_sesgo, msb, msw, k, N, lambda, z, conf) {
  a <- (1 - conf) / 2
  c1 <- 1 / lambda; c2 <- max(0, 1 - 1 / lambda)
  s2 <- max(c1 * msb + c2 * msw, msw)
  d1 <- k - 1; d2 <- N - k
  v_inf <- s2 - sqrt((c1 * msb * (1 - d1 / qchisq(1 - a, d1)))^2 +
                       (c2 * msw * (1 - d2 / qchisq(1 - a, d2)))^2)
  v_sup <- s2 + sqrt((c1 * msb * (d1 / qchisq(a, d1) - 1))^2 +
                       (c2 * msw * (d2 / qchisq(a, d2) - 1))^2)
  s <- sqrt(s2); l2 <- sqrt(max(v_inf, 0)); u2 <- sqrt(v_sup)
  l1 <- ic_sesgo[1]; u1 <- ic_sesgo[2]
  sup <- sesgo + z * s
  inf <- sesgo - z * s
  list(sup = c(sup - sqrt((sesgo - l1)^2 + z^2 * (s - l2)^2),
               sup + sqrt((u1 - sesgo)^2 + z^2 * (u2 - s)^2)),
       inf = c(inf - sqrt((sesgo - l1)^2 + z^2 * (u2 - s)^2),
               inf + sqrt((u1 - sesgo)^2 + z^2 * (s - l2)^2)))
}
bland_altman <- function(m, d, u, conf) {
  n <- length(d)
  z <- qnorm(0.975)
  al <- (1 - conf) / 2
  rep_u <- if (!is.null(u)) table(u) else NULL
  repetido <- !is.null(rep_u) && any(rep_u > 1)
  r <- list(n = n, n_unidades = if (is.null(u)) n else length(rep_u), repetido = repetido,
            de_entre = NA_real_, de_dentro = NA_real_)
  if (!repetido) {
    sesgo <- mean(d); s <- sd(d)
    r$sesgo <- sesgo
    r$ic_sesgo <- sesgo + c(-1, 1) * qt(1 - al, n - 1) * s / sqrt(n)
    r$de <- s
    r$limites <- sesgo + c(-1, 1) * z * s
    r$ic_inf <- limite_ba_exacto(sesgo, s, n, -z, conf)
    r$ic_sup <- limite_ba_exacto(sesgo, s, n, z, conf)
    r$metodo_ic <- "exact"
    pd <- d; pm <- m
  } else {
    f <- factor(u)
    k <- nlevels(f); mi <- as.numeric(table(f)); N <- sum(mi)
    um <- tapply(d, f, mean)
    msw <- sum((d - um[as.integer(f)])^2) / (N - k)
    msb <- sum(mi * (um - mean(d))^2) / (k - 1)
    lambda <- (N^2 - sum(mi^2)) / ((k - 1) * N)
    s2b <- max(0, (msb - msw) / lambda)
    s2 <- s2b + msw
    sesgo <- mean(d)
    ee <- sqrt(s2b * sum(mi^2) / N^2 + msw / N)
    r$sesgo <- sesgo
    r$ic_sesgo <- sesgo + c(-1, 1) * qt(1 - al, k - 1) * ee
    r$de <- sqrt(s2); r$de_entre <- sqrt(s2b); r$de_dentro <- sqrt(msw)
    r$limites <- sesgo + c(-1, 1) * z * sqrt(s2)
    mv <- limites_ba_mover(sesgo, r$ic_sesgo, msb, msw, k, N, lambda, z, conf)
    r$ic_inf <- mv$inf; r$ic_sup <- mv$sup
    r$metodo_ic <- "mover"
    pd <- as.numeric(um); pm <- as.numeric(tapply(m, f, mean))
  }
  r$prop <- c(pendiente = NA_real_, inf = NA_real_, sup = NA_real_, p = NA_real_)
  if (length(pd) >= 3 && sd(pm) > 0) {
    ajuste <- lm(pd ~ pm)
    cf <- summary(ajuste)$coefficients
    if (nrow(cf) >= 2 && is.finite(cf[2, 2])) {
      r$prop <- c(pendiente = cf[2, 1], inf = confint(ajuste, level = conf)[2, 1],
                  sup = confint(ajuste, level = conf)[2, 2], p = cf[2, 4])
    }
  }
  r$p_shapiro <- if (length(d) >= 3 && length(d) <= 5000 && sd(d) > 0) {
    tryCatch(shapiro.test(d)$p.value, error = function(e) NA_real_)
  } else NA_real_
  r
}
## La tabla de un Bland-Altman: una fila por cantidad, con su intervalo; en la
## escala logarítmica, también el cociente A/B (exp del sesgo y los límites).
tabla_ba <- function(r, escala) {
  t <- data.frame(
    Quantity = c("bias", "sd", "sd_between", "sd_within", "loa_low", "loa_high",
                 "prop_slope", "shapiro"),
    Estimate = c(r$sesgo, r$de, r$de_entre, r$de_dentro, r$limites[1], r$limites[2],
                 r$prop[["pendiente"]], NA),
    CI_low = c(r$ic_sesgo[1], NA, NA, NA, r$ic_inf[1], r$ic_sup[1], r$prop[["inf"]], NA),
    CI_high = c(r$ic_sesgo[2], NA, NA, NA, r$ic_inf[2], r$ic_sup[2], r$prop[["sup"]], NA),
    P_value = c(NA, NA, NA, NA, NA, NA, r$prop[["p"]], r$p_shapiro),
    stringsAsFactors = FALSE)
  if (identical(escala, "log")) {
    t <- rbind(t, data.frame(
      Quantity = c("ratio_bias", "ratio_loa_low", "ratio_loa_high"),
      Estimate = exp(c(r$sesgo, r$limites)),
      CI_low = exp(c(r$ic_sesgo[1], r$ic_inf[1], r$ic_sup[1])),
      CI_high = exp(c(r$ic_sesgo[2], r$ic_inf[2], r$ic_sup[2])),
      P_value = NA_real_, stringsAsFactors = FALSE))
  }
  t
}
}-")

rscript_t5_agreement_code <- function(state) {
  ag <- state$tanda5$agreement
  id <- state$vars$id_col
  head <- c(
    "## ===========================================================================",
    paste0("## CONCORDANCIA DE DOS MÉTODOS (Bland-Altman): «", rs_inline(ag$a), "» frente a «",
           rs_inline(ag$b), "»"),
    "## ===========================================================================",
    rs_comment(c(
      paste0("Diferencia A - B en la escala «", ag$scale, "» (diff = A - B; log = log A - log B, leída como el cociente A/B; pct = 100 (A - B) / media de A y B)."),
      "Sesgo con su intervalo t, límites de concordancia sesgo ± 1,96 DE con su intervalo (exacto con un par por unidad; MOVER con varios), sesgo proporcional (pendiente de la diferencia sobre la media) y la prueba de Shapiro-Wilk de las diferencias.")),
    paste0("metodo_a <- ", rs_chr(ag$a)),
    paste0("metodo_b <- ", rs_chr(ag$b)),
    paste0("escala_ba <- ", rs_chr(ag$scale)),
    paste0("conf_ba <- ", rs_num(ag$conf %||% (1 - ((state$options %||% list())$alpha %||% 0.05))))
  )
  if (!identical(ag$status, "ok")) {
    # SC-567: also all the pairs of one unit, or limits that are not numbers
    return(c(head,
             "## Numora no calculó los límites (muy pocos pares, valores que no admiten logaritmo, todos los pares de una sola unidad o límites que no son números).",
             paste0("resultados$t5_concordancia <- list(pares = data.frame(A = metodo_a, B = metodo_b, Scale = escala_ba, Status = ",
                    rs_chr(ag$status), ", stringsAsFactors = FALSE))")))
  }
  if (rs_t5_ba_from_data(state)) {
    read <- c(
      paste0("unidad_ba <- ", if (!is.null(id) && length(id) == 1 && nzchar(id)) rs_chr(id) else "NULL"),
      r"-{x <- numero(datos[[metodo_a]]); y <- numero(datos[[metodo_b]])
u <- if (!is.null(unidad_ba) && unidad_ba %in% names(datos)) as.character(datos[[unidad_ba]]) else NULL
ok <- !is.na(x) & !is.na(y) & is.finite(x) & is.finite(y)
if (!is.null(u)) ok <- ok & !is.na(u) & nzchar(u)
x <- x[ok]; y <- y[ok]; if (!is.null(u)) u <- u[ok]
m <- (x + y) / 2
d <- switch(escala_ba, log = log(x) - log(y), pct = 100 * (x - y) / m, x - y)
if (escala_ba == "pct") {
  finita <- is.finite(d)
  m <- m[finita]; d <- d[finita]; if (!is.null(u)) u <- u[finita]
}}-")
  } else {
    p <- ag$points
    read <- c(
      rs_comment("Numora hizo el Bland-Altman con las filas ANTES de promediar las de cada unidad (y con los controles de validación), que no están en el CSV de unidades analizadas. Aquí van la media y la diferencia de cada par que usó, en la escala elegida; el guion rehace desde ellas todo lo demás."),
      paste0("pares_ba <- data.frame(\n  unidad = ", rs_chr(p$unit),
             ",\n  media = ", rs_num(p$mean),
             ",\n  diferencia = ", rs_num(p$diff), ",\n  stringsAsFactors = FALSE)"),
      "m <- pares_ba$media; d <- pares_ba$diferencia",
      paste0("u <- ", if (isTRUE(ag$repeated)) "pares_ba$unidad" else "NULL"))
  }
  c(head, read,
    r"-{ba <- bland_altman(m, d, u, conf_ba)
resultados$t5_concordancia <- list(
  pares = data.frame(A = metodo_a, B = metodo_b, Scale = escala_ba, Status = "ok",
                     n = ba$n, n_units = ba$n_unidades, Repeated = ba$repetido,
                     CI_method = ba$metodo_ic, stringsAsFactors = FALSE),
  resumen = tabla_ba(ba, escala_ba))}-")
}

rscript_register(
  id = "t5_agreement", covers = "tanda5.agreement", order = 130,
  title = "Concordancia de dos métodos (Bland-Altman): sesgo, límites de concordancia y sus intervalos",
  code = rscript_t5_agreement_code,
  helpers = "t5_bland_altman",
  limits = function(state) {
    ag <- state$tanda5$agreement
    if (identical(ag$status, "ok") && !rs_t5_ba_from_data(state)) {
      c(rs_lim_t5_ba_rows = "en el Bland-Altman, leer los pares de las filas sin promediar: el CSV lleva las unidades analizadas, así que el guion trae escritas la media y la diferencia de cada par que usó Numora y rehace desde ellas el sesgo, los límites y sus intervalos")
    } else character(0)
  })

## ---------------------------------------------------------------------------
## Partial correlation and the plain correlation beside it
## ---------------------------------------------------------------------------

rscript_helper("t5_correlaciones", r"-{
## Correlación parcial de cada par de variables, con las de control fijas:
## Pearson = correlación de los residuos de cada variable regresada sobre los
## controles; Spearman = lo mismo sobre los rangos de todas las columnas. Prueba
## t con n - 2 - k gl; intervalo z de Fisher con error 1/sqrt(n - 3 - k) (en
## Spearman, sqrt(1,06/(n - 3 - k))). Holm entre los pares, Spearman y Pearson
## cada uno en su familia.
residuos_controles <- function(v, ctrl) {
  if (is.null(ctrl) || !ncol(ctrl)) return(v - mean(v))
  as.numeric(lm.fit(cbind(1, as.matrix(ctrl)), v)$residuals)
}
correlacion_parcial <- function(datos, vars, controles, alpha) {
  vars <- setdiff(vars, controles)
  M <- vapply(c(vars, controles), function(v) numero(datos[[v]]), numeric(nrow(datos)))
  if (is.null(dim(M))) M <- matrix(M, nrow = 1, dimnames = list(NULL, c(vars, controles)))
  q <- qnorm(1 - alpha / 2)
  k <- length(controles)
  cb <- combn(vars, 2)
  filas <- lapply(seq_len(ncol(cb)), function(j) {
    cols <- c(cb[1, j], cb[2, j], controles)
    ok <- complete.cases(M[, cols, drop = FALSE])
    n <- sum(ok)
    base <- data.frame(Var1 = cb[1, j], Var2 = cb[2, j],
                       Controls = paste(controles, collapse = ", "), n = n, k = k,
                       stringsAsFactors = FALSE)
    if (n - 3 - k < 2) {
      return(cbind(base, data.frame(Spearman = NA_real_, S_low = NA_real_, S_high = NA_real_,
                                    S_p = NA_real_, Pearson = NA_real_, P_low = NA_real_,
                                    P_high = NA_real_, P_p = NA_real_)))
    }
    X <- M[ok, cols, drop = FALSE]
    una <- function(X, fac) {
      ctrl <- X[, -(1:2), drop = FALSE]
      r1 <- residuos_controles(X[, 1], ctrl); r2 <- residuos_controles(X[, 2], ctrl)
      if (sd(r1) == 0 || sd(r2) == 0) return(rep(NA_real_, 4))
      r <- cor(r1, r2)
      gl <- n - 2 - k
      tt <- r * sqrt(gl / max(1 - r^2, .Machine$double.eps))
      zr <- atanh(min(max(r, -0.9999999), 0.9999999))
      ee <- sqrt(fac / (n - 3 - k))
      c(r, tanh(zr - q * ee), tanh(zr + q * ee), 2 * pt(-abs(tt), gl))
    }
    pe <- una(X, 1)
    sp <- una(apply(X, 2, rank), 1.06)
    cbind(base, data.frame(Spearman = sp[1], S_low = sp[2], S_high = sp[3], S_p = sp[4],
                           Pearson = pe[1], P_low = pe[2], P_high = pe[3], P_p = pe[4]))
  })
  t <- do.call(rbind, filas)
  t$S_p_adj <- p.adjust(t$S_p, "holm")
  t$P_p_adj <- p.adjust(t$P_p, "holm")
  t
}
## Las correlaciones sin controles de cada par (Spearman y Pearson, con el
## intervalo z de Fisher; p exacto de Spearman con menos de 10 pares y sin
## empates), Holm sobre los p de Spearman. Con menos de 5 pares, NA.
correlaciones <- function(datos, vars, alpha) {
  cb <- combn(vars, 2)
  q <- qnorm(1 - alpha / 2)
  filas <- lapply(seq_len(ncol(cb)), function(j) {
    a <- numero(datos[[cb[1, j]]]); b <- numero(datos[[cb[2, j]]])
    ok <- !is.na(a) & !is.na(b); n <- sum(ok)
    if (n < 5) {
      return(data.frame(Var1 = cb[1, j], Var2 = cb[2, j], n = n,
                        Spearman = NA_real_, S_low = NA_real_, S_high = NA_real_, S_p = NA_real_,
                        Pearson = NA_real_, P_low = NA_real_, P_high = NA_real_, P_p = NA_real_))
    }
    a <- a[ok]; b <- b[ok]
    rs <- cor(a, b, method = "spearman"); rp <- cor(a, b)
    zs <- atanh(min(max(rs, -0.9999), 0.9999)); zp <- atanh(min(max(rp, -0.9999), 0.9999))
    data.frame(Var1 = cb[1, j], Var2 = cb[2, j], n = n, Spearman = rs,
               S_low = tanh(zs - q * sqrt(1.06 / (n - 3))), S_high = tanh(zs + q * sqrt(1.06 / (n - 3))),
               S_p = suppressWarnings(cor.test(a, b, method = "spearman",
                                               exact = n < 10 && !anyDuplicated(a) && !anyDuplicated(b))$p.value),
               Pearson = rp, P_low = tanh(zp - q / sqrt(n - 3)), P_high = tanh(zp + q / sqrt(n - 3)),
               P_p = cor.test(a, b)$p.value)
  })
  t <- do.call(rbind, filas)
  t$S_p_adj <- p.adjust(t$S_p, "holm")
  t
}
}-")

rscript_t5_partial_code <- function(state) {
  px <- state$tanda5$partial
  ctrl <- strsplit(px$Controls[1], ", ", fixed = TRUE)[[1]]
  vc <- intersect(setdiff(state$vars$responses, ctrl), unique(c(px$Var1, px$Var2)))
  head <- c(
    "## ===========================================================================",
    "## CORRELACIÓN PARCIAL de las respuestas, con otras variables fijas",
    "## ===========================================================================",
    paste0("vars_pc <- ", rs_chr(vc)),
    paste0("controles_pc <- ", rs_chr(ctrl), "   # las variables que se mantienen fijas"))
  if (!rs_t5_pcor_from_data(state)) {
    return(c(head,
             rs_comment("No se rehace: Numora promedió las variables de control por unidad desde las filas sin promediar, y esos promedios no están en el CSV de unidades analizadas. Sus números están en las tablas de Numora."),
             "message(\"Correlación parcial: no se rehace (controles promediados desde filas que el CSV no lleva).\")"))
  }
  c(head,
    rs_comment("Una fila por unidad analizada (las del CSV). Al lado, las correlaciones de los mismos pares sin controles."),
    "resultados$t5_correlacion_parcial <- list(",
    "  parcial = correlacion_parcial(datos, vars_pc, controles_pc, alpha),",
    "  sin_controles = correlaciones(datos, vars_pc, alpha))")
}

rscript_register(
  id = "t5_partial", covers = "tanda5.partial", order = 131,
  title = "Correlación parcial (Pearson y Spearman, intervalo de Fisher y Holm) y la correlación sin controles",
  code = rscript_t5_partial_code,
  helpers = "t5_correlaciones",
  limits = function(state) {
    if (!rs_t5_pcor_from_data(state)) {
      c(rs_lim_t5_pcor_rows = "la correlación parcial cuando las variables de control se promedian por unidad desde filas que el CSV no lleva")
    } else character(0)
  })

## ---------------------------------------------------------------------------
## Friedman and its pairs
## ---------------------------------------------------------------------------

rscript_helper("t5_friedman", r"-{
## Prueba de Friedman (1937) de una respuesta: matriz unidades × condiciones
## (varias filas de una unidad en una condición se promedian; solo unidades
## completas), W de Kendall = chi² / (n (k - 1)), y los pares con Holm:
## Conover sobre las sumas de rangos dentro de las unidades (t con
## (n - 1)(k - 1) gl; Conover e Iman 1981) o Wilcoxon de rangos con signo
## (exacto sin empates ni ceros y con menos de 50 unidades).
matriz_friedman <- function(datos, resp, grupo, unidad, niveles) {
  y <- numero(datos[[resp]])
  g <- factor(as.character(datos[[grupo]]), levels = niveles)
  u <- as.character(datos[[unidad]])
  ok <- !is.na(y) & !is.na(g) & !is.na(u)
  if (!any(ok)) return(NULL)
  m <- tapply(y[ok], list(u[ok], droplevels(g[ok])), mean)
  m[complete.cases(m), , drop = FALSE]
}
pares_conover <- function(m) {
  r <- t(apply(m, 1, rank))
  n <- nrow(r); k <- ncol(r)
  Rs <- colSums(r); A <- sum(r^2)
  den <- 2 * (n * A - sum(Rs^2)) / ((n - 1) * (k - 1))
  cb <- combn(k, 2)
  do.call(rbind, lapply(seq_len(ncol(cb)), function(j) {
    i1 <- cb[1, j]; i2 <- cb[2, j]
    tt <- if (den > 0) unname((Rs[i2] - Rs[i1]) / sqrt(den)) else NA_real_
    data.frame(Level1 = colnames(m)[i1], Level2 = colnames(m)[i2],
               Diff_rank = unname((Rs[i2] - Rs[i1]) / n), Statistic = tt,
               df = (n - 1) * (k - 1),
               P_value = if (is.na(tt)) NA_real_ else 2 * pt(-abs(tt), (n - 1) * (k - 1)),
               stringsAsFactors = FALSE)
  }))
}
pares_wilcoxon <- function(m) {
  cb <- combn(ncol(m), 2)
  do.call(rbind, lapply(seq_len(ncol(cb)), function(j) {
    i1 <- cb[1, j]; i2 <- cb[2, j]
    d <- sin_ruido(m[, i2] - m[, i1])
    exacta <- length(d) < 50 && !anyDuplicated(abs(d)) && !any(d == 0)
    w <- tryCatch(suppressWarnings(wilcox.test(d, exact = exacta, correct = !exacta)),
                  error = function(e) NULL)
    data.frame(Level1 = colnames(m)[i1], Level2 = colnames(m)[i2],
               Diff_rank = median(d),
               Statistic = if (is.null(w)) NA_real_ else unname(w$statistic),
               df = NA_real_, P_value = if (is.null(w)) NA_real_ else w$p.value,
               stringsAsFactors = FALSE)
  }))
}
friedman_una <- function(datos, resp, grupo, unidad, niveles, posthoc) {
  m <- if (length(niveles)) matriz_friedman(datos, resp, grupo, unidad, niveles)
  vacio <- data.frame(Response = resp, n = if (is.null(m)) 0L else nrow(m),
                      k = if (is.null(m)) 0L else ncol(m), Statistic = NA_real_,
                      df = NA_real_, P_value = NA_real_, W = NA_real_,
                      Posthoc = posthoc, Status = "ok", stringsAsFactors = FALSE)
  if (is.null(m) || ncol(m) < 3) { vacio$Status <- "few_conditions"; return(list(global = vacio)) }
  if (nrow(m) < 3) { vacio$Status <- "too_few"; return(list(global = vacio)) }
  ft <- friedman.test(m)
  n <- nrow(m); k <- ncol(m)
  global <- vacio
  global$Statistic <- unname(ft$statistic); global$df <- unname(ft$parameter)
  global$P_value <- ft$p.value
  global$W <- global$Statistic / (n * (k - 1))
  r <- t(apply(m, 1, rank))
  resumen <- data.frame(Response = resp, Level = colnames(m), n = n,
                        Median = apply(m, 2, median), Mean_rank = colMeans(r),
                        stringsAsFactors = FALSE)
  pares <- if (posthoc == "wilcoxon") pares_wilcoxon(m) else pares_conover(m)
  pares$P_adj <- p.adjust(pares$P_value, "holm", n = nrow(pares))   # uno sin p cuenta en m
  list(global = global, resumen = resumen, pares = cbind(Response = resp, pares))
}
}-", needs = "diferencias_exactas")

rscript_t5_friedman_code <- function(state) {
  fx <- state$tanda5$friedman
  sd0 <- state$data
  lv <- lapply(fx$results, function(f) {
    m <- tryCatch(friedman_matrix(sd0, f$response, fx$group, fx$unit), error = function(e) NULL)
    if (is.null(m)) character(0) else colnames(m)
  })
  names(lv) <- vapply(fx$results, `[[`, "", "response")
  c(
    "## ===========================================================================",
    paste0("## FRIEDMAN: condiciones de «", rs_inline(fx$group), "» dentro de cada ",
           if (identical(fx$unit_kind, "block")) "bloque" else "unidad", " («", rs_inline(fx$unit), "»)"),
    "## ===========================================================================",
    paste0("grupo_fr <- ", rs_chr(fx$group)),
    paste0("unidad_fr <- ", rs_chr(fx$unit)),
    paste0("posthoc_fr <- ", rs_chr(fx$posthoc), "   # conover o wilcoxon; Holm entre los pares"),
    paste0("niveles_fr <- ", rs_named_list(lv), "   # las condiciones, en el orden de Numora"),
    r"-{fr <- lapply(names(niveles_fr), function(resp)
  friedman_una(datos, resp, grupo_fr, unidad_fr, niveles_fr[[resp]], posthoc_fr))
resultados$t5_friedman <- list(
  global = do.call(rbind, lapply(fr, `[[`, "global")),
  resumen = do.call(rbind, lapply(fr, `[[`, "resumen")),
  pares = do.call(rbind, lapply(fr, `[[`, "pares")))
for (tb in names(resultados$t5_friedman)) rownames(resultados$t5_friedman[[tb]]) <- NULL}-")
}

rscript_register(
  id = "t5_friedman", covers = "tanda5.friedman", order = 132,
  title = "Friedman con la W de Kendall y los pares (Conover o Wilcoxon) con Holm",
  code = rscript_t5_friedman_code,
  helpers = "t5_friedman")

## ---------------------------------------------------------------------------
## ART and ATS of two factors
## ---------------------------------------------------------------------------

rscript_helper("t5_rangos_2f", r"-{
## Dos factores sin normalidad. ART (Wobbrock y cols., 2011): para cada efecto
## se alinea la respuesta (residuo de la celda + el efecto estimado, con medias
## ponderadas por observaciones), se ordena (rangos medios) y se ajusta el
## modelo factorial completo con contrastes de suma cero; solo se lee la F de
## ese efecto (tipo III, car::Anova).
anova_art <- function(d) {
  y <- d$y; A <- d$A; B <- d$B
  gm <- mean(y)
  mA <- ave(y, A); mB <- ave(y, B); mAB <- ave(y, A, B)
  resid <- y - mAB
  efecto <- list(A = mA - gm, B = mB - gm, AB = mAB - mA - mB + gm)
  termino <- c(A = "A", B = "B", AB = "A:B")
  do.call(rbind, lapply(names(efecto), function(e) {
    r <- rank(resid + efecto[[e]])
    ajuste <- lm(r ~ A * B, data = data.frame(r = r, A = A, B = B),
                 contrasts = list(A = "contr.sum", B = "contr.sum"))
    an <- car::Anova(ajuste, type = 3)
    i <- match(termino[[e]], rownames(an))
    F <- an[i, "F value"]; gl1 <- an[i, "Df"]; gl2 <- an["Residuals", "Df"]
    data.frame(Effect = e, F = F, df1 = gl1, df2 = gl2, P_value = an[i, "Pr(>F)"],
               Eta2_p = F * gl1 / (F * gl1 + gl2), stringsAsFactors = FALSE)
  }))
}
## Inversa de Moore-Penrose (la de MASS::ginv, sin MASS).
inversa_mp <- function(X, tol = sqrt(.Machine$double.eps)) {
  s <- svd(X)
  pos <- s$d > max(tol * s$d[1L], 0)
  if (!any(pos)) return(array(0, dim(X)[2L:1L]))
  s$v[, pos, drop = FALSE] %*% ((1 / s$d[pos]) * t(s$u[, pos, drop = FALSE]))
}
## Matrices de contraste de A, B y la interacción sobre las celdas (A × B, con
## B variando más deprisa).
contrastes_celdas_2f <- function(a, b) {
  P <- function(m) diag(m) - matrix(1 / m, m, m)
  J <- function(m) matrix(1 / m, 1, m)
  list(A = kronecker(P(a), J(b)), B = kronecker(J(a), P(b)), AB = kronecker(P(a), P(b)))
}
## ATS sobre los rangos entre las N observaciones (Brunner, Dette y Munk,
## 1997): solo cuando las celdas que compara un efecto no se solapan nada.
ats_rangos <- function(d) {
  N <- nrow(d)
  R <- rank(d$y)
  celda <- interaction(d$A, d$B, lex.order = TRUE, drop = FALSE)
  ni <- as.numeric(table(celda))
  if (any(ni < 2)) return(NULL)
  p <- (tapply(R, celda, mean) - 0.5) / N
  s2 <- tapply(R, celda, var) / N^2
  V <- N * diag(as.numeric(s2 / ni), nrow = length(ni))
  L <- diag(1 / (ni - 1), nrow = length(ni))
  Cs <- contrastes_celdas_2f(nlevels(d$A), nlevels(d$B))
  do.call(rbind, lapply(names(Cs), function(e) {
    C <- Cs[[e]]
    Tm <- t(C) %*% inversa_mp(C %*% t(C)) %*% C
    TV <- Tm %*% V
    trTV <- sum(diag(TV))
    F <- as.numeric(N * t(p) %*% Tm %*% p / trTV)
    f1 <- trTV^2 / sum(diag(TV %*% TV))
    DT <- diag(diag(Tm), nrow = nrow(Tm))
    f2 <- trTV^2 / sum(diag(DT %*% DT %*% V %*% V %*% L))
    data.frame(Effect = e, F = F, df1 = f1, df2 = f2,
               P_value = pf(F, f1, f2, lower.tail = FALSE), stringsAsFactors = FALSE)
  }))
}
## ATS sobre PSEUDO-RANGOS (Brunner, Konietschke, Pauly y Puri, 2017): efectos
## relativos sin ponderar psi_i = integral de G dF_i, con G la media sin
## ponderar de las funciones de distribución de las celdas; covarianza de suma
## de medias independientes por celda, F = N psi' T psi / tr(TV) con gl f1 y
## f2 de Box. Si un efecto no tiene varianza en su dirección (celdas separadas
## del todo): p = 1 si tampoco hay efecto; si no, los rangos entre las N.
ats_pseudorangos <- function(d) {
  N <- nrow(d)
  a <- nlevels(d$A); b <- nlevels(d$B)
  celda <- interaction(d$A, d$B, lex.order = TRUE, drop = FALSE)
  ni <- as.numeric(table(celda))
  if (any(ni < 2)) return(NULL)
  nc <- length(ni)
  ci <- as.integer(celda)
  Fm <- vapply(seq_len(nc), function(i) {
    yi <- d$y[ci == i]
    vapply(d$y, function(x) sum(yi < x) + sum(yi == x) / 2, numeric(1)) / ni[i]
  }, numeric(N))
  Fm <- matrix(Fm, N, nc)
  G <- rowMeans(Fm)
  psi <- vapply(seq_len(nc), function(i) mean(G[ci == i]), numeric(1))
  Vr <- lapply(seq_len(nc), function(r) {
    k <- ci == r
    Y <- -Fm[k, , drop = FALSE] / nc
    Y[, r] <- Y[, r] + G[k]
    N * cov(Y) / ni[r]
  })
  V <- Reduce(`+`, Vr)
  Cs <- contrastes_celdas_2f(a, b)
  filas <- lapply(names(Cs), function(e) {
    C <- Cs[[e]]
    Tm <- t(C) %*% inversa_mp(C %*% t(C)) %*% C
    TV <- Tm %*% V
    trTV <- sum(diag(TV))
    num <- as.numeric(N * t(psi) %*% Tm %*% psi)
    if (!is.finite(trTV) || trTV <= 1e-12) {
      if (num > 1e-12) return(NULL)
      return(data.frame(Effect = e, F = 0, df1 = NA_real_, df2 = NA_real_,
                        P_value = 1, stringsAsFactors = FALSE))
    }
    F <- num / trTV
    f1 <- trTV^2 / sum(diag(TV %*% TV))
    f2 <- trTV^2 / sum(vapply(seq_len(nc), function(r) {
      TVr <- Tm %*% Vr[[r]]
      sum(diag(TVr %*% TVr)) / (ni[r] - 1)
    }, numeric(1)))
    data.frame(Effect = e, F = F, df1 = f1, df2 = f2,
               P_value = pf(F, f1, f2, lower.tail = FALSE), stringsAsFactors = FALSE)
  })
  sin_var <- names(Cs)[vapply(filas, is.null, TRUE)]
  if (length(sin_var)) {
    rk <- ats_rangos(d)
    filas[names(Cs) %in% sin_var] <- split(rk[rk$Effect %in% sin_var, , drop = FALSE],
                                           rk$Effect[rk$Effect %in% sin_var])[sin_var]
  }
  t <- do.call(rbind, filas)
  rownames(t) <- NULL
  attr(t, "celdas") <- data.frame(Cell = levels(celda), n = ni, Rel_effect = psi,
                                  stringsAsFactors = FALSE)
  t
}
}-")

rscript_t5_rank2_code <- function(state) {
  rx <- state$tanda5$rank2
  resp <- vapply(rx$results, `[[`, "", "response")
  lev <- function(col) {
    out <- lapply(resp, function(r) {
      d <- tryCatch(rank2_data(state$data, r, rx$A, rx$B), error = function(e) NULL)
      if (is.null(d)) character(0) else levels(d[[col]])
    })
    names(out) <- resp
    out
  }
  c(
    "## ===========================================================================",
    paste0("## DOS FACTORES SIN NORMALIDAD (ART y ATS): «", rs_inline(rx$A), "» × «", rs_inline(rx$B), "»"),
    "## ===========================================================================",
    rs_comment("Hacen falta al menos 2 unidades en cada celda; si no, la respuesta queda sin analizar (Status = cells)."),
    paste0("factor_a_r2 <- ", rs_chr(rx$A)),
    paste0("factor_b_r2 <- ", rs_chr(rx$B)),
    paste0("niveles_a_r2 <- ", rs_named_list(lev("A"))),
    paste0("niveles_b_r2 <- ", rs_named_list(lev("B"))),
    r"-{art_t <- list(); ats_t <- list(); celdas_t <- list(); estado_t <- list()
for (resp in names(niveles_a_r2)) {
  d <- data.frame(y = numero(datos[[resp]]),
                  A = factor(as.character(datos[[factor_a_r2]]), levels = niveles_a_r2[[resp]]),
                  B = factor(as.character(datos[[factor_b_r2]]), levels = niveles_b_r2[[resp]]))
  d <- d[complete.cases(d), , drop = FALSE]
  d$A <- droplevels(d$A); d$B <- droplevels(d$B)
  ok <- nlevels(d$A) >= 2 && nlevels(d$B) >= 2 && all(table(d$A, d$B) >= 2)
  estado_t[[resp]] <- data.frame(Response = resp, n = nrow(d),
                                 Status = if (ok) "ok" else "cells", stringsAsFactors = FALSE)
  if (!ok) next
  art <- tryCatch(anova_art(d), error = function(e) NULL)
  ats <- tryCatch(ats_pseudorangos(d), error = function(e) NULL)
  if (!is.null(art)) art_t[[resp]] <- cbind(Response = resp, art)
  if (!is.null(ats)) {
    celdas_t[[resp]] <- cbind(Response = resp, attr(ats, "celdas"))
    attr(ats, "celdas") <- NULL
    ats_t[[resp]] <- cbind(Response = resp, ats)
  }
}
junta <- function(l) { if (!length(l)) return(NULL); t <- do.call(rbind, l); rownames(t) <- NULL; t }
resultados$t5_rangos_dos_factores <- list(estado = junta(estado_t), art = junta(art_t),
                                          ats = junta(ats_t), celdas = junta(celdas_t))}-")
}

rscript_register(
  id = "t5_rank2", covers = "tanda5.rank2", order = 133,
  title = "Dos factores sin normalidad: ART (rangos alineados) y ATS sobre pseudo-rangos",
  code = rscript_t5_rank2_code,
  helpers = "t5_rangos_2f",
  packages = "car")

## ---------------------------------------------------------------------------
## Default Bayes factors
## ---------------------------------------------------------------------------

rscript_helper("t5_bayes", r"-{
## Factores de Bayes por defecto. t de dos grupos (Student) o de las
## diferencias pareadas: JZS de Rouder y cols. (2009), previa de Cauchy de
## escala r sobre el efecto tipificado delta, integrando en una dimensión
## sobre g (en la escala v = log g). La posterior de delta, normalizada en una
## rejilla fina (mediana e intervalo de colas iguales). ANOVA de un factor:
## Rouder y cols. (2012), una sola g, con r_anova = r / sqrt(2). Las mismas
## llamadas a optimize() e integrate() que Numora.
bf_integral_log <- function(lf) {
  segura <- function(v) { x <- lf(v); x[!is.finite(x)] <- -Inf; x }
  opt <- optimize(segura, c(-30, 30), maximum = TRUE)
  mx <- opt$objective
  if (!is.finite(mx)) return(NA_real_)
  val <- tryCatch(integrate(function(v) exp(segura(v) - mx), -Inf, Inf,
                            rel.tol = 1e-10, subdivisions = 2000L)$value,
                  error = function(e) NA_real_)
  exp(log(val) + mx)
}
bf_jzs <- function(t, n1, n2 = NULL, r) {
  if (!is.finite(t)) return(NA_real_)
  if (is.null(n2)) { N <- n1; nu <- n1 - 1 } else { N <- n1 * n2 / (n1 + n2); nu <- n1 + n2 - 2 }
  if (nu < 1) return(NA_real_)
  lnull <- -(nu + 1) / 2 * log1p(t^2 / nu)
  lf <- function(v) {
    g <- exp(v)
    a <- 1 + N * g * r^2
    -0.5 * log(a) - (nu + 1) / 2 * log1p(t^2 / (a * nu)) -
      0.5 * log(2 * pi) - 1.5 * v - 1 / (2 * g) + v - lnull
  }
  bf_integral_log(lf)
}
posterior_delta <- function(t, n1, n2 = NULL, r, conf, n_rejilla = 8001L) {
  if (!is.finite(t)) return(list(mediana = NA_real_, ic = c(NA_real_, NA_real_)))
  if (is.null(n2)) { N <- n1; nu <- n1 - 1 } else { N <- n1 * n2 / (n1 + n2); nu <- n1 + n2 - 2 }
  est <- t / sqrt(N)
  ee <- sqrt(1 / N + est^2 / (2 * nu))
  d <- seq(min(0, est) - 12 * ee, max(0, est) + 12 * ee, length.out = n_rejilla)
  ld <- suppressWarnings(dt(t, nu, ncp = d * sqrt(N), log = TRUE)) + dcauchy(d, 0, r, log = TRUE)
  ld[!is.finite(ld)] <- -Inf
  w <- exp(ld - max(ld))
  fda <- cumsum((w[-1] + w[-n_rejilla]) / 2)
  fda <- c(0, fda / fda[length(fda)])
  q <- function(p) approx(fda, d, xout = p, ties = "ordered")$y
  a <- (1 - conf) / 2
  list(mediana = q(0.5), ic = c(q(a), q(1 - a)))
}
bf_anova_un_factor <- function(y, g, r) {
  ok <- !is.na(y) & !is.na(g)
  y <- y[ok]; g <- droplevels(as.factor(g[ok]))
  a <- nlevels(g); N <- length(y)
  if (a < 2 || N <= a) return(NA_real_)
  Q <- eigen(diag(a) - matrix(1 / a, a, a), symmetric = TRUE)$vectors[, seq_len(a - 1), drop = FALSE]
  X <- model.matrix(~ g - 1) %*% Q
  X <- scale(X, scale = FALSE); yc <- y - mean(y)
  S <- sum(yc^2)
  if (S <= 0) return(NA_real_)
  e <- eigen(crossprod(X), symmetric = TRUE)
  lam <- pmax(e$values, 0)
  bvec <- as.numeric(crossprod(e$vectors, crossprod(X, yc)))
  lf <- function(v) {
    gg <- exp(v)
    vapply(gg, function(gi) {
      quad <- sum(bvec^2 / (1 / gi + lam))
      -0.5 * sum(log1p(gi * lam)) - (N - 1) / 2 * log1p(-min(quad / S, 1 - 1e-15))
    }, numeric(1)) +
      0.5 * log(r^2 / 2) - lgamma(0.5) - 1.5 * v - r^2 / (2 * exp(v)) + v
  }
  bf_integral_log(lf)
}
## Categorías de Jeffreys (1961) con los nombres de Lee y Wagenmakers (2013).
categoria_bf <- function(bf10) {
  vapply(bf10, function(b) {
    if (is.na(b)) return(NA_character_)
    lado <- if (b >= 1) "h1" else "h0"
    x <- if (b >= 1) b else 1 / b
    if (x < 3) "anecdotal" else paste0(lado, "_", if (x < 10) "moderate" else
      if (x < 30) "strong" else if (x < 100) "very_strong" else "extreme")
  }, character(1), USE.NAMES = FALSE)
}
## Los pares que se comparan: todos, o cada nivel frente a la referencia.
pares_bf <- function(niveles, comparaciones, referencia) {
  if (identical(comparaciones, "control") && !is.na(referencia) && referencia %in% niveles) {
    return(lapply(setdiff(niveles, referencia), function(l) c(referencia, l)))
  }
  if (length(niveles) < 2) return(list())
  cb <- combn(niveles, 2)
  lapply(seq_len(ncol(cb)), function(j) cb[, j])
}
fila_bf <- function(resp, l1, l2, tipo, t, n1, n2, r, conf, est) {
  bf <- bf_jzs(t, n1, n2, r)
  po <- posterior_delta(t, n1, n2, r, conf)
  data.frame(Response = resp, Level1 = l1, Level2 = l2, Kind = tipo,
             n1 = n1, n2 = if (is.null(n2)) NA_real_ else n2, Estimate = est,
             t = t, BF10 = bf, BF01 = 1 / bf, Category = categoria_bf(bf),
             Delta = po$mediana, Delta_low = po$ic[1], Delta_high = po$ic[2],
             Conf = conf, r = r, stringsAsFactors = FALSE)
}
}-")

rscript_t5_bayes_code <- function(state) {
  bx <- state$tanda5$bayes
  v <- state$vars
  o <- state$options %||% list()
  sd0 <- state$data
  paired <- identical(bx$design, "paired")
  lv <- lapply(v$responses, function(r) {
    if (paired) {
      m <- tryCatch(friedman_matrix(sd0, r, v$group, v$id_col), error = function(e) NULL)
      if (is.null(m) || ncol(m) < 2) character(0) else colnames(m)
    } else rs_t5_levels(sd0, r, v$group)
  })
  names(lv) <- v$responses
  head <- c(
    "## ===========================================================================",
    paste0("## FACTORES DE BAYES por defecto: condiciones de «", rs_inline(v$group), "»",
           if (paired) paste0(" dentro de cada unidad («", rs_inline(v$id_col), "»)") else ", grupos independientes"),
    "## ===========================================================================",
    rs_comment(c(
      "BF10 = evidencia de una diferencia frente a ninguna; BF01 = 1/BF10. Se leen AL LADO del análisis frecuentista, no en su lugar. La t es la de Student (varianzas iguales), no la de Welch.",
      if (paired && isTRUE(bx$log)) "Escala logarítmica: diferencias de log dentro de cada unidad.")),
    paste0("grupo_bf <- ", rs_chr(v$group)),
    paste0("r_bf <- ", rs_num(bx$r), "   # escala de la previa de Cauchy"),
    paste0("conf_bf <- ", rs_num(bx$conf)),
    paste0("comparaciones_bf <- ", rs_chr(o$comparisons %||% "all")),
    paste0("referencia_bf <- ", rs_chr(o$reference_level %||% NA_character_)),
    paste0("niveles_bf <- ", rs_named_list(lv), "   # en el orden de Numora"))
  body <- if (paired) {
    c(paste0("unidad_bf <- ", rs_chr(v$id_col)),
      paste0("log_bf <- ", if (isTRUE(bx$log)) "TRUE" else "FALSE"),
      r"-{## matriz unidades × condiciones (solo unidades completas), como Friedman
matriz_bf <- function(filas, resp, niveles) {
  y <- numero(filas[[resp]])
  g <- factor(as.character(filas[[grupo_bf]]), levels = niveles)
  u <- as.character(filas[[unidad_bf]])
  ok <- !is.na(y) & !is.na(g) & !is.na(u)
  if (!any(ok)) return(NULL)
  m <- tapply(y[ok], list(u[ok], droplevels(g[ok])), mean)
  m[complete.cases(m), , drop = FALSE]
}
pares_t <- list()
for (resp in names(niveles_bf)) {
  if (length(niveles_bf[[resp]]) < 2) next
  for (pr in pares_bf(niveles_bf[[resp]], comparaciones_bf, referencia_bf)) {
    mm <- matriz_bf(datos[as.character(datos[[grupo_bf]]) %in% pr, , drop = FALSE], resp, pr)
    if (is.null(mm) || !all(pr %in% colnames(mm))) next
    a <- mm[, pr[1]]; b <- mm[, pr[2]]
    if (log_bf) { if (any(a <= 0 | b <= 0)) next; a <- log(a); b <- log(b) }
    d <- b - a
    if (length(d) < 2 || sd(d) == 0) next
    tt <- mean(d) / (sd(d) / sqrt(length(d)))
    pares_t[[length(pares_t) + 1]] <- fila_bf(resp, pr[1], pr[2], "paired", tt,
                                              length(d), NULL, r_bf, conf_bf, mean(d))
  }
}
resultados$t5_bayes <- list(pares = if (length(pares_t)) do.call(rbind, pares_t))}-")
  } else {
    r"-{pares_t <- list(); anova_t <- list()
for (resp in names(niveles_bf)) {
  y <- numero(datos[[resp]])
  g <- factor(as.character(datos[[grupo_bf]]), levels = niveles_bf[[resp]])
  ok <- !is.na(y) & !is.na(g)
  y <- y[ok]; g <- droplevels(g[ok])
  lv <- levels(g)
  for (pr in pares_bf(lv, comparaciones_bf, referencia_bf)) {
    a <- y[g == pr[1]]; b <- y[g == pr[2]]
    if (length(a) < 2 || length(b) < 2) next
    tt <- tryCatch(unname(t.test(b, a, var.equal = TRUE)$statistic), error = function(e) NA_real_)
    fila <- fila_bf(resp, pr[1], pr[2], "groups", tt, length(a), length(b), r_bf, conf_bf,
                    mean(b) - mean(a))
    va <- var(a); vb <- var(b)
    fila$Var_ratio <- if (min(va, vb) > 0) max(va, vb) / min(va, vb) else NA_real_
    pares_t[[length(pares_t) + 1]] <- fila
  }
  if (length(lv) >= 3) {
    ra <- r_bf / sqrt(2)
    bf <- bf_anova_un_factor(y, g, ra)
    anova_t[[length(anova_t) + 1]] <- data.frame(Response = resp, k = length(lv), N = length(y),
      BF10 = bf, BF01 = 1 / bf, Category = categoria_bf(bf), r = ra, stringsAsFactors = FALSE)
  }
}
resultados$t5_bayes <- list(pares = if (length(pares_t)) do.call(rbind, pares_t),
                            anova = if (length(anova_t)) do.call(rbind, anova_t))}-"
  }
  c(head, body)
}

rscript_register(
  id = "t5_bayes", covers = "tanda5.bayes", order = 134,
  title = "Factores de Bayes por defecto (JZS de cada par, ANOVA de un factor) y la posterior del efecto",
  code = rscript_t5_bayes_code,
  helpers = "t5_bayes")

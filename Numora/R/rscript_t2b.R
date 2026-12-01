## ---------------------------------------------------------------------------
## rscript_t2b.R -- the sections of the reproducible R script for the analyses
## of tanda 2b (state$t2b, stats_tanda2b.R): the ANCOVA (stats_ancova.R), the
## multiple regression (stats_regression.R) and the three-factor model
## (stats_multifactor.R). (UTF-8)
##
## Each section is registered with rscript_register() (rscript.R) and writes R
## code that repeats, with base R, stats and car, the arithmetic of its engine:
##
##  * ancova      the type III tests of the terms with HC2 and the HTZ test
##                (Pustejovsky & Tipton, 2018), the common slopes, the adjusted
##                means and their pairs with HC2 and Bell-McCaffrey df, the
##                parallel-slopes test by wild bootstrap of the HC3 Wald
##                statistic (same seed and same calls to the RNG, so the same
##                p), the slope of each group, the comparisons at chosen values
##                of the covariate, and the adjustment by family; the classical
##                F and t when the robust fit is not defined;
##  * regression  the type II F of each term with the adjustment of its family,
##                the VIF, the coefficients with the interval of the family's
##                level, the standardized coefficients and the overall F;
##  * threeway    the Welch-James tests of the seven terms (or the classical
##                type III F, also with the three-factor interaction left out),
##                the marginal means and their pairs (Welch, Holm within each
##                factor, Bonferroni intervals) and the adjustment of each term
##                across the responses of its family.
##
## The helpers of the robust linear model (mc_robusto, prueba_htz,
## wald_salvaje) are in rscript_comun.R; welch_james and contraste_celdas,
## ajuste_familia and nivel_ic_familia in rscript_numora.R. The numbers are
## checked against the app by Developer/Numora/tests/testthat/test-guion-r-modelos-lineales.R.
## ---------------------------------------------------------------------------

## ---------------------------------------------------------------------------
## Helpers of the script
## ---------------------------------------------------------------------------

rscript_helper("medias_marginales_L", r"-{
## Filas de la matriz del diseño de un ajuste para una rejilla de valores
## nuevos (los mismos contrastes y niveles que el ajuste).
filas_diseno <- function(ajuste, rejilla) {
  tt <- delete.response(terms(ajuste))
  mf <- model.frame(tt, rejilla, xlev = ajuste$xlevels)
  model.matrix(tt, mf, contrasts.arg = ajuste$contrasts)
}
## Coeficientes de las medias marginales de `por` (Searle, Speed y Milliken,
## 1980; lo que da emmeans): el modelo predicho en cada combinación de los
## factores, con las covariables en `en`, y promediado con el mismo peso
## sobre los niveles del otro factor. Una fila por nivel de `por`.
medias_L <- function(ajuste, d, por, factores, en) {
  nv <- lapply(factores, function(f) levels(d[[f]]))
  names(nv) <- factores
  rejilla <- expand.grid(nv, stringsAsFactors = FALSE)
  for (f in factores) rejilla[[f]] <- factor(rejilla[[f]], levels = levels(d[[f]]))
  if ("C" %in% names(d)) {
    clave <- do.call(paste, c(lapply(factores, function(f) as.character(rejilla[[f]])),
                              list(sep = " | ")))
    rejilla$C <- factor(clave, levels = levels(d$C))
  }
  for (cv in names(en)) rejilla[[cv]] <- en[[cv]]
  X <- filas_diseno(ajuste, rejilla)
  L <- do.call(rbind, lapply(levels(d[[por]]), function(l) {
    colMeans(X[rejilla[[por]] == l, , drop = FALSE])
  }))
  rownames(L) <- levels(d[[por]])
  L
}
}-")

rscript_helper("hipotesis_tres_factores", r"-{
## Matrices de hipótesis (contrastes que suman cero) de los siete términos de
## tres factores; celdas en el orden de expand.grid(A, B, C) (A varía antes).
hipotesis_tres_factores <- function(a, b, c) {
  ct <- function(k) cbind(diag(k - 1), -1)
  j <- function(k) matrix(1, 1, k)
  K <- function(z, y, x) kronecker(z, kronecker(y, x))
  list(A = K(j(c), j(b), ct(a)), B = K(j(c), ct(b), j(a)), C = K(ct(c), j(b), j(a)),
       `A:B` = K(j(c), ct(b), ct(a)), `A:C` = K(ct(c), j(b), ct(a)),
       `B:C` = K(ct(c), ct(b), j(a)), `A:B:C` = K(ct(c), ct(b), ct(a)))
}
}-")

## ---------------------------------------------------------------------------
## Constants of a section, as R source
## ---------------------------------------------------------------------------

#' The responses of a tanda-2b result whose model was fitted.
rs_t2b_ok <- function(x) {
  x$responses[vapply(x$responses, function(r) identical(x$results[[r]]$status, "ok"),
                     logical(1))]
}

#' The levels of one column of the data of each fitted response, as a named
#' list (the levels Numora used, after dropping the empty ones and putting the
#' reference first).
rs_t2b_levels <- function(x, ok, col) {
  stats::setNames(lapply(ok, function(r) {
    f <- x$results[[r]]$data[[col]]
    if (is.null(f)) character(0) else levels(f)
  }), ok)
}

## ---------------------------------------------------------------------------
## ANCOVA
## ---------------------------------------------------------------------------

rscript_ancova_code <- function(state) {
  x <- state$t2b
  ok <- rs_t2b_ok(x)
  has_B <- !is.null(x$factor2)
  at <- suppressWarnings(as.numeric((state$options$t2b %||% list())$at %||% numeric(0)))
  c(
    "## ===========================================================================",
    paste0("## ANCOVA: las respuestas frente a «", rs_inline(x$group), "»",
           if (has_B) paste0(" × «", rs_inline(x$factor2), "»"),
           ", ajustadas por ", paste0("«", rs_inline(x$covariates), "»", collapse = ", ")),
    "## ===========================================================================",
    rs_comment(c(
      paste0("Modelo y ~ ", if (has_B) "A * B" else "A", " + covariable(s), con una pendiente común por covariable, por mínimos cuadrados. Pruebas de los términos: hipótesis de tipo III con contrastes de suma cero (car::Anova), cada una con la covarianza HC2 y la T² de Hotelling aproximada de Pustejovsky y Tipton (2018, prueba HTZ), que no supone varianzas iguales; la F clásica de tipo III queda al lado. Si algún punto tiene palanca 1 (el ajuste robusto no existe), la F y la t clásicas, como Numora."),
      "Medias ajustadas: cada grupo predicho en la media de la covariable (y promediado con el mismo peso sobre el otro factor, como emmeans), con error HC2 y gl de Bell y McCaffrey (2002); lo mismo para las pendientes comunes y los pares. Los pares se ajustan en la familia de cada respuesta (Holm en las confirmatorias, BH en la exploratoria), con el intervalo al nivel de la familia; cada término, entre las respuestas de su familia.",
      "Pendientes paralelas: el modelo con una pendiente por grupo (o celda) frente a la común, por bootstrap salvaje de la prueba de Wald HC3 (Davidson y Flachaire, 2008), con la semilla de Numora para ese paso; con ella, el p es exactamente el de Numora. Con una covariable, además, los grupos comparados en valores elegidos de ella (los cuartiles si no se eligieron), con el modelo de pendientes separadas, Holm sobre todas esas comparaciones e intervalos de Bonferroni.")),
    paste0("grupo_anc <- ", rs_chr(x$group)),
    paste0("factor_2_anc <- ", if (has_B) rs_chr(x$factor2) else "NULL"),
    paste0("covariables <- ", rs_chr(x$covariates)),
    paste0("niveles_todos <- ", rs_chr(x$levels), "   # la referencia primero"),
    paste0("modo_anc <- ", rs_chr(x$comparisons %||% "all"),
           "   # all = todos los pares; control = cada grupo frente a la referencia"),
    paste0("niveles_A <- ", rs_named_list(rs_t2b_levels(x, ok, "A"))),
    paste0("niveles_B <- ", if (has_B) rs_named_list(rs_t2b_levels(x, ok, "B")) else "NULL"),
    paste0("familia_anc <- ", rs_named_chr(x$roles[ok])),
    paste0("valores_en <- ", rs_num(at), "   # valores de la covariable elegidos (vacío: los cuartiles)"),
    paste0("B_salvaje <- ", rs_num(ANCOVA_WB_B), "; semilla_salvaje <- ", rs_num(ANCOVA_WB_SEED),
           "   # bootstrap salvaje de las pendientes paralelas"),
    r"-{covs <- paste0("x", seq_along(covariables))
nombre_cov <- setNames(covariables, covs)
tiene_B <- !is.null(factor_2_anc)
factores <- c("A", if (tiene_B) "B")
etiqueta_t <- c(A = grupo_anc, B = if (tiene_B) factor_2_anc else "",
                `A:B` = paste(grupo_anc, "×", if (tiene_B) factor_2_anc else ""), nombre_cov)
clave_t <- c(A = "main1", B = "main2", `A:B` = "interaction",
             setNames(paste0("cov", seq_along(covs)), covs))
## Los pares (contraste = b - a): todos, o cada grupo frente a la referencia
if (modo_anc == "control") {
  pares_anc <- data.frame(a = niveles_todos[1], b = niveles_todos[-1], stringsAsFactors = FALSE)
} else {
  cb <- combn(seq_along(niveles_todos), 2)
  pares_anc <- data.frame(a = niveles_todos[cb[1, ]], b = niveles_todos[cb[2, ]],
                          stringsAsFactors = FALSE)
}
anc <- list()
for (resp in names(niveles_A)) {
  fam <- familia_anc[[resp]]
  d <- data.frame(y = numero(datos[[resp]]),
                  A = factor(datos[[grupo_anc]], levels = niveles_A[[resp]]))
  if (tiene_B) d$B <- factor(datos[[factor_2_anc]], levels = niveles_B[[resp]])
  for (i in seq_along(covs)) d[[covs[i]]] <- numero(datos[[covariables[i]]])
  d <- d[complete.cases(d), , drop = FALSE]
  d$A <- droplevels(d$A)
  if (tiene_B) d$B <- droplevels(d$B)
  d$C <- if (tiene_B) {
    factor(paste(d$A, d$B, sep = " | "),
           levels = as.vector(outer(levels(d$A), levels(d$B), paste, sep = " | ")))
  } else d$A
  d$C <- droplevels(d$C)
  ajuste <- lm(as.formula(paste("y ~", paste(c(if (tiene_B) "A * B" else "A", covs),
                                              collapse = " + "))), d)
  gl_res <- ajuste$df.residual
  ## Tipo III con contrastes de suma cero: hipótesis sobre las medias sin ponderar
  ctr <- list(A = "contr.sum"); if (tiene_B) ctr$B <- "contr.sum"
  ajuste_suma <- lm(formula(ajuste), d, contrasts = ctr)
  av <- car::Anova(ajuste_suma, type = "III")
  ## La inferencia robusta (NULL si algún punto tiene palanca 1)
  rob <- mc_robusto(model.matrix(ajuste_suma), d$y)
  rob_t <- if (!is.null(rob)) mc_robusto(model.matrix(ajuste), d$y)
  tt <- setdiff(rownames(av), c("Residuals", "(Intercept)"))
  asg <- attr(model.matrix(ajuste_suma), "assign")
  tl <- attr(terms(ajuste_suma), "term.labels")
  ht <- lapply(tt, function(t) {
    if (is.null(rob)) return(NULL)
    Lt <- diag(length(rob$beta))[which(asg == match(t, tl)), , drop = FALSE]
    colnames(Lt) <- names(rob$beta)
    r <- prueba_htz(rob, Lt)
    if (is.finite(r$p)) r
  })
  robusto <- !is.null(rob_t) && !any(vapply(ht, is.null, logical(1)))
  anc$terminos <- rbind(anc$terminos, data.frame(
    Parameter = resp, Family = fam, Term = unname(etiqueta_t[tt]),
    Term_key = unname(clave_t[tt]), Df = av[tt, "Df"],
    Df_res = if (robusto) sapply(ht, `[[`, "gl2") else gl_res,
    F_value = if (robusto) sapply(ht, `[[`, "F") else av[tt, "F value"],
    P_value = if (robusto) sapply(ht, `[[`, "p") else av[tt, "Pr(>F)"],
    Test_type = if (robusto) "htz" else "classical",
    F_classical = av[tt, "F value"], P_classical = av[tt, "Pr(>F)"],
    row.names = NULL, stringsAsFactors = FALSE))
  ## Combinaciones lineales de los coeficientes: HC2 y Bell-McCaffrey (la t
  ## clásica si no hay ajuste robusto)
  combina <- function(Lm) {
    if (robusto) {
      r <- contrastes_hc2(rob_t, Lm[, names(rob_t$beta), drop = FALSE])
      return(list(est = r$Estimate, ee = r$SE, gl = r$df))
    }
    b <- coef(ajuste); V <- vcov(ajuste); Lm <- Lm[, names(b), drop = FALSE]
    list(est = drop(Lm %*% b), ee = sqrt(pmax(0, rowSums((Lm %*% V) * Lm))),
         gl = rep(gl_res, nrow(Lm)))
  }
  ## Pendientes comunes
  Lb <- diag(length(coef(ajuste)))[match(covs, names(coef(ajuste))), , drop = FALSE]
  colnames(Lb) <- names(coef(ajuste))
  sb <- combina(Lb)
  qb <- qt(1 - alpha / 2, sb$gl)
  anc$pendientes <- rbind(anc$pendientes, data.frame(
    Parameter = resp, Family = fam, Covariate = unname(nombre_cov[covs]),
    Slope = sb$est, SE = sb$ee, df = sb$gl,
    CI_low = sb$est - qb * sb$ee, CI_high = sb$est + qb * sb$ee,
    P_value = 2 * pt(-abs(sb$est / sb$ee), sb$gl), stringsAsFactors = FALSE))
  ## Pendientes paralelas: una pendiente por grupo (celda) frente a la común
  ajuste_sep <- tryCatch(lm(as.formula(paste("y ~", paste(c(if (tiene_B) "A * B" else "A",
                                                             paste0("C:", covs)), collapse = " + "))), d),
                         error = function(e) NULL)
  par <- data.frame(Parameter = resp, Family = fam, F_value = NA_real_, Df = NA_real_,
                    Df_res = NA_real_, P_value = NA_real_, Test_type = NA_character_,
                    B = NA_integer_, F_classical = NA_real_, P_classical = NA_real_,
                    stringsAsFactors = FALSE)
  if (!is.null(ajuste_sep) && ajuste_sep$df.residual >= 1 && !anyNA(coef(ajuste_sep)) &&
      ajuste_sep$df.residual < gl_res) {
    a <- anova(ajuste, ajuste_sep)
    par$F_value <- par$F_classical <- a$F[2]
    par$P_value <- par$P_classical <- a[["Pr(>F)"]][2]
    par$Df <- a$Df[2]; par$Df_res <- a$Res.Df[2]; par$Test_type <- "classical"
    ## la pendiente de cada grupo igual a la del primero: bootstrap salvaje
    rs <- if (robusto) mc_robusto(model.matrix(ajuste_sep), d$y)
    if (!is.null(rs)) {
      Ls <- do.call(rbind, lapply(covs, function(cv) {
        nm <- paste0("C", levels(d$C), ":", cv)
        m <- matrix(0, length(nm) - 1, length(rs$beta), dimnames = list(NULL, names(rs$beta)))
        for (j in seq_len(nrow(m))) { m[j, nm[j + 1]] <- 1; m[j, nm[1]] <- -1 }
        m
      }))
      wb <- wald_salvaje(rs, Ls, B = B_salvaje, sem = semilla_salvaje)
      if (is.finite(wb$p)) {
        par$F_value <- wb$F; par$P_value <- wb$p
        par$Test_type <- "wild_bootstrap"; par$B <- wb$B
      }
    }
    cf <- coef(ajuste_sep)
    anc$pendientes_grupo <- rbind(anc$pendientes_grupo, do.call(rbind, lapply(covs, function(cv) {
      nm <- paste0("C", levels(d$C), ":", cv)
      data.frame(Parameter = resp, Family = fam, Covariate = nombre_cov[[cv]],
                 Group = levels(d$C), Slope = unname(cf[nm]), stringsAsFactors = FALSE)
    })))
  } else {
    ajuste_sep <- NULL
  }
  anc$paralelas <- rbind(anc$paralelas, par)
  ## Medias ajustadas (covariables en su media) y sus pares
  en_media <- lapply(setNames(covs, covs), function(cv) mean(d[[cv]]))
  L <- medias_L(ajuste, d, "A", factores, en_media)
  em <- combina(L)
  q <- qt(1 - alpha / 2, em$gl)
  anc$medias <- rbind(anc$medias, data.frame(
    Parameter = resp, Family = fam, Group = levels(d$A), n = as.integer(table(d$A)),
    Mean = as.numeric(tapply(d$y, d$A, mean)),
    SD = as.numeric(tapply(d$y, d$A, function(v) if (length(v) > 1) sd(v) else NA_real_)),
    Adj_mean = em$est, SE = em$ee, df = em$gl,
    CI_low = em$est - q * em$ee, CI_high = em$est + q * em$ee, stringsAsFactors = FALSE))
  util <- pares_anc$a %in% levels(d$A) & pares_anc$b %in% levels(d$A)
  est <- ee <- glc <- rep(NA_real_, nrow(pares_anc))
  if (any(util)) {
    cc <- combina(L[pares_anc$b[util], , drop = FALSE] - L[pares_anc$a[util], , drop = FALSE])
    est[util] <- cc$est; ee[util] <- cc$ee; glc[util] <- cc$gl
  }
  anc$contrastes <- rbind(anc$contrastes, data.frame(
    Parameter = resp, Family = fam, Contrast = paste(pares_anc$b, "−", pares_anc$a),
    Group_a = pares_anc$a, Group_b = pares_anc$b, Estimate = est, SE = ee, df = glc,
    t = est / ee, P_value = 2 * pt(-abs(est / ee), glc),
    Test_type = if (robusto) "hc2_bm" else "classical", stringsAsFactors = FALSE))
  ## Con una covariable y pendientes separadas: los grupos comparados en
  ## valores elegidos de ella (modelo de pendientes separadas, error clásico)
  if (!is.null(ajuste_sep) && length(covs) == 1 && any(util)) {
    cv <- covs; xc <- d[[cv]]
    pts <- valores_en[is.finite(valores_en)]
    if (!length(pts)) pts <- unname(quantile(xc, c(0.25, 0.5, 0.75)))
    pts <- sort(unique(signif(pts, 6)))
    pu <- pares_anc[util, , drop = FALSE]
    b <- coef(ajuste_sep); V <- vcov(ajuste_sep); gl_sep <- ajuste_sep$df.residual
    en <- do.call(rbind, lapply(pts, function(p) {
      Lp <- medias_L(ajuste_sep, d, "A", factores, setNames(list(p), cv))
      Lpc <- (Lp[pu$b, , drop = FALSE] - Lp[pu$a, , drop = FALSE])[, names(b), drop = FALSE]
      e <- drop(Lpc %*% b); s <- sqrt(pmax(0, rowSums((Lpc %*% V) * Lpc)))
      data.frame(Parameter = resp, Family = fam, At = p, Contrast = paste(pu$b, "−", pu$a),
                 Estimate = e, SE = s, df = gl_sep, P_value = 2 * pt(-abs(e / s), gl_sep),
                 Outside = p < min(xc) || p > max(xc), stringsAsFactors = FALSE)
    }))
    m <- nrow(en)
    en$P_adj <- p.adjust(en$P_value, "holm"); en$m <- m
    qm <- qt(1 - alpha / (2 * m), en$df)
    en$Conf_level <- 1 - alpha / m
    en$CI_low <- en$Estimate - qm * en$SE; en$CI_high <- en$Estimate + qm * en$SE
    anc$en <- rbind(anc$en, en)
  }
  anc$modelo <- rbind(anc$modelo, data.frame(
    Parameter = resp, Family = fam, N = nrow(d), Df_res = gl_res, Sigma = sigma(ajuste),
    R2 = summary(ajuste)$r.squared, Robust = robusto, stringsAsFactors = FALSE))
}
## Cada término, ajustado entre las respuestas de su familia
if (!is.null(anc$terminos)) {
  anc$terminos$P_adj <- anc$terminos$P_value
  anc$terminos$P_adjust_method <- "none"; anc$terminos$m <- 1L
  for (tk in unique(anc$terminos$Term_key)) {
    i <- which(anc$terminos$Term_key == tk)
    aj <- ajuste_familia(anc$terminos$P_value[i], anc$terminos$Family[i])
    anc$terminos$P_adj[i] <- aj$p_adj
    anc$terminos$P_adjust_method[i] <- aj$metodo; anc$terminos$m[i] <- aj$m
  }
}
## Los pares, ajustados en su familia, con el intervalo del nivel de la familia
if (!is.null(anc$contrastes)) {
  ct <- anc$contrastes
  aj <- ajuste_familia(ct$P_value, ct$Family)
  ct$P_adj <- aj$p_adj; ct$P_adjust_method <- aj$metodo; ct$m <- aj$m
  ct$Conf_level <- NA_real_; ct$CI_type <- NA_character_
  ct$CI_low <- ct$CI_high <- NA_real_
  for (f in unique(ct$Family)) {
    i <- which(ct$Family == f & !is.na(ct$P_value))
    if (!length(i)) next
    nv <- nivel_ic_familia(alpha, ct$P_adjust_method[i[1]], ct$m[i[1]], sum(ct$P_adj[i] < alpha))
    q <- qt(1 - (1 - nv$conf) / 2, ct$df[i])
    ct$Conf_level[i] <- nv$conf; ct$CI_type[i] <- nv$tipo
    ct$CI_low[i] <- ct$Estimate[i] - q * ct$SE[i]
    ct$CI_high[i] <- ct$Estimate[i] + q * ct$SE[i]
  }
  anc$contrastes <- ct
}
resultados$ancova <- list(terminos = anc$terminos, pendientes = anc$pendientes,
                          paralelas = anc$paralelas, pendientes_grupo = anc$pendientes_grupo,
                          medias = anc$medias, contrastes = anc$contrastes,
                          en_valores = anc$en, modelo = anc$modelo)
}-")
}

rscript_register(
  id = "ancova", covers = "t2b", order = 90,
  title = "ANCOVA: términos (HC2 y HTZ), pendientes, medias ajustadas y pares (HC2, Bell-McCaffrey), pendientes paralelas (bootstrap salvaje) y ajuste",
  applies = function(state) identical(state$t2b$kind, "ancova"),
  code = rscript_ancova_code,
  helpers = c("ajuste_familia", "nivel_ic_familia", "mc_robusto", "prueba_htz",
              "wald_salvaje", "medias_marginales_L"),
  packages = "car",
  limits = function(state) {
    out <- c(rs_lim_anc_diag = "en la ANCOVA, la eta² parcial (descriptiva), los diagnósticos de los residuos (normalidad, Levene, Cook) y la comprobación de la covariable entre los grupos (desequilibrio y extrapolación)")
    if (length(state$t2b$covariates) == 1) {
      out <- c(out, rs_lim_anc_jn = "en la ANCOVA, la región de Johnson-Neyman de cada par (los valores de la covariable en los que la diferencia es significativa)")
    }
    out
  })

## ---------------------------------------------------------------------------
## Multiple regression
## ---------------------------------------------------------------------------

rscript_regression_code <- function(state) {
  x <- state$t2b
  ok <- rs_t2b_ok(x)
  fs <- if (length(x$factors)) paste0("f", seq_along(x$factors)) else character(0)
  lv <- stats::setNames(lapply(fs, function(f) rs_t2b_levels(x, ok, f)), fs)
  lv_src <- if (length(fs)) {
    paste0("list(\n", paste0("  ", fs, " = ", vapply(lv, rs_named_list, "", indent = "    "),
                             collapse = ",\n"), ")")
  } else "list()"
  c(
    "## ===========================================================================",
    paste0("## REGRESIÓN MÚLTIPLE: las respuestas frente a ",
           paste0("«", rs_inline(c(x$predictors, x$factors)), "»", collapse = ", ")),
    "## ===========================================================================",
    rs_comment(c(
      "Modelo aditivo por mínimos cuadrados, y ~ x1 + x2 + ... (+ factores). Cada término con la F clásica de tipo II (car::Anova), ajustada entre los términos de la familia de su respuesta (Holm en las confirmatorias, BH en la exploratoria); cada coeficiente con su intervalo al nivel que va con ese ajuste y, si su término tiene una sola columna, el p ajustado del término. Coeficientes tipificados: en desviaciones típicas de la respuesta por desviación típica del predictor (por categoría en un factor). VIF de car::vif (en un factor de varias columnas, GVIF^(1/(2 gl)) al cuadrado).")),
    paste0("predictores <- ", rs_chr(x$predictors)),
    paste0("factores_reg <- ", rs_chr(x$factors %||% character(0))),
    paste0("niveles_reg <- ", lv_src),
    paste0("familia_reg <- ", rs_named_chr(x$roles[ok])),
    r"-{xs <- paste0("x", seq_along(predictores))
fs <- if (length(factores_reg)) paste0("f", seq_along(factores_reg)) else character(0)
nombres_reg <- setNames(c(predictores, factores_reg), c(xs, fs))
reg <- list()
for (resp in names(familia_reg)) {
  fam <- familia_reg[[resp]]
  d <- data.frame(y = numero(datos[[resp]]))
  for (i in seq_along(xs)) d[[xs[i]]] <- numero(datos[[predictores[i]]])
  for (i in seq_along(fs)) d[[fs[i]]] <- factor(datos[[factores_reg[i]]],
                                                levels = niveles_reg[[fs[i]]][[resp]])
  d <- d[complete.cases(d), , drop = FALSE]
  for (f in fs) d[[f]] <- droplevels(d[[f]])
  fs_ok <- fs[vapply(fs, function(f) nlevels(d[[f]]) >= 2, logical(1))]
  ajuste <- lm(as.formula(paste("y ~", paste(c(xs, fs_ok), collapse = " + "))), d)
  gl_res <- ajuste$df.residual
  av <- car::Anova(ajuste, type = "II")
  tt <- setdiff(rownames(av), "Residuals")
  ## VIF de cada término (GVIF^(1/(2 gl)) al cuadrado en uno de varias columnas)
  et <- attr(terms(ajuste), "term.labels")
  vif <- setNames(rep(NA_real_, length(et)), et)
  if (length(et) >= 2) {
    v <- tryCatch(suppressWarnings(car::vif(ajuste)), error = function(e) NULL)
    if (is.matrix(v)) vif[rownames(v)] <- v[, ncol(v)]^2 else if (!is.null(v)) vif[names(v)] <- v
  }
  reg$terminos <- rbind(reg$terminos, data.frame(
    Parameter = resp, Family = fam, Term = tt, Term_key = tt, Df = av[tt, "Df"],
    Df_res = gl_res, F_value = av[tt, "F value"], P_value = av[tt, "Pr(>F)"],
    VIF = unname(vif[tt]), row.names = NULL, stringsAsFactors = FALSE))
  ## Los coeficientes, con el término al que pertenece cada uno
  sm <- summary(ajuste)
  cf <- sm$coefficients
  termino <- c("(Intercept)", et)[attr(model.matrix(ajuste), "assign") + 1]
  nivel <- vapply(seq_along(termino), function(i) {
    if (termino[i] %in% fs) sub(paste0("^", termino[i]), "", rownames(cf)[i]) else ""
  }, character(1))
  sd_y <- sd(d$y)
  escala <- vapply(termino, function(t) {
    if (t %in% xs) sd(d[[t]]) / sd_y else if (t %in% fs) 1 / sd_y else NA_real_
  }, numeric(1))
  reg$coeficientes <- rbind(reg$coeficientes, data.frame(
    Parameter = resp, Family = fam, Term = termino, Level = nivel, Estimate = cf[, 1],
    SE = cf[, 2], t = cf[, 3], df = gl_res, P_value = cf[, 4], Std_scale = unname(escala),
    row.names = NULL, stringsAsFactors = FALSE))
  fst <- sm$fstatistic
  reg$modelo <- rbind(reg$modelo, data.frame(
    Parameter = resp, Family = fam, N = nrow(d), Params = length(coef(ajuste)),
    Df_res = gl_res, R2 = sm$r.squared, R2_adj = sm$adj.r.squared,
    F_value = unname(fst[1]), Df1 = unname(fst[2]), Df2 = unname(fst[3]),
    P_value = unname(pf(fst[1], fst[2], fst[3], lower.tail = FALSE)), Sigma = sm$sigma,
    stringsAsFactors = FALSE))
}
if (!is.null(reg$terminos)) {
  ## cada término es una hipótesis de la familia de su respuesta
  tm <- reg$terminos
  aj <- ajuste_familia(tm$P_value, tm$Family)
  tm$P_adj <- aj$p_adj; tm$P_adjust_method <- aj$metodo; tm$m <- aj$m
  co <- reg$coeficientes
  co$Conf_level <- 1 - alpha; co$CI_type <- NA_character_
  co$P_adj <- NA_real_; co$P_adjust_method <- "none"
  for (f in unique(co$Family)) {
    tf <- tm[tm$Family == f, , drop = FALSE]
    if (!nrow(tf)) next
    nv <- nivel_ic_familia(alpha, tf$P_adjust_method[1], tf$m[1], sum(tf$P_adj < alpha))
    i <- which(co$Family == f & co$Term != "(Intercept)")
    co$Conf_level[i] <- nv$conf; co$CI_type[i] <- nv$tipo
    ## el p ajustado del término, en los coeficientes de un término de una columna
    h <- match(paste(co$Parameter[i], co$Term[i]), paste(tf$Parameter, tf$Term_key))
    una <- !is.na(h) & tf$Df[h] == 1
    co$P_adj[i[una]] <- tf$P_adj[h[una]]
    co$P_adjust_method[i] <- tf$P_adjust_method[1]
  }
  q <- qt(1 - (1 - co$Conf_level) / 2, co$df)
  co$CI_low <- co$Estimate - q * co$SE
  co$CI_high <- co$Estimate + q * co$SE
  co$Std_estimate <- co$Estimate * co$Std_scale
  co$Std_low <- co$CI_low * co$Std_scale
  co$Std_high <- co$CI_high * co$Std_scale
  ## los nombres de las columnas de los datos
  co$Term <- ifelse(co$Term %in% names(nombres_reg), unname(nombres_reg[co$Term]), co$Term)
  tm$Term <- unname(nombres_reg[tm$Term]); tm$Term_key <- tm$Term
  reg$terminos <- tm; reg$coeficientes <- co
}
resultados$regresion <- list(terminos = reg$terminos, coeficientes = reg$coeficientes,
                             modelo = reg$modelo)
}-")
}

rscript_register(
  id = "regression", covers = "t2b", order = 91,
  title = "Regresión múltiple: F de tipo II de cada término, coeficientes (también tipificados) con su intervalo, VIF, R² y ajuste por familias",
  applies = function(state) identical(state$t2b$kind, "regression"),
  code = rscript_regression_code,
  helpers = c("ajuste_familia", "nivel_ic_familia"),
  packages = "car",
  limits = function(state) c(rs_lim_reg_diag = "en la regresión, la eta² parcial (descriptiva) y los diagnósticos de los residuos y la influencia (normalidad, varianza no constante, Cook y palanca)"))

## ---------------------------------------------------------------------------
## Three factors
## ---------------------------------------------------------------------------

rscript_threeway_code <- function(state) {
  x <- state$t2b
  ok <- rs_t2b_ok(x)
  f <- x$factors
  c(
    "## ===========================================================================",
    paste0("## TRES FACTORES: «", rs_inline(f[1]), "» × «", rs_inline(f[2]), "» × «",
           rs_inline(f[3]), "», con sus interacciones"),
    "## ===========================================================================",
    rs_comment(c(
      "Pruebas de Welch-James (Johansen, 1980) de los siete términos sobre las medias de celda, cada celda con su varianza. Si alguna celda tiene una sola unidad, o ninguna más de dos, o Welch-James no está definida, la F clásica de tipo III con contrastes de suma cero (car::Anova); sin grados de libertad residuales con el modelo completo, se deja fuera la interacción de los tres factores (y ~ (A + B + C)^2) y la F clásica, como Numora.",
      "Cada término se ajusta entre las respuestas de su familia. Medias marginales de cada factor (medias sin ponderar de las medias de celda) y sus pares, con error de tipo Welch y gl de Satterthwaite, Holm dentro de cada factor e intervalos de Bonferroni.")),
    paste0("factores_3 <- ", rs_chr(f)),
    paste0("niveles_3A <- ", rs_named_list(rs_t2b_levels(x, ok, "A")), "   # la referencia primero"),
    paste0("niveles_3B <- ", rs_named_list(rs_t2b_levels(x, ok, "B"))),
    paste0("niveles_3C <- ", rs_named_list(rs_t2b_levels(x, ok, "C"))),
    paste0("familia_3f <- ", rs_named_chr(x$roles[ok])),
    r"-{etiqueta_3 <- c(A = factores_3[1], B = factores_3[2], C = factores_3[3],
                `A:B` = paste(factores_3[1], "×", factores_3[2]),
                `A:C` = paste(factores_3[1], "×", factores_3[3]),
                `B:C` = paste(factores_3[2], "×", factores_3[3]),
                `A:B:C` = paste(factores_3[1], "×", factores_3[2], "×", factores_3[3]))
tf3 <- list()
for (resp in names(niveles_3A)) {
  fam <- familia_3f[[resp]]
  d <- data.frame(y = numero(datos[[resp]]),
                  A = factor(datos[[factores_3[1]]], levels = niveles_3A[[resp]]),
                  B = factor(datos[[factores_3[2]]], levels = niveles_3B[[resp]]),
                  C = factor(datos[[factores_3[3]]], levels = niveles_3C[[resp]]))
  d <- d[complete.cases(d), , drop = FALSE]
  a <- nlevels(d$A); b <- nlevels(d$B); cc <- nlevels(d$C)
  ## sin gl residuales con el modelo completo, fuera la interacción de los tres
  reducido <- nrow(d) <= a * b * cc
  clasica <- car::Anova(lm(if (reducido) y ~ (A + B + C)^2 else y ~ A * B * C, data = d,
                           contrasts = list(A = "contr.sum", B = "contr.sum", C = "contr.sum")),
                        type = "III")
  rejilla <- expand.grid(A = levels(d$A), B = levels(d$B), C = levels(d$C),
                         stringsAsFactors = FALSE)
  rejilla$clave <- paste(rejilla$A, rejilla$B, rejilla$C, sep = " | ")
  celda <- factor(paste(d$A, d$B, d$C, sep = " | "), levels = rejilla$clave)
  rejilla$n <- as.integer(tapply(d$y, celda, length))
  rejilla$media <- as.numeric(tapply(d$y, celda, mean))
  rejilla$var <- as.numeric(tapply(d$y, celda, function(v) if (length(v) > 1) var(v) else NA_real_))
  fina <- any(rejilla$n == 1)
  solo_pares <- !fina && max(rejilla$n) <= 2
  wj <- NULL
  if (!reducido && !fina && !solo_pares) {
    wj <- lapply(hipotesis_tres_factores(a, b, cc), function(C)
      welch_james(rejilla$media, rejilla$var, rejilla$n, C))
    if (any(vapply(wj, function(w) is.null(w) || !is.finite(w$p), logical(1)))) wj <- NULL
  }
  razon <- if (!is.null(wj)) "" else if (reducido) "reduced" else if (fina) "thin_cell"
           else if (solo_pares) "pairs" else "wj_unavailable"
  gl_res <- clasica["Residuals", "Df"]
  mse <- clasica["Residuals", "Sum Sq"] / gl_res
  tt <- intersect(names(etiqueta_3), rownames(clasica))
  tf3$terminos <- rbind(tf3$terminos, data.frame(
    Parameter = resp, Family = fam, Term = unname(etiqueta_3[tt]), Term_key = tt,
    Df = clasica[tt, "Df"],
    Df_res = if (is.null(wj)) gl_res else sapply(wj[tt], `[[`, "gl2"),
    F_value = if (is.null(wj)) clasica[tt, "F value"] else sapply(wj[tt], `[[`, "F"),
    P_value = if (is.null(wj)) clasica[tt, "Pr(>F)"] else sapply(wj[tt], `[[`, "p"),
    Test_type = if (is.null(wj)) "classical" else "welch_james", Test_reason = razon,
    F_classical = clasica[tt, "F value"], P_classical = clasica[tt, "Pr(>F)"],
    row.names = NULL, stringsAsFactors = FALSE))
  ## Medias marginales de cada factor y sus pares (Holm dentro del factor)
  for (fk in c("A", "B", "C")) {
    nombre <- factores_3[match(fk, c("A", "B", "C"))]
    lv <- levels(d[[fk]])
    pesos <- function(l) {
      i <- rejilla[[fk]] == l
      setNames(rep(1 / sum(i), sum(i)), rejilla$clave[i])
    }
    tf3$marginales <- rbind(tf3$marginales, do.call(rbind, lapply(lv, function(l) {
      r <- contraste_celdas(pesos(l), rejilla, mse, gl_res, conf)
      data.frame(Parameter = resp, Family = fam, Factor = nombre, Level = l,
                 Mean = r$Estimate, SE = r$SE, CI_low = r$CI_low, CI_high = r$CI_high,
                 stringsAsFactors = FALSE)
    })))
    if (length(lv) < 2) next
    pr <- combn(lv, 2)
    m <- ncol(pr)
    ct3 <- do.call(rbind, lapply(seq_len(m), function(k) {
      cbind(data.frame(Parameter = resp, Family = fam, Factor = nombre, Term_key = fk,
                       Contrast = paste(pr[2, k], "−", pr[1, k]), stringsAsFactors = FALSE),
            contraste_celdas(c(pesos(pr[2, k]), -pesos(pr[1, k])), rejilla, mse, gl_res,
                             1 - alpha / m))
    }))
    ct3$P_adj <- p.adjust(ct3$P_value, "holm", n = m)
    ct3$Family_size <- m
    tf3$contrastes <- rbind(tf3$contrastes, ct3)
  }
}
## Cada término, ajustado entre las respuestas de su familia
if (!is.null(tf3$terminos)) {
  tf3$terminos$P_adj <- tf3$terminos$P_value
  tf3$terminos$P_adjust_method <- "none"; tf3$terminos$m <- 1L
  for (tk in unique(tf3$terminos$Term_key)) {
    i <- which(tf3$terminos$Term_key == tk)
    aj <- ajuste_familia(tf3$terminos$P_value[i], tf3$terminos$Family[i])
    tf3$terminos$P_adj[i] <- aj$p_adj
    tf3$terminos$P_adjust_method[i] <- aj$metodo; tf3$terminos$m[i] <- aj$m
  }
}
resultados$tres_factores <- list(terminos = tf3$terminos, marginales = tf3$marginales,
                                 contrastes = tf3$contrastes)
}-")
}

rscript_register(
  id = "threeway", covers = "t2b", order = 92,
  title = "Tres factores: Welch-James (o F clásica) de los siete términos, medias marginales y pares, y ajuste por familias",
  applies = function(state) identical(state$t2b$kind, "threeway"),
  code = rscript_threeway_code,
  helpers = c("ajuste_familia", "welch_james", "contraste_celdas", "hipotesis_tres_factores"),
  packages = "car",
  limits = function(state) c(rs_lim_threeway = "en tres factores, la eta² parcial (descriptiva), los intervalos de las medias de celda y los diagnósticos (normalidad, Levene)"))

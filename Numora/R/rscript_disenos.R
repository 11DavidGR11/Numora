## ---------------------------------------------------------------------------
## rscript_disenos.R -- the sections of the reproducible R script for the
## designs of the extension plan: one reactor through its stages, treatments
## in blocks, a numeric dose and the correlation between responses. (UTF-8)
##
## Each section is registered with rscript_register() (rscript.R) and writes
## R code that repeats, with base R, stats and nlme, the arithmetic of
## stats_reactor.R, stats_block.R (with stats_lm_robust.R, ported in
## rscript_comun.R) and stats_dose.R. The helpers are written in Spanish, like
## those of rscript_numora.R, and their numbers are checked against the app by
## Developer/Numora/tests/testthat/test-guion-r-disenos.R, which runs the
## script in a separate R process.
## ---------------------------------------------------------------------------

## ---------------------------------------------------------------------------
## Helpers shared by the sections of this file
## ---------------------------------------------------------------------------

rscript_helper("ajuste_e_ic_t", r"-{
## Ajuste de multiplicidad por familias de una tabla de contrastes con t
## (Estimate, SE, df, P_value, Family) y su intervalo al nivel de la familia:
## estimación ± t(gl) · EE, con el nivel de Bonferroni (Holm) o FCR (BH).
ajuste_e_ic_t <- function(ct) {
  aj <- ajuste_familia(ct$P_value, ct$Family)
  ct$P_adj <- aj$p_adj; ct$P_adjust_method <- aj$metodo; ct$m <- aj$m
  ct$Conf_level <- NA_real_; ct$CI_type <- NA_character_
  ct$CI_low <- NA_real_; ct$CI_high <- NA_real_
  for (f in unique(ct$Family)) {
    i <- which(ct$Family == f & !is.na(ct$P_value))
    if (!length(i)) next
    nv <- nivel_ic_familia(alpha, ct$P_adjust_method[i[1]], ct$m[i[1]],
                           sum(ct$P_adj[i] < alpha))
    q <- qt(1 - (1 - nv$conf) / 2, ct$df[i])
    ct$Conf_level[i] <- nv$conf; ct$CI_type[i] <- nv$tipo
    ct$CI_low[i] <- ct$Estimate[i] - q * ct$SE[i]
    ct$CI_high[i] <- ct$Estimate[i] + q * ct$SE[i]
  }
  rownames(ct) <- NULL
  ct
}
}-", needs = c("ajuste_familia", "nivel_ic_familia"))

## ---------------------------------------------------------------------------
## One reactor through its stages
## ---------------------------------------------------------------------------

# SC-569: gls_etapas() with a single stage and rho_limite() with a
# constant stage, as reactor_fit() and reactor_rho_limit() (stats_reactor.R).
rscript_helper("modelo_etapas", r"-{
## Mínimos cuadrados generalizados (nlme::gls, REML) con la etapa como único
## factor, autocorrelación de primer orden en tiempo continuo (corCAR1: dos
## muestreos más cercanos se parecen más, sea cual sea el espaciado) y una
## varianza por etapa (si todas varían; con por_etapa = FALSE, una común).
## phi fija la autocorrelación por día. Con una etapa sola (las demás, con
## todos sus muestreos iguales), su media.
gls_etapas <- function(y, etapa, t, phi = NULL, por_etapa = TRUE) {
  d <- data.frame(y = y, stage = etapa, t = t)
  una <- length(unique(d$stage)) < 2
  varianzas <- if (!una && por_etapa && all(tapply(d$y, d$stage, function(z) sd(z) > 0), na.rm = TRUE)) {
    nlme::varIdent(form = ~ 1 | stage)
  }
  tryCatch({
    cs <- if (is.null(phi)) nlme::corCAR1(form = ~ t) else
      nlme::corCAR1(value = min(max(phi, 1e-6), 1 - 1e-6), form = ~ t, fixed = TRUE)
    suppressWarnings(nlme::gls(
      if (una) y ~ 1 else y ~ stage, data = d, correlation = cs, weights = varianzas, method = "REML",
      control = nlme::glsControl(maxIter = 200, msMaxIter = 200)))
  }, error = function(e) NULL)
}
## Autocorrelación por día estimada y la correlación que implica entre dos
## muestreos seguidos (al espaciado mediano dentro de una etapa).
rho_etapas <- function(ajuste, etapa, t) {
  phi <- unname(coef(ajuste$modelStruct$corStruct, unconstrained = FALSE))
  o <- order(t)
  misma <- diff(as.integer(etapa[o])) == 0
  hueco <- median(diff(t[o])[misma])
  list(phi = phi, gap = hueco, rho = phi^hueco)
}
## Límite superior de la autocorrelación compatible con los datos, por
## verosimilitud perfil: la mayor correlación entre muestreos seguidos de la
## rejilla, por encima de la estimada, cuya log-verosimilitud REML queda a
## menos de qchisq(nivel, 1) / 2 de la mejor. Devuelve la autocorrelación
## por día en ese límite.
phi_superior <- function(y, etapa, t, ajuste, hueco, nivel, rho_est) {
  ll_max <- as.numeric(logLik(ajuste))
  corte <- qchisq(nivel, 1) / 2
  g <- rejilla_rho[rejilla_rho > rho_est]
  ll <- vapply(g, function(rr) {
    m <- gls_etapas(y, etapa, t, phi = rr^(1 / hueco))
    if (is.null(m)) NA_real_ else as.numeric(logLik(m))
  }, numeric(1))
  dentro <- !is.na(ll) & (ll_max - ll) <= corte
  sup <- if (any(dentro)) max(g[dentro]) else max(rho_est, 1e-4)
  sup^(1 / hueco)
}
## Para un contraste sin p: la correlación más alta entre muestreos seguidos
## (0 y la rejilla, de menor a mayor) con la que la diferencia b - a seguiría
## siendo significativa (p < alpha, sin corregir), con esas dos etapas solas y
## la correlación fija (una varianza común si una etapa tiene menos de 3
## muestreos). estado: "value", "none" (ni con muestreos independientes),
## "all" (aún en lo más alto de la rejilla) o "na". Si todos los muestreos de
## una de las dos valen lo mismo, su media cuenta como exacta: se ajusta la
## otra sola, con sus n - 1 grados de libertad; si son las dos, "na".
rho_limite <- function(y, etapa, t, a, b, alpha) {
  na <- list(estado = "na", rho = NA_real_)
  i <- etapa %in% c(a, b) & !is.na(y) & !is.na(t)
  yy <- y[i]; tt <- t[i]; f <- factor(etapa[i], levels = c(a, b))
  n <- as.integer(table(f))
  if (length(n) != 2 || any(n < 2)) return(na)
  o <- order(tt)
  hueco <- median(diff(tt[o])[diff(as.integer(f[o])) == 0])
  if (!is.finite(hueco) || hueco <= 0) return(na)
  const <- levels(f)[tapply(yy, f, sd) %in% 0]
  if (length(const) == 2) return(na)
  p_con <- function(rr) {
    phi <- if (rr > 0) rr^(1 / hueco) else 1e-6
    if (length(const)) {
      w <- f != const
      m <- gls_etapas(yy[w], droplevels(f[w]), tt[w], phi = phi)
      if (is.null(m)) return(NA_real_)
      est <- (unname(coef(m)[1]) - yy[!w][1]) * if (const == a) 1 else -1
      ee <- sqrt(vcov(m)[1, 1]); gl <- sum(w) - 1
    } else {
      m <- gls_etapas(yy, f, tt, phi = phi, por_etapa = all(n >= 3))
      if (is.null(m)) return(NA_real_)
      est <- unname(coef(m)[2]); ee <- sqrt(vcov(m)[2, 2]); gl <- sum(n) - 2
    }
    if (!is.finite(ee) || ee <= 0) return(NA_real_)
    2 * pt(-abs(est / ee), gl)
  }
  rejilla <- c(0, rejilla_rho)
  ultima <- NA_real_
  for (rr in rejilla) {
    p <- p_con(rr)
    if (is.na(p)) return(if (is.na(ultima)) na else list(estado = "value", rho = ultima))
    if (p >= alpha) break
    ultima <- rr
  }
  if (is.na(ultima)) list(estado = "none", rho = NA_real_)
  else if (ultima == max(rejilla)) list(estado = "all", rho = ultima)
  else list(estado = "value", rho = ultima)
}
## Tendencia lineal dentro de una etapa, en % de su media por día.
tendencia_etapa <- function(y, t) {
  ok <- !is.na(y) & !is.na(t)
  if (sum(ok) < 3 || sd(t[ok]) == 0 || mean(y[ok]) == 0) return(NA_real_)
  b <- coef(lm(y[ok] ~ t[ok]))[2]
  unname(100 * b / abs(mean(y[ok])))
}
## Los mismos contrastes como si cada muestreo fuera una réplica independiente
## (Welch): lo que diría una t sobre los muestreos.
ingenuo_etapas <- function(y, etapa, pares, conf) {
  out <- lapply(seq_len(nrow(pares)), function(j) {
    a <- y[etapa == pares$a[j]]; z <- y[etapa == pares$b[j]]
    va <- var(a) / length(a); vz <- var(z) / length(z)
    ee <- sqrt(va + vz)
    gl <- (va + vz)^2 / (va^2 / (length(a) - 1) + vz^2 / (length(z) - 1))
    est <- mean(z) - mean(a)
    q <- qt(1 - (1 - conf) / 2, gl)
    c(est = est, low = est - q * ee, high = est + q * ee,
      p = 2 * pt(-abs(est / ee), gl))
  })
  as.data.frame(do.call(rbind, out))
}
}-")

rscript_reactor_code <- function(state) {
  rx <- state$reactor
  ref <- rx$reference %||% rx$levels[1]
  c(
    "## ===========================================================================",
    paste0("## UN REACTOR POR ETAPAS: las etapas de «", rs_inline(rx$stage), "» de un solo reactor"),
    "## ===========================================================================",
    rs_comment(c(
      paste0("El tiempo de cada fila es la columna «", RSCRIPT_TIME_COL, "» del CSV: el que calculó Numora (días desde el primer muestreo, a partir de «", rs_inline(rx$time$col %||% "-"), "»)."),
      "Un reactor es UNA unidad: sus muestreos no son réplicas y los seguidos se parecen (autocorrelación). Cada respuesta se ajusta con mínimos cuadrados generalizados (nlme::gls, REML), la etapa como factor, autocorrelación CAR(1) en tiempo continuo y una varianza por etapa. Para no subestimar la autocorrelación, el modelo se reajusta con ella fija en el límite superior de su intervalo de verosimilitud perfil (75 %), y los contrastes b - a usan t con N - k grados de libertad.",
      paste0("Solo entran en los contrastes las etapas con al menos ", rx$min_n, " muestreos; si la correlación entre muestreos seguidos pasa de ", REACTOR_RHO_MAX, " (casi un paseo aleatorio) no se da p. A los contrastes sin p se les calcula hasta qué correlación entre muestreos seguidos serían significativos (rho_limite)."),
      # SC-569: the stages with every sampling equal, as reactor_analysis()
      if (any(rx$stages$n >= rx$min_n & rx$stages$SD %in% 0))
        "Las etapas en las que todos los muestreos valen lo mismo (DE 0) no tienen varianza que ajustar: quedan fuera del ajuste y su media cuenta como exacta (el límite de la t de Welch cuando una de las varianzas es 0), con los n - 1 grados de libertad de la otra etapa; entre dos de ellas no se da p.",
      "El p se ajusta en cada familia de respuestas y el intervalo lleva el nivel de ese ajuste. La etapa está confundida con el tiempo: lo que se describe es ESTE reactor.")),
    paste0("etapa_r <- ", rs_chr(rx$stage)),
    paste0("niveles_r <- ", rs_chr(rx$levels), "   # en el orden en que el reactor pasó por ellas"),
    paste0("comparaciones_r <- ", rs_chr(rx$comparisons %||% "all")),
    paste0("referencia_r <- ", rs_chr(ref)),
    paste0("familia_r <- ", rs_named_chr(rx$roles)),
    paste0("n_min_r <- ", rs_num(rx$min_n), "        # muestreos mínimos de una etapa para sus contrastes"),
    paste0("rho_max <- ", rs_num(REACTOR_RHO_MAX)),
    paste0("nivel_phi <- ", rs_num(REACTOR_PHI_LEVEL), "     # nivel del intervalo perfil de la autocorrelación"),
    paste0("rejilla_rho <- ", rs_num(REACTOR_RHO_GRID)),
    paste0("metodo_r <- ", rs_chr(REACTOR_METHOD), "   # gls_up: autocorrelación en su límite superior, gl = N - k"),
    paste0("tiempo_r <- numero(datos[[", rs_chr(RSCRIPT_TIME_COL), "]])"),
    # SC-569: the loop leaves the constant stages out of the fit
    # (constantes, ajustadas, ambas_const, gl_de), as reactor_analysis()
    r"-{etapas <- list(); contr_r <- list(); modelo_r <- list()
for (resp in names(familia_r)) {
  y <- numero(datos[[resp]])
  g <- as.character(datos[[etapa_r]])
  ok <- !is.na(y) & !is.na(g) & !is.na(tiempo_r)
  yy <- y[ok]; tt <- tiempo_r[ok]; gg <- g[ok]
  lv <- niveles_r[niveles_r %in% gg]
  st <- do.call(rbind, lapply(lv, function(s) {
    i <- gg == s
    data.frame(Parameter = resp, Stage = s, From = min(tt[i]), To = max(tt[i]),
               n = sum(i), Mean = mean(yy[i]),
               SD = if (sum(i) > 1) sd(yy[i]) else NA_real_,
               Trend = tendencia_etapa(yy[i], tt[i]), stringsAsFactors = FALSE)
  }))
  elegibles <- st$Stage[st$n >= n_min_r]
  ## una etapa con todos sus muestreos iguales (DE 0) no tiene varianza que
  ## ajustar: queda fuera del ajuste y su media cuenta como exacta
  constantes <- intersect(elegibles, st$Stage[st$SD %in% 0])
  ajustadas <- setdiff(elegibles, constantes)
  estado <- "ok"; ajuste <- NULL; rho <- NULL
  if (length(elegibles) < 2) {
    estado <- "too_few"
  } else if (!length(ajustadas)) {
    estado <- "constant"
  } else {
    keep <- gg %in% ajustadas
    f <- factor(gg[keep], levels = ajustadas)
    ajuste <- gls_etapas(yy[keep], f, tt[keep])
    if (is.null(ajuste)) {
      estado <- "no_fit"
    } else {
      rho <- rho_etapas(ajuste, f, tt[keep])
      if (rho$rho > rho_max) estado <- "rho_high"
    }
    ## el modelo otra vez, con la autocorrelación fija en su límite superior
    if (estado == "ok" && grepl("_up", metodo_r, fixed = TRUE)) {
      rho$nivel <- nivel_phi
      sup <- phi_superior(yy[keep], f, tt[keep], ajuste, rho$gap, nivel_phi, rho$rho)
      ajuste_sup <- if (is.finite(sup)) {
        gls_etapas(yy[keep], f, tt[keep], phi = min(max(sup, rho$phi), 0.9999))
      }
      if (is.null(ajuste_sup)) {
        estado <- "no_fit"
      } else {
        ajuste <- ajuste_sup
        rho$rho_usada <- rho_etapas(ajuste_sup, f, tt[keep])$rho
      }
    }
  }
  rho_usada <- if (is.null(rho)) NA_real_ else if (is.null(rho$rho_usada)) rho$rho else rho$rho_usada
  ## número efectivo de muestreos independientes: n (1 - rho) / (1 + rho)
  st$n_eff <- if (!is.null(rho)) pmax(1, st$n * (1 - rho$rho) / (1 + rho$rho)) else NA_real_
  etapas[[resp]] <- st
  modelo_r[[resp]] <- data.frame(
    Parameter = resp, Status = estado, Family = familia_r[[resp]],
    Rho = if (!is.null(rho)) rho$rho else NA_real_, Rho_used = rho_usada,
    Phi_level = if (!is.null(rho) && !is.null(rho$nivel)) rho$nivel else NA_real_,
    Phi = if (!is.null(rho)) rho$phi else NA_real_,
    Gap = if (!is.null(rho)) rho$gap else NA_real_,
    n_total = sum(st$n), k = nrow(st), stringsAsFactors = FALSE)
  ## los contrastes pedidos, entre las etapas con muestreos suficientes
  pares <- if (comparaciones_r == "control") {
    otras <- setdiff(lv, referencia_r)
    data.frame(a = rep(referencia_r, length(otras)), b = otras, stringsAsFactors = FALSE)
  } else if (length(lv) >= 2) {
    cb <- combn(seq_along(lv), 2)
    data.frame(a = lv[cb[1, ]], b = lv[cb[2, ]], stringsAsFactors = FALSE)
  } else data.frame(a = character(0), b = character(0))
  if (!nrow(pares)) next
  ## dos etapas constantes: una diferencia exacta, sin p
  ambas_const <- pares$a %in% constantes & pares$b %in% constantes
  usable <- pares$a %in% elegibles & pares$b %in% elegibles & !ambas_const
  ingenuo <- ingenuo_etapas(yy, gg, pares, 1 - alpha)
  est <- ee <- gl <- rep(NA_real_, nrow(pares))
  ## grados de libertad de las etapas s: N - k (o con el n efectivo)
  gl_de <- function(s) {
    n_s <- st$n[match(s, st$Stage)]
    if (grepl("neff", metodo_r, fixed = TRUE)) {
      max(1, sum(pmax(1, n_s * (1 - rho_usada) / (1 + rho_usada))) - length(s))
    } else sum(n_s) - length(s)
  }
  if (estado == "ok" && any(usable)) {
    b <- coef(ajuste); V <- vcov(ajuste)
    for (j in which(usable)) {
      ## la media de cada etapa: el intercepto más su coeficiente, o su valor
      ## exacto si es constante
      L <- numeric(length(ajustadas)); cv <- 0
      for (lado in list(list(s = pares$b[j], w = 1), list(s = pares$a[j], w = -1))) {
        if (lado$s %in% constantes) {
          cv <- cv + lado$w * st$Mean[st$Stage == lado$s]
        } else {
          ix <- match(lado$s, ajustadas)
          L[1] <- L[1] + lado$w
          if (ix > 1) L[ix] <- L[ix] + lado$w
        }
      }
      est[j] <- sum(L * b) + cv; ee[j] <- sqrt(drop(t(L) %*% V %*% L))
      ## entre etapas ajustadas, N - k del ajuste; frente a una constante, los
      ## n - 1 de la otra (los de Welch cuando una de las varianzas es 0)
      otra <- if (pares$a[j] %in% constantes) pares$b[j] else if (pares$b[j] %in% constantes) pares$a[j] else ajustadas
      gl[j] <- gl_de(otra)
    }
  }
  media_a <- st$Mean[match(pares$a, st$Stage)]
  ## sin p: hasta qué correlación entre muestreos seguidos sería significativa
  lim <- lapply(seq_len(nrow(pares)), function(j)
    if (is.na(est[j])) rho_limite(yy, gg, tt, pares$a[j], pares$b[j], alpha)
    else list(estado = NA_character_, rho = NA_real_))
  contr_r[[resp]] <- data.frame(
    Parameter = resp, Contrast = paste(pares$b, "−", pares$a),
    Stage_a = pares$a, Stage_b = pares$b, Estimate = est, SE = ee, df = gl,
    Pct = 100 * est / abs(media_a),
    P_value = ifelse(is.na(est), NA_real_, 2 * pt(-abs(est / ee), gl)),
    Naive_est = ingenuo$est, Naive_low = ingenuo$low, Naive_high = ingenuo$high,
    Naive_p = ingenuo$p,
    Reason = ifelse(ambas_const, "constant", ifelse(!usable, "too_few", if (estado == "ok") NA_character_ else estado)),
    Rho_limit = vapply(lim, function(z) z$rho, 0), Rho_limit_state = vapply(lim, function(z) z$estado, ""),
    Family = familia_r[[resp]], stringsAsFactors = FALSE)
}
contr_r <- if (length(contr_r)) do.call(rbind, contr_r)
if (!is.null(contr_r) && nrow(contr_r)) contr_r <- ajuste_e_ic_t(contr_r)
etapas <- do.call(rbind, etapas); rownames(etapas) <- NULL
modelo_r <- do.call(rbind, modelo_r); rownames(modelo_r) <- NULL
resultados$reactor <- list(etapas = etapas, contrastes = contr_r, modelo = modelo_r)
}-")
}

rscript_register(
  id = "reactor", covers = "reactor", order = 50,
  title = "Un reactor por etapas: contrastes con autocorrelación (gls), intervalo, p y ajuste",
  code = rscript_reactor_code,
  helpers = c("ajuste_e_ic_t", "modelo_etapas"),
  packages = "nlme",
  data = function(state, d) {
    tm <- state$reactor$t
    if (length(tm) == nrow(d)) d[[RSCRIPT_TIME_COL]] <- tm
    d
  },
  limits = function(state) c(rs_lim_reactor = "en un reactor, los avisos (etapas con pocos muestreos, deriva dentro de una etapa, autocorrelación muy alta) y el gráfico de la serie"))

## ---------------------------------------------------------------------------
## Treatments in blocks
## ---------------------------------------------------------------------------

rscript_block_code <- function(state) {
  bx <- state$block
  pairs <- unique(bx$contrasts[, c("Group_a", "Group_b")])
  c(
    "## ===========================================================================",
    paste0("## BLOQUES: los tratamientos de «", rs_inline(bx$group), "» comparados dentro de cada bloque de «", rs_inline(bx$block), "»"),
    "## ===========================================================================",
    rs_comment(c(
      "Modelo aditivo y ~ tratamiento + bloque por mínimos cuadrados, con errores HC2 (consistentes con varianzas distintas) y, para cada contraste b - a, los grados de libertad de Bell y McCaffrey (2002). El bloque sale del error: los tratamientos se comparan dentro de los bloques.",
      "El p se ajusta en cada familia de respuestas sobre todos sus contrastes, y el intervalo (estimación ± t · EE) lleva el nivel de ese ajuste. Junto a él, la comparación que ignora el bloque (Welch) y la prueba F de la interacción tratamiento × bloque (solo con réplicas en cada celda); ninguna de las dos es el análisis.")),
    paste0("grupo_b <- ", rs_chr(bx$group)),
    paste0("bloque <- ", rs_chr(bx$block)),
    paste0("niveles_b <- ", rs_chr(bx$levels)),
    paste0("pares_b <- data.frame(a = ", rs_chr(pairs$Group_a), ", b = ",
           rs_chr(pairs$Group_b), ", stringsAsFactors = FALSE)"),
    paste0("familia_b <- ", rs_named_chr(bx$roles)),
    r"-{contr_b <- list(); modelo_b <- list()
for (resp in names(familia_b)) {
  y <- numero(datos[[resp]])
  g <- factor(as.character(datos[[grupo_b]]), levels = niveles_b)
  bl <- factor(as.character(datos[[bloque]]))
  ok <- !is.na(y) & !is.na(g) & !is.na(bl)
  yy <- y[ok]; gg <- droplevels(g[ok]); bb <- droplevels(bl[ok])
  medias <- tapply(yy, gg, mean)
  ## el modelo aditivo (NULL sin grados de libertad residuales, con el diseño
  ## sin rango completo o con una unidad de palanca 1)
  p <- NULL
  if (nlevels(bb) >= 2 && nlevels(gg) >= 2) {
    X <- model.matrix(~ gg + bb)
    colnames(X) <- sub("^gg", "g", sub("^bb", "b", colnames(X)))
    if (nrow(X) - ncol(X) >= 1) p <- mc_robusto(X, yy)
  }
  est <- ee <- gl <- rep(NA_real_, nrow(pares_b))
  usable <- pares_b$a %in% levels(gg) & pares_b$b %in% levels(gg)
  if (!is.null(p) && any(usable)) {
    C <- matrix(0, sum(usable), length(p$beta), dimnames = list(NULL, names(p$beta)))
    for (k in seq_len(sum(usable))) {
      j <- which(usable)[k]
      if (match(pares_b$b[j], levels(gg)) > 1) C[k, paste0("g", pares_b$b[j])] <- 1
      if (match(pares_b$a[j], levels(gg)) > 1) {
        C[k, paste0("g", pares_b$a[j])] <- C[k, paste0("g", pares_b$a[j])] - 1
      }
    }
    cc <- contrastes_hc2(p, C)
    est[usable] <- cc$Estimate; ee[usable] <- cc$SE; gl[usable] <- cc$df
  }
  ## lo que diría la comparación que ignora el bloque (Welch)
  ingenuo <- t(vapply(seq_len(nrow(pares_b)), function(j) {
    a <- yy[gg == pares_b$a[j]]; z <- yy[gg == pares_b$b[j]]
    if (length(a) < 2 || length(z) < 2) return(rep(NA_real_, 4))
    va <- var(a) / length(a); vz <- var(z) / length(z)
    s <- sqrt(va + vz)
    glw <- (va + vz)^2 / (va^2 / (length(a) - 1) + vz^2 / (length(z) - 1))
    q <- qt(1 - alpha / 2, glw); e <- mean(z) - mean(a)
    c(e, e - q * s, e + q * s, 2 * pt(-abs(e / s), glw))
  }, numeric(4)))
  contr_b[[resp]] <- data.frame(
    Parameter = resp, Contrast = paste(pares_b$b, "−", pares_b$a),
    Group_a = pares_b$a, Group_b = pares_b$b, Estimate = est, SE = ee, df = gl,
    Pct = 100 * est / abs(unname(medias[pares_b$a])),
    P_value = ifelse(is.na(est), NA_real_, 2 * pt(-abs(est / ee), gl)),
    Naive_est = ingenuo[, 1], Naive_low = ingenuo[, 2], Naive_high = ingenuo[, 3],
    Naive_p = ingenuo[, 4], Family = familia_b[[resp]], stringsAsFactors = FALSE)
  ## ¿cambia el efecto del tratamiento de un bloque a otro? (información)
  p_int <- NA_real_
  if (min(table(gg, bb)) >= 2) {
    m0 <- lm(yy ~ gg + bb); m1 <- lm(yy ~ gg * bb)
    if (m1$df.residual >= 1) p_int <- anova(m0, m1)[["Pr(>F)"]][2]
  }
  modelo_b[[resp]] <- data.frame(
    Parameter = resp, Status = if (is.null(p)) "no_fit" else "ok",
    Family = familia_b[[resp]], N = length(yy), k = nlevels(gg), Blocks = nlevels(bb),
    Min_cell = min(table(gg, bb)), df = if (is.null(p)) NA_real_ else p$gl,
    Resid_sd = if (is.null(p)) NA_real_ else sqrt(sum(p$e^2) / p$gl),
    P_interaction = p_int, stringsAsFactors = FALSE)
}
contr_b <- ajuste_e_ic_t(do.call(rbind, contr_b))
modelo_b <- do.call(rbind, modelo_b); rownames(modelo_b) <- NULL
resultados$bloques <- list(contrastes = contr_b, modelo = modelo_b)
}-")
}

rscript_register(
  id = "block", covers = "block", order = 60,
  title = "Bloques: modelo aditivo con errores HC2 y gl de Bell-McCaffrey, intervalo, p y ajuste",
  code = rscript_block_code,
  helpers = c("ajuste_e_ic_t", "mc_robusto"),
  limits = function(state) c(rs_lim_block = "en bloques, las medias descriptivas de cada tratamiento, la dispersión entre bloques, los avisos y el gráfico"))

## ---------------------------------------------------------------------------
## A numeric dose: the linear slope
## ---------------------------------------------------------------------------

rscript_helper("pendiente_dosis", r"-{
## Covarianza HC3 de los coeficientes de un modelo lineal (MacKinnon y White,
## 1985).
cov_hc3_lm <- function(m) {
  X <- model.matrix(m)[, !is.na(coef(m)), drop = FALSE]
  u <- residuals(m); h <- hatvalues(m)
  XtXi <- solve(crossprod(X))
  V <- XtXi %*% crossprod(X * sqrt(u^2 / (1 - h)^2)) %*% XtXi
  dimnames(V) <- list(colnames(X), colnames(X))
  V
}
## La pendiente de la respuesta frente a la dosis. Con varianza en cada dosis,
## la pendiente de mínimos cuadrados de las MEDIAS de dosis, como contraste
## lineal c = (x - media x) / suma (x - media x)^2, con el error de Welch (cada
## dosis con su varianza) y gl de Satterthwaite; la falta de ajuste es la
## prueba de Welch-James de los k - 2 contrastes ortogonales a la recta. Si
## alguna dosis tiene una sola unidad o todas iguales, la pendiente de mínimos
## cuadrados sobre todas las unidades con error HC3 y n - 2 gl.
pendiente_dosis <- function(y, x, n_min = 3) {
  ok <- !is.na(y) & !is.na(x)
  y <- y[ok]; x <- x[ok]
  if (!length(y)) return(NULL)
  st <- do.call(rbind, lapply(split(y, x), function(z) {
    c(m = mean(z), v = if (length(z) > 1) var(z) else NA_real_, n = length(z))
  }))
  xx <- as.numeric(rownames(st))
  if (nrow(st) < n_min) return(NULL)
  sola <- xx[st[, "n"] < 2]
  plana <- xx[st[, "n"] >= 2 & st[, "v"] <= 0]
  ols <- lm(y ~ x)
  if (length(sola) || length(plana)) {
    gl <- ols$df.residual
    b <- unname(coef(ols)[2])
    if (!is.finite(b) || gl < 1) return(NULL)
    ee <- sqrt(cov_hc3_lm(ols)[2, 2])
    if (!is.finite(ee) || ee <= 0) return(NULL)
    return(list(est = b, se = ee, df = gl, p = 2 * pt(-abs(b / ee), gl),
                lof_p = NA_real_, r2 = summary(ols)$r.squared, ols_est = b,
                ols_p = summary(ols)$coefficients[2, 4], sd_ratio = NA_real_,
                n_max = max(st[, "n"]), method = "hc3", single = sola, flat = plana,
                intercept = unname(coef(ols)[1])))
  }
  cvec <- (xx - mean(xx)) / sum((xx - mean(xx))^2)
  wj <- welch_james(st[, "m"], st[, "v"], st[, "n"], matrix(cvec, nrow = 1))
  gl <- if (is.null(wj)) NA_real_ else wj$gl2
  est <- sum(cvec * st[, "m"])
  ee <- sqrt(sum(cvec^2 * st[, "v"] / st[, "n"]))
  Q <- qr.Q(qr(cbind(1, xx)), complete = TRUE)[, -(1:2), drop = FALSE]
  lof <- if (ncol(Q)) {
    w <- welch_james(st[, "m"], st[, "v"], st[, "n"], t(Q))
    if (is.null(w)) NA_real_ else w$p
  } else NA_real_
  list(est = est, se = ee, df = gl, p = 2 * pt(-abs(est / ee), gl),
       lof_p = lof, r2 = summary(ols)$r.squared, ols_est = unname(coef(ols)[2]),
       ols_p = summary(ols)$coefficients[2, 4],
       sd_ratio = max(sqrt(st[, "v"])) / min(sqrt(st[, "v"])),
       n_max = max(st[, "n"]), method = "welch", single = numeric(0),
       flat = numeric(0), intercept = NA_real_)
}
}-", needs = "welch_james")

rscript_dose_code <- function(state) {
  dx <- state$dose
  vals <- dx$values
  c(
    "## ===========================================================================",
    paste0("## DOSIS: la pendiente de cada respuesta frente a «", rs_inline(dx$group), "», leída como número"),
    "## ===========================================================================",
    rs_comment(c(
      "Cada nivel del factor es una dosis (el valor que leyó Numora va en «dosis»). La pendiente es la de mínimos cuadrados de las medias de dosis, con el error de tipo Welch (cada dosis con su varianza) y los gl de Satterthwaite; la falta de ajuste a la recta, la prueba de Welch-James de las medias frente a ella. Si una dosis tiene una sola unidad o todas sus unidades iguales, la pendiente de mínimos cuadrados sobre todas las unidades, con error HC3 y n - 2 gl. Hacen falta al menos 3 dosis.",
      "El p se ajusta en cada familia de respuestas y el intervalo (estimación ± t · EE) lleva el nivel de ese ajuste.")),
    paste0("grupo_d <- ", rs_chr(dx$group)),
    paste0("dosis <- c(", paste0(encodeString(names(vals), quote = "\""), " = ",
                                 vapply(unname(vals), rs_num, ""), collapse = ", "), ")"),
    paste0("dosis_min <- ", rs_num(DOSE_MIN_LEVELS)),
    paste0("familia_d <- ", rs_named_chr(dx$roles)),
    r"-{nivel_d <- trimws(as.character(datos[[grupo_d]]))
x_d <- unname(dosis[nivel_d])
x_d[is.na(x_d) & !is.na(nivel_d)] <- numero(gsub(",", ".", nivel_d[is.na(x_d) & !is.na(nivel_d)], fixed = TRUE))
filas <- list()
for (resp in names(familia_d)) {
  f <- pendiente_dosis(numero(datos[[resp]]), x_d, dosis_min)
  vacio <- function(v, defecto = NA_real_) if (is.null(v)) defecto else v
  filas[[resp]] <- data.frame(
    Parameter = resp, Status = if (is.null(f)) "too_few" else "ok",
    Estimate = vacio(f$est), SE = vacio(f$se), df = vacio(f$df),
    P_value = vacio(f$p), LOF_p = vacio(f$lof_p), R2 = vacio(f$r2),
    OLS_est = vacio(f$ols_est), OLS_p = vacio(f$ols_p),
    SD_ratio = vacio(f$sd_ratio), n_max = vacio(f$n_max),
    Method = vacio(f$method, NA_character_),
    Dose_single = paste(as.character(signif(vacio(f$single, numeric(0)), 6)), collapse = ", "),
    Dose_flat = paste(as.character(signif(vacio(f$flat, numeric(0)), 6)), collapse = ", "),
    Intercept = vacio(f$intercept), Family = familia_d[[resp]], stringsAsFactors = FALSE)
}
pendientes <- ajuste_e_ic_t(do.call(rbind, filas))
resultados$dosis <- list(pendientes = pendientes)
}-")
}

rscript_register(
  id = "dose", covers = "dose", order = 70,
  title = "Dosis: pendiente lineal (Welch o HC3), falta de ajuste, intervalo, p y ajuste",
  code = rscript_dose_code,
  helpers = c("ajuste_e_ic_t", "pendiente_dosis"),
  limits = function(state) c(rs_lim_dose = "en la dosis, la tabla de medias por dosis, los avisos (falta de ajuste, varianzas muy distintas, dosis sin varianza) y el gráfico"))

## ---------------------------------------------------------------------------
## Correlation between responses
## ---------------------------------------------------------------------------

rscript_correlation_code <- function(state) {
  cx <- state$correlation
  resp <- unique(as.vector(rbind(cx$Var1, cx$Var2)))
  c(
    "## ===========================================================================",
    "## CORRELACIONES entre respuestas, una fila por unidad",
    "## ===========================================================================",
    rs_comment(c(
      "Cada par de respuestas: Spearman con el intervalo de la z de Fisher y la varianza de Fieller 1,06 / (n - 3), y Pearson con el intervalo de la z de Fisher. El p de Spearman es exacto con menos de 10 unidades y sin empates. Los p de Spearman de los pares se ajustan con Holm. Hacen falta al menos 5 unidades.")),
    paste0("respuestas_cor <- ", rs_chr(resp)),
    r"-{pares_cor <- combn(respuestas_cor, 2)
q <- qnorm(1 - alpha / 2)
correlaciones <- do.call(rbind, lapply(seq_len(ncol(pares_cor)), function(j) {
  a <- numero(datos[[pares_cor[1, j]]]); b <- numero(datos[[pares_cor[2, j]]])
  ok <- !is.na(a) & !is.na(b); n <- sum(ok)
  if (n < 5) {
    return(data.frame(Var1 = pares_cor[1, j], Var2 = pares_cor[2, j], n = n,
                      Spearman = NA_real_, S_low = NA_real_, S_high = NA_real_, S_p = NA_real_,
                      Pearson = NA_real_, P_low = NA_real_, P_high = NA_real_, P_p = NA_real_))
  }
  a <- a[ok]; b <- b[ok]
  rs <- cor(a, b, method = "spearman"); rp <- cor(a, b)
  zs <- atanh(min(max(rs, -0.9999), 0.9999)); zp <- atanh(min(max(rp, -0.9999), 0.9999))
  data.frame(Var1 = pares_cor[1, j], Var2 = pares_cor[2, j], n = n,
             Spearman = rs,
             S_low = tanh(zs - q * sqrt(1.06 / (n - 3))), S_high = tanh(zs + q * sqrt(1.06 / (n - 3))),
             S_p = suppressWarnings(cor.test(a, b, method = "spearman",
                                             exact = n < 10 && !anyDuplicated(a) && !anyDuplicated(b))$p.value),
             Pearson = rp, P_low = tanh(zp - q / sqrt(n - 3)), P_high = tanh(zp + q / sqrt(n - 3)),
             P_p = cor.test(a, b)$p.value)
}))
correlaciones$S_p_adj <- p.adjust(correlaciones$S_p, "holm")
resultados$correlacion <- list(pares = correlaciones)
}-",
    rscript_correlation_within_code(state))
}

# The correlation within the treatments (26-10-2026, decision 8;
# correlation_within() in stats_dose.R): each unit minus the mean of its
# treatment (in its experiment, with several), then Pearson.
rscript_correlation_within_code <- function(state) {
  cw <- state$correlation_within
  if (is.null(cw)) return(character(0))
  strata <- cw$Strata[1] %||% ""
  c(
    "",
    rs_comment(c(
      "Dentro de los tratamientos: cada unidad menos la media de su tratamiento (en su experimento, con varios), y Pearson de lo que queda (la correlación parcial con el tratamiento como control). La t tiene n - tratamientos - 1 grados de libertad y hacen falta 3; el intervalo, el de la z de Fisher con 1 / (n - tratamientos - 2). Los p de los pares se ajustan con Holm, aparte de los de arriba.")),
    paste0("grupo_cor <- ", rs_chr(state$vars$group)),
    paste0("estrato_cor <- ", rs_chr(strata), "   # \"\": sin experimentos que separar"),
    r"-{clave_cor <- as.character(datos[[grupo_cor]])
if (nzchar(estrato_cor)) {
  e <- as.character(datos[[estrato_cor]])
  clave_cor <- ifelse(is.na(clave_cor) | is.na(e), NA, paste(e, clave_cor, sep = "\r"))
}
dentro <- do.call(rbind, lapply(seq_len(ncol(pares_cor)), function(j) {
  a <- numero(datos[[pares_cor[1, j]]]); b <- numero(datos[[pares_cor[2, j]]])
  ok <- !is.na(a) & !is.na(b) & !is.na(clave_cor)
  g <- clave_cor[ok]; n <- sum(ok); k <- length(unique(g)); gl <- n - k - 1
  fila <- data.frame(Var1 = pares_cor[1, j], Var2 = pares_cor[2, j], n = n, Groups = k,
                     Pearson = NA_real_, P_low = NA_real_, P_high = NA_real_, P_p = NA_real_)
  if (k < 2 || gl < 3) return(fila)
  ra <- a[ok] - ave(a[ok], g); rb <- b[ok] - ave(b[ok], g)
  if (sd(ra) == 0 || sd(rb) == 0) return(fila)
  r <- cor(ra, rb)
  z <- atanh(min(max(r, -0.9999999), 0.9999999)); se <- 1 / sqrt(n - k - 2)
  fila$Pearson <- r; fila$P_low <- tanh(z - q * se); fila$P_high <- tanh(z + q * se)
  fila$P_p <- 2 * pt(-abs(r * sqrt(gl / max(1 - r^2, .Machine$double.eps))), gl)
  fila
}))
dentro$P_p_adj <- p.adjust(dentro$P_p, "holm")
resultados$correlacion$dentro <- dentro
}-")
}

rscript_register(
  id = "correlation", covers = c("correlation", "correlation_within"), order = 80,
  title = "Correlaciones entre respuestas: Spearman y Pearson con su intervalo, p y Holm, y con varios tratamientos, Pearson dentro de ellos",
  code = rscript_correlation_code,
  limits = function(state) c(rs_lim_correlation = "en las correlaciones, los diagramas de dispersión"))

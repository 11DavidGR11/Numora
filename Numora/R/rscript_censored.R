## ---------------------------------------------------------------------------
## rscript_censored.R -- the section of the reproducible R script for the
## censored values analysed with survival methods (state$censored_surv,
## stats_censored_surv.R; tanda 3, N20). (UTF-8)
##
## The script reads the censored cells as the text the CSV carries ("<0.5",
## "n.d.": every column is read as character), and repeats in base R and stats
## what stats_censored_surv.R does with the survival package:
##
##   * the reading of each cell (cell_kinds() and censored_surv_parse());
##   * the Kaplan-Meier estimator on the flipped scale (survfit), written out:
##     with one limit it is the estimator itself, and with several the closed
##     form of Turnbull's estimator that the engine reports (the EM of survfit
##     is only the engine's check, column Check, which is not redone);
##   * the median and quartiles, the Kaplan-Meier mean (Helsel's convention)
##     and its SE (the formula of NADA::cenfit);
##   * the Peto-Peto test: by permutation of the Peto-Peto scores with small
##     groups (exact, or Monte Carlo with the seed of the analysis and the same
##     sequence of random draws), and otherwise the chi-square of
##     survdiff(rho = 1), written out;
##   * Holm between the pairs of each response and the adjustment of the
##     global p within each family of responses.
##
## The helpers and the comments of the generated script are in Spanish; the
## numbers are checked against the app by
## Developer/Numora/tests/testthat/test-guion-r-censored.R.
## ---------------------------------------------------------------------------

## ---------------------------------------------------------------------------
## Helpers of the generated script
## ---------------------------------------------------------------------------

rscript_helper("leer_censurados", r"-{
## Lee una columna con valores censurados como valores e indicadores de
## censura, con las mismas reglas que Numora: una celda es un número, un
## número con coma decimal (error), un censurado («<0,5», «≤0.1», «n.d.»,
## «<LD», «BDL»...) o texto (se lee como falta). Un censurado vale su límite;
## si ningún censurado escribe su límite, se toma uno común igual al menor
## valor medido. Devuelve ok = FALSE con «>», con límites escritos y sin
## escribir mezclados, con comas decimales o sin ningún valor medido (Numora
## no analiza esas columnas).
leer_censurados <- function(x) {
  s <- trimws(as.character(x))
  n <- length(s)
  tipo <- rep("texto", n)
  tipo[is.na(s) | !nzchar(s)] <- "falta"
  abierto <- tipo == "texto"
  tipo[abierto & !is.na(suppressWarnings(as.numeric(s)))] <- "numero"
  abierto <- tipo == "texto"
  tipo[abierto & grepl("^[+-]?([0-9]{1,3}([.][0-9]{3})+|[0-9]*),[0-9]+([eE][+-]?[0-9]+)?$", s)] <- "coma"
  abierto <- tipo == "texto"
  plegado <- gsub("[^a-z0-9]", "", tolower(chartr(
    "áéíóúüñÁÉÍÓÚÜÑ",
    "aeiouunAEIOUUN", s)))
  palabras <- paste0(
    "^(nd|bdl|bld|bql|blq|nq|ld|lod|loq|lq|dl|ql|mdl|lc|tr|trace|traces|",
    "traza|trazas|",
    "(no|not|non)(detect|cuantific|quantif)[a-z]*|",
    "(below|bajo|under|inferior|menor|debajo)[a-z]*",
    "(lod|loq|ld|lq|dl|limit|detec|cuantif|quantif)[a-z]*)$")
  tipo[abierto & (grepl("^(<|>|≤|≥)", s) | grepl(palabras, plegado))] <- "censurado"
  out <- list(ok = FALSE, valor = rep(NA_real_, n), cens = rep(FALSE, n),
              usar = rep(FALSE, n), lds = numeric(0))
  if (any(tipo == "coma")) return(out)
  num <- suppressWarnings(as.numeric(as.character(x)))
  medido <- tipo == "numero" & is.finite(num)
  if (!any(medido)) return(out)
  out$valor[medido] <- num[medido]
  idx <- which(tipo == "censurado")
  if (length(idx)) {
    cs <- s[idx]
    if (any(grepl("^(>|≥)", cs))) return(out)
    bajo <- grepl("^(<|≤)", cs)
    cuerpo <- sub("^(<|≤)\\s*", "", cs)
    lim <- rep(NA_real_, length(cs))
    lim[bajo] <- suppressWarnings(as.numeric(gsub(",", ".", cuerpo[bajo], fixed = TRUE)))
    conocido <- !is.na(lim)
    if (any(conocido) && any(!conocido)) return(out)
    if (!any(conocido)) lim[] <- min(num[medido])   # límite sin escribir: común
    out$valor[idx] <- lim
    out$cens[idx] <- TRUE
  }
  out$usar <- medido | tipo == "censurado"
  out$lds <- sort(unique(out$valor[out$cens]))
  out$ok <- TRUE
  out
}
}-")

rscript_helper("km_volteado", r"-{
## Kaplan-Meier en la escala volteada: cada valor se resta de una constante
## (ff), y un censurado «<LD» pasa a ser un tiempo censurado por la derecha.
## Se devuelven los tiempos volteados (crecientes), los mismos en la escala
## original (decrecientes), los que siguen en riesgo, los eventos (valores
## medidos) y la supervivencia en cada tiempo, como survival::survfit.
km_volteado <- function(valor, cens) {
  ff <- max(valor) + diff(range(valor)) / 2 + 1
  t <- ff - valor
  ev <- !cens
  tv <- sort(unique(t))
  n_riesgo <- vapply(tv, function(u) sum(t >= u), numeric(1))
  n_evento <- vapply(tv, function(u) sum(t == u & ev), numeric(1))
  list(ff = ff, tiempo_v = tv, tiempo = ff - tv, n_riesgo = n_riesgo,
       n_evento = n_evento, surv = cumprod(1 - n_evento / n_riesgo))
}
}-")

rscript_helper("media_km", r"-{
## Media de Kaplan-Meier con la convención de Helsel (la probabilidad que
## queda por debajo del menor valor medido se pone en él: si ese valor está
## censurado, la media es una cota superior) y su error estándar, con la
## fórmula de NADA::cenfit.
media_km <- function(km) {
  det <- which(km$n_evento > 0)
  if (!length(det)) return(c(media = NA_real_, ee = NA_real_))
  st <- km$tiempo[det]; su <- km$surv[det]
  nr <- km$n_riesgo[det]; ne <- km$n_evento[det]
  n <- length(st)
  t_min <- min(0, min(st))
  hh <- c(ifelse((nr[-n] - ne[-n]) == 0, 0, ne[-n] / (nr[-n] * (nr[-n] - ne[-n]))), 0)
  dif <- c(diff(c(t_min, st)), 0)
  m <- dif * c(1, su)
  varmedia <- sum(rev(cumsum(rev(m))^2)[-1] * hh)
  nd <- sum(ne)
  c(media = sum(m), ee = if (nd > 1) sqrt(varmedia * nd / (nd - 1)) else NA_real_)
}
}-")

rscript_helper("distribucion_censurada", r"-{
## Función de distribución de un grupo en sus valores medidos: P(X <= x) en
## cada uno y la probabilidad que queda por debajo del menor. Con un límite es
## Kaplan-Meier; con varios, la forma cerrada del estimador de Turnbull para
## datos censurados solo por la izquierda, que es el mismo Kaplan-Meier
## volteado (Numora la da así y usa el EM de Turnbull solo como comprobación).
distribucion_censurada <- function(valor, cens) {
  x <- sort(unique(valor[!cens]))
  if (!length(x)) return(list(x = numeric(0), F = numeric(0), debajo = 1))
  km <- km_volteado(valor, cens)
  S_der <- stepfun(km$tiempo_v, c(1, km$surv))
  S_izq <- stepfun(km$tiempo_v, c(1, km$surv), right = TRUE)
  list(x = x, F = S_izq(km$ff - x), debajo = S_der(km$ff - min(x)))
}
## Percentil p: el menor valor medido cuya P(X <= x) llega a p; NA si los
## censurados llegan a p (está por debajo del menor valor medido).
percentil_censurado <- function(dist, p) {
  if (!length(dist$x) || p <= dist$debajo + 1e-10) return(NA_real_)
  i <- which(dist$F >= p - 1e-10)
  if (!length(i)) return(NA_real_)
  dist$x[i[1]]
}
}-", needs = "km_volteado")

rscript_helper("peto_peto", r"-{
## Prueba de Peto-Peto (Wilcoxon generalizada; rho = 1) entre grupos, en la
## escala volteada, como NADA::cendiff y survival::survdiff(rho = 1).
##
## Puntuación de Peto-Peto de cada unidad: su peso (el Kaplan-Meier conjunto
## justo antes de su tiempo) si es un valor medido, menos el riesgo ponderado
## acumulado hasta su tiempo. Suman cero.
peto_puntuaciones <- function(valor, cens) {
  ff <- max(valor) + diff(range(valor)) / 2 + 1
  tt <- ff - valor
  ev <- !cens
  ut <- sort(unique(tt[ev]))
  if (!length(ut)) return(rep(0, length(tt)))
  d <- as.numeric(table(factor(tt[ev], levels = ut)))
  n <- vapply(ut, function(t) sum(tt >= t), numeric(1))
  w <- c(1, cumprod(1 - d / n))[seq_along(ut)]
  h <- c(0, cumsum(w * d / n))
  wi <- w[match(tt, ut)]
  ifelse(ev, wi, 0) - h[findInterval(tt, ut) + 1]
}
## p por permutación de las etiquetas: el estadístico es
## (N - 1) sum_g U_g^2 / n_g / sum_i a_i^2. Exacto (todas las particiones) con
## dos grupos y hasta 200000 particiones; si no, Monte Carlo con 9999
## permutaciones y la semilla del análisis, p = (1 + b) / (B + 1).
peto_permutacion <- function(valor, cens, g, semilla) {
  g <- droplevels(as.factor(g))
  k <- nlevels(g)
  a <- peto_puntuaciones(valor, cens)
  s2 <- sum(a^2)
  N <- length(a)
  if (!(s2 > 0)) return(list(chisq = 0, gl = k - 1, p = 1, metodo = "exact"))
  gi <- as.integer(g)
  ng <- tabulate(gi, k)
  estad <- function(u) (N - 1) * sum(u^2 / ng) / s2
  q_obs <- estad(as.numeric(rowsum(a, gi, reorder = TRUE)))
  tol <- 1e-9 * max(1, q_obs)
  if (k == 2 && choose(N, ng[1]) <= 200000) {
    cb <- utils::combn(N, ng[1])
    u1 <- colSums(matrix(a[cb], nrow = ng[1]))
    q <- (N - 1) * u1^2 * (1 / ng[1] + 1 / ng[2]) / s2
    p <- mean(q >= q_obs - tol)
    metodo <- "exact"
  } else {
    fin <- cumsum(ng)
    set.seed(semilla)   # la misma semilla y la misma secuencia de sorteos que Numora
    q <- vapply(seq_len(9999), function(b) {
      cs <- cumsum(a[sample.int(N)])[fin]
      estad(diff(c(0, cs)))
    }, numeric(1))
    p <- (1 + sum(q >= q_obs - tol)) / (9999 + 1)
    metodo <- "monte_carlo"
  }
  list(chisq = q_obs, gl = k - 1, p = min(1, p), metodo = metodo)
}
## Ji-cuadrado asintótica de survival::survdiff(rho = 1), escrita en R base:
## observados menos esperados ponderados por el Kaplan-Meier conjunto justo
## antes de cada tiempo, con su varianza; se quita el primer grupo.
peto_asintotica <- function(valor, cens, g) {
  g <- droplevels(as.factor(g))
  k <- nlevels(g)
  ff <- max(valor) + diff(range(valor)) / 2 + 1
  tt <- ff - valor
  ev <- !cens
  gi <- as.integer(g)
  obs <- esp <- numeric(k)
  V <- matrix(0, k, k)
  km <- 1
  for (u in sort(unique(tt[ev]))) {
    riesgo <- tabulate(gi[tt >= u], k)
    nr <- sum(riesgo)
    muertes <- tabulate(gi[tt == u & ev], k)
    d <- sum(muertes)
    w <- km
    obs <- obs + w * muertes
    esp <- esp + w * d * riesgo / nr
    if (nr > 1) {
      f <- w^2 * d * (nr - d) / (nr * (nr - 1))
      V <- V + f * (diag(riesgo, k) - outer(riesgo, riesgo) / nr)
    }
    km <- km * (nr - d) / nr
  }
  df <- esp > 0
  chisq <- if (sum(df) < 2) 0 else tryCatch({
    o <- ((obs - esp)[df])[-1]
    vv <- V[df, df, drop = FALSE][-1, -1, drop = FALSE]
    sum(solve(vv, o) * o)
  }, error = function(e) NA_real_)
  gl <- k - 1
  list(chisq = chisq, gl = gl, p = pchisq(chisq, gl, lower.tail = FALSE),
       metodo = "asymptotic")
}
## La prueba que usa Numora: por permutación si el grupo menor tiene menos
## de 15 unidades; si no, la ji-cuadrado asintótica.
prueba_peto <- function(valor, cens, g, semilla) {
  g <- droplevels(as.factor(g))
  if (nlevels(g) < 2) return(list(chisq = NA_real_, gl = NA_real_, p = NA_real_,
                                  metodo = "asymptotic"))
  if (min(table(g)) < 15) return(peto_permutacion(valor, cens, g, semilla))
  peto_asintotica(valor, cens, g)
}
}-")

## ---------------------------------------------------------------------------
## The section
## ---------------------------------------------------------------------------

#' The R code of the section: the censored responses of state$censored_surv,
#' group by group and compared, with the column names of the app's tables
#' (desc, global, pairs).
rscript_censored_surv_code <- function(state) {
  cs <- state$censored_surv
  roles <- cs$roles %||% stats::setNames(rep("primary", length(cs$responses)),
                                         cs$responses)
  c(
    "## ===========================================================================",
    paste0("## CENSURADOS (<LD) CON MÉTODOS DE SUPERVIVENCIA: por grupos de «",
           rs_inline(cs$group), "»"),
    "## ===========================================================================",
    rs_comment(c(
      paste0("Respuestas: ", rs_inline(paste(cs$responses, collapse = ", ")),
             ". Sus celdas censuradas llegan como texto («<0,5», «n.d.») y se leen aquí; no se sustituye ningún valor."),
      "La distribución de cada grupo es la de Kaplan-Meier en la escala volteada (Helsel, 2012); con varios límites, la forma cerrada del estimador de Turnbull, que es la misma. De ella salen la mediana, los cuartiles (NA si caen por debajo del menor valor medido) y la media de Kaplan-Meier con su error estándar (NADA::cenfit).",
      "Los grupos se comparan con la prueba de Peto-Peto: por permutación si el grupo menor tiene menos de 15 unidades (exacta con dos grupos y hasta 200000 particiones; si no, Monte Carlo con 9999 permutaciones y la semilla del análisis), y si no con la ji-cuadrado de survdiff(rho = 1). Los pares de cada respuesta se ajustan con Holm, y la prueba global en cada familia de respuestas, que comparten con las demás respuestas: esta sección va antes que la de un factor, que rehace el ajuste de la familia entera.")),
    paste0("grupo_cs <- ", rs_chr(cs$group)),
    paste0("niveles_cs <- ", rs_chr(cs$levels), "   # en el orden de Numora"),
    paste0("referencia_cs <- ", rs_chr(cs$reference %||% NA_character_)),
    paste0("comparaciones_cs <- ", rs_chr(cs$comparisons %||% "all")),
    paste0("familia_cs <- ", rs_named_chr(roles)),
    r"-{stopifnot(grupo_cs %in% names(datos), all(names(familia_cs) %in% names(datos)))
desc_cs <- list(); global_cs <- list(); pares_cs <- list()
for (resp in names(familia_cs)) {
  lc <- leer_censurados(datos[[resp]])
  if (!lc$ok) next
  gg <- as.character(datos[[grupo_cs]])
  ok <- lc$usar & !is.na(gg)
  v <- lc$valor[ok]; cn <- lc$cens[ok]; g <- factor(gg[ok], levels = niveles_cs)
  metodo <- if (length(lc$lds) > 1) "turnbull" else "km"
  usados <- niveles_cs[niveles_cs %in% as.character(g)]
  desc_cs[[resp]] <- do.call(rbind, lapply(usados, function(l) {
    i <- g == l
    dist <- distribucion_censurada(v[i], cn[i])
    mm <- if (any(!cn[i])) media_km(km_volteado(v[i], cn[i])) else c(media = NA_real_, ee = NA_real_)
    z <- qnorm(0.975)
    data.frame(Parameter = resp, Group = l, n = sum(i), n_cens = sum(cn[i]),
               Pct_cens = 100 * mean(cn[i]),
               LD = if (any(cn[i])) paste(format(sort(unique(v[i][cn[i]]))), collapse = ", ") else "",
               Method = metodo,
               Mean = unname(mm["media"]), SE = unname(mm["ee"]),
               Mean_low = unname(mm["media"] - z * mm["ee"]),
               Mean_high = unname(mm["media"] + z * mm["ee"]),
               Mean_upper_bound = isTRUE(dist$debajo > 0),
               Q1 = percentil_censurado(dist, 0.25), Median = percentil_censurado(dist, 0.5),
               Q3 = percentil_censurado(dist, 0.75),
               Min_detected = if (length(dist$x)) min(dist$x) else NA_real_,
               P_below = dist$debajo, stringsAsFactors = FALSE)
  }))
  # solo los grupos con dos unidades o más entran en las comparaciones
  usados2 <- usados[vapply(usados, function(l) sum(g == l) >= 2, logical(1))]
  sel <- g %in% usados2
  pt <- prueba_peto(v[sel], cn[sel], droplevels(g[sel]), semilla)
  global_cs[[resp]] <- data.frame(Parameter = resp, Method = metodo, k = length(usados2),
                                  n = sum(sel), n_cens = sum(cn[sel]),
                                  Chisq = pt$chisq, df = pt$gl, P_value = pt$p,
                                  P_method = pt$metodo, Family = familia_cs[[resp]],
                                  stringsAsFactors = FALSE)
  if (length(usados2) >= 2) {
    pr <- if (identical(comparaciones_cs, "control") && referencia_cs %in% usados2) {
      data.frame(a = referencia_cs, b = setdiff(usados2, referencia_cs), stringsAsFactors = FALSE)
    } else {
      cb <- utils::combn(usados2, 2)
      data.frame(a = cb[1, ], b = cb[2, ], stringsAsFactors = FALSE)
    }
    dd <- desc_cs[[resp]]
    ph <- do.call(rbind, lapply(seq_len(nrow(pr)), function(j) {
      a <- pr$a[j]; b <- pr$b[j]
      i <- g %in% c(a, b)
      tt <- prueba_peto(v[i], cn[i], droplevels(factor(as.character(g[i]), levels = c(a, b))),
                        semilla)
      ma <- dd$Median[dd$Group == a]; mb <- dd$Median[dd$Group == b]
      data.frame(Parameter = resp, Group_1 = a, Group_2 = b,
                 Median_1 = ma, Median_2 = mb, Median_diff = mb - ma,
                 Chisq = tt$chisq, P_value = tt$p, P_method = tt$metodo,
                 stringsAsFactors = FALSE)
    }))
    ph$P_adj <- if (nrow(ph) > 1) p.adjust(ph$P_value, "holm") else ph$P_value
    ph$P_adjust_method <- if (nrow(ph) > 1) "holm" else "none"
    pares_cs[[resp]] <- ph
  }
}
global_cs <- if (length(global_cs)) do.call(rbind, global_cs)
if (!is.null(global_cs)) {
  aj <- ajuste_familia(global_cs$P_value, global_cs$Family)
  global_cs$P_adj <- aj$p_adj; global_cs$P_adjust_method <- aj$metodo; global_cs$m <- aj$m
  rownames(global_cs) <- NULL
}
desc_cs <- if (length(desc_cs)) do.call(rbind, desc_cs)
if (!is.null(desc_cs)) rownames(desc_cs) <- NULL
pares_cs <- if (length(pares_cs)) do.call(rbind, pares_cs)
if (!is.null(pares_cs)) rownames(pares_cs) <- NULL
## En una familia de varias respuestas con Holm o Bonferroni, los pares se
## corrigen como los de las demás respuestas: con medias, cada respuesta a
## alpha/m (su Holm por m); con las otras estimaciones, la corrección de la
## familia sobre sus M pares (M_otros: los de las respuestas de un factor). Con
## dos grupos, el único par lleva el ajuste de su p global.
pares_familia_cs <- function(pares, global, estimando, M_otros = numeric(0)) {
  if (is.null(pares) || !nrow(pares) || is.null(global)) return(pares)
  pares$P_adj <- pares$P_adj_resp; pares$P_adjust_method <- pares$P_adjust_method_resp
  for (f in unique(global$Family[!is.na(global$Family)])) {
    filas <- global[global$Family %in% f, , drop = FALSE]
    m <- filas$m[1]; met <- filas$P_adjust_method[1]
    if (!isTRUE(m > 1) || !isTRUE(met %in% c("holm", "bonferroni"))) next
    sel <- pares$Parameter %in% filas$Parameter
    M <- sum(M_otros[names(M_otros) == f]) + sum(sel)
    if (identical(estimando, "mean")) {
      pares$P_adj[sel] <- pmin(1, m * pares$P_adj[sel])
    } else {
      ok <- sel & !is.na(pares$P_value)
      if (any(ok)) pares$P_adj[ok] <- p.adjust(pares$P_value[ok], met, n = max(M, sum(ok)))
    }
    pares$P_adjust_method[sel] <- met
    for (r in filas$Parameter[filas$k == 2]) {
      j <- which(pares$Parameter == r)
      if (length(j) == 1) pares$P_adj[j] <- filas$P_adj[filas$Parameter == r]
    }
  }
  pares
}
if (!is.null(pares_cs)) {
  pares_cs$P_adj_resp <- pares_cs$P_adj
  pares_cs$P_adjust_method_resp <- pares_cs$P_adjust_method
  pares_cs <- pares_familia_cs(pares_cs, global_cs, estimando)
}
resultados$censurados <- list(descriptivos = desc_cs, global = global_cs, pares = pares_cs)
}-")
}

rscript_register(
  id = "censored_surv", covers = "censored_surv", order = 5,   # antes que un factor (F-3)
  title = "Censurados con métodos de supervivencia: Kaplan-Meier o Turnbull, mediana, media de Kaplan-Meier, Peto-Peto global y por pares, y ajuste",
  code = rscript_censored_surv_code,
  helpers = c("ajuste_familia", "leer_censurados", "km_volteado", "media_km",
              "distribucion_censurada", "peto_peto"),
  limits = function(state) {
    cs <- state$censored_surv
    out <- character(0)
    if (!is.null(cs$global) && any(cs$global$Method == "turnbull")) {
      out <- c(out, rs_lim_cens_surv_check = "con varios límites de detección, la comprobación interna con el algoritmo EM de Turnbull (columna Check): el guion da la forma cerrada del estimador, la que usa Numora para sus números")
    }
    c(out, rs_lim_cens_surv_notes = "las notas que acompañan a los censurados (mediana por debajo del menor valor medido, media que es solo una cota superior): en el guion son Median = NA y Mean_upper_bound = TRUE")
  })

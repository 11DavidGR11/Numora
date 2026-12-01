## ---------------------------------------------------------------------------
## rscript_categorical.R -- the section of the reproducible R script for
## categorical, binomial and count responses (tanda 2a, N17;
## stats_categorical.R). (UTF-8)
##
## The section repeats, with base R and stats only, the arithmetic of
## categorical_analysis(): the table of conditions × categories with Pearson's
## χ² or Fisher's exact test (Monte Carlo with the seed of Numora when the
## exact r × c computation does not fit), the difference of proportions with
## Newcombe's interval, the odds ratio (conditional or Woolf's) and the
## MOVER-Wilson risk ratio; and the binomial or Poisson model of the
## conditions (with trials, exposure and block), its dispersion floored at 1,
## the F or likelihood-ratio test of the conditions and the Wald ratio of each
## pair (or the likelihood ratio of the merged model when a condition has no
## events). The p-values are adjusted within the families and the intervals
## take the level of their family, as in the app. The numbers are checked
## against the app by Developer/Numora/tests/testthat/test-guion-r-categorical.R.
##
## The helper code is kept in raw strings, r"-{ ... }-", so that it reads as
## the R it is; its names and comments are in Spanish, for the lab.
## ---------------------------------------------------------------------------

rscript_helper("ic_wilson", r"-{
## Intervalo de Wilson (1927) de una proporción x/n; x y n pueden ser
## «efectivos» (no enteros) cuando la dispersión ensancha el intervalo.
ic_wilson <- function(x, n, conf = 0.95) {
  if (!is.finite(n) || n <= 0) return(c(NA_real_, NA_real_))
  z <- qnorm(1 - (1 - conf) / 2)
  p <- x / n
  den <- 1 + z^2 / n
  centro <- (p + z^2 / (2 * n)) / den
  medio <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / den
  c(max(0, centro - medio), min(1, centro + medio))
}
}-")

rscript_helper("tablas_categoricas", r"-{
## Respuestas categóricas: tabla de condiciones × categorías.
## Intervalo híbrido de Newcombe (1998, método 10) de la diferencia pb - pa.
ic_newcombe <- function(xa, na, xb, nb, conf = 0.95) {
  pa <- xa / na; pb <- xb / nb
  wa <- ic_wilson(xa, na, conf); wb <- ic_wilson(xb, nb, conf)
  d <- pb - pa
  c(d - sqrt((pb - wb[1])^2 + (wa[2] - pa)^2),
    d + sqrt((wb[2] - pb)^2 + (pa - wa[1])^2))
}
## Razón de riesgos pb/pa con el intervalo MOVER-Wilson (Zou y Donner, 2008):
## infinita (solo el límite inferior es finito) si la referencia no tiene
## ningún evento, 0 si no lo tiene la otra condición, NA si ninguna.
razon_riesgos <- function(xa, na, xb, nb, conf = 0.95) {
  if (!is.finite(na) || !is.finite(nb) || na <= 0 || nb <= 0 || (xa == 0 && xb == 0)) {
    return(c(NA_real_, NA_real_, NA_real_))
  }
  pa <- xa / na; pb <- xb / nb
  wa <- ic_wilson(xa, na, conf); wb <- ic_wilson(xb, nb, conf)
  l1 <- wb[1]; u1 <- wb[2]; l2 <- wa[1]; u2 <- wa[2]
  ab <- pb * pa
  den_lo <- u2 * (2 * pa - u2); k_lo <- l1 * (2 * pb - l1)
  lo <- if (abs(den_lo) < 1e-12) {
    if (ab > 0) k_lo / (2 * ab) else 0
  } else (ab - sqrt(max(0, ab^2 - k_lo * den_lo))) / den_lo
  den_hi <- l2 * (2 * pa - l2); k_hi <- u1 * (2 * pb - u1)
  hi <- if (den_hi <= 0) Inf else (ab + sqrt(max(0, ab^2 - k_hi * den_hi))) / den_hi
  c(if (xa == 0) Inf else pb / pa, max(0, lo), hi)
}
## Razón de odds de b frente a a con el intervalo logit de Woolf (1955); se
## suma 0,5 a cada celda si alguna está vacía (Haldane).
or_woolf <- function(xa, na, xb, nb, conf = 0.95) {
  celdas <- c(xb, nb - xb, xa, na - xa)
  if (any(celdas == 0)) celdas <- celdas + 0.5
  or <- (celdas[1] * celdas[4]) / (celdas[2] * celdas[3])
  ee <- sqrt(sum(1 / celdas))
  z <- qnorm(1 - (1 - conf) / 2)
  c(or, or * exp(-z * ee), or * exp(z * ee))
}
## Prueba exacta de Fisher; si el cálculo exacto r × c no cabe en memoria,
## Monte Carlo con B réplicas y la semilla de Numora (fijada en cada llamada,
## como hace Numora, así que da el mismo p).
prueba_fisher <- function(tab, conf = 0.95) {
  r <- tryCatch({
    f <- fisher.test(tab, workspace = 2e7, conf.level = conf)
    list(p = f$p.value, metodo = "fisher",
         or = if (is.null(f$estimate)) NA_real_ else unname(f$estimate),
         or_ic = if (is.null(f$conf.int)) c(NA_real_, NA_real_) else as.numeric(f$conf.int))
  }, error = function(e) NULL)
  if (!is.null(r)) return(r)
  antes <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv())
  on.exit(if (!is.null(antes)) assign(".Random.seed", antes, envir = globalenv()), add = TRUE)
  set.seed(semilla)
  f <- fisher.test(tab, simulate.p.value = TRUE, B = fisher_B)
  list(p = f$p.value, metodo = "fisher_mc", or = NA_real_, or_ic = c(NA_real_, NA_real_))
}
## Independencia de filas y columnas: χ² de Pearson sin corrección de
## continuidad si todas las frecuencias esperadas son >= esperada_min
## (Cochran, 1954); si no, la prueba exacta de Fisher. V de Cramér.
independencia <- function(tab, conf = 0.95) {
  tab <- tab[rowSums(tab) > 0, colSums(tab) > 0, drop = FALSE]
  if (nrow(tab) < 2 || ncol(tab) < 2) return(NULL)
  N <- sum(tab)
  E <- outer(rowSums(tab), colSums(tab)) / N
  chi <- sum((tab - E)^2 / E)
  gl <- (nrow(tab) - 1) * (ncol(tab) - 1)
  p_chi <- pchisq(chi, gl, lower.tail = FALSE)
  pequena <- min(E) < esperada_min
  fi <- if (pequena) prueba_fisher(tab, conf) else NULL
  list(prueba = if (pequena) fi$metodo else "chisq", estad = chi, gl = gl,
       p_chisq = p_chi, p_fisher = if (pequena) fi$p else NA_real_,
       p = if (pequena) fi$p else p_chi, min_esperada = min(E),
       n_pequenas = sum(E < esperada_min), n_celdas = length(E),
       v_cramer = sqrt(chi / (N * (min(dim(tab)) - 1))), N = N)
}
## Un par de condiciones (b frente a a) al nivel conf: con dos categorías,
## diferencia de proporciones (Newcombe), razón de odds (condicional y exacta
## si corrió Fisher; de Woolf con χ²) y razón de riesgos; con más, la V de
## Cramér de la subtabla.
par_tabla <- function(tab, a, b, binaria, evento, conf = 0.95) {
  if (!all(c(a, b) %in% rownames(tab))) return(NULL)
  ind <- independencia(tab[c(a, b), , drop = FALSE], conf)
  na <- sum(tab[a, ]); nb <- sum(tab[b, ])
  # las dos condiciones en una sola categoría: la p de Fisher es 1 (cuenta en m)
  igual <- is.null(ind) && na > 0 && nb > 0 && sum(colSums(tab[c(a, b), , drop = FALSE]) > 0) == 1
  base <- list(n_a = na, n_b = nb,
               Test = if (igual) "fisher" else if (is.null(ind)) NA_character_ else ind$prueba,
               P_value = if (igual) 1 else if (is.null(ind)) NA_real_ else ind$p,
               Min_expected = if (is.null(ind)) NA_real_ else ind$min_esperada,
               Status = "ok")
  if (!binaria) {
    return(c(base, list(Measure = "cramer_v",
                        Estimate = if (is.null(ind)) NA_real_ else ind$v_cramer,
                        CI_low = NA_real_, CI_high = NA_real_,
                        OR = NA_real_, OR_low = NA_real_, OR_high = NA_real_,
                        RR = NA_real_, RR_low = NA_real_, RR_high = NA_real_)))
  }
  xa <- tab[a, evento]; xb <- tab[b, evento]
  dic <- ic_newcombe(xa, na, xb, nb, conf)
  or <- if (identical(ind$prueba, "fisher")) {
    f <- fisher.test(matrix(c(xb, nb - xb, xa, na - xa), 2, byrow = TRUE), conf.level = conf)
    c(unname(f$estimate), f$conf.int)
  } else or_woolf(xa, na, xb, nb, conf)
  rr <- razon_riesgos(xa, na, xb, nb, conf)
  c(base, list(Measure = "diff", Estimate = xb / nb - xa / na,
               CI_low = dic[1], CI_high = dic[2],
               OR = or[1], OR_low = or[2], OR_high = or[3],
               RR = rr[1], RR_low = rr[2], RR_high = rr[3]))
}
}-", needs = "ic_wilson")

rscript_helper("modelos_conteo", r"-{
## Respuestas binomiales (éxitos de n ensayos) y de conteo (Poisson, con la
## exposición como offset), con el bloque como término aditivo.
## Dispersión de Pearson: con regla "floor", cuasi-verosimilitud con la
## dispersión acotada por abajo en 1 (F y t con los gl residuales) siempre que
## haya gl residuales; "test", solo si la prueba de sobredispersión da p < 0,05.
dispersion_glm <- function(ajuste, regla = regla_dispersion) {
  glr <- ajuste$df.residual
  pear <- sum(residuals(ajuste, type = "pearson")^2)
  phi_est <- if (glr > 0) pear / glr else NA_real_
  p_disp <- if (glr > 0) pchisq(pear, glr, lower.tail = FALSE) else NA_real_
  cuasi <- glr > 0 && switch(regla, floor = TRUE, test = isTRUE(p_disp < 0.05), FALSE)
  phi <- if (!cuasi) 1 else if (identical(regla, "floor")) max(1, phi_est) else phi_est
  list(phi = phi, phi_est = phi_est, p_disp = p_disp, cuasi = cuasi, gl = glr)
}
## El modelo de las condiciones (más el bloque) y la prueba de las condiciones:
## F con la dispersión (cuasi) o razón de verosimilitudes.
modelo_glm <- function(y, g, niveles, familia, ensayos = NULL, exposicion = NULL,
                       bloque = NULL) {
  d <- data.frame(y = y, g = factor(g, levels = niveles))
  d$n <- if (is.null(ensayos)) 1 else ensayos
  d$e <- if (is.null(exposicion)) 1 else exposicion
  d$b <- if (is.null(bloque)) "1" else as.character(bloque)
  d <- d[complete.cases(d), , drop = FALSE]
  d$g <- droplevels(d$g)
  if (nlevels(d$g) < 2) return(NULL)
  con_bloque <- length(unique(d$b)) >= 2
  d$b <- factor(d$b)
  dcha <- if (con_bloque) "g + b" else "g"
  fam <- if (familia == "binomial") binomial() else poisson()
  izda <- if (familia == "binomial") "cbind(y, n - y)" else "y"
  off <- if (familia == "poisson") " + offset(log(e))" else ""
  ajusta <- function(r, datos_m) suppressWarnings(glm(
    as.formula(paste(izda, "~", r, off)), family = fam, data = datos_m))
  ajuste <- ajusta(dcha, d)
  ajuste0 <- ajusta(if (con_bloque) "b" else "1", d)
  disp <- dispersion_glm(ajuste)
  dev <- max(0, deviance(ajuste0) - deviance(ajuste))
  gl1 <- ajuste0$df.residual - ajuste$df.residual
  if (disp$cuasi) {
    estad <- dev / gl1 / disp$phi
    p <- pf(estad, gl1, disp$gl, lower.tail = FALSE); prueba <- "f"
  } else {
    estad <- dev
    p <- pchisq(estad, gl1, lower.tail = FALSE); prueba <- "lr"
  }
  tot <- tapply(d$y, d$g, sum)
  tn <- tapply(if (familia == "binomial") d$n else d$e, d$g, sum)
  separadas <- names(tot)[tot == 0 | (familia == "binomial" & tot == tn)]
  list(ajuste = ajuste, datos = d, familia = familia, con_bloque = con_bloque,
       dcha = dcha, izda = izda, off = off, fam = fam, disp = disp,
       global = list(prueba = prueba, estad = estad, gl1 = gl1, gl2 = disp$gl, p = p),
       separadas = separadas, niveles = levels(d$g))
}
## Un par b frente a a: razón (de odds o de tasas) con su intervalo de Wald
## (t con los gl residuales en cuasi-verosimilitud). Si una de las dos
## condiciones no tiene eventos (o solo eventos), el p sale de la razón de
## verosimilitudes del modelo con las dos condiciones juntas, sin intervalo.
par_glm <- function(m, a, b, conf = 0.95) {
  nada <- list(Estimate = NA_real_, CI_low = NA_real_, CI_high = NA_real_,
               P_value = NA_real_, Test = NA_character_, Status = "missing")
  if (is.null(m) || !all(c(a, b) %in% m$niveles)) return(nada)
  ajuste <- m$ajuste; phi <- m$disp$phi; cuasi <- m$disp$cuasi; glr <- m$disp$gl
  if (any(c(a, b) %in% m$separadas)) {
    d2 <- m$datos
    junta <- as.character(d2$g); junta[junta %in% c(a, b)] <- paste(a, b, sep = "\u001f")
    d2$g <- factor(junta)
    dcha2 <- if (nlevels(d2$g) < 2) (if (m$con_bloque) "b" else "1") else m$dcha
    ajuste2 <- suppressWarnings(glm(as.formula(paste(m$izda, "~", dcha2, m$off)),
                                    family = m$fam, data = d2))
    dev <- max(0, deviance(ajuste2) - deviance(ajuste))
    p <- if (cuasi) pf(dev / phi, 1, glr, lower.tail = FALSE) else
      pchisq(dev, 1, lower.tail = FALSE)
    return(list(Estimate = NA_real_, CI_low = NA_real_, CI_high = NA_real_,
                P_value = p, Test = if (cuasi) "f" else "lr", Status = "separated"))
  }
  cf <- coef(ajuste)
  V <- vcov(ajuste) / summary(ajuste)$dispersion * phi
  k <- setNames(numeric(length(cf)), names(cf))
  if (paste0("g", b) %in% names(k)) k[paste0("g", b)] <- 1
  if (paste0("g", a) %in% names(k)) k[paste0("g", a)] <- -1
  ok <- !is.na(cf)
  est <- sum(k[ok] * cf[ok])
  ee <- sqrt(drop(t(k[ok]) %*% V[ok, ok, drop = FALSE] %*% k[ok]))
  if (!is.finite(ee) || ee <= 0) return(nada)
  q <- if (cuasi) qt(1 - (1 - conf) / 2, glr) else qnorm(1 - (1 - conf) / 2)
  z <- est / ee
  p <- if (cuasi) 2 * pt(-abs(z), glr) else 2 * pnorm(-abs(z))
  list(Estimate = exp(est), CI_low = exp(est - q * ee), CI_high = exp(est + q * ee),
       P_value = p, Test = if (cuasi) "t" else "z", Status = "ok")
}
## Intervalo exacto de Poisson de un conteo x (Garwood).
ic_poisson <- function(x, conf = 0.95) {
  a <- 1 - conf
  c(if (x <= 0) 0 else qchisq(a / 2, 2 * x) / 2, qchisq(1 - a / 2, 2 * x + 2) / 2)
}
## Lo que reúne cada condición: unidades, eventos, ensayos (o exposición), la
## proporción o tasa conjunta y su intervalo del 95 % ensanchado por la
## dispersión (Wilson o Garwood sobre los conteos efectivos x/phi).
descripcion_glm <- function(m) {
  d <- m$datos; phi <- m$disp$phi
  do.call(rbind, lapply(m$niveles, function(l) {
    x <- d[d$g == l, , drop = FALSE]
    s <- sum(x$y)
    if (m$familia == "binomial") {
      n <- sum(x$n); ic <- ic_wilson(s / phi, n / phi, 0.95)
      data.frame(Group = l, Units = nrow(x), Events = s, Total = n, Rate = s / n,
                 Low = ic[1], High = ic[2], stringsAsFactors = FALSE)
    } else {
      e <- sum(x$e); ic <- ic_poisson(s / phi, 0.95) * phi / e
      data.frame(Group = l, Units = nrow(x), Events = s, Total = e, Rate = s / e,
                 Low = ic[1], High = ic[2], stringsAsFactors = FALSE)
    }
  }))
}
}-", needs = "ic_wilson")

#' A column name as R source, or NULL when it is not given.
#'
#' @param x the name (NULL, "" or a string).
#' @return "NULL" or the quoted name.
rs_col_or_null <- function(x) {
  if (length(x) == 1 && !is.na(x) && nzchar(x)) rs_chr(x) else "NULL"
}

#' The lines of R of the categorical section.
#'
#' @param state the result of run_analysis() with state$categorical.
#' @return character vector, one line each.
rscript_categorical_code <- function(state) {
  cx <- state$categorical
  tipo <- cx$type
  des <- cat_design(cx$levels, cx$reference, cx$comparisons %||% "all")
  cats <- lapply(cx$responses, function(r) {
    tb <- cx$tables[[r]]
    if (is.null(tb)) character(0) else colnames(tb)
  })
  names(cats) <- cx$responses
  ev <- vapply(cx$responses, function(r) {
    e <- unname(cx$events[r])
    if (length(e) && !is.na(e)) e else NA_character_
  }, character(1))
  # only the columns the engine used (it ignores a name absent from the data)
  col_of <- function(x) if (length(x) == 1 && !is.na(x) && nzchar(x) &&
                            x %in% names(state$data)) x else NULL
  explain <- switch(tipo,
    categorical = c(
      "Respuesta categórica: tabla de condiciones × categorías. Independencia con la χ² de Pearson sin corrección de continuidad mientras todas las frecuencias esperadas sean al menos 5 (Cochran, 1954); si no, la prueba exacta de Fisher (Monte Carlo con la semilla de Numora si el cálculo exacto no cabe en memoria).",
      "Con dos categorías, cada par de condiciones se describe con la diferencia de proporciones (intervalo híbrido de Newcombe), la razón de odds (condicional y exacta si corrió Fisher; de Woolf con χ²) y la razón de riesgos (MOVER-Wilson); con más de dos, con la V de Cramér de la subtabla."),
    binomial = c(
      "Respuesta binomial (éxitos de n ensayos, o 0/1): modelo lineal generalizado binomial de las condiciones (más el bloque, si lo hay), con la dispersión de Pearson acotada en 1 (cuasi-verosimilitud; F y t con los gl residuales). Cada par: razón de odds b/a con su intervalo de Wald."),
    c(
      "Respuesta de conteo: modelo lineal generalizado de Poisson de las condiciones (más el bloque, si lo hay; la exposición como offset), con la dispersión de Pearson acotada en 1 (cuasi-verosimilitud; F y t con los gl residuales). Cada par: razón de tasas b/a con su intervalo de Wald."))
  c(
    "## ===========================================================================",
    paste0("## RESPUESTAS CATEGÓRICAS, BINOMIALES O DE CONTEO: condiciones de «",
           rs_inline(cx$group), "»"),
    "## ===========================================================================",
    rs_comment(c(explain,
      if (!identical(tipo, "categorical")) "Si una condición del par no tiene eventos (o solo eventos), el coeficiente se escapa: el p sale de la razón de verosimilitudes del modelo con las dos condiciones juntas y no hay estimación ni intervalo.",
      "Los p se ajustan en cada familia sobre todas las pruebas de sus respuestas, y los intervalos de los pares llevan el nivel de ese ajuste.")),
    paste0("tipo_c <- ", rs_chr(tipo), "   # categorical, binomial o count"),
    paste0("grupo_c <- ", rs_chr(cx$group)),
    paste0("niveles_c <- ", rs_chr(cx$levels), "   # la referencia primero"),
    paste0("pares_c <- data.frame(a = ", rs_chr(des$pairs$a), ", b = ",
           rs_chr(des$pairs$b), ", stringsAsFactors = FALSE)"),
    paste0("familia_c <- ", rs_named_chr(stats::setNames(as.character(cx$roles[cx$responses]), cx$responses))),
    paste0("ensayos_c <- ", rs_col_or_null(col_of(cx$trials)), "   # columna de ensayos (binomial)"),
    paste0("exposicion_c <- ", rs_col_or_null(col_of(cx$exposure)), "   # columna de exposición (conteo)"),
    paste0("bloque_c <- ", rs_col_or_null(col_of(cx$block))),
    paste0("categorias_c <- ", rs_named_list(cats), "   # en el orden de Numora"),
    paste0("evento_c <- ", rs_named_chr(ev), "   # la categoría contada como evento"),
    paste0("esperada_min <- ", rs_num(CAT_MIN_EXPECTED)),
    paste0("fisher_B <- ", rs_num(CAT_FISHER_B), "   # réplicas de Fisher por Monte Carlo"),
    paste0("regla_dispersion <- ", rs_chr(cx$rule %||% GLM_DISPERSION_RULE)),
    r"-{g_c <- as.character(datos[[grupo_c]])
columna <- function(nm) if (is.null(nm)) NULL else numero(datos[[nm]])
glob <- list(); descr <- list(); guardado <- list()
for (resp in names(familia_c)) {
  if (tipo_c == "categorical") {
    y <- trimws(datos[[resp]])
    y[!is.na(y) & !nzchar(y)] <- NA_character_
    ok <- !is.na(y) & !is.na(g_c) & g_c %in% niveles_c
    gg <- droplevels(factor(g_c[ok], levels = niveles_c))
    cats <- categorias_c[[resp]]
    tab <- table(gg, factor(y[ok], levels = cats))
    binaria <- length(cats) == 2
    ev <- if (binaria) evento_c[[resp]] else NA_character_
    guardado[[resp]] <- list(tab = tab, binaria = binaria, evento = ev)
    ind <- independencia(tab)
    v <- function(x, nada) if (is.null(x)) nada else x
    glob[[resp]] <- data.frame(
      Parameter = resp, Model = if (binaria) "table_2" else "table_k",
      Test = v(ind$prueba, NA_character_), Statistic = v(ind$estad, NA_real_),
      df1 = v(ind$gl, NA_real_), df2 = NA_real_, P_value = v(ind$p, NA_real_),
      P_chisq = v(ind$p_chisq, NA_real_), P_fisher = v(ind$p_fisher, NA_real_),
      Min_expected = v(ind$min_esperada, NA_real_),
      N_small = v(ind$n_pequenas, NA_integer_), N_cells = v(ind$n_celdas, NA_integer_),
      Effect = v(ind$v_cramer, NA_real_), N = v(ind$N, 0),
      Dispersion = NA_real_, Dispersion_p = NA_real_, Quasi = NA,
      Event = ev, Family = familia_c[[resp]], stringsAsFactors = FALSE)
    descr[[resp]] <- do.call(rbind, lapply(rownames(tab), function(l) {
      n <- sum(tab[l, ])
      if (binaria) {
        x <- tab[l, ev]; ic <- ic_wilson(x, n, 0.95)
        data.frame(Parameter = resp, Group = l, Category = ev, n = n, Count = x,
                   Prop = x / n, Low = ic[1], High = ic[2], stringsAsFactors = FALSE)
      } else {
        data.frame(Parameter = resp, Group = l, Category = cats, n = n,
                   Count = as.integer(tab[l, ]), Prop = as.numeric(tab[l, ]) / n,
                   Low = NA_real_, High = NA_real_, stringsAsFactors = FALSE)
      }
    }))
  } else {
    familia_glm <- if (tipo_c == "binomial") "binomial" else "poisson"
    bl <- if (is.null(bloque_c)) NULL else datos[[bloque_c]]
    m <- modelo_glm(numero(datos[[resp]]), g_c, niveles_c, familia_glm,
                    ensayos = columna(ensayos_c), exposicion = columna(exposicion_c),
                    bloque = bl)
    guardado[[resp]] <- m
    cuasi <- isTRUE(m$disp$cuasi)
    glob[[resp]] <- data.frame(
      Parameter = resp, Model = paste0(if (cuasi) "quasi", familia_glm),
      Test = if (is.null(m)) NA_character_ else m$global$prueba,
      Statistic = if (is.null(m)) NA_real_ else m$global$estad,
      df1 = if (is.null(m)) NA_real_ else m$global$gl1,
      df2 = if (cuasi) m$global$gl2 else NA_real_,
      P_value = if (is.null(m)) NA_real_ else m$global$p,
      P_chisq = NA_real_, P_fisher = NA_real_, Min_expected = NA_real_,
      N_small = NA_integer_, N_cells = NA_integer_, Effect = NA_real_,
      N = if (is.null(m)) 0 else nrow(m$datos),
      Dispersion = if (is.null(m)) NA_real_ else m$disp$phi_est,
      Dispersion_p = if (is.null(m)) NA_real_ else m$disp$p_disp, Quasi = cuasi,
      Event = NA_character_, Family = familia_c[[resp]], stringsAsFactors = FALSE)
    if (!is.null(m)) descr[[resp]] <- cbind(Parameter = resp, descripcion_glm(m),
                                            stringsAsFactors = FALSE)
  }
}
global_c <- do.call(rbind, glob)
aj <- ajuste_familia(global_c$P_value, global_c$Family)
global_c$P_adj <- aj$p_adj; global_c$P_adjust_method <- aj$metodo; global_c$m <- aj$m
rownames(global_c) <- NULL

## Los pares de condiciones, ajustados en la familia sobre todas las respuestas
un_par <- function(resp, a, b, conf) {
  s <- guardado[[resp]]
  if (tipo_c == "categorical") return(par_tabla(s$tab, a, b, s$binaria, s$evento, conf))
  out <- par_glm(s, a, b, conf)
  c(out, list(n_a = sum(s$datos$g == a), n_b = sum(s$datos$g == b),
              Measure = if (tipo_c == "binomial") "or" else "rr",
              Min_expected = NA_real_, OR = NA_real_, OR_low = NA_real_,
              OR_high = NA_real_, RR = NA_real_, RR_low = NA_real_, RR_high = NA_real_))
}
filas <- list()
for (resp in names(familia_c)) for (j in seq_len(nrow(pares_c))) {
  a <- pares_c$a[j]; b <- pares_c$b[j]
  x <- un_par(resp, a, b, 1 - alpha)
  if (is.null(x)) next
  filas[[length(filas) + 1]] <- data.frame(
    Parameter = resp, Contrast = paste(b, "−", a), Group_a = a, Group_b = b,
    n_a = x$n_a, n_b = x$n_b, Measure = x$Measure, Estimate = x$Estimate,
    CI_low = x$CI_low, CI_high = x$CI_high, P_value = x$P_value,
    Test = x$Test, Status = x$Status, Min_expected = x$Min_expected,
    OR = x$OR, OR_low = x$OR_low, OR_high = x$OR_high,
    RR = x$RR, RR_low = x$RR_low, RR_high = x$RR_high,
    Family = familia_c[[resp]], stringsAsFactors = FALSE)
}
pares_res <- if (length(filas)) do.call(rbind, filas)
if (!is.null(pares_res)) {
  aj <- ajuste_familia(pares_res$P_value, pares_res$Family)
  pares_res$P_adj <- aj$p_adj; pares_res$P_adjust_method <- aj$metodo; pares_res$m <- aj$m
  pares_res$Conf_level <- 1 - alpha; pares_res$CI_type <- NA_character_
  for (f in unique(pares_res$Family)) {
    i <- which(pares_res$Family == f & !is.na(pares_res$P_value))
    if (!length(i)) next
    nv <- nivel_ic_familia(alpha, pares_res$P_adjust_method[i[1]], pares_res$m[i[1]],
                           sum(pares_res$P_adj[i] < alpha))
    pares_res$Conf_level[i] <- nv$conf; pares_res$CI_type[i] <- nv$tipo
    if (is.na(nv$tipo)) next
    # el intervalo, rehecho al nivel de la familia
    for (k in i) {
      x <- un_par(pares_res$Parameter[k], pares_res$Group_a[k], pares_res$Group_b[k], nv$conf)
      for (col in c("CI_low", "CI_high", "OR_low", "OR_high", "RR_low", "RR_high")) {
        pares_res[[col]][k] <- x[[col]]
      }
    }
  }
  rownames(pares_res) <- NULL
}
descriptiva_c <- do.call(rbind, descr)
if (!is.null(descriptiva_c)) rownames(descriptiva_c) <- NULL
resultados$categorica <- list(global = global_c, pares = pares_res,
                              descriptiva = descriptiva_c)
}-")
}

rscript_register(
  id = "categorical", covers = "categorical", order = 100,
  title = "Respuestas categóricas, binomiales o de conteo: χ² o Fisher, modelo binomial o de Poisson, pares, intervalo, p y ajuste por familias",
  code = rscript_categorical_code,
  helpers = c("ajuste_familia", "nivel_ic_familia", "ic_wilson",
              "tablas_categoricas", "modelos_conteo"),
  limits = function(state) {
    c(rs_lim_categorical = "en respuestas categóricas, binomiales o de conteo, las figuras y los avisos (Fisher en lugar de χ², sobredispersión, condiciones sin eventos o con un intervalo abierto); los números de las tablas sí se rehacen")
  })

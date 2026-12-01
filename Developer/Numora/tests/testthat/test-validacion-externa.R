## ---------------------------------------------------------------------------
## test-validacion-externa.R -- cada análisis de Numora contra un paquete
## independiente (to-do N14). (UTF-8)
##
## Las demás pruebas fijan valores de la propia app o de stats::. Aquí los
## mismos cálculos se repiten con paquetes escritos por otros: WRS2 (Yuen,
## t1way, lincon, t2way, akp.effect, trimse), PMCMRplus y rstatix
## (Games-Howell), emmeans (contrastes de dos factores, bloque, dosis, pareado
## y modelo mixto de curvas), effectsize y MBESS (intervalos no centrales de d,
## η² y ω²), car (tipo II/III y errores HC3) y survival (censurados). Los usa
## solo esta prueba, no la app, y cada bloque se salta si su paquete no está
## instalado.
##
## Lo que NO coincide por diseño (convenciones distintas, documentadas en
## tests/fixtures/publicados/LEEME.md y en el informe de la tanda 1):
##   * IC de η² parcial y ω² de effectsize (lo convierte con gl del error);
##     Numora sigue a Steiger (2004) como MBESS::ci.pvaf;
##   * IC de la g de Hedges de effectsize (multiplicado por J; Numora no, N3);
##   * p de Welch-James de WRS2::t2way (aproximación ji-cuadrado de Johansen
##     con p en pasos de 0,001; Numora usa la F); el estadístico sí coincide;
##   * IC de lincon (módulo máximo studentizado; Numora, Bonferroni);
##   * IC de la correlación biserial de rangos (Fisher z en effectsize,
##     Newcombe en Numora) y los IC bootstrap (otra secuencia aleatoria);
##   * gl de emmeans con nlme (contención; Numora usa los de las unidades).
## ---------------------------------------------------------------------------

#' Datos de prueba: grupos con medias, DE y tamaños dados, y algún atípico.
ext_groups <- function(n, mean, sd, seed, outlier = TRUE) {
  set.seed(seed)
  lv <- letters[seq_along(n)]
  y <- unlist(lapply(seq_along(n), function(i) stats::rnorm(n[i], mean[i], sd[i])))
  if (outlier) y[n[1]] <- y[n[1]] + 4 * sd[1]
  data.frame(g = factor(rep(lv, n), levels = lv), y = y)
}
EXT_SETS <- list(
  list(n = c(10, 12), mean = c(0, 1), sd = c(1, 1), seed = 11),
  list(n = c(6, 15), mean = c(5, 6.5), sd = c(1, 3), seed = 12),
  list(n = c(20, 8), mean = c(10, 10), sd = c(2, 0.5), seed = 13),
  list(n = c(5, 5), mean = c(0, 2), sd = c(1, 1), seed = 14)
)
EXT_K <- list(
  list(n = c(8, 10, 12), mean = c(0, 0.5, 1), sd = c(1, 2, 1), seed = 21),
  list(n = c(5, 9, 6, 11), mean = c(3, 4, 3, 5), sd = c(0.5, 1, 1.5, 1), seed = 22),
  list(n = c(15, 15, 15), mean = c(0, 0, 0), sd = c(1, 1, 1), seed = 23)
)
mk <- function(s) ext_groups(s$n, s$mean, s$sd, s$seed)

## --- WRS2 ---------------------------------------------------------------------

test_that("Yuen de dos grupos = WRS2::yuen (estimación, IC, t, gl, p)", {
  skip_if_not_installed("WRS2")
  for (s in EXT_SETS) {
    d <- mk(s); p <- split(d$y, d$g)
    yt <- yuen_test(p$a, p$b)
    w <- WRS2::yuen(y ~ g, data = d, tr = 0.2)
    # WRS2 da a - b y el |t|; Numora b - a.
    expect_equal(yt$estimate, -w$diff, tolerance = 1e-10)
    expect_equal(yt$ci, -rev(w$conf.int), tolerance = 1e-10)
    expect_equal(abs(yt$statistic), w$test, tolerance = 1e-10)
    expect_equal(yt$df, w$df, tolerance = 1e-10)
    expect_equal(yt$p.value, w$p.value, tolerance = 1e-10)
    # y tal como sale en la tabla de la app
    g <- analyse_family(d, "y", "g", estimand = "trimmed", n_perm = 0)$global
    expect_equal(g$P_value, w$p.value, tolerance = 1e-10)
    expect_equal(c(g$CI_low, g$CI_high), -rev(w$conf.int), tolerance = 1e-10)
  }
})

test_that("ANOVA de medias recortadas = WRS2::t1way, y con tr = 0 = Welch", {
  skip_if_not_installed("WRS2")
  for (s in EXT_K) {
    d <- mk(s)
    w <- WRS2::t1way(y ~ g, data = d, tr = 0.2)
    g <- analyse_family(d, "y", "g", estimand = "trimmed", n_perm = 0)$global
    expect_equal(g$Statistic, w$test, tolerance = 1e-10)
    expect_equal(g$df2, w$df2, tolerance = 1e-10)
    expect_equal(g$P_value, w$p.value, tolerance = 1e-10)
    w0 <- WRS2::t1way(y ~ g, data = d, tr = 0)
    expect_equal(trimmed_welch_anova(d$y, d$g, tr = 0)$statistic, w0$test, tolerance = 1e-10)
  }
})

test_that("pares de Yuen con Holm = WRS2::lincon(method = 'holm'); IC = yuen al nivel de Bonferroni", {
  skip_if_not_installed("WRS2")
  for (s in EXT_K) {
    d <- mk(s)
    ph <- posthoc_yuen(d)
    lc <- WRS2::lincon(y ~ g, data = d, tr = 0.2, method = "holm")$comp
    lv <- levels(d$g); m <- nrow(lc)
    for (i in seq_len(m)) {
      a <- lv[lc[i, 1]]; b <- lv[lc[i, 2]]
      r <- ph[ph$Group_1 == a & ph$Group_2 == b, ]
      expect_equal(r$Estimate, -unname(lc[i, "psihat"]), tolerance = 1e-10)
      expect_equal(r$P_adjusted, unname(lc[i, "p.value"]), tolerance = 1e-10)
      # IC de Bonferroni: la diferencia ± t(1 − α/2m, gl) · ET de WRS2::yuen
      # (ET = |diferencia| / |t|)
      sub <- droplevels(d[d$g %in% c(a, b), ])
      w <- WRS2::yuen(y ~ g, data = sub, tr = 0.2)
      q <- stats::qt(1 - 0.05 / (2 * m), w$df)
      se <- abs(w$diff) / w$test
      expect_equal(c(r$CI_low, r$CI_high), -w$diff + c(-1, 1) * q * se, tolerance = 1e-10)
    }
  }
})

test_that("d de AKP = WRS2::akp.effect (constante exacta, N14)", {
  skip_if_not_installed("WRS2")
  for (s in EXT_SETS) {
    d <- mk(s); p <- split(d$y, d$g)
    w <- WRS2::akp.effect(y ~ g, data = d, EQVAR = TRUE, tr = 0.2)
    expect_equal(akp_d(p$a, p$b), -w$AKPeffect, tolerance = 1e-8)
  }
  expect_equal(akp_const(0.2), 0.6419, tolerance = 1e-4)
})

test_that("media recortada pareada: la varianza winsorizada = la de WRS2::trimse", {
  skip_if_not_installed("WRS2")
  # WRS2::trimse usa el ET asintótico s_w / ((1 − 2γ)·√n); Numora, el de
  # Tukey y McLaughlin (1963) con h = n − 2g, s_w·√((n − 1)/(h(h − 1))), el del
  # t de Yuen de una muestra. Las dos salen de la misma varianza winsorizada.
  for (seed in 31:33) {
    set.seed(seed)
    dd <- c(stats::rnorm(11, 1), 6)
    n <- length(dd); h <- n - 2 * floor(0.2 * n)
    inf <- paired_inference(dd, "trimmed")
    sw2_numora <- inf$se^2 * h * (h - 1) / (n - 1)
    sw2_wrs2 <- (WRS2::trimse(dd, tr = 0.2) * (1 - 2 * 0.2) * sqrt(n))^2
    expect_equal(sw2_numora, sw2_wrs2, tolerance = 1e-10)
    expect_equal(inf$df, h - 1)
    expect_equal(inf$estimate, mean(dd, trim = 0.2), tolerance = 1e-12)
  }
})

## --- Games-Howell -------------------------------------------------------------

test_that("Games-Howell = PMCMRplus::gamesHowellTest y rstatix::games_howell_test", {
  skip_if_not_installed("PMCMRplus")
  skip_if_not_installed("rstatix")
  for (s in EXT_K) {
    d <- mk(s)
    f <- analyse_family(d, "y", "g", n_perm = 0)
    ph <- f$posthoc
    pm <- PMCMRplus::gamesHowellTest(y ~ g, data = d)$p.value
    rs <- as.data.frame(rstatix::games_howell_test(d, y ~ g, conf.level = 0.95))
    for (i in seq_len(nrow(ph))) {
      a <- ph$Group_1[i]; b <- ph$Group_2[i]
      expect_equal(ph$P_adjusted[i], pm[b, a], tolerance = 1e-6)
      r <- rs[rs$group1 == a & rs$group2 == b, ]
      expect_equal(ph$Estimate[i], r$estimate, tolerance = 1e-10)
      expect_equal(c(ph$CI_low[i], ph$CI_high[i]), c(r$conf.low, r$conf.high),
                   tolerance = 1e-8)
    }
  }
})

## --- effectsize y MBESS -------------------------------------------------------

test_that("IC no central de t = MBESS::conf.limits.nct", {
  skip_if_not_installed("MBESS")
  for (tt in c(-6, -2.3, 0.4, 1.5, 3, 8)) for (df in c(3, 7.5, 20)) for (cf in c(0.9, 0.95, 0.99)) {
    m <- MBESS::conf.limits.nct(ncp = tt, df = df, conf.level = cf)
    expect_equal(ncp_t_ci(tt, df, cf), c(m$Lower.Limit, m$Upper.Limit), tolerance = 1e-5)
  }
})

test_that("IC no central de F = MBESS::conf.limits.ncf; ω² y η² parcial = MBESS::ci.pvaf", {
  skip_if_not_installed("MBESS")
  for (f in c(2.5, 5, 12)) for (df in list(c(2, 20), c(3, 11.4), c(1, 40))) {
    m <- MBESS::conf.limits.ncf(F.value = f, df.1 = df[1], df.2 = df[2], conf.level = 0.95)
    lo <- if (is.na(m$Lower.Limit)) 0 else m$Lower.Limit
    expect_equal(ncp_f_ci(f, df[1], df[2]), c(lo, m$Upper.Limit), tolerance = 1e-5)
    N <- round(df[1] + df[2] + 1)
    pv <- MBESS::ci.pvaf(F.value = f, df.1 = df[1], df.2 = df[2], N = N)
    expect_equal(omega2_ci(f, df[1], df[2], N)$ci,
                 c(pv$Lower.Limit.Proportion.of.Variance.Accounted.for,
                   pv$Upper.Limit.Proportion.of.Variance.Accounted.for), tolerance = 1e-5)
  }
  # η² parcial, con el N total del modelo (hasta 2.0.0, gl1 + gl2 + 1): en un
  # factor es lo mismo; con dos (2 x 3, n = 4: N = 24, gl del error 18), no.
  for (x in list(c(df2 = 20, N = 23), c(df2 = 18, N = 24))) {
    pv <- MBESS::ci.pvaf(F.value = 5, df.1 = 2, df.2 = x[["df2"]], N = x[["N"]])
    expect_equal(partial_eta2_ci(5, 2, x[["df2"]], x[["N"]])$ci,
                 c(pv$Lower.Limit.Proportion.of.Variance.Accounted.for,
                   pv$Upper.Limit.Proportion.of.Variance.Accounted.for), tolerance = 1e-5)
  }
})

test_that("g de Hedges y d_av = effectsize (estimación) y MBESS::ci.smd / effectsize (IC)", {
  skip_if_not_installed("effectsize")
  skip_if_not_installed("MBESS")
  for (s in EXT_SETS) {
    d <- mk(s); p <- split(d$y, d$g)
    h <- hedges_g_ci(p$a, p$b)
    expect_equal(h$estimate, effectsize::hedges_g(p$b, p$a)$Hedges_g, tolerance = 1e-8)
    cd <- effectsize::cohens_d(p$b, p$a, alternative = "two.sided")
    expect_equal(h$ci, c(cd$CI_low, cd$CI_high), tolerance = 1e-5)
    m <- MBESS::ci.smd(smd = cd$Cohens_d, n.1 = length(p$b), n.2 = length(p$a))
    expect_equal(h$ci, c(m$Lower.Conf.Limit.smd, m$Upper.Conf.Limit.smd), tolerance = 1e-5)
    da <- d_av_ci(p$a, p$b)
    cu <- effectsize::cohens_d(p$b, p$a, pooled_sd = FALSE, alternative = "two.sided")
    expect_equal(da$estimate / da$J, cu$Cohens_d, tolerance = 1e-10)
    expect_equal(da$ci, c(cu$CI_low, cu$CI_high), tolerance = 1e-5)
  }
})

test_that("tamaños del efecto de rangos = effectsize y rstatix", {
  skip_if_not_installed("effectsize")
  skip_if_not_installed("rstatix")
  for (s in EXT_SETS) {
    d <- mk(s); p <- split(d$y, d$g)
    expect_equal(prob_superiority(p$a, p$b)$r,
                 effectsize::rank_biserial(p$b, p$a)$r_rank_biserial, tolerance = 1e-10)
  }
  for (s in EXT_K) {
    d <- mk(s)
    expect_equal(epsilon2_rank(d$y, d$g, adjust = FALSE),
                 effectsize::rank_epsilon_squared(y ~ g, data = d)$rank_epsilon_squared,
                 tolerance = 1e-10)
    # el ε² corregido de Numora es el η²[H] de Tomczak y Tomczak (2014)
    expect_equal(epsilon2_rank(d$y, d$g),
                 max(0, rstatix::kruskal_effsize(d, y ~ g)$effsize), tolerance = 1e-10)
  }
})

## --- dos factores -------------------------------------------------------------

#' Diseños de dos factores: equilibrado y no, con una celda más variable.
ext_twoway <- function(seed, n = 4, sd = c(1, 2)) {
  set.seed(seed)
  A <- factor(rep(c("a1", "a2"), each = 3 * n)); B <- factor(rep(rep(c("b1", "b2", "b3"), each = n), 2))
  y <- stats::rnorm(length(A), as.integer(A) + 0.5 * as.integer(B), sd[as.integer(A)])
  data.frame(y, A, B)
}

test_that("Welch-James: su estadístico = WRS2::t2way(tr = 0); p cercana (otra aproximación)", {
  skip_if_not_installed("WRS2")
  for (sd_ in list(c(1, 1), c(1, 2))) for (seed in 41:43) {
    d <- ext_twoway(seed, sd = sd_)
    if (seed == 43) d <- d[-c(1, 14), ]
    tab <- two_way_anova(d, "y", "A", "B")$table
    expect_true(all(tab$Test_type == "welch_james"))
    w <- WRS2::t2way(y ~ A * B, data = d, tr = 0)
    r <- tab$Df; A_ <- r * (r + 2) / (3 * tab$Df_res)
    expect_equal(tab$F_value * (r + 2 * A_ - 6 * A_ / (r + 2)), c(w$Qa, w$Qb, w$Qab),
                 tolerance = 1e-6)
    # WRS2 da la p de la aproximación ji-cuadrado de Johansen, en pasos de 0,001
    expect_true(all(abs(tab$P_value - c(w$A.p.value, w$B.p.value, w$AB.p.value)) < 0.02))
  }
})

test_that("F clásica = car::Anova tipo III (= tipo II en diseño equilibrado); η² parcial = effectsize", {
  skip_if_not_installed("effectsize")
  d <- ext_twoway(44)
  tab <- two_way_anova(d, "y", "A", "B")$table
  fit <- stats::lm(y ~ A * B, data = d)
  a2 <- car::Anova(fit, type = 2)
  expect_equal(tab$F_classical, a2[c("A", "B", "A:B"), "F value"], tolerance = 1e-10)
  fit3 <- stats::lm(y ~ A * B, data = d, contrasts = list(A = "contr.sum", B = "contr.sum"))
  a3 <- car::Anova(fit3, type = 3)
  expect_equal(tab$F_classical, a3[c("A", "B", "A:B"), "F value"], tolerance = 1e-10)
  es <- effectsize::eta_squared(a2, partial = TRUE)
  expect_equal(tab$Partial_eta2, es$Eta2_partial, tolerance = 1e-10)
  # no equilibrado: tipo III con contrastes de suma cero (NA-16, cierre de 2.0.0)
  du <- d[-c(2, 3, 20), ]
  tu <- two_way_anova(du, "y", "A", "B")$table
  expect_equal(tu$F_classical,
               car::Anova(stats::lm(y ~ A * B, data = du,
                                    contrasts = list(A = "contr.sum", B = "contr.sum")),
                          type = 3)[c("A", "B", "A:B"), "F value"],
               tolerance = 1e-10)
})

test_that("efectos simples e interacción = emmeans sobre gls con una varianza por celda", {
  skip_if_not_installed("emmeans")
  for (seed in 45:46) {
    d <- ext_twoway(seed, sd = c(1, 2.5))
    ct <- two_way_anova(d, "y", "A", "B")$contrasts
    gm <- nlme::gls(y ~ A * B, data = d, method = "REML",
                    weights = nlme::varIdent(form = ~ 1 | A * B))
    em <- emmeans::emmeans(gm, ~ A * B, mode = "satterthwaite", data = d)
    sA <- as.data.frame(emmeans::contrast(em, "revpairwise", by = "B", adjust = "none"))
    sB <- as.data.frame(emmeans::contrast(em, "revpairwise", by = "A", adjust = "none"))
    it <- as.data.frame(emmeans::contrast(em, interaction = c("revpairwise", "revpairwise"),
                                          adjust = "none"))
    nu <- ct[ct$Family == "simple_A", ]
    expect_equal(nu$Estimate, sA$estimate, tolerance = 1e-8)
    expect_equal(nu$SE, sA$SE, tolerance = 1e-5)     # REML de gls: optimizador
    expect_equal(nu$df, sA$df, tolerance = 2e-2)     # Satterthwaite: emmeans, numérico
    expect_equal(nu$P_value, sA$p.value, tolerance = 2e-3)
    nb <- ct[ct$Family == "simple_B", ]
    ord <- order(nb$At)
    expect_equal(sort(nb$Estimate), sort(sB$estimate), tolerance = 1e-8)
    expect_equal(sort(nb$SE), sort(sB$SE), tolerance = 1e-5)
    ni <- ct[ct$Family == "interaction", ]
    expect_equal(sort(abs(ni$Estimate)), sort(abs(it$estimate)), tolerance = 1e-8)
    expect_equal(sort(ni$SE), sort(it$SE), tolerance = 1e-5)
  }
})

## --- bloque, dosis, pareado y curvas --------------------------------------------

test_that("bloque (HC2, NA-8) = emmeans con car::hccm(type = 'hc2'); gl de Bell-McCaffrey", {
  skip_if_not_installed("emmeans")
  set.seed(51)
  d <- data.frame(trt = factor(rep(c("T1", "T2", "T3"), each = 6)),
                  blk = factor(rep(rep(c("B1", "B2", "B3"), each = 2), 3)))
  d$y <- stats::rnorm(18, c(0, 1, 1.5)[as.integer(d$trt)] + c(0, 2, -1)[as.integer(d$blk)],
                      c(1, 1, 3)[as.integer(d$trt)])
  ct <- block_analysis(d, "y", "trt", "blk")$contrasts
  m <- stats::lm(y ~ trt + blk, d)
  em <- as.data.frame(emmeans::contrast(
    emmeans::emmeans(m, ~ trt, vcov. = car::hccm(m, type = "hc2")), "revpairwise", adjust = "none"))
  expect_equal(ct$Estimate, em$estimate, tolerance = 1e-10)
  expect_equal(ct$SE, em$SE, tolerance = 1e-10)
  # los gl de Bell-McCaffrey, por debajo de los residuales, y el p con ellos
  expect_true(all(ct$df > 1 & ct$df < stats::df.residual(m)))
  expect_equal(ct$P_value, 2 * stats::pt(-abs(em$estimate / em$SE), ct$df), tolerance = 1e-10)
})

test_that("pendiente de Welch de la dosis = contraste de emmeans sobre gls (varianza por dosis)", {
  skip_if_not_installed("emmeans")
  for (seed in 52:53) {
    set.seed(seed)
    dd <- data.frame(dose = rep(c(0, 1, 2, 4), each = 4))
    dd$y <- stats::rnorm(16, 1 + 0.4 * dd$dose, c(0.5, 1, 1.5, 2)[match(dd$dose, c(0, 1, 2, 4))])
    dd$g <- as.character(dd$dose)
    sl <- dose_analysis(dd, "y", "g")$slopes
    gm <- nlme::gls(y ~ factor(dose), dd, weights = nlme::varIdent(form = ~ 1 | factor(dose)))
    xx <- c(0, 1, 2, 4); cv <- (xx - mean(xx)) / sum((xx - mean(xx))^2)
    em <- as.data.frame(emmeans::contrast(emmeans::emmeans(gm, ~ dose, mode = "satterthwaite",
                                                           data = dd),
                                          list(slope = cv)))
    expect_equal(sl$Estimate, em$estimate, tolerance = 1e-8)
    expect_equal(sl$SE, em$SE, tolerance = 1e-5)
    expect_equal(sl$df, em$df, tolerance = 5e-3)
  }
})

test_that("pareado (medidas repetidas) = emmeans sobre lm(y ~ condición + unidad) y lme", {
  skip_if_not_installed("emmeans")
  set.seed(54)
  pd <- data.frame(u = rep(paste0("u", 1:8), 2), c = rep(c("antes", "despues"), each = 8))
  pd$y <- rep(stats::rnorm(8, 10, 3), 2) + ifelse(pd$c == "despues", 0.8, 0) + stats::rnorm(16)
  ct <- paired_analysis(pd, "y", "c", "u", reference = "antes")$contrasts
  e1 <- as.data.frame(emmeans::contrast(emmeans::emmeans(stats::lm(y ~ c + u, pd), ~ c),
                                        "revpairwise"))
  expect_equal(ct$Estimate, e1$estimate, tolerance = 1e-10)
  expect_equal(ct$SE, e1$SE, tolerance = 1e-10)
  expect_equal(ct$df, e1$df)
  expect_equal(ct$P_value, e1$p.value, tolerance = 1e-10)
  f <- nlme::lme(y ~ c, random = ~ 1 | u, data = pd)
  e2 <- as.data.frame(emmeans::contrast(emmeans::emmeans(f, ~ c), "revpairwise"))
  expect_equal(ct$Estimate, e2$estimate, tolerance = 1e-8)
  expect_equal(ct$SE, e2$SE, tolerance = 1e-5)
  expect_equal(ct$P_value, e2$p.value, tolerance = 1e-5)
})

test_that("curvas (modelo mixto) = emmeans y emtrends sobre el mismo modelo de nlme", {
  skip_if_not_installed("emmeans")
  set.seed(55)
  days <- c(0, 2, 4, 7, 10, 14)
  cd <- do.call(rbind, lapply(c("A", "B", "C"), function(gr) do.call(rbind, lapply(1:4, function(i) {
    y <- stats::rnorm(1, 10, 1) + stats::rnorm(1, c(A = 1, B = 1.2, C = 0.8)[[gr]], 0.2) * days +
      stats::rnorm(6, 0, 0.7)
    data.frame(reactor = paste0(gr, i), cond = gr, dia = days, y = y)
  }))))
  cx <- curves_analysis(cd, "y", "cond", "reactor", list(t = cd$dia, col = "dia", kind = "number"))
  skip_if_not_installed("nlme")
  expect_identical(cx$fits$Method, "lme_car1")
  d <- curves_long(cd, "y", "cond", "reactor", cd$dia, c("A", "B", "C"))
  d$tc <- d$t - mean(d$t)
  f <- nlme::lme(y ~ g * tc, random = ~ tc | u, data = d, method = "REML",
                 correlation = nlme::corCAR1(form = ~ t | u),
                 control = nlme::lmeControl(msMaxIter = 200, opt = "optim"))
  lev <- as.data.frame(emmeans::contrast(emmeans::emmeans(f, ~ g, at = list(tc = 0)),
                                         "revpairwise", adjust = "none"))
  trd <- as.data.frame(emmeans::contrast(emmeans::emtrends(f, ~ g, var = "tc"),
                                         "revpairwise", adjust = "none"))
  ct <- cx$contrasts
  for (q in list(list("level", lev), list("trend", trd))) {
    nu <- ct[ct$Question == q[[1]], ]
    ref <- q[[2]][match(sub(" − ", " - ", nu$Contrast), q[[2]]$contrast), ]
    expect_equal(nu$Estimate, ref$estimate, tolerance = 1e-4)
    expect_equal(nu$SE, ref$SE, tolerance = 1e-3)
  }
})

## --- censurados ---------------------------------------------------------------

test_that("censurados como empate bajo el LD: p = wilcox.test exacta y kruskal.test con el mismo empate", {
  set.seed(61)
  y <- c(stats::rlnorm(8), stats::rlnorm(8, 1), stats::rlnorm(8, 0.5)); g <- rep(c("c", "t1", "t2"), each = 8)
  ld <- 0.8
  txt <- ifelse(y < ld, "<0.8", format(round(y, 3)))
  v <- list(responses = "y", group = "g", factor2 = NULL, id_col = NULL, order_col = NULL,
            unit_class = NULL, censored_na = character(0), censored_rank = "y")
  sub <- ifelse(y < ld, 0, round(y, 3))
  two <- g != "t2"
  st <- run_analysis(data.frame(g = g[two], y = txt[two], stringsAsFactors = FALSE), v,
                     analysis_options(estimand = "rank", validation = character(0)))
  w <- stats::wilcox.test(sub[g == "t1"], sub[g == "c"], exact = TRUE)
  expect_equal(st$oneway$global$P_value, w$p.value, tolerance = 1e-10)
  st3 <- run_analysis(data.frame(g = g, y = txt, stringsAsFactors = FALSE), v,
                      analysis_options(estimand = "rank", validation = character(0)))
  kw <- stats::kruskal.test(sub, factor(g))
  expect_equal(st3$oneway$global$Statistic, unname(kw$statistic), tolerance = 1e-10)
  expect_equal(st3$oneway$global$P_value, kw$p.value, tolerance = 1e-10)
})

test_that("censurados: misma dirección que la prueba de Peto-Prentice (survival, como NADA::cendiff)", {
  set.seed(62)
  y <- c(stats::rlnorm(10), stats::rlnorm(10, 1.2)); g <- rep(c("c", "t"), each = 10)
  ld <- 0.8; cens <- y < ld; obs <- ifelse(cens, ld, y)
  txt <- ifelse(cens, "<0.8", format(round(y, 3)))
  v <- list(responses = "y", group = "g", factor2 = NULL, id_col = NULL, order_col = NULL,
            unit_class = NULL, censored_na = character(0), censored_rank = "y")
  st <- run_analysis(data.frame(g = g, y = txt, stringsAsFactors = FALSE), v,
                     analysis_options(estimand = "rank", validation = character(0)))
  # NADA::cendiff = survdiff(rho = 1) sobre los valores volteados (censura por la izquierda)
  sd_ <- survival::survdiff(survival::Surv(max(obs) + 1 - obs, !cens) ~ g, rho = 1)
  p_pp <- stats::pchisq(sd_$chisq, 1, lower.tail = FALSE)
  # pruebas distintas (Mann-Whitney con empates frente a Peto-Prentice): mismo
  # sentido y p del mismo orden
  expect_true(st$oneway$global$P_value < 0.05 && p_pp < 0.05)
  expect_true(abs(log10(st$oneway$global$P_value) - log10(p_pp)) < 1)
})

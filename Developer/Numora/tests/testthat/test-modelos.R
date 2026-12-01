## ---------------------------------------------------------------------------
## test-modelos.R -- the models revised for Numora 2.0.0 after the audit of
## 04-10-2026: robust
## inference for linear models (stats_lm_robust.R), the ANCOVA with robust
## tests, type III hypotheses in the two- and three-factor fallbacks, the
## pseudo-ranks of the ATS, the blocks with HC2 and Bell-McCaffrey (NA-8), the
## exact conditional signed-rank test (NA-12) and the reactor with a high
## autocorrelation (NB-10). The simulations behind each choice are in
## Developer/Numora/tests/simulation/{ancova-hetero,na8,na12,na15,nb10}/.
##
## Al final, la tanda 2b (N19): ANCOVA, regresión múltiple y tres factores,
## comprobados con car::Anova, emmeans y lm().
## ---------------------------------------------------------------------------

## --- stats_lm_robust.R ------------------------------------------------------------------

test_that("HC2 and Bell-McCaffrey: the covariance by hand and the df of two groups", {
  set.seed(11)
  g <- factor(rep(c("a", "b", "c"), c(4, 7, 9)))
  y <- stats::rnorm(20, 0, c(a = 3, b = 1, c = 1)[as.character(g)])
  X <- stats::model.matrix(~ g)
  p <- lmr_fit(X, y)
  h <- stats::hatvalues(stats::lm(y ~ g)); e <- stats::residuals(stats::lm(y ~ g))
  XtXi <- solve(crossprod(X))
  V2 <- XtXi %*% t(X) %*% diag(e^2 / (1 - h)) %*% X %*% XtXi
  expect_equal(unname(lmr_vcov(p, "HC2")), unname(V2), tolerance = 1e-10)
  V3 <- XtXi %*% t(X) %*% diag(e^2 / (1 - h)^2) %*% X %*% XtXi
  expect_equal(unname(lmr_vcov(p, "HC3")), unname(V3), tolerance = 1e-10)
  # one-way: the HC2 variance of a difference of means is s_a^2/n_a + s_b^2/n_b,
  # and its Bell-McCaffrey df the Welch-Satterthwaite df with equal variances
  r <- lmr_contrasts_bm(p, matrix(c(0, 1, 0), 1, dimnames = list(NULL, colnames(X))))
  ya <- y[g == "a"]; yb <- y[g == "b"]
  expect_equal(r$SE, sqrt(stats::var(ya) / 4 + stats::var(yb) / 7), tolerance = 1e-10)
  expect_equal(r$Estimate, mean(yb) - mean(ya), tolerance = 1e-10)
  ws <- (1 / 4 + 1 / 7)^2 / (1 / (4^2 * 3) + 1 / (7^2 * 6))
  expect_equal(r$df, ws, tolerance = 1e-10)
  # with leverage 1 (a group of one) there is no robust fit
  expect_null(lmr_fit(stats::model.matrix(~ factor(c("a", "b", "b"))), c(1, 2, 3)))
})

test_that("the HTZ test: with one row it is the Bell-McCaffrey t, and it ignores the basis", {
  set.seed(12)
  g <- factor(rep(c("a", "b", "c"), c(5, 6, 9))); x <- stats::runif(20)
  y <- x + stats::rnorm(20, 0, c(a = 2, b = 1, c = 1)[as.character(g)])
  X <- stats::model.matrix(~ g + x, contrasts.arg = list(g = "contr.sum"))
  p <- lmr_fit(X, y)
  L1 <- matrix(c(0, 0, 0, 1), 1, dimnames = list(NULL, colnames(X)))
  ht <- lmr_htz_test(p, L1); bm <- lmr_contrasts_bm(p, L1)
  expect_equal(ht$stat, bm$t^2, tolerance = 1e-10)
  expect_equal(ht$df2, bm$df, tolerance = 1e-8)
  expect_equal(ht$p, bm$P_value, tolerance = 1e-8)
  # the test of the group: the same with any basis of the hypothesis
  L <- rbind(c(0, 1, 0, 0), c(0, 0, 1, 0)); colnames(L) <- colnames(X)
  a1 <- lmr_htz_test(p, L); a2 <- lmr_htz_test(p, rbind(L[1, ] + L[2, ], L[1, ] - 2 * L[2, ]))
  expect_equal(a1$stat, a2$stat, tolerance = 1e-8)
  expect_equal(a1$df2, a2$df2, tolerance = 1e-8)
  expect_identical(a1$df1, 2L)
})

test_that("the wild bootstrap: reproducible, and its p a share of its samples", {
  set.seed(13)
  g <- factor(rep(c("a", "b"), each = 8)); x <- stats::runif(16)
  y <- x + stats::rnorm(16)
  X <- stats::model.matrix(~ g + g:x); p <- lmr_fit(X, y)
  L <- matrix(0, 1, ncol(X), dimnames = list(NULL, colnames(X)))
  L[1, "gb:x"] <- 1; L[1, "ga:x"] <- -1
  w1 <- lmr_wild_wald(p, L, B = 199L, seed = 1L)
  w2 <- lmr_wild_wald(p, L, B = 199L, seed = 1L)
  expect_identical(w1, w2)
  expect_equal(w1$p * 200, round(w1$p * 200))
  expect_true(w1$p > 0 && w1$p <= 1)
  # the random state of the session is left alone
  set.seed(5); u1 <- stats::runif(1)
  set.seed(5); invisible(lmr_wild_wald(p, L, B = 99L)); u2 <- stats::runif(1)
  expect_identical(u1, u2)
})

## --- ANCOVA ------------------------------------------------------------------------------

anc_sim <- function(seed = 1, n = c(4, 6, 10), sd = c(3, 1, 1)) {
  set.seed(seed)
  g <- rep(c("A", "B", "C"), n)
  x <- stats::runif(sum(n), 1, 5)
  data.frame(g = g, x = x, y = 1 + 0.5 * x + stats::rnorm(sum(n), 0, rep(sd, n)),
             stringsAsFactors = FALSE)
}

test_that("ANCOVA: the HTZ test of each term, robust pairs and the adapted warning", {
  d <- anc_sim()
  a <- ancova_analysis(d, "y", "g", "x")
  expect_identical(a$terms$Test_type, c("htz", "htz"))
  expect_true(isTRUE(a$model$Robust))
  # the test of the group by hand: HC2 and HTZ on the sum-to-zero model
  X <- stats::model.matrix(~ g + x, d, contrasts.arg = list(g = "contr.sum"))
  p <- lmr_fit(X, d$y)
  L <- rbind(c(0, 1, 0, 0), c(0, 0, 1, 0)); colnames(L) <- colnames(X)
  ht <- lmr_htz_test(p, L)
  expect_equal(a$terms$P_value[1], ht$p, tolerance = 1e-10)
  expect_equal(a$terms$Df_res[1], ht$df2, tolerance = 1e-10)
  # every pair: HC2 + Bell-McCaffrey, the estimate of the common-slope model
  fit <- stats::lm(y ~ g + x, d)
  ct <- a$contrasts
  expect_equal(ct$Estimate[ct$Contrast == "B − A"], unname(stats::coef(fit)["gB"]), tolerance = 1e-10)
  expect_identical(unique(ct$Test_type), "hc2_bm")
  expect_true(all(ct$df < fit$df.residual))
  # the slopes test by wild bootstrap, with the classical F beside it
  expect_identical(a$parallel$Test_type, "wild_bootstrap")
  expect_equal(a$parallel$B, ANCOVA_WB_B)
  expect_true(is.finite(a$parallel$P_classical))
  # the same data, the same p
  expect_identical(ancova_analysis(d, "y", "g", "x")$parallel$P_value, a$parallel$P_value)
  # unequal variances: information, not a warning, with the robust tests
  k <- keys_in(t2b_issues(a))
  expect_true("t2b_anc_hetero_robust" %in% k)
  expect_false("t2b_anc_hetero" %in% k)
  m <- t2b_methods_paragraph(list(t2b = a, options = list(alpha = 0.05)), "en")
  expect_match(m, "Pustejovsky and Tipton (2018", fixed = TRUE)
  expect_match(m, "Bell-McCaffrey", fixed = TRUE)
  expect_no_match(m, "type II ", fixed = TRUE)
})

test_that("ANCOVA with two factors: type III on sum-to-zero contrasts (NA-16)", {
  set.seed(4)
  d <- data.frame(g = rep(c("a", "b", "c"), each = 8), h = rep(c("u", "v"), 12),
                  x = stats::runif(24), stringsAsFactors = FALSE)
  d$y <- d$x + stats::rnorm(24) + (d$g == "b")
  d <- d[-c(1, 2, 5), ]
  a <- ancova_analysis(d, "y", "g", "x", factor2 = "h")
  av <- car::Anova(stats::lm(y ~ g * h + x, d, contrasts = list(g = "contr.sum", h = "contr.sum")),
                   type = "III")
  i <- match(c("main1", "main2", "cov1", "interaction"), a$terms$Term_key)
  expect_equal(a$terms$F_classical[i], unname(av[c("g", "h", "x", "g:h"), "F value"]))
  expect_equal(a$terms$P_classical[i], unname(av[c("g", "h", "x", "g:h"), "Pr(>F)"]))
  # the adjusted means are the unweighted ones: emmeans with the HC2 covariance
  if (requireNamespace("emmeans", quietly = TRUE)) {
    fit <- stats::lm(y ~ g * h + x, d)
    em <- as.data.frame(emmeans::emmeans(fit, "g"))
    expect_equal(a$means$Adj_mean, em$emmean, tolerance = 1e-10)
  }
})

## --- two and three factors ------------------------------------------------------------------

test_that("the classical fallback of two factors is type III, and the interaction note reads P_adj", {
  set.seed(21)
  d <- data.frame(A = rep(c("a1", "a2"), each = 6), B = rep(c("b1", "b2", "b3"), 4))
  d$y1 <- stats::rnorm(12) + 3 * (d$A == "a2" & d$B == "b1")
  d$y2 <- stats::rnorm(12); d$y3 <- stats::rnorm(12)
  d <- d[-c(7), ]                                # a2b1 keeps one unit: classical F
  tw <- two_way_anova(d, c("y1", "y2", "y3"), "A", "B")
  t1 <- tw$table[tw$table$Parameter == "y1", ]
  expect_identical(unique(t1$Test_type), "classical")
  av <- car::Anova(stats::lm(y1 ~ A * B, d, contrasts = list(A = "contr.sum", B = "contr.sum")),
                   type = "III")
  expect_equal(t1$F_value[t1$Term_key == "main1"], av["A", "F value"], tolerance = 1e-10)
  expect_equal(t1$P_value[t1$Term_key == "interaction"], av["A:B", "Pr(>F)"], tolerance = 1e-10)
  # the note of the interaction: one for every adjusted p below alpha, with that p
  int <- tw$table[tw$table$Term_key == "interaction", ]
  notes <- Filter(function(n) identical(n$key, "note_twoway_interaction_adj"), tw$notes)
  expect_identical(length(notes), sum(int$P_adj < 0.05))
  expect_false(any(vapply(tw$notes, function(n) identical(n$key, "note_twoway_interaction"), TRUE)))
  expect_true(nzchar(tr("note_twoway_interaction_adj", "en", p = 0.01)))
})

test_that("three factors with a cell of one unit: the classical F is type III", {
  set.seed(22)
  d <- expand.grid(rep = 1:2, A = c("a1", "a2"), B = c("b1", "b2"), C = c("c1", "c2"))
  d$y <- stats::rnorm(nrow(d))
  d <- d[-1, ]
  t3 <- threeway_anova(d, "y", c("A", "B", "C"))
  tb <- t3$table
  expect_identical(unique(tb$Test_type), "classical")
  fit <- stats::lm(y ~ A * B * C, d, contrasts = list(A = "contr.sum", B = "contr.sum", C = "contr.sum"))
  av <- car::Anova(fit, type = "III")
  for (k in c("A", "B:C", "A:B:C")) {
    expect_equal(tb$P_value[tb$Term_key == k], av[k, "Pr(>F)"], tolerance = 1e-10)
  }
})

## --- ATS with pseudo-ranks ---------------------------------------------------------------

test_that("ATS: pseudo-ranks are the ranks when the cells are equal, and do not follow the cell sizes", {
  set.seed(31)
  g <- expand.grid(rep = 1:6, A = c("a1", "a2"), B = c("b1", "b2"))
  g$y <- stats::rnorm(nrow(g))
  rd <- rank2_data(g, "y", "A", "B")
  ce <- attr(ats_anova(rd), "cells")
  R <- rank(rd$y); cell <- interaction(rd$A, rd$B, lex.order = TRUE)
  expect_equal(ce$Rel_effect, as.numeric((tapply(R, cell, mean) - 0.5) / nrow(rd)), tolerance = 1e-12)
  # every unit of one cell twice: the unweighted relative effects stay
  dup <- rbind(rd, rd[cell == levels(cell)[4], ])
  ce2 <- attr(ats_anova(dup), "cells")
  expect_equal(ce2$Rel_effect, ce$Rel_effect, tolerance = 1e-12)
  # the ranks among all N do move
  Rd <- rank(dup$y); celld <- interaction(dup$A, dup$B, lex.order = TRUE)
  expect_false(isTRUE(all.equal(as.numeric((tapply(Rd, celld, mean) - 0.5) / nrow(dup)),
                                ce$Rel_effect)))
  at <- ats_anova(rd)
  expect_identical(at$Effect, c("A", "B", "AB"))
  expect_true(all(at$P_value > 0 & at$P_value <= 1))
})

test_that("ATS with separated cells: no variance means p = 1 with no effect, else the ranks", {
  cell_d <- function(v) data.frame(y = v, A = factor(rep(c("a1", "a1", "a2", "a2"), each = 4)),
                                   B = factor(rep(c("b1", "b2", "b1", "b2"), each = 4)))
  # cells a1b1 and a2b2 above a1b2 and a2b1: the interaction has no variance
  d <- cell_d(c(0.30, 1.99, 0.48, 0.55, -0.23, -2.06, -1.15, -0.18,
                -1.10, -1.57, -0.05, -0.60, 2.42, 0.11, 0.45, 0.49))
  at <- ats_anova(d)
  expect_identical(attr(at, "rank_fallback"), "AB")
  rk <- ats_anova_ranks(d)
  expect_equal(at$P_value[3], rk$P_value[3], tolerance = 1e-12)
  expect_true(all(is.finite(at$P_value)))
  # a2b1 far below and a2b2 far above a1: A has no unweighted effect and no variance
  d2 <- cell_d(c(c(-0.5, 0.1, 0.4, -0.2), c(0.3, -0.4, 0.2, 0.0), -10 + (1:4) / 10, 10 + (1:4) / 10))
  a2 <- ats_anova(d2)
  expect_identical(a2$P_value[a2$Effect == "A"], 1)
  expect_false("A" %in% attr(a2, "rank_fallback"))
})

## --- paired ranks with ties (NA-12) --------------------------------------------------

test_that("signed ranks: exact as wilcox.test without ties, exact conditional with them", {
  d0 <- c(1.2, -0.4, 2.3, 0.8, 1.9, -1.1, 0.5, 2.8, 1.4)
  inf <- paired_inference(d0, "rank", 0.95)
  w <- stats::wilcox.test(d0, conf.int = TRUE, exact = TRUE)
  expect_equal(inf$p, w$p.value, tolerance = 1e-10)
  expect_equal(inf$ci, as.numeric(w$conf.int), tolerance = 1e-10)
  expect_identical(inf$dist, "exact")
  # with ties and a zero: the p of every sign pattern of the mid-ranks
  d <- c(1, 1, 2, 2, 2, 3, -1, 4, 0, 5)
  inf <- paired_inference(d, "rank", 0.95)
  expect_identical(inf$dist, "exact_cond")
  z <- d[d != 0]; r <- rank(abs(z)); w0 <- sum(r[z > 0])
  s <- as.matrix(expand.grid(rep(list(c(0, 1)), length(z))))
  W <- drop(s %*% r)
  p_bf <- min(1, 2 * min(mean(W <= w0 + 1e-9), mean(W >= w0 - 1e-9)))
  expect_equal(inf$p, p_bf, tolerance = 1e-12)
  # the interval: the closure of the shifts not rejected, with the level it
  # really has (at least the nominal one: the size of the test is at most alpha)
  expect_equal(inf$ci, c(0.5, 3))
  expect_true(inf$conf >= 0.95 - 1e-12 && inf$conf < 1)
  for (th in c(0.75, 1.75, 2.9)) expect_gt(signrank_cond_test(d, th)$p, 0.05)
  for (th in c(0.25, 3.25)) expect_lt(signrank_cond_test(d, th)$p, 0.05)
})

test_that("paired ranks with ties: the table carries the distribution and the methods say it", {
  dp <- data.frame(id = rep(1:10, 2), c = rep(c("A", "B"), each = 10),
                   y = c(rep(10, 10), 10 + c(1, 1, 2, 2, 2, 3, -1, 4, 0, 5)))
  px <- paired_analysis(dp, "y", "c", "id", estimand = "rank")
  ct <- px$contrasts
  expect_identical(ct$Rank_dist, "exact_cond")
  expect_identical(ct$Method, "wilcoxon")
  expect_true(ct$Conf_level >= 0.95 - 1e-12 && ct$Conf_level < 1)
  st <- list(paired = px, options = list(alpha = 0.05))
  m <- paired_methods_paragraph(st, "es")
  expect_match(m, "distribución exacta condicionada", fixed = TRUE)
})

## --- reactor with a high autocorrelation (NB-10) ---------------------------------------

test_that("the reactor keeps the 75 % profile with a high correlation, and the table says it", {
  expect_identical(REACTOR_PHI_LEVEL, 0.75)
  set.seed(41)
  tt <- c(seq(0, 45, 3), seq(55, 100, 3))
  e <- numeric(length(tt)); e[1] <- stats::rnorm(1)
  for (i in 2:length(tt)) {
    a <- 0.9^((tt[i] - tt[i - 1]) / 3)
    e[i] <- a * e[i - 1] + sqrt(1 - a^2) * stats::rnorm(1)
  }
  d <- data.frame(y = e, etapa = rep(c("E1", "E2"), c(16, 16)), dia = tt)
  tm <- list(t = d$dia, col = "dia", kind = "days")
  rx <- reactor_analysis(d, "y", "etapa", tm)
  m <- rx$model
  expect_true(is.finite(m$Rho[1]))
  expect_identical(m$Phi_level[1], 0.75)
  # a wider profile (the simulations) fixes a higher correlation
  r90 <- reactor_analysis(d, "y", "etapa", tm, phi_level = 0.90)
  expect_identical(r90$model$Phi_level[1], 0.90)
  if (identical(m$Status[1], "ok") && identical(r90$model$Status[1], "ok")) {
    expect_true(r90$model$Rho_used[1] >= m$Rho_used[1] - 1e-8)
  }
})

## --- ANCOVA, regresión múltiple y tres factores (tanda 2b, N19) ----------------------
## stats_ancova.R, stats_regression.R y stats_multifactor.R, con su sitio en los
## pasos 2 a 6 (stats_tanda2b.R, ui_tanda2b.R, i18n_tanda2b.R). Los números se
## comprueban con car::Anova, emmeans y lm().

t2b_example <- function() {
  utils::read.csv(file.path(examples_dir(numora_root()), "bmp_inoculo_covariable.csv"),
                  check.names = FALSE, stringsAsFactors = FALSE)
}
T2B_Y <- "BMP (NmL CH4/g SV)"
T2B_X <- "inoculo (g SV)"

t2b_sim <- function(seed = 1, n = 6, slopes = c(3, 3, 3)) {
  set.seed(seed)
  d <- data.frame(g = rep(c("C", "T1", "T2"), each = n),
                  f2 = rep(c("a", "b"), length.out = 3 * n),
                  x = stats::runif(3 * n, 1, 3), stringsAsFactors = FALSE)
  b <- slopes[match(d$g, c("C", "T1", "T2"))]
  d$y <- 2 + b * d$x + (d$g == "T1") * 1 + stats::rnorm(3 * n, 0, 0.5)
  d$y2 <- d$y + stats::rnorm(3 * n)
  d
}

## --- ANCOVA --------------------------------------------------------------------------

test_that("ANCOVA: type III terms of car::Anova and adjusted means of emmeans", {
  skip_if_not_installed("emmeans")
  d <- t2b_sim()
  a <- ancova_analysis(d, "y", "g", "x")
  fit <- stats::lm(y ~ g + x, d)
  # the classical F beside the robust test: type III with contr.sum (with one
  # factor, the type II F too)
  av <- car::Anova(stats::lm(y ~ g + x, d, contrasts = list(g = "contr.sum")), type = "III")
  expect_equal(a$terms$F_classical, unname(av[c("g", "x"), "F value"]))
  expect_equal(a$terms$P_classical, unname(av[c("g", "x"), "Pr(>F)"]))
  expect_equal(a$terms$F_classical, unname(car::Anova(fit, type = "II")[c("g", "x"), "F value"]))
  expect_identical(unique(a$terms$Test_type), "htz")
  expect_identical(a$terms$Term, c("g", "x"))
  # the adjusted means of emmeans, with the HC2 covariance written out by hand
  X <- stats::model.matrix(fit); h <- stats::hatvalues(fit); u <- stats::residuals(fit)
  XtXi <- solve(crossprod(X))
  V2 <- XtXi %*% crossprod(X * (u / sqrt(1 - h))) %*% XtXi
  em <- as.data.frame(emmeans::emmeans(fit, "g", vcov. = V2))
  expect_equal(a$means$Adj_mean, em$emmean, tolerance = 1e-10)
  expect_equal(a$means$SE, em$SE, tolerance = 1e-10)
  # every pair, estimate and HC2 SE of emmeans; Bell-McCaffrey df, then Holm
  pr <- as.data.frame(emmeans::contrast(emmeans::emmeans(fit, "g", vcov. = V2), "revpairwise",
                                        adjust = "none"))
  ct <- a$contrasts
  expect_equal(sort(abs(ct$Estimate)), sort(abs(pr$estimate)), tolerance = 1e-10)
  expect_equal(sort(ct$SE), sort(pr$SE), tolerance = 1e-10)
  expect_true(all(ct$df > 0 & ct$df <= fit$df.residual))
  expect_equal(ct$P_value, 2 * stats::pt(-abs(ct$Estimate / ct$SE), ct$df))
  expect_equal(ct$P_adj, stats::p.adjust(ct$P_value, "holm"))
  expect_equal(unique(ct$Conf_level), 1 - 0.05 / 3)
  # the common slope is the coefficient of lm()
  expect_equal(a$slopes$Slope, unname(stats::coef(fit)["x"]))
})

test_that("ANCOVA with two factors: the means of emmeans averaged over the second", {
  skip_if_not_installed("emmeans")
  d <- t2b_sim(seed = 3, n = 8)
  a <- ancova_analysis(d, "y", "g", "x", factor2 = "f2")
  fit <- stats::lm(y ~ g * f2 + x, d)
  em <- as.data.frame(emmeans::emmeans(fit, "g"))
  expect_equal(a$means$Adj_mean, em$emmean, tolerance = 1e-10)
  av <- car::Anova(stats::lm(y ~ g * f2 + x, d, contrasts = list(g = "contr.sum", f2 = "contr.sum")),
                   type = "III")
  expect_equal(a$terms$F_classical, unname(av[c("g", "f2", "x", "g:f2"), "F value"])[
    match(a$terms$Term_key, c("main1", "main2", "cov1", "interaction"))])
  expect_setequal(a$terms$Term_key, c("main1", "main2", "interaction", "cov1"))
})

test_that("ANCOVA against a control: k - 1 contrasts, the control first", {
  d <- t2b_sim()
  a <- ancova_analysis(d, c("y", "y2"), "g", "x", comparisons = "control", reference = "T2")
  ct <- a$contrasts[a$contrasts$Parameter == "y", ]
  expect_identical(nrow(ct), 2L)
  expect_true(all(ct$Group_a == "T2"))
  # the two responses form one family of primaries
  expect_identical(unique(a$contrasts$m), 4L)
})

test_that("non-parallel slopes: the test, the comparisons at values and Johnson-Neyman", {
  d <- t2b_sim(seed = 5, n = 10, slopes = c(1, 3, 5))
  a <- ancova_analysis(d, "y", "g", "x", at = c(1.5, 2.5))
  sep <- stats::lm(y ~ g + g:x, d)
  common <- stats::lm(y ~ g + x, d)
  an <- stats::anova(common, sep)
  expect_equal(a$parallel$P_classical, an[["Pr(>F)"]][2])
  # the wild bootstrap test: the smallest p its 1999 samples can give
  expect_identical(a$parallel$Test_type, "wild_bootstrap")
  expect_equal(a$parallel$P_value, 1 / 2000)
  expect_true("t2b_anc_nonparallel" %in% keys_in(t2b_issues(a)))
  # the difference T1 - C at x = 2.5 is that of the separate lines
  cf <- stats::coef(sep)
  at <- a$at[a$at$At == 2.5 & a$at$Contrast == paste("T1", "−", "C"), ]
  expect_equal(at$Estimate, unname(cf["gT1"] + 2.5 * (cf["gT1:x"] - cf["gC:x"])),
               tolerance = 1e-10)
  expect_equal(nrow(a$at), 6L)
  expect_equal(a$at$P_adj, stats::p.adjust(a$at$P_value, "holm"))
  # at a limit of the Johnson-Neyman region, |t| equals the critical value
  jn <- a$jn[a$jn$Contrast == paste("T2", "−", "C"), ]
  expect_true(nzchar(jn$Region))
  lim <- as.numeric(strsplit(strsplit(jn$Region, ";")[[1]][1], "|", fixed = TRUE)[[1]])
  edge <- lim[is.finite(lim) & lim > min(d$x) + 1e-6 & lim < max(d$x) - 1e-6]
  if (length(edge)) {
    sep2 <- stats::lm(y ~ g + g:x, d)  # T2 - C at x = edge
    nm <- names(stats::coef(sep2))
    L <- stats::setNames(rep(0, length(nm)), nm)
    L["gT2"] <- 1; L["gT2:x"] <- edge[1]; L["gC:x"] <- -edge[1]
    est <- sum(L * stats::coef(sep2)); se <- sqrt(drop(t(L) %*% stats::vcov(sep2) %*% L))
    expect_equal(abs(est / se), stats::qt(1 - 0.05 / (2 * 3), sep2$df.residual), tolerance = 1e-3)
  }
})

test_that("the ANCOVA checks: covariate, group sizes, design", {
  d <- t2b_sim()
  v <- list(responses = "y", group = "g", covariates = "x", lm_kind = "ancova")
  expect_identical(validate_t2b(d, v), list())
  expect_identical(keys_in(validate_t2b(d, modifyList(v, list(covariates = "y")))),
                   "val_t2b_cov_is_used")
  expect_identical(keys_in(validate_t2b(transform(d, x = 1), v)), "val_t2b_cov_constant")
  small <- d[!(d$g == "T2" & seq_len(nrow(d)) %% 6 != 0), ]
  expect_identical(keys_in(validate_t2b(small, v)), "val_anc_group_small")
  expect_identical(keys_in(validate_t2b(d, modifyList(v, list(factor2 = "f2", factor3 = "g")))),
                   "val_t2b_cov_and_f3")
  expect_identical(keys_in(validate_t2b(d, v, action = "paired")), "val_t2b_design")
  expect_identical(keys_in(validate_t2b(d, modifyList(v, list(block = "f2")))),
                   "val_t2b_with_block")
  expect_identical(t2b_parse_at("10; 12,5 15"), c(10, 12.5, 15))
  expect_identical(t2b_parse_at(""), numeric(0))
})

## --- multiple regression ---------------------------------------------------------------

test_that("regression: coefficients of lm(), type II F, VIF of car", {
  d <- t2b_sim()
  set.seed(9); d$z <- d$x + stats::rnorm(nrow(d), 0, 0.2)
  r <- regression_analysis(d, "y", c("x", "z"), factors = "g")
  fit <- stats::lm(y ~ x + z + g, d)
  cf <- r$coefs
  expect_equal(cf$Estimate, unname(stats::coef(fit)))
  expect_equal(cf$SE, unname(summary(fit)$coefficients[, 2]))
  av <- car::Anova(fit, type = "II")
  expect_equal(r$terms$F_value, unname(av[c("x", "z", "g"), "F value"]))
  vf <- car::vif(fit)
  expect_equal(r$terms$VIF, unname(vf[, "GVIF"]^(1 / (2 * vf[, "Df"])))^2, tolerance = 1e-8)
  expect_equal(r$model$R2_adj, summary(fit)$adj.r.squared)
  # the intervals of the slopes at the family level (Holm over 3 terms)
  expect_equal(cf$Conf_level[cf$Term == "x"], 1 - 0.05 / 3)
  ci <- stats::confint(fit, "x", level = 1 - 0.05 / 3)
  expect_equal(c(cf$CI_low[cf$Term == "x"], cf$CI_high[cf$Term == "x"]), unname(ci[1, ]))
  # standardized: the slope of the regression on standardized variables
  zs <- data.frame(y = scale(d$y)[, 1], x = scale(d$x)[, 1], z = scale(d$z)[, 1], g = d$g)
  expect_equal(cf$Std_estimate[cf$Term == "x"],
               unname(stats::coef(stats::lm(y ~ x + z + g, zs))["x"]), tolerance = 1e-10)
  expect_true(any(c("t2b_reg_vif", "t2b_reg_vif_strong") %in% keys_in(t2b_issues(r))))
})

test_that("regression: an influential point is said", {
  d <- t2b_sim()
  d$y[1] <- d$y[1] + 30; d$x[1] <- 6
  r <- regression_analysis(d, "y", "x")
  expect_true("t2b_influential" %in% keys_in(t2b_issues(r)))
  expect_identical(r$diag$Cook_row, 1L)
})

## --- three factors -----------------------------------------------------------------------

t3_data <- function(n = 3, seed = 2) {
  set.seed(seed)
  d <- expand.grid(A = c("a1", "a2"), B = c("b1", "b2", "b3"), C = c("c1", "c2"),
                   rep = seq_len(n), stringsAsFactors = FALSE)
  d$y <- stats::rnorm(nrow(d)) + (d$A == "a2")
  d
}

test_that("three factors: the classical F is car::Anova type III on sum-to-zero contrasts, the full model", {
  # unequal cells (two cells keep 2 of their 3 units), where types II and III
  # differ; the app uses type III (NA-15)
  d <- t3_data()[-c(1, 14), ]
  t3 <- threeway_anova(d, "y", c("A", "B", "C"))
  cs <- list(A = "contr.sum", B = "contr.sum", C = "contr.sum")
  av <- car::Anova(stats::lm(y ~ A * B * C, d, contrasts = cs), type = "III")
  keys <- c("A", "B", "C", "A:B", "A:C", "B:C", "A:B:C")
  tab <- t3$table[match(keys, t3$table$Term_key), ]
  expect_equal(tab$F_classical, unname(av[keys, "F value"]))
  av2 <- car::Anova(stats::lm(y ~ A * B * C, d), type = "II")
  expect_false(isTRUE(all.equal(tab$F_classical, unname(av2[keys, "F value"]))))
  expect_identical(unique(tab$Test_type), "welch_james")
  expect_false(t3$model$Reduced)
  # the marginal means of A: unweighted means of its cells
  cm <- t3$cell_means
  expect_equal(t3$marginal$Mean[t3$marginal$Factor == "A" & t3$marginal$Level == "a1"],
               mean(cm$Mean[cm$A == "a1"]))
})

test_that("three factors without replicates: no three-way term, classical F", {
  d <- t3_data(n = 1)
  iss <- validate_threeway(d, "y", "A", "B", "C")
  expect_true("val_t3_reduced" %in% keys_in(iss))
  t3 <- threeway_anova(d, "y", c("A", "B", "C"))
  expect_true(t3$model$Reduced)
  expect_false("A:B:C" %in% t3$table$Term_key)
  av <- car::Anova(stats::lm(y ~ (A + B + C)^2, d,
                              contrasts = list(A = "contr.sum", B = "contr.sum", C = "contr.sum")),
                   type = "III")
  expect_equal(t3$table$F_value[t3$table$Term_key == "A:B"], av["A:B", "F value"])
  expect_identical(unique(t3$table$Test_type), "classical")
})

test_that("three factors: the checks of validate_twoway, one factor more", {
  d <- t3_data()
  expect_identical(keys_in(validate_threeway(d, "y", "A", "B", "C")), character(0))
  expect_true("val_t3_same_factor" %in% keys_in(validate_threeway(d, "y", "A", "B", "B")))
  expect_true("val_t3_needs_factor2" %in% keys_in(validate_threeway(d, "y", "A", NULL, "C")))
  expect_true("val_t3_one_level" %in% keys_in(validate_threeway(transform(d, C = "c1"), "y", "A", "B", "C")))
  holed <- d[!(d$A == "a1" & d$B == "b1" & d$C == "c1"), ]
  expect_true("val_t3_empty_cell" %in% keys_in(validate_threeway(holed, "y", "A", "B", "C")))
})

## --- through the steps ----------------------------------------------------------------------

t2b_vars <- function(...) {
  utils::modifyList(list(responses = T2B_Y, group = "sustrato", id_col = "botella"), list(...))
}

test_that("run_analysis: each analysis replaces the comparison of groups", {
  d <- t2b_example()
  s <- run_analysis(d, t2b_vars(covariates = T2B_X, lm_kind = "ancova"), analysis_options())
  expect_identical(s$t2b$kind, "ancova")
  expect_null(s$oneway); expect_null(s$twoway)
  expect_lt(s$t2b$terms$P_adj[s$t2b$terms$Term_key == "main1"], 0.001)
  expect_true(all(s$t2b$contrasts$P_adj[1:2] < 0.01))
  r <- run_analysis(d, t2b_vars(covariates = c(T2B_X, "AGV inicial (mg/L)"),
                                lm_kind = "regression", reg_factors = FALSE),
                    analysis_options(t2b = list(standardize = TRUE)))
  expect_identical(r$t2b$kind, "regression")
  expect_true(r$t2b$standardize)
  t3 <- run_analysis(d, t2b_vars(factor2 = "temperatura", factor3 = "pretratamiento"),
                     analysis_options())
  expect_identical(t3$t2b$kind, "threeway")
  expect_identical(t3$t2b$factors, c("sustrato", "temperatura", "pretratamiento"))
  # a design that does not combine stops the run
  expect_error(run_analysis(d, t2b_vars(covariates = T2B_X, block = "temperatura"),
                            analysis_options()))
})

test_that("without covariates or a third factor, nothing changes", {
  d <- t2b_example()
  v <- t2b_vars()
  s <- run_analysis(d, v, analysis_options())
  expect_null(s$t2b)
  expect_false(is.null(s$oneway))
  expect_false(t2b_active(v))
  expect_identical(t2b_vars_publish(list(responses = "y", group = "g"), list()),
                   list(responses = "y", group = "g"))
})

test_that("tables, cards, figures, methods and report of each analysis", {
  d <- t2b_example()
  runs <- list(
    ancova = run_analysis(d, t2b_vars(covariates = T2B_X), analysis_options()),
    regression = run_analysis(d, t2b_vars(covariates = c(T2B_X, "AGV inicial (mg/L)"),
                                          lm_kind = "regression", reg_factors = TRUE),
                              analysis_options()),
    threeway = run_analysis(d, t2b_vars(factor2 = "temperatura", factor3 = "pretratamiento"),
                            analysis_options()))
  for (k in names(runs)) {
    s <- runs[[k]]
    for (lang in c("es", "en")) {
      tabs <- all_tables(s, lang)
      expect_true(length(tabs) >= 4, info = paste(k, lang))
      expect_true(all(vapply(tabs, is.data.frame, TRUE)), info = k)
      html <- t2b_cards_html(s$t2b, lang, source = s)
      expect_match(html, "rc-card", fixed = TRUE)
      m <- methods_paragraph(s, lang)
      expect_match(m, "R ", fixed = TRUE)
      expect_no_match(m, "\\{[a-z0-9_]+\\}")
    }
    for (tp in t2b_plot_types(s$t2b)) {
      p <- plot_t2b(s$t2b, T2B_Y, tp, lang = "es")
      expect_true(inherits(p, "ggplot"), info = paste(k, tp))
    }
    f <- tempfile(fileext = ".html")
    render_report_html(s, f, "es", meta = list(methods = methods_paragraph(s, "es")))
    rep <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "")
    expect_match(rep, tr(paste0("t2b_rep_title_", k), "es"), fixed = TRUE)
    refs <- report_procedures(s)
    expect_true(length(refs) > 0)
  }
  expect_match(methods_paragraph(runs$ancova, "en"), "Searle", fixed = TRUE)
  expect_match(methods_paragraph(runs$regression, "en"), "Fox & Monette", fixed = TRUE)
  expect_match(methods_paragraph(runs$threeway, "en"), "three crossed factors", fixed = TRUE)
})

test_that("step 2 offers the covariates and the third factor, and publishes them", {
  d <- t2b_example()
  rv <- shiny::reactiveValues(raw = d, lang = "es", vars = NULL, manifest = NULL)
  shiny::testServer(mod_variables_server, args = list(rv = rv), {
    session$setInputs(responses = T2B_Y, group = "sustrato", factor2 = "", block = "",
                      order_col = "", id_col = "botella")
    html <- as.character(output$t2b_ui$html)
    expect_match(html, T2B_X, fixed = TRUE)
    expect_no_match(html, "t2b_factor3", fixed = TRUE)  # no second factor yet
    expect_null(rv$vars$covariates)
    session$setInputs(t2b_covariates = T2B_X)
    expect_identical(rv$vars$covariates, T2B_X)
    expect_identical(rv$vars$lm_kind, "ancova")
    expect_match(as.character(output$t2b_kind_ui$html), "t2b_kind", fixed = TRUE)
    session$setInputs(t2b_kind = "regression", t2b_reg_factors = FALSE)
    expect_identical(rv$vars$lm_kind, "regression")
    expect_false(rv$vars$reg_factors)
    session$setInputs(t2b_covariates = character(0), factor2 = "temperatura")
    expect_match(as.character(output$t2b_ui$html), "t2b_factor3", fixed = TRUE)
    session$setInputs(t2b_factor3 = "pretratamiento")
    expect_identical(rv$vars$factor3, "pretratamiento")
    expect_false(has_errors(issues()))
  })
})

test_that("steps 2, 4 and 5 show the analyses of the tanda", {
  d <- t2b_example()
  v <- t2b_vars(covariates = T2B_X, lm_kind = "ancova")
  rv <- shiny::reactiveValues(data = d, raw = d, vars = v, lang = "es",
                              manifest = NULL, filter = NULL)
  shiny::testServer(mod_analysis_server, args = list(rv = rv), {
    session$flushReact()
    expect_false(has_errors(issues()))
    session$setInputs(modules = "oneway", estimand = "mean", comparisons = "all",
                      t2b_at = "")
    session$setInputs(run = 1)
    expect_identical(rv$results$t2b$kind, "ancova")
  })
  s <- run_analysis(d, v, analysis_options())
  rv2 <- shiny::reactiveValues(results = s, lang = "es")
  shiny::testServer(mod_results_server, args = list(rv = rv2), {
    session$flushReact()
    html <- as.character(output$body$html)
    expect_match(html, tr("t2b_tab_contrasts", "es"), fixed = TRUE)
  })
})

## --- texts and sources ------------------------------------------------------------------------

test_that("every text of the tanda exists in both languages", {
  keys <- grep("^(t2b_|t3_|val_t2b_|val_t3_|val_anc_|val_reg_|src_t2b_)", names(I18N), value = TRUE)
  expect_gt(length(keys), 150)
  expect_bilingual(keys)
  # every key the code asks for, including the ones built with paste0()
  T2B_KINDS <- c("ancova", "regression", "threeway")
  dyn <-c(paste0("t2b_an_note_", T2B_KINDS), paste0("t2b_badge_", T2B_KINDS),
           paste0("t2b_badge_", T2B_KINDS, "_tip"), paste0("t2b_method_", T2B_KINDS),
           paste0("t2b_rep_title_", T2B_KINDS), paste0("t2b_rep_lead_", T2B_KINDS),
           paste0("t2b_status_", c("ok", "too_few", "no_df", "aliased", "no_fit")),
           paste0("t2b_test_", c("welch_james", "classical")),
           paste0("t2b_plot_type_", c("coef", "resid")),
           paste0("t2b_why_", rep(T2B_KINDS, each = 3), "_", 1:3),
           paste0("t3_classical_", c("thin_cell", "pairs", "wj_unavailable")))
  expect_identical(setdiff(dyn, names(I18N)), character(0))
  x <- run_analysis(t2b_example(), t2b_vars(covariates = T2B_X), analysis_options())$t2b
  expect_identical(setdiff(vapply(t2b_tables(x), `[[`, "", "help"), names(I18N)), character(0))
})

test_that("the new sources carry a DOI", {
  for (k in c("bauer2005", "miller2001", "searle1980", "cook1977", "fox1992",
              "obrien2007", "cook1983")) {
    expect_true(nzchar(REFS[[k]]$doi %||% ""), info = k)
  }
})


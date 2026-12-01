## ---------------------------------------------------------------------------
## test-complementarios.R -- los análisis complementarios (tanda 5):
## Bland-Altman, correlación parcial, Friedman, ART/ATS y factores de Bayes.
##
## The engines are checked against their formulas and against the reference
## packages (BayesFactor, PMCMRplus, rstatix), which are used here only: the
## application computes everything in base R. (El editor de datos de la
## misma tanda está en test-datos.R.)
## ---------------------------------------------------------------------------

ba_data <- function(n = 30, seed = 11, bias = 0.4, sd = 0.5) {
  set.seed(seed)
  truth <- stats::runif(n, 5, 20)
  data.frame(id = paste0("s", seq_len(n)), a = truth + stats::rnorm(n, bias, sd),
             b = truth + stats::rnorm(n, 0, sd / 2))
}

fr_data <- function(n = 10, k = 4, seed = 5, shift = c(0, 0.5, 1, 1.2)) {
  set.seed(seed)
  base <- stats::rnorm(n, 20, 4)
  do.call(rbind, lapply(seq_len(k), function(j) {
    data.frame(unit = paste0("u", seq_len(n)), cond = paste0("c", j),
               y = base + shift[j] + stats::rnorm(n))
  }))
}

r2_data <- function(n = 6, seed = 9, eff = c(0, 1)) {
  set.seed(seed)
  g <- expand.grid(rep = seq_len(n), A = c("a1", "a2", "a3"), B = c("b1", "b2"))
  g$y <- stats::rexp(nrow(g)) + eff[as.integer(g$B)] + 0.8 * (g$A == "a3")
  g
}

# The same Bayes factor computed over delta instead of g: the marginal
# likelihood of t under the Cauchy prior over its likelihood at delta = 0, an
# independent check of bf_jzs_t().
bf_jzs_t_delta <- function(t, n1, n2 = NULL, r = BF_R_T) {
  if (is.null(n2)) { N <- n1; nu <- n1 - 1 } else { N <- n1 * n2 / (n1 + n2); nu <- n1 + n2 - 2 }
  f <- function(d) suppressWarnings(stats::dt(t, nu, ncp = d * sqrt(N))) * stats::dcauchy(d, 0, r)
  num <- stats::integrate(f, -Inf, Inf, rel.tol = 1e-10, subdivisions = 2000L)$value
  num / stats::dt(t, nu)
}

test_that("Bland-Altman gives the bias, the limits and their exact intervals", {
  d <- ba_data()
  ag <- agreement_analysis(d, "a", "b")
  dd <- d$a - d$b; n <- length(dd)
  expect_equal(ag$status, "ok")
  expect_equal(ag$bias, mean(dd))
  expect_equal(ag$sd, stats::sd(dd))
  expect_equal(ag$loa, mean(dd) + c(-1, 1) * stats::qnorm(0.975) * stats::sd(dd))
  expect_equal(ag$bias_ci, mean(dd) + c(-1, 1) * stats::qt(0.975, n - 1) * stats::sd(dd) / sqrt(n))
  ## the exact interval of the upper limit (Carkeet 2015): non-central t
  z <- stats::qnorm(0.975)
  q <- stats::qt(c(0.025, 0.975), n - 1, ncp = z * sqrt(n)) / sqrt(n)
  expect_equal(ag$loa_high_ci, mean(dd) + stats::sd(dd) * q)
  expect_equal(ag$loa_low_ci, mean(dd) - stats::sd(dd) * rev(q))
  ## it is a little wider than the approximation of Bland and Altman (1999)
  se_ba <- stats::sd(dd) * sqrt(1 / n + z^2 / (2 * (n - 1)))
  expect_gt(diff(ag$loa_high_ci), 2 * stats::qt(0.975, n - 1) * se_ba * 0.99)
  expect_equal(ag$ci_method, "exact")
  ## proportional bias: the slope of the difference on the mean
  fit <- stats::lm(dd ~ I((d$a + d$b) / 2))
  expect_equal(ag$prop$slope, unname(stats::coef(fit)[2]))
  expect_equal(ag$prop$p, summary(fit)$coefficients[2, 4])
})

test_that("Bland-Altman on logarithms is read back as a ratio, and percentages too", {
  d <- ba_data()
  ag <- agreement_analysis(d, "a", "b", scale = "log")
  expect_equal(ag$bias, mean(log(d$a) - log(d$b)))
  expect_equal(ag$back$bias, exp(ag$bias))
  expect_equal(ag$back$loa, exp(ag$loa))
  ap <- agreement_analysis(d, "a", "b", scale = "pct")
  expect_equal(ap$bias, mean(100 * (d$a - d$b) / ((d$a + d$b) / 2)))
  d$a[1] <- -1
  expect_equal(agreement_analysis(d, "a", "b", scale = "log")$status, "nonpositive")
  expect_equal(agreement_analysis(d[1:4, ], "a", "b")$status, "too_few")
})

test_that("Bland-Altman with several pairs per unit splits the variance", {
  set.seed(4)
  u <- rep(paste0("u", 1:8), times = c(2, 3, 4, 2, 3, 3, 2, 4))
  ue <- stats::rnorm(8, 0, 0.6)[as.integer(factor(u, levels = paste0("u", 1:8)))]
  d <- data.frame(u = u, a = 10 + ue + stats::rnorm(length(u), 0.3, 0.3), b = 10)
  ag <- agreement_analysis(d, "a", "b", id = "u")
  expect_true(ag$repeated)
  expect_equal(ag$n_units, 8)
  expect_equal(ag$bias, mean(d$a - d$b))
  ## one-way ANOVA of the differences on the units (Bland & Altman 1999, 5.2)
  dd <- d$a - d$b
  an <- stats::anova(stats::lm(dd ~ factor(u)))
  msw <- an[2, "Mean Sq"]; msb <- an[1, "Mean Sq"]
  mi <- table(u); N <- length(dd); k <- length(mi)
  lam <- (N^2 - sum(mi^2)) / ((k - 1) * N)
  expect_equal(ag$sd, sqrt(max(msb - msw, 0) / lam + msw))
  expect_equal(ag$ci_method, "mover")
  expect_true(ag$loa_high_ci[1] < ag$loa[2] && ag$loa[2] < ag$loa_high_ci[2])
  expect_true(ag$loa_low_ci[1] < ag$loa[1] && ag$loa[1] < ag$loa_low_ci[2])
  ## MOVER (Zou 2013), written out: limits of the variance from the chi-square
  ## limits of each mean square, then recovered with those of the bias
  s2 <- msb / lam + (1 - 1 / lam) * msw
  q <- function(p, df) df / stats::qchisq(p, df)
  L2 <- s2 - sqrt((msb / lam * (1 - q(0.975, k - 1)))^2 + ((1 - 1 / lam) * msw * (1 - q(0.975, N - k)))^2)
  U2 <- s2 + sqrt((msb / lam * (q(0.025, k - 1) - 1))^2 + ((1 - 1 / lam) * msw * (q(0.025, N - k) - 1))^2)
  z <- stats::qnorm(0.975); s <- sqrt(s2)
  up <- ag$bias + z * s
  expect_equal(ag$loa_high_ci,
               c(up - sqrt((ag$bias - ag$bias_ci[1])^2 + z^2 * (s - sqrt(L2))^2),
                 up + sqrt((ag$bias_ci[2] - ag$bias)^2 + z^2 * (sqrt(U2) - s)^2)))
  ## the bias: t with k - 1 df on the variance of the mean of unbalanced units
  se <- sqrt(max(msb - msw, 0) / lam * sum(mi^2) / N^2 + msw / N)
  expect_equal(ag$bias_ci, ag$bias + c(-1, 1) * stats::qt(0.975, k - 1) * se)
  ## nothing random: the same data give the same interval
  expect_identical(agreement_analysis(d, "a", "b", id = "u")$loa_high_ci, ag$loa_high_ci)
  expect_true("t5_ba_repeated" %in% keys_in(agreement_issues(ag)))
})

test_that("Bland-Altman never says ok without limits: one unit, or limits that are not numbers", {
  # SC-567: every pair from one unit (one reactor sampled eight times).
  # The variation between units cannot be estimated from one unit, so there
  # are no limits, and the status says so instead of "ok" with NaN.
  d <- ba_data(n = 8); d$u <- "R1"
  ag <- agreement_analysis(d, "a", "b", id = "u")
  expect_identical(ag$status, "one_unit")
  expect_equal(ag$n_units, 1)
  expect_null(ag$loa)
  expect_identical(keys_in(agreement_issues(ag)), "t5_ba_one_unit")
  expect_match(issue_text(agreement_issues(ag)[[1]], "es"), "una sola unidad", fixed = TRUE)
  ## each row a unit of its own (no unit given): the classic analysis, with limits
  ag1 <- agreement_analysis(d, "a", "b")
  expect_identical(ag1$status, "ok")
  expect_true(all(is.finite(c(ag1$loa, ag1$loa_low_ci, ag1$loa_high_ci))))
  ## two units: repeated measurements, with limits
  d$u <- rep(c("R1", "R2"), each = 4)
  ag2 <- agreement_analysis(d, "a", "b", id = "u")
  expect_identical(ag2$status, "ok")
  expect_true(ag2$repeated)
  expect_true(all(is.finite(c(ag2$loa, ag2$loa_low_ci, ag2$loa_high_ci))))
  ## a difference that overflows: no limits, and not "ok"
  d$a[1] <- 1.7e308; d$b[1] <- -1.7e308
  ag3 <- agreement_analysis(d, "a", "b")
  expect_identical(ag3$status, "not_estimable")
  expect_identical(keys_in(agreement_issues(ag3)), "t5_ba_not_estimable")
  expect_bilingual(c("t5_ba_one_unit", "t5_ba_not_estimable"))
})

test_that("a proportional bias is flagged", {
  set.seed(8)
  x <- stats::runif(40, 1, 50)
  d <- data.frame(a = x * 1.15 + stats::rnorm(40, 0, 0.5), b = x)
  expect_true("t5_ba_proportional" %in% keys_in(agreement_issues(agreement_analysis(d, "a", "b"))))
})

test_that("the partial correlation is the correlation of the residuals, with the df of the controls", {
  set.seed(21)
  n <- 40
  w <- stats::rnorm(n); v <- stats::rnorm(n)
  d <- data.frame(x = w + stats::rnorm(n), y = w + 0.3 * stats::rnorm(n) + 0.2 * v, w = w, v = v)
  pc <- partial_correlation(d, c("x", "y"), c("w", "v"))
  rx <- stats::resid(stats::lm(x ~ w + v, d)); ry <- stats::resid(stats::lm(y ~ w + v, d))
  expect_equal(pc$Pearson, stats::cor(rx, ry))
  ## its test is the t test of x in the regression of y on x and the controls
  expect_equal(pc$P_p, summary(stats::lm(y ~ x + w + v, d))$coefficients["x", 4])
  ## the precision matrix gives the same coefficient
  P <- solve(stats::cor(d[, c("x", "y", "w", "v")]))
  expect_equal(pc$Pearson, -P[1, 2] / sqrt(P[1, 1] * P[2, 2]))
  ## Fisher z with n - 3 - k
  zc <- atanh(pc$Pearson) + c(-1, 1) * stats::qnorm(0.975) / sqrt(n - 3 - 2)
  expect_equal(c(pc$P_low, pc$P_high), tanh(zc))
  ## Spearman: the same on the ranks of every column
  rk <- as.data.frame(lapply(d, rank))
  ex <- stats::resid(stats::lm(x ~ w + v, rk)); ey <- stats::resid(stats::lm(y ~ w + v, rk))
  expect_equal(pc$Spearman, stats::cor(ex, ey))
  expect_equal(pc$k, 2)
})

test_that("the partial correlations of several pairs are adjusted by Holm", {
  set.seed(3)
  d <- data.frame(a = stats::rnorm(30), b = stats::rnorm(30), c = stats::rnorm(30), w = stats::rnorm(30))
  pc <- partial_correlation(d, c("a", "b", "c"), "w")
  expect_equal(nrow(pc), 3)
  expect_equal(pc$P_p_adj, stats::p.adjust(pc$P_p, "holm"))
  expect_equal(pc$S_p_adj, stats::p.adjust(pc$S_p, "holm"))
  long <- correlation_matrix_long(pc)
  expect_equal(nrow(long), 9)
  ## too few units for the controls: no interval
  few <- partial_correlation(d[1:5, ], c("a", "b"), "w")
  expect_true(is.na(few$P_low))
})

test_that("Friedman, Kendall's W and the Conover pairs match the reference packages", {
  d <- fr_data()
  f <- friedman_one(d, "y", "cond", "unit")
  m <- f$matrix
  ft <- stats::friedman.test(m)
  expect_equal(f$statistic, unname(ft$statistic))
  expect_equal(f$p, ft$p.value)
  if (requireNamespace("rstatix", quietly = TRUE)) {
    w <- rstatix::friedman_effsize(d, y ~ cond | unit)
    expect_equal(f$W, unname(w$effsize))
  }
  if (requireNamespace("PMCMRplus", quietly = TRUE)) {
    rownames(m) <- seq_len(nrow(m))
    ref <- suppressWarnings(PMCMRplus::frdAllPairsConoverTest(m, p.adjust.method = "none"))
    pv <- ref$p.value
    for (i in seq_len(nrow(f$pairs))) {
      l1 <- f$pairs$Level1[i]; l2 <- f$pairs$Level2[i]
      ref_p <- if (l2 %in% rownames(pv) && l1 %in% colnames(pv)) pv[l2, l1] else pv[l1, l2]
      expect_equal(f$pairs$P_value[i], ref_p, tolerance = 1e-8)
    }
    expect_equal(f$pairs$P_adj, stats::p.adjust(f$pairs$P_value, "holm"))
  }
})

test_that("the pairwise Wilcoxon after Friedman is the paired signed-rank test with Holm", {
  d <- fr_data(n = 9)
  f <- friedman_one(d, "y", "cond", "unit", posthoc = "wilcoxon")
  m <- f$matrix
  w <- stats::wilcox.test(m[, "c2"], m[, "c1"], paired = TRUE)
  i <- which(f$pairs$Level1 == "c1" & f$pairs$Level2 == "c2")
  expect_equal(f$pairs$P_value[i], w$p.value)
  expect_equal(f$pairs$P_adj, stats::p.adjust(f$pairs$P_value, "holm"))
  if (requireNamespace("rstatix", quietly = TRUE)) {
    ref <- rstatix::wilcox_test(d, y ~ cond, paired = TRUE, p.adjust.method = "holm")
    ref <- ref[order(ref$group1, ref$group2), ]
    mine <- f$pairs[order(f$pairs$Level1, f$pairs$Level2), ]
    expect_equal(mine$P_value, ref$p, tolerance = 1e-3)
  }
})

test_that("the pairwise Wilcoxon after Friedman takes as ties the differences equal on paper", {
  a <- c(0.9, 0.2, 5.1, 3.3, 2.0, 4.4, 6.1, 1.5); b <- c(1.2, 0.5, 4.8, 3.8, 2.6, 4.2, 7.0, 2.3)
  m <- cbind(a = a, b = b, c = b + 1)
  w <- friedman_wilcoxon(m); w10 <- friedman_wilcoxon(round(10 * m))
  expect_equal(w$P_value, w10$P_value)
  expect_equal(w$Diff_rank, w10$Diff_rank / 10)
})

test_that("Friedman needs three conditions and enough units", {
  d <- fr_data(k = 2, shift = c(0, 1))
  expect_equal(friedman_one(d, "y", "cond", "unit")$status, "few_conditions")
  d <- fr_data(n = 2)
  expect_equal(friedman_one(d, "y", "cond", "unit")$status, "too_few")
})

test_that("ART aligns, ranks and runs the ANOVA of each effect", {
  d <- r2_data()
  rd <- rank2_data(d, "y", "A", "B")
  art <- art_anova(rd)
  ## by hand, on balanced data (type III = sequential)
  gm <- mean(rd$y)
  mA <- ave(rd$y, rd$A); mB <- ave(rd$y, rd$B); mAB <- ave(rd$y, rd$A, rd$B)
  res <- rd$y - mAB
  hand <- function(al, term) {
    r <- rank(al)
    an <- summary(stats::aov(r ~ A * B, data = data.frame(r = r, A = rd$A, B = rd$B)))[[1]]
    rownames(an) <- trimws(rownames(an))
    an[term, "F value"]
  }
  expect_equal(art$F[art$Effect == "A"], hand(res + mA - gm, "A"))
  expect_equal(art$F[art$Effect == "B"], hand(res + mB - gm, "B"))
  expect_equal(art$F[art$Effect == "AB"], hand(res + mAB - mA - mB + gm, "A:B"))
  expect_equal(art$df2[1], nrow(rd) - 6)
})

test_that("ATS depends only on the ranks and has one df for a two-level effect", {
  d <- r2_data()
  rd <- rank2_data(d, "y", "A", "B")
  a1 <- ats_anova(rd)
  rd2 <- rd; rd2$y <- exp(rd$y)
  a2 <- ats_anova(rd2)
  expect_equal(a1$F, a2$F)
  expect_equal(a1$df1[a1$Effect == "B"], 1)
  expect_lt(a1$P_value[a1$Effect == "B"], 0.05)
  ## the relative effects lie in (0, 1) and average 1/2 over balanced cells
  cells <- attr(a1, "cells")
  expect_true(all(cells$Rel_effect > 0 & cells$Rel_effect < 1))
  expect_equal(mean(cells$Rel_effect), 0.5)
})

test_that("ATS for a 2 x 2 design matches the Box-type F written out by hand", {
  set.seed(31)
  g <- expand.grid(rep = 1:7, A = c("a1", "a2"), B = c("b1", "b2"))
  g$y <- stats::rnorm(nrow(g)) + 0.9 * (g$A == "a2")
  rd <- rank2_data(g, "y", "A", "B")
  # the ATS on the ranks of the N observations (Numora 1.2, kept for the
  # simulation of NA-15); the pseudo-ranks: test-modelos.R
  at <- ats_anova_ranks(rd)
  ## Brunner, Dette & Munk (1997): F = N tr(T)^-1 p' T p / tr(T V); with the
  ## main effect of A in a 2 x 2, T = P2 (x) J2/2
  N <- nrow(rd); R <- rank(rd$y)
  cell <- interaction(rd$A, rd$B, lex.order = TRUE)
  ni <- as.vector(table(cell)); Rb <- tapply(R, cell, mean)
  p <- (Rb - 0.5) / N
  s2 <- tapply(R, cell, stats::var) / N^2
  V <- diag(N * s2 / ni)
  P2 <- diag(2) - 1 / 2; J2 <- matrix(1 / 2, 2, 2)
  Tm <- kronecker(P2, J2)
  Fa <- N / sum(diag(Tm)) * drop(t(p) %*% Tm %*% p)
  Fa <- Fa / (sum(diag(Tm %*% V)) / sum(diag(Tm)))
  expect_equal(at$F[at$Effect == "A"], Fa)
})

test_that("the JZS Bayes factor matches its integral over delta and BayesFactor", {
  for (cs in list(list(t = 2.5, n1 = 10, n2 = 12), list(t = 0.3, n1 = 15, n2 = NULL),
                  list(t = -4, n1 = 8, n2 = 8), list(t = 1, n1 = 50, n2 = 45))) {
    bf <- bf_jzs_t(cs$t, cs$n1, cs$n2)
    expect_equal(bf, bf_jzs_t_delta(cs$t, cs$n1, cs$n2), tolerance = 1e-5)
  }
  if (requireNamespace("BayesFactor", quietly = TRUE)) {
    for (cs in list(list(t = 2.5, n1 = 10, n2 = 12, r = sqrt(2) / 2),
                    list(t = 0.3, n1 = 15, n2 = NULL, r = 1),
                    list(t = 3.1, n1 = 20, n2 = 20, r = sqrt(2)))) {
      ref <- if (is.null(cs$n2)) {
        exp(BayesFactor::ttest.tstat(cs$t, cs$n1, rscale = cs$r)$bf)
      } else exp(BayesFactor::ttest.tstat(cs$t, cs$n1, cs$n2, rscale = cs$r)$bf)
      expect_equal(bf_jzs_t(cs$t, cs$n1, cs$n2, cs$r), ref, tolerance = 1e-5)
    }
  }
})

test_that("the Bayes factor behaves as Rouder et al. (2009) describe", {
  ## with t = 0 it favours the null, more so with more data
  expect_lt(bf_jzs_t(0, 20), 1)
  expect_lt(bf_jzs_t(0, 200), bf_jzs_t(0, 20))
  ## a wider prior favours the null more for the same data
  expect_lt(bf_jzs_t(2, 30, r = sqrt(2)), bf_jzs_t(2, 30, r = sqrt(2) / 2))
  ## it grows with |t| and is symmetric
  expect_gt(bf_jzs_t(4, 30), bf_jzs_t(2, 30))
  expect_equal(bf_jzs_t(-2.2, 12, 14), bf_jzs_t(2.2, 12, 14))
  expect_equal(bf_category(c(1.5, 5, 0.05, 200, NA)),
               c("anecdotal", "h1_moderate", "h0_strong", "h1_extreme", NA))
})

test_that("the one-way ANOVA Bayes factor matches anovaBF and the t with two groups", {
  set.seed(12)
  y <- c(stats::rnorm(10, 0), stats::rnorm(10, 0.6), stats::rnorm(10, 1))
  g <- factor(rep(c("a", "b", "c"), each = 10))
  bf <- bf_anova_oneway(y, g, r = 0.5)
  if (requireNamespace("BayesFactor", quietly = TRUE)) {
    ref <- BayesFactor::extractBF(BayesFactor::anovaBF(y ~ g, data = data.frame(y = y, g = g),
                                                       rscaleFixed = 0.5, progress = FALSE))$bf
    expect_equal(bf, ref, tolerance = 1e-3)
  }
  two <- g != "c"
  tt <- stats::t.test(y[two & g == "b"], y[two & g == "a"], var.equal = TRUE)$statistic
  expect_equal(bf_anova_oneway(y[two], droplevels(g[two]), r = BF_R_T / sqrt(2)),
               bf_jzs_t(unname(tt), 10, 10, BF_R_T), tolerance = 1e-4)
})

test_that("the posterior of delta is centred on the estimate and shrunk towards 0", {
  po <- bf_posterior_delta(3, 20, 20)
  dhat <- 3 * sqrt(1 / 20 + 1 / 20)
  expect_lt(po$median, dhat)
  expect_gt(po$median, 0)
  expect_true(po$ci[1] < po$median && po$median < po$ci[2])
  if (requireNamespace("BayesFactor", quietly = TRUE)) {
    set.seed(1)
    x <- stats::rnorm(20); y <- stats::rnorm(20, 0.9)
    tt <- unname(stats::t.test(y, x, var.equal = TRUE)$statistic)
    mine <- bf_posterior_delta(tt, 20, 20)
    set.seed(2)
    ch <- BayesFactor::posterior(BayesFactor::ttestBF(y, x), iterations = 20000, progress = FALSE)
    del <- as.numeric(ch[, "delta"])
    expect_equal(mine$median, stats::median(del), tolerance = 0.05)
    expect_equal(mine$ci, unname(stats::quantile(del, c(0.025, 0.975))), tolerance = 0.06)
  }
})

## --- El factor de Bayes con varianzas distintas (NB-12) ------------------------------

test_that("the Bayes factor says when the variances of a pair differ (NB-12)", {
  set.seed(13)
  d <- data.frame(g = rep(c("A", "B"), each = 8),
                  y = c(stats::rnorm(8, 0, 1), stats::rnorm(8, 1, 4)))
  b <- bayes_groups(d, "y", "g")
  expect_gt(b$pairs$Var_ratio, BF_VAR_RATIO_WARN)
  st <- run_analysis(d, one_way_vars(), analysis_options(t5 = list(bayes = TRUE)))
  expect_true("t5_bf_unequal_var" %in% keys_in(st$issues))
})

## --- En la tubería y en los pasos 4 y 5 ----------------------------------------------

test_that("without the complementary analyses nothing changes", {
  d <- three_groups()
  v <- one_way_vars(c("y", "z"))
  a <- run_analysis(d, v, analysis_options())
  b <- run_analysis_core(d, v, analysis_options())
  for (s in c("timestamp", "analysis_id")) a$provenance[[s]] <- b$provenance[[s]] <- NULL
  expect_true(isTRUE(all.equal(a, b)))
  expect_null(a$tanda5)
  ## and with them, the results of the design are the same
  o <- analysis_options(t5 = list(agree = TRUE, pcor = TRUE, pcor_controls = "w", bayes = TRUE))
  s <- run_analysis(d, v, o)
  expect_equal(s$oneway, a$oneway)
  expect_false(is.null(s$tanda5$agreement))
  expect_false(is.null(s$tanda5$partial))
  expect_false(is.null(s$tanda5$bayes$anova))
  expect_true("t5_bf_beside" %in% keys_in(s$issues))
})

test_that("each design gets the analyses that fit it", {
  d <- three_groups()
  s <- run_analysis(d, one_way_vars("y", factor2 = "f2"), analysis_options(t5 = list(np = TRUE)))
  expect_false(is.null(s$tanda5$rank2))
  expect_equal(nrow(s$tanda5$rank2$results$y$art), 3)
  s1 <- run_analysis(d, one_way_vars("y"), analysis_options(t5 = list(np = TRUE, pcor = TRUE)))
  expect_true(all(c("t5_np_design", "t5_pcor_need") %in% keys_in(s1$issues)))
  dp <- fr_data(n = 8, k = 3, shift = c(0, 1, 2))
  vp <- list(responses = "y", group = "cond", factor2 = NULL, id_col = "unit",
             order_col = NULL, unit_class = "paired")
  sp <- run_analysis(dp, vp, analysis_options(t5 = list(np = TRUE, bayes = TRUE, pcor = TRUE)))
  expect_equal(sp$tanda5$friedman$results$y$status, "ok")
  expect_equal(sp$tanda5$bayes$design, "paired")
  expect_equal(nrow(sp$tanda5$bayes$pairs), 3)
  expect_true("t5_pcor_design" %in% keys_in(sp$issues))
})

test_that("tables, figures, methods and report carry the complementary analyses", {
  d <- three_groups()
  o <- analysis_options(t5 = list(agree = TRUE, agree_a = "y", agree_b = "z",
                                  pcor = TRUE, pcor_controls = "w", bayes = TRUE))
  s <- run_analysis(d, one_way_vars(c("y", "z")), o)
  for (lang in c("es", "en")) {
    tabs <- t5_tables(s, lang)
    expect_true(length(tabs) >= 4)
    expect_true(all(vapply(tabs, nrow, 1L) > 0))
    expect_s3_class(plot_t5_agreement(s$tanda5$agreement, lang), "ggplot")
    expect_s3_class(plot_t5_cor_matrix(s$tanda5$partial, s$tanda5$partial_full, lang, s), "ggplot")
    expect_s3_class(plot_t5_bayes(s$tanda5$bayes, lang, s), "ggplot")
    m <- methods_paragraph(s, lang)
    expect_match(m, "Bland")
    expect_match(m, "Rouder")
    expect_true(all(names(tabs) %in% names(all_tables(s, lang))))
    f <- tempfile(fileext = ".html")
    render_report_html(s, f, lang, meta = list(methods = m))
    html <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
    expect_match(html, tr("t5_title", lang), fixed = TRUE)
    expect_match(html, "Jeffreys", fixed = TRUE)
  }
  pr <- report_procedures(s)
  expect_true(any(grepl("rouder2009|Rouder", unlist(pr))))
})

test_that("step 4 offers the complementary analyses and step 5 shows them", {
  d <- fr_data(n = 8, k = 3, shift = c(0, 1, 2))
  vp <- list(responses = "y", group = "cond", factor2 = NULL, id_col = "unit",
             order_col = NULL, unit_class = "paired")
  rv <- shiny::reactiveValues(data = d, raw = d, vars = vp, lang = "es",
                              manifest = NULL, filter = NULL)
  shiny::testServer(mod_analysis_server, args = list(rv = rv), {
    session$flushReact()
    expect_match(as.character(output$t5_controls$html), "t5_an_bayes", fixed = TRUE)
    session$setInputs(modules = "oneway", estimand = "mean", comparisons = "all",
                      t5_np = TRUE, t5_np_posthoc = "wilcoxon", t5_bayes = TRUE,
                      t5_bayes_r = "wide")
    session$setInputs(run = 1)
    expect_false(is.null(rv$results$paired))
    expect_equal(rv$results$tanda5$friedman$posthoc, "wilcoxon")
    expect_equal(rv$results$tanda5$bayes$r, 1)
  })
  s <- run_analysis(d, vp, analysis_options(t5 = list(np = TRUE, bayes = TRUE)))
  rv2 <- shiny::reactiveValues(results = s, lang = "es")
  shiny::testServer(mod_results_server, args = list(rv = rv2), {
    session$flushReact()
    html <- as.character(output$t5_body$html)
    expect_match(html, tr("t5_tab_friedman", "es"), fixed = TRUE)
    expect_match(html, tr("t5_tab_bayes", "es"), fixed = TRUE)
  })
})


## ---------------------------------------------------------------------------
## test-effectsize.R -- los tamaños del efecto y sus intervalos: la J de Hedges
## (N3), el ajuste de cada intervalo al de su comparación (N4), el intervalo de
## Newcombe de la PS, épsilon² y el bootstrap con miles de unidades (NC-7).
## ---------------------------------------------------------------------------

## N3 (Numora 2.4.0): Hedges' J only on the point estimate, never on the limits
## of the interval, and at the degrees of freedom of the standardiser. Until
## 2.3.0 both d_av and g multiplied the limits by J, and d_av took J at Welch's
## degrees of freedom of the t: coverage fell to 0.84-0.92 with 3 + 3 and a
## large effect (Developer/Numora/tests/simulation/n3/).
##
## The fixed values below come from an independent computation in plain R
## (gamma() for J, uniroot() on pt() for the noncentral limits), not from
## Numora's code.

ncp_by_hand <- function(t, df, conf = 0.95) {
  a <- (1 - conf) / 2
  f <- function(ncp, target) suppressWarnings(stats::pt(t, df, ncp)) - target
  c(stats::uniroot(f, c(t - 10, t + 10), target = 1 - a, tol = 1e-12)$root,
    stats::uniroot(f, c(t - 10, t + 10), target = a, tol = 1e-12)$root)
}

test_that("Hedges' J is the exact gamma form", {
  expect_equal(hedges_j(2), 1 / sqrt(pi), tolerance = 1e-12)       # 0.5642
  expect_equal(hedges_j(4), 2 / sqrt(2 * pi), tolerance = 1e-12)   # 0.7979
  expect_equal(hedges_j(10), 0.922745608053, tolerance = 1e-10)
  # The usual approximation is close from about ten degrees of freedom on.
  expect_equal(hedges_j(40), 1 - 3 / (4 * 40 - 1), tolerance = 1e-4)
  expect_true(is.na(hedges_j(1)))
})

test_that("d_av: fixed values, J at the df of the average variance", {
  x1 <- c(10.2, 11.5, 9.8); x2 <- c(12.1, 13.4, 14.9)
  r <- d_av_ci(x1, x2)
  expect_equal(r$df_j, 4.77045821033, tolerance = 1e-9)
  expect_equal(r$J, 0.832596850027, tolerance = 1e-9)
  expect_equal(r$estimate, 2.10517942576, tolerance = 1e-9)
  expect_equal(r$df, 3.38522910516, tolerance = 1e-9)          # Welch's
  expect_equal(r$ci, c(0.0433421599482, 4.88814533628), tolerance = 1e-6)
})

test_that("d_av: the interval limits do not carry J", {
  for (seed in 1:10) {
    d <- sim_groups(n = c(3, 5), mean = c(0, 2), sd = c(1, 1.5), seed = seed)
    a <- d$y[d$g == "a"]; b <- d$y[d$g == "b"]
    r <- d_av_ci(a, b)
    se <- sqrt(var(a) / 3 + var(b) / 5); s_av <- sqrt((var(a) + var(b)) / 2)
    w <- t.test(b, a)
    expect_equal(r$ci, ncp_by_hand(unname(w$statistic), unname(w$parameter)) *
                   se / s_av, tolerance = 1e-6)
    # The estimate is the raw d shrunk by J, which is below 1.
    raw <- (mean(b) - mean(a)) / s_av
    expect_equal(r$estimate, raw * r$J)
    expect_lt(r$J, 1)
  }
})

test_that("d_av: the df of J are those of the denominator, not Welch's", {
  # Equal sample variances and sizes: S^2 / D - 2 = 2n.
  expect_equal(d_av_df(2, 2, 3, 3), 6)
  expect_equal(d_av_df(1, 1, 10, 10), 20)
  # One variance dominating: the df of that group, never less than min(n) - 1.
  expect_equal(d_av_df(1e-12, 5, 3, 8), 7, tolerance = 1e-9)
  expect_equal(d_av_df(5, 1e-12, 3, 8), 2, tolerance = 1e-9)
  # Never below 2, where J is still defined (a group of two).
  expect_true(d_av_df(9, 1e-6, 2, 2) >= 2)
  expect_true(is.finite(d_av_ci(c(1, 3), c(2, 2.1, 2.3))$estimate))
  # The interval keeps Welch's df; J uses d_av_df(). With 3 + 3 and similar
  # variances Welch's df are close to 4 and those of J close to 6.
  x1 <- c(10, 11, 12); x2 <- c(12, 13.1, 14)
  r <- d_av_ci(x1, x2)
  expect_equal(r$df, unname(t.test(x2, x1)$parameter))
  expect_lt(r$df, 4)
  expect_equal(r$df_j, (var(x1) + var(x2))^2 /
                 (var(x1)^2 / 4 + var(x2)^2 / 4) - 2)
  expect_gt(r$df_j, 5.9)
})

test_that("Hedges' g: fixed values, J at n1 + n2 - 2 and not on the limits", {
  x1 <- c(10.2, 11.5, 9.8); x2 <- c(12.1, 13.4, 14.9)
  h <- hedges_g_ci(x1, x2)
  expect_equal(h$J, 0.797884560803, tolerance = 1e-10)
  expect_equal(h$estimate, 2.01741114139, tolerance = 1e-9)
  expect_equal(h$ci, c(0.140887829955, 4.79088440467), tolerance = 1e-6)
  sp <- sqrt((2 * var(x1) + 2 * var(x2)) / 4); sc <- sqrt(2 / 3)
  expect_equal(h$ci, ncp_by_hand((mean(x2) - mean(x1)) / sp / sc, 4) * sc,
               tolerance = 1e-6)
})
## --- El intervalo del tamaño del efecto con el ajuste de su comparación (N4) ---------

## N4 (Numora 2.4.0): the interval of each pairwise effect size carries the
## same multiplicity adjustment as its comparison. Until then d_av, the AKP
## robust d and the probability of superiority came with individual 95 %
## intervals next to adjusted p-values, and with Games-Howell d_av could
## exclude zero for a pair that was not significant (4 groups of 4: B - A,
## p = 0.120, difference [-0.59; 4.63], d_av [0.12; 3.76]).
## Simulation: Developer/Numora/tests/simulation/n4/.

gh_data <- function() {
  data.frame(g = factor(rep(LETTERS[1:4], each = 4)),
             y = c(-0.894, -0.307, -0.005, 0.988, 2.44, 2.305, 2.906, 0.212,
                   2.073, 0.984, 1.552, 1.392, -0.183, 0.524, -0.071, 1.519))
}

excl0 <- function(lo, hi, null = 0) lo > null | hi < null

test_that("Games-Howell: the example of the to-do list, computed by hand", {
  ph <- posthoc_games_howell(gh_data())
  r <- ph[ph$Contrast == "B − A", ]
  expect_equal(r$P_adjusted, 0.119669513, tolerance = 1e-7)
  # Independent computation: Welch df of the pair, the Games-Howell critical
  # value, its individual level, and the noncentral t inverted at that level.
  x1 <- c(-0.894, -0.307, -0.005, 0.988); x2 <- c(2.44, 2.305, 2.906, 0.212)
  v1 <- var(x1) / 4; v2 <- var(x2) / 4; se <- sqrt(v1 + v2)
  df <- (v1 + v2)^2 / (v1^2 / 3 + v2^2 / 3)
  q <- qtukey(0.95, 4, df) / sqrt(2)
  lev <- 1 - 2 * pt(-q, df)
  expect_equal(lev, 0.9860047, tolerance = 1e-6)
  t <- (mean(x2) - mean(x1)) / se
  f <- function(ncp, target) suppressWarnings(pt(t, df, ncp)) - target
  a <- (1 - lev) / 2
  ncp <- c(uniroot(f, c(t - 10, t + 10), target = 1 - a, tol = 1e-12)$root,
           uniroot(f, c(t - 10, t + 10), target = a, tol = 1e-12)$root)
  s_av <- sqrt((var(x1) + var(x2)) / 2)
  expect_equal(c(r$ES_low, r$ES_high), ncp * se / s_av, tolerance = 1e-6)
  # Not significant, and now neither the difference nor d_av excludes zero;
  # the individual 95 % interval of d_av did.
  expect_gt(r$P_adjusted, 0.05)
  expect_false(excl0(r$ES_low, r$ES_high))
  expect_false(excl0(r$CI_low, r$CI_high))
  expect_true(excl0(d_av_ci(x1, x2, 0.95)$ci[1], d_av_ci(x1, x2, 0.95)$ci[2]))
  expect_identical(unique(ph$ES_CI_type), "simultaneous")
  expect_identical(unique(ph$ES_conf), 0.95)
})

test_that("Games-Howell: d_av excludes zero exactly when the pair is significant", {
  # 36 seeds: three turns of the cycle of k, n and the unequal first group
  # (228 pairs, 21 of them significant).
  both <- c(sig = 0L, ns = 0L); bad_sig <- bad_ci <- integer(0)
  for (seed in 1:36) {
    k <- 3 + seed %% 3
    n <- rep(3 + seed %% 4, k); n[1] <- n[1] + seed %% 2
    d <- sim_groups(n = n, mean = c(0, 1.8, rep(0.9, k - 2)),
                    sd = c(1, 1, 2, 1, 1.5)[seq_len(k)], seed = seed)
    ph <- posthoc_games_howell(d)
    sig <- ph$P_adjusted < 0.05
    ex_es <- excl0(ph$ES_low, ph$ES_high)
    if (!identical(ex_es, sig)) bad_sig <- c(bad_sig, seed)
    # ...and exactly when the simultaneous interval of the difference does.
    if (!identical(ex_es, excl0(ph$CI_low, ph$CI_high))) bad_ci <- c(bad_ci, seed)
    both <- both + c(sum(sig), sum(!sig))
  }
  expect_identical(bad_sig, integer(0), info = "d_av against the p")
  expect_identical(bad_ci, integer(0), info = "d_av against the interval")
  # Both kinds of pairs were exercised.
  expect_gt(both[["sig"]], 15); expect_gt(both[["ns"]], 15)
})

test_that("Games-Howell with two groups keeps the individual interval", {
  # qtukey(conf, 2, df) / sqrt(2) is qt(1 - alpha / 2, df): no adjustment.
  expect_equal(conf_from_crit(qtukey(0.95, 2, 7.3) / sqrt(2), 7.3), 0.95,
               tolerance = 1e-6)
  d <- sim_groups(n = c(5, 7), mean = c(0, 1), sd = c(1, 2), seed = 4)
  ph <- posthoc_games_howell(d)
  a <- d$y[d$g == "a"]; b <- d$y[d$g == "b"]
  expect_equal(c(ph$ES_low, ph$ES_high), d_av_ci(a, b, 0.95)$ci, tolerance = 1e-6)
  expect_true(is.na(conf_from_crit(NA, 3)))
})

test_that("the noncentral t interval keeps its decision beyond |t| = 30", {
  # Up to 2.3 a normal approximation took over at |t| > 30 and could put the
  # lower limit below zero with few degrees of freedom (t = 31, df = 2: -6.2
  # at the Games-Howell level of five groups; the exact limit is 2.64).
  for (df in c(2, 3, 5, 10)) for (t in c(31, 50, 300, 2000)) {
    for (conf in c(0.95, 0.99, 0.9995)) {
      ci <- ncp_t_ci(t, df, conf)
      expect_identical(ci[1] > 0, pt(t, df) > 1 - (1 - conf) / 2,
                       info = paste(df, t, conf))
      expect_true(ci[1] < t && t < ci[2])
      expect_equal(ncp_t_ci(-t, df, conf), -rev(ci), tolerance = 1e-6)
    }
  }
  q <- qtukey(0.95, 5, 2) / sqrt(2)
  expect_equal(ncp_t_ci(31, 2, conf_from_crit(q, 2))[1], 2.639, tolerance = 1e-3)
  # pt_nc() is pt() where pt() is accurate, and continuous across the switch.
  expect_equal(pt_nc(40, 6, 30), pt(40, 6, 30))
  expect_equal(pt_nc(45, 6, 37.2), pt(45, 6, 37.2), tolerance = 1e-5)
  expect_equal(pt_nc(-80, 6, -45), 1 - pt_nc(80, 6, 45), tolerance = 1e-8)
  # Checked by simulation: P(T <= 100) at df = 10, ncp = 53.63 is 0.984
  # (pt() says 0.975).
  expect_equal(pt_nc(100, 10, 53.6301), 0.984, tolerance = 2e-3)
})

test_that("partial eta squared: its interval uses the total N of the model, as MBESS", {
  lam <- ncp_f_ci(5, 2, 18)
  # 2 x 3 with four units per cell: N = 24, 18 df of error.
  expect_equal(partial_eta2_ci(5, 2, 18, 24)$ci, lam / (lam + 24))
  expect_equal(partial_eta2_ci(5, 2, 18, 24)$estimate, 10 / 28)
  # In one factor N = df1 + df2 + 1: the same as up to 2.0.0.
  lam1 <- ncp_f_ci(5, 2, 20)
  expect_equal(partial_eta2_ci(5, 2, 20, 23)$ci, lam1 / (lam1 + 23))
  # The table of two factors: N is the number of units of the model.
  set.seed(8)
  d <- data.frame(A = rep(c("a1", "a2"), each = 12), B = rep(rep(c("b1", "b2", "b3"), each = 4), 2))
  d$y <- rnorm(24) + (d$A == "a2") * 0.8
  tw <- two_way_anova(d, "y", "A", "B")
  t <- tw$table[tw$table$Term_key == "main1", ]
  l <- ncp_f_ci(t$F_classical, t$Df, t$Df_res_classical)
  expect_equal(c(t$PE2_low, t$PE2_high), l / (l + 24))
  expect_false(isTRUE(all.equal(c(t$PE2_low, t$PE2_high), l / (l + t$Df + t$Df_res_classical + 1))))
})

test_that("Holm families: effect-size intervals at the Bonferroni level", {
  d <- sim_groups(n = c(10, 10, 10, 10), mean = c(0, 1, 0.5, 1.5), seed = 8)
  lv <- levels(d$g); parts <- split(d$y, d$g)
  m <- 6; cb <- 1 - 0.05 / m
  mw <- posthoc_mann_whitney(d)
  expect_identical(unique(mw$ES_CI_type), "bonferroni")
  expect_equal(unique(mw$ES_conf), cb)
  ps <- prob_superiority(parts$a, parts$b, conf = cb)$ci
  expect_equal(c(mw$ES_low[1], mw$ES_high[1]), ps)
  yu <- posthoc_yuen(d)
  expect_equal(unique(yu$ES_conf), cb)
  akp <- akp_d_ci(parts$a, parts$b, conf = cb, seed = 1234)$ci
  expect_equal(c(yu$ES_low[1], yu$ES_high[1]), akp)
  # (Against the control, d_av goes at the individual level of the maximum
  # |t| and excludes zero with its interval: test-comparaciones.R.)
  # the canonical columns of every pairwise table
  canon <- c("Group_1", "Group_2", "Contrast", "Est_type", "Estimate", "CI_low",
             "CI_high", "CI_type", "Statistic", "df", "P_adjusted", "ES_type",
             "Effect_size", "ES_low", "ES_high", "ES_CI_type", "ES_conf", "Method",
             "CI_low_open", "CI_high_open")
  expect_identical(canon, names(mw))
  expect_identical(canon, names(posthoc_games_howell(d)))
  expect_identical(canon, names(posthoc_welch_maxt(d, 0.95, control_pairs(lv))))
})

test_that("the pairwise table says the level of each effect-size interval", {
  st <- analyse_family(gh_data(), "y", "g", n_perm = 0)
  es <- table_posthoc(st, "es")[[tr("tbl_effect_ci", "es")]]
  en <- table_posthoc(st, "en")[[tr("tbl_effect_ci", "en")]]
  expect_true(all(grepl("(IC 95 % simultáneo)", es, fixed = TRUE)))
  expect_true(all(grepl("(95% simultaneous CI)", en, fixed = TRUE)))
  d <- sim_groups(n = c(6, 6, 6, 6), mean = c(0, 1, 2, 3), seed = 2)
  st <- analyse_family(d, "y", "g", estimand = "rank", n_perm = 0)
  es <- table_posthoc(st, "es")[[tr("tbl_effect_ci", "es")]]
  en <- table_posthoc(st, "en")[[tr("tbl_effect_ci", "en")]]
  expect_true(all(grepl("(IC 99,2 % Bonferroni)", es, fixed = TRUE)))
  expect_true(all(grepl("(99.2% Bonferroni CI)", en, fixed = TRUE)))
  # No interval, or results saved before 2.4.0: no level.
  expect_identical(es_ci_note(NA, NA, "bonferroni", 0.99, "es"), "")
  expect_identical(es_ci_note(c(0.1, 0.2), c(1, 2), NULL, NULL, "en"), c("", ""))
  st$posthoc$ES_CI_type <- NULL; st$posthoc$ES_conf <- NULL
  expect_false(any(grepl("Bonferroni CI", table_posthoc(st, "en")[[tr("tbl_effect_ci", "en")]])))
})

test_that("the texts no longer promise what Games-Howell did not do", {
  for (lang in c("es", "en")) {
    expect_match(tr("rat_es_d_av", lang),
                 if (lang == "es") "mismo ajuste" else "same adjustment", fixed = TRUE)
    means <- EXPLANATIONS$effect_size[[lang]]$means
    expect_match(means, "Games-Howell", fixed = TRUE)
    expect_match(means, "Bonferroni", fixed = TRUE)
  }
  st <- analyse_family(gh_data(), "y", "g", n_perm = 0)
  for (lang in c("es", "en")) {
    m <- es_methods_sentence(st, 95, lang)
    expect_match(m, tr("meth_es_adj_gh", lang, conf = 95), fixed = TRUE)
    expect_no_match(m, tr("meth_es_adj_bonf", lang), fixed = TRUE)
  }
  d <- sim_groups(n = c(6, 6, 6), mean = c(0, 1, 2), seed = 3)
  st <- analyse_family(d, "y", "g", estimand = "rank", n_perm = 0)
  for (lang in c("es", "en")) {
    m <- es_methods_sentence(st, 95, lang)
    expect_match(m, tr("meth_es_adj_bonf", lang), fixed = TRUE)
    expect_match(m, tr("meth_es_adj_border", lang,
                       what = tr("meth_es_what_prob_superiority", lang)), fixed = TRUE)
    expect_no_match(m, tr("meth_es_adj_gh", lang, conf = 95), fixed = TRUE)
    expect_no_match(m, "[{][a-z_]+[}]")
  }
  # Two groups: no pairwise family, no extra sentence.
  st <- analyse_family(sim_groups(n = c(5, 5)), "y", "g", n_perm = 0)
  expect_null(pairwise_es_sentence(st, 95, "en"))
})
## --- El intervalo de Newcombe de la probabilidad de superioridad ---------------------

test_that("Newcombe's interval always contains the probability of superiority", {
  # Complete separation with 3 against 3: PS = 1, and the interval reaches it.
  # (Since N8 the reported interval is widened to 0.5 here, because the
  # exact test cannot reject with 3 + 3: Newcombe's own interval is checked.)
  ps <- prob_superiority(1:3, 4:6)
  expect_identical(ps$estimate, 1)
  expect_identical(ps$ci[2], 1)
  expect_true(ps$widened)
  expect_equal(ps$ci[1], 0.5)
  nc <- newcombe_ps_ci(1, 3, 3)
  expect_equal(nc[1], 0.5010188, tolerance = 1e-6)
  expect_equal(ps$r_ci, 2 * ps$ci - 1)
  # Swapping the groups swaps the interval.
  sw <- prob_superiority(4:6, 1:3)
  expect_identical(sw$estimate, 0)
  expect_equal(sw$ci, 1 - rev(ps$ci), tolerance = 1e-9)
  expect_equal(newcombe_ps_ci(0, 3, 3), 1 - rev(nc), tolerance = 1e-9)
  # At the lower end of the interval the score statistic equals z^2.
  z <- stats::qnorm(0.975); th <- nc[1]; n <- 3
  v <- th * (1 - th) / (n * n) * (1 + (n - 1) * ((1 - th) / (2 - th) + th / (1 + th)))
  expect_equal((1 - th)^2 / v, z^2, tolerance = 1e-6)
  # All ties: PS = 0.5, in the middle of a symmetric interval.
  tie <- prob_superiority(rep(1, 4), rep(1, 4))
  expect_identical(tie$estimate, 0.5)
  expect_equal(sum(tie$ci), 1, tolerance = 1e-9)

  set.seed(20260924)
  for (i in 1:60) {
    n1 <- sample(2:12, 1); n2 <- sample(2:12, 1)
    x1 <- round(stats::rnorm(n1), 1)
    x2 <- round(stats::rnorm(n2, stats::runif(1, -3, 3)), 1)
    r <- prob_superiority(x1, x2, conf = sample(c(0.9, 0.95, 0.99), 1))
    expect_true(r$ci[1] <= r$estimate && r$estimate <= r$ci[2], info = i)
    expect_true(r$ci[1] >= 0 && r$ci[2] <= 1, info = i)
    expect_true(r$ci[1] < r$ci[2], info = i)
  }
  # A wider confidence level gives a wider interval.
  w90 <- newcombe_ps_ci(0.7, 6, 7, 0.90); w99 <- newcombe_ps_ci(0.7, 6, 7, 0.99)
  expect_true(w99[1] < w90[1] && w90[2] < w99[2])
  # No data, no interval.
  expect_true(all(is.na(prob_superiority(numeric(0), 1:3)$ci)))
})

test_that("Newcombe's interval matches the closed form and covers the true value", {
  # The same variance written as in the modified Wald interval built on it,
  # V = theta (1 - theta) / (n1 n2) * [2N - 1 - (3N - 3) / ((2 - theta)(1 + theta))]
  # with N = (n1 + n2) / 2: both ends of the interval solve
  # (PS - theta)^2 = z^2 V(theta) with this form too.
  closed <- function(th, n1, n2) {
    N <- (n1 + n2) / 2
    th * (1 - th) / (n1 * n2) * (2 * N - 1 - (3 * N - 3) / ((2 - th) * (1 + th)))
  }
  z <- stats::qnorm(0.975)
  for (case in list(c(0.8, 5, 7), c(0.3, 4, 4), c(0.55, 12, 3), c(1, 3, 3))) {
    ci <- newcombe_ps_ci(case[1], case[2], case[3])
    for (th in ci[ci > 0 & ci < 1]) {
      expect_equal((case[1] - th)^2 / closed(th, case[2], case[3]), z^2,
                   tolerance = 1e-6, info = paste(case, collapse = " "))
    }
  }
  # One unit per group: the lower end at PS = 1 is 1 / (1 + z^2).
  expect_equal(newcombe_ps_ci(1, 1, 1)[1], 1 / (1 + z^2), tolerance = 1e-9)

  # Coverage: normal groups one SD apart (true PS = pnorm(1 / sqrt(2))), 8
  # against 8; a 95 % interval should cover the true value about 95 % of the
  # time (Newcombe reports coverage close to nominal for this method).
  set.seed(505)
  truth <- stats::pnorm(1 / sqrt(2))
  hits <- vapply(1:400, function(i) {
    ci <- prob_superiority(stats::rnorm(8), stats::rnorm(8, 1))$ci
    ci[1] <= truth && truth <= ci[2]
  }, logical(1))
  expect_true(mean(hits) > 0.92 && mean(hits) < 0.99, info = mean(hits))
})

## --- Épsilon² ajustado y la PS con 3 + 3 (N8) ----------------------------------------

test_that("the adjusted rank epsilon squared is unbiased under no effect", {
  set.seed(11)
  g <- factor(rep(1:3, each = 3))
  e0 <- replicate(2000, epsilon2_rank(stats::rnorm(9), g, adjust = FALSE))
  # before: a mean of 0.26; after: the untruncated estimator is unbiased
  # (E[H] = k - 1), and truncating at 0 leaves a small positive mean
  u <- (e0 * (9 - 1) - 2) / (9 - 3)       # H / (N - 1) = e0
  expect_gt(mean(e0), 0.2)
  expect_lt(abs(mean(u)), 0.03)
  e <- pmax(u, 0)
  expect_lt(mean(e), 0.15)
  expect_true(all(e >= 0))
  # the formula
  y <- c(1, 2, 3, 4, 5, 6, 7, 8, 9)
  H <- stats::kruskal.test(y, g)$statistic
  expect_equal(epsilon2_rank(y, g), unname(max((H - 2) / (9 - 3), 0)))
  # no magnitude label
  expect_true(is.na(effect_magnitude(0.5, "epsilon2_rank")))
  expect_identical(tr("es_epsilon2_rank", "en"), "adjusted ε² (ranks)")
})

test_that("with 3 + 3 units the interval of PS includes 0.5 when the test does not reject", {
  ps <- prob_superiority(c(1, 2, 3), c(7, 8, 9))
  expect_true(isTRUE(ps$widened))
  expect_true(ps$ci[1] <= 0.5)
  # when the test rejects nothing changes
  set.seed(4)
  ps2 <- prob_superiority(1:8, 11:18)
  expect_false(isTRUE(ps2$widened))
  expect_gt(ps2$ci[1], 0.5)
  d <- data.frame(g = rep(c("A", "B"), each = 3), y = c(1, 2, 3, 7, 8, 9))
  f <- analyse_family(d, "y", "g", estimand = "rank", n_perm = 0)
  expect_true(f$global$ES_low <= 0.5)
  expect_true("note_ps_widened" %in% vapply(f$notes, function(n) n$key,
                                            character(1)))
})

## --- El bootstrap con miles de unidades (NC-7) ---------------------------------------

test_that("the bootstrap stays percentile with few units and turns normal with thousands (NC-7)", {
  shift <- function(p) mean(p[[2]]) - mean(p[[1]])
  set.seed(1)
  small <- boot_ci(list(stats::rnorm(30), stats::rnorm(30) + 1), shift)
  expect_identical(small$type, "percentile")
  expect_identical(small$B, BOOT_B)

  n <- boot_percentile_max_n()
  expect_identical(n, floor(BOOT_WORK / BOOT_B))
  big <- boot_ci(list(stats::rnorm(n), stats::rnorm(n) + 1), shift)
  expect_identical(big$type, "normal")
  expect_true(big$B >= BOOT_SE_B[["min"]] && big$B <= BOOT_SE_B[["max"]])
  expect_true(big$ci[1] < 1 && big$ci[2] > 1)
  expect_lt(diff(big$ci), 0.2)
})

test_that("a normal interval of epsilon squared stays inside [0, 1] (NC-7)", {
  set.seed(2)
  y <- stats::rnorm(4000)
  g <- rep(c("a", "b"), each = 2000)
  e <- epsilon2_rank_ci(y, g)
  expect_true(all(is.finite(e$ci)))
  expect_gte(e$ci[1], 0)
  expect_lte(e$ci[2], 1)
})

test_that("the methods say when the bootstrap interval was the normal one (NC-7)", {
  res <- function(N) {
    list(global = data.frame(Test = "kruskal", ES_type = "epsilon2_rank",
                             Effect_size = 0.1, Est_type = NA_character_, N = N,
                             stringsAsFactors = FALSE))
  }
  for (lang in c("es", "en")) {
    clause <- tr("meth_ci_boot_normal", lang, n = boot_percentile_max_n(),
                 bmin = BOOT_SE_B[["min"]], bmax = BOOT_SE_B[["max"]])
    expect_match(es_methods_sentence(res(50000), 95, lang), clause, fixed = TRUE)
    expect_no_match(es_methods_sentence(res(60), 95, lang), clause, fixed = TRUE)
  }
})


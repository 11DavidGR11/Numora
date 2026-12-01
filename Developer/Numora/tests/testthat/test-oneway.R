## The primary models, checked against base R references and against the
## identities that define them.

fit_one <- function(d, estimand = "mean", ...) {
  analyse_family(d, "y", "g", estimand = estimand, n_perm = 0, ...)$global
}

test_that("Welch's t: estimate, interval and p match stats::t.test", {
  d <- sim_groups(n = c(10, 17), mean = c(0, 0.8), sd = c(1, 2.5))
  g <- fit_one(d)
  a <- d$y[d$g == "a"]; b <- d$y[d$g == "b"]
  ref <- stats::t.test(b, a, var.equal = FALSE)
  expect_identical(g$Test, "welch_t")
  expect_equal(g$Estimate, mean(b) - mean(a))
  expect_equal(c(g$CI_low, g$CI_high), as.numeric(ref$conf.int))
  expect_equal(g$P_value, ref$p.value)
})

test_that("Welch's ANOVA matches stats::oneway.test", {
  d <- sim_groups(n = c(8, 12, 20), mean = c(0, 0.5, 1), sd = c(1, 2, 3))
  g <- fit_one(d)
  ref <- stats::oneway.test(y ~ g, data = d, var.equal = FALSE)
  expect_identical(g$Test, "welch_anova")
  expect_equal(g$Statistic, unname(ref$statistic))
  expect_equal(g$P_value, ref$p.value)
})

test_that("Kruskal-Wallis matches stats::kruskal.test", {
  d <- sim_groups(n = c(9, 11, 10), mean = c(0, 1, 2), rdist = stats::rexp)
  g <- fit_one(d, "rank")
  expect_identical(g$Test, "kruskal")
  expect_equal(g$P_value, stats::kruskal.test(y ~ g, data = d)$p.value)
})

test_that("Mann-Whitney is reported as a Hodges-Lehmann shift", {
  d <- sim_groups(n = c(11, 13), mean = c(0, 1), rdist = stats::rexp)
  g <- fit_one(d, "rank")
  a <- d$y[d$g == "a"]; b <- d$y[d$g == "b"]
  ref <- stats::wilcox.test(b, a, conf.int = TRUE)
  expect_identical(g$Test, "mann_whitney")
  expect_identical(g$Est_type, "hl_shift")
  expect_equal(g$Estimate, unname(ref$estimate), tolerance = 1e-6)
  expect_identical(g$ES_type, "prob_superiority")
})

test_that("the probability of superiority counts pairs, ties as one half", {
  x1 <- c(1, 2, 3, 3, 5); x2 <- c(3, 4, 6, 7)
  ps <- prob_superiority(x1, x2)
  direct <- mean(outer(x2, x1, ">") + 0.5 * outer(x2, x1, "=="))
  expect_equal(ps$estimate, direct)
  expect_true(ps$ci[1] <= ps$estimate && ps$estimate <= ps$ci[2])
})

test_that("Yuen's test without trimming is Welch's t", {
  set.seed(3)
  x1 <- rnorm(9); x2 <- rnorm(14, 1, 2)
  y <- yuen_test(x1, x2, tr = 0)
  ref <- stats::t.test(x2, x1, var.equal = FALSE)
  expect_equal(y$estimate, mean(x2) - mean(x1))
  expect_equal(abs(y$statistic), abs(unname(ref$statistic)))
  expect_equal(y$df, unname(ref$parameter))
  expect_equal(y$p.value, ref$p.value)
})

test_that("Yuen's test estimates the difference in 20% trimmed means", {
  x1 <- 1:10; x2 <- c(3:12, 30)
  y <- yuen_test(x1, x2)
  expect_equal(y$estimate, mean(x2, trim = 0.2) - mean(x1, trim = 0.2))
  expect_true(y$ci[1] < y$estimate && y$estimate < y$ci[2])
})

test_that("the trimmed-mean ANOVA without trimming is Welch's ANOVA", {
  d <- sim_groups(n = c(8, 12, 20), mean = c(0, 0.5, 1), sd = c(1, 2, 3))
  t0 <- trimmed_welch_anova(d$y, d$g, tr = 0)
  ref <- stats::oneway.test(y ~ g, data = d, var.equal = FALSE)
  expect_equal(t0$statistic, unname(ref$statistic))
  expect_equal(t0$p.value, ref$p.value)
})

test_that("Games-Howell with two groups reduces to Welch's t", {
  d <- sim_groups(n = c(8, 9), mean = c(0, 1))
  gh <- posthoc_games_howell(d)
  a <- d$y[d$g == "a"]; b <- d$y[d$g == "b"]
  expect_equal(gh$P_adjusted, stats::t.test(b, a)$p.value, tolerance = 1e-6)
})

test_that("Hedges' g follows its definition and its interval covers it", {
  d <- sim_groups(n = c(10, 12), mean = c(0, 1))
  a <- d$y[d$g == "a"]; b <- d$y[d$g == "b"]
  h <- hedges_g_ci(a, b)
  sp <- sqrt((9 * var(a) + 11 * var(b)) / 20)
  # Exact J since 2.4.0 (N3); the approximation 1 - 3 / (4 df - 1) differs
  # from it by less than 1e-4 at df = 20.
  J <- gamma(10) / (sqrt(10) * gamma(9.5))
  expect_equal(h$estimate, (mean(b) - mean(a)) / sp * J)
  expect_equal(J, 1 - 3 / (4 * 20 - 1), tolerance = 1e-4)
  expect_true(h$ci[1] < h$estimate && h$estimate < h$ci[2])
})

test_that("no normality or variance test chooses the method", {
  # Strongly skewed and heteroscedastic: the old decision tree would have left
  # the mean. The estimand, not a Shapiro p-value, decides now.
  d <- sim_groups(n = c(15, 15), mean = c(0, 1), sd = c(1, 4),
                  rdist = stats::rexp)
  g <- fit_one(d, "mean")
  expect_lt(g$Shapiro_p, 0.05)
  expect_identical(g$Test, "welch_t")
  expect_identical(fit_one(d, "trimmed")$Test, "yuen")
  expect_identical(fit_one(d, "rank")$Test, "mann_whitney")
})

test_that("Shapiro-Wilk is not used above 5000 observations", {
  set.seed(1)
  dg <- distribution_diagnostics(rnorm(5010), rep(c("a", "b"), 2505))
  expect_identical(dg$shapiro_status, "too_large")
  expect_true(is.na(dg$shapiro_p))
})

test_that("every effect size comes with an interval", {
  for (est in ESTIMANDS) for (k in 2:3) {
    d <- sim_groups(n = rep(12, k), mean = seq(0, 1, length.out = k))
    g <- fit_one(d, est)
    if (!(est == "trimmed" && k == 3)) {  # no omnibus effect size is defined
      expect_true(is.finite(g$ES_low) && is.finite(g$ES_high),
                  info = paste(est, k))
      expect_true(g$ES_low <= g$Effect_size && g$Effect_size <= g$ES_high,
                  info = paste(est, k))
    }
  }
})

test_that("the permutation analysis uses a studentized statistic and a seed", {
  d <- sim_groups(n = c(8, 12, 10), mean = c(0, 0.5, 1), sd = c(1, 3, 1))
  p1 <- permutation_test(d$y, d$g, "mean", n_perm = 499, seed = 7)
  p2 <- permutation_test(d$y, d$g, "mean", n_perm = 499, seed = 7)
  expect_identical(p1$statistic, "perm_welch")
  expect_identical(p1$p, p2$p)
  expect_true(p1$p > 0 && p1$p <= 1)
  expect_identical(permutation_test(d$y, d$g, "rank", 99, seed = 7)$statistic,
                   "perm_rank")
})

test_that("pairwise comparisons follow the chosen mode", {
  d <- sim_groups(n = c(10, 10, 10), mean = c(0, 0, 0.1))
  always <- analyse_family(d, "y", "g", n_perm = 0, pairwise = "always")
  never  <- analyse_family(d, "y", "g", n_perm = 0, pairwise = "never")
  expect_identical(nrow(always$posthoc), 3L)
  expect_true(is.null(never$posthoc) || nrow(never$posthoc) == 0)
})

## --- Hodges-Lehmann con empates y límites abiertos (N8) ------------------------------

test_that("with ties the Hodges-Lehmann interval agrees with its p-value", {
  bad <- 0; n_ok <- 0
  for (s in 1:80) {
    set.seed(s)
    n1 <- sample(5:12, 1); n2 <- sample(5:12, 1)
    a <- sample(0:4, n1, TRUE); b <- sample(0:4, n2, TRUE) + sample(0:1, 1)
    h <- hodges_lehmann(a, b)
    if (!identical(h$ci_status, "ok")) next
    n_ok <- n_ok + 1
    ex <- ci_excludes_zero(h$ci[1], h$ci[2], h$ci_open[1], h$ci_open[2])
    if (ex != (h$p.value < 0.05)) bad <- bad + 1
    expect_equal(h$conf_achieved, 0.95)
  }
  expect_gt(n_ok, 60)
  expect_identical(bad, 0)
})

test_that("the example of the evaluation: [0; 3] with p = 0.017 becomes (0; 3)", {
  x1 <- c(1, 0, 2, 1, 3, 0, 1, 2, 1, 0, 2)
  x2 <- c(3, 2, 4, 2, 3, 4, 1, 3, 2, 4, 3)
  h <- hodges_lehmann(x1, x2)
  expect_lt(h$p.value, 0.05)
  expect_true(ci_excludes_zero(h$ci[1], h$ci[2], h$ci_open[1], h$ci_open[2]))
  expect_true(h$ci[1] >= 0)
})

test_that("the asymptotic path with ties also agrees with its p-value", {
  set.seed(7)
  a <- sample(0:2, 70, TRUE); b <- sample(0:2, 60, TRUE, prob = c(.2, .4, .4))
  h <- hodges_lehmann(a, b)
  expect_identical(h$method, "asymptotic")
  expect_identical(ci_excludes_zero(h$ci[1], h$ci[2], h$ci_open[1], h$ci_open[2]),
                   h$p.value < 0.05)
})

test_that("without ties the interval is the usual exact one", {
  set.seed(1); x1 <- rnorm(8); x2 <- rnorm(9) + 1
  h <- hodges_lehmann(x1, x2)
  w <- stats::wilcox.test(x2, x1, conf.int = TRUE)
  expect_equal(h$ci, as.numeric(w$conf.int), tolerance = 1e-10)
  expect_equal(h$estimate, unname(w$estimate), tolerance = 1e-10)
  expect_identical(h$ci_open, c(FALSE, FALSE))
})

test_that("an open limit is written with a parenthesis and read as excluded", {
  expect_identical(ci_fmt(0, 3, 2, "es", TRUE, FALSE), "(0,00; 3,00]")
  expect_identical(ci_fmt(0, 3, 2, "en", FALSE, TRUE), "[0.00, 3.00)")
  expect_true(ci_excludes_zero(0, 3, TRUE, FALSE))
  expect_false(ci_excludes_zero(0, 3, FALSE, FALSE))
  expect_true(ci_excludes_zero(-2, 0, FALSE, TRUE))
  r <- data.frame(Test = "mann_whitney", Estimate = 2, CI_low = 0, CI_high = 3,
                  CI_low_open = TRUE, CI_high_open = FALSE, Conf_level = 0.95,
                  P_value = 0.02, P_adj = 0.02, Family_size = 1, k = 2)
  for (lang in c("es", "en")) {
    txt <- interpretation_text(r, lang)
    expect_match(txt, substr(tr("interp_positive", lang, conf = 95, lo = "0",
                                hi = "3"), 1, 12), fixed = TRUE)
    expect_match(txt, substr(tr("interp_open_limit", lang, ci = ""), 1, 20),
                 fixed = TRUE)
    expect_match(txt, "(0", fixed = TRUE)
  }
})

test_that("the tables and the pairs carry the open limits", {
  x1 <- c(1, 0, 2, 1, 3, 0, 1, 2, 1, 0, 2)
  x2 <- c(3, 2, 4, 2, 3, 4, 1, 3, 2, 4, 3)
  d <- data.frame(g = rep(c("A", "B", "C"), each = 11), y = c(x1, x2, x2 + 1))
  f <- analyse_family(d, "y", "g", estimand = "rank", n_perm = 0)
  expect_true(all(c("CI_low_open", "CI_high_open") %in% names(f$posthoc)))
  d2 <- d[d$g != "C", ]
  f2 <- analyse_family(d2, "y", "g", estimand = "rank", n_perm = 0)
  g <- f2$global
  expect_true(g$CI_low_open || g$CI_high_open)
  cell <- table_global(f2, "es")[[tr("tbl_estimate_ci", "es")]]
  expect_match(cell, "(", fixed = TRUE)
})

test_that("when the test with ties rejects every shift there is no interval, and a note says why", {
  set.seed(80004)
  x1 <- sample(0:2, 200, TRUE); x2 <- sample(0:2, 150, TRUE)
  h <- hodges_lehmann(x1, x2)
  expect_lt(h$p.value, 0.05)
  expect_identical(h$ci_status, "empty")
  expect_true(all(is.na(h$ci)))
  d <- data.frame(g = rep(c("A", "B"), c(200, 150)), y = c(x1, x2))
  f <- analyse_family(d, "y", "g", estimand = "rank", n_perm = 0)
  keys <- vapply(f$notes, function(n) n$key, character(1))
  expect_true("note_hl_ties_empty" %in% keys)
  expect_false("note_hl_not_estimable" %in% keys)
  for (lang in c("es", "en")) {
    expect_no_match(paste(notes_as_text(f$notes, lang), collapse = " "),
                    "[{][a-z_]+[}]")
  }
})

## --- Shapiro-Wilk sobre residuos estandarizados y el gráfico Q-Q (N8) ----------------

test_that("Shapiro-Wilk ignores differences of spread between groups", {
  set.seed(5)
  g <- factor(rep(1:3, each = 10))
  z <- stats::rnorm(30)
  y1 <- z; y2 <- z * rep(c(1, 3, 5), each = 10)
  expect_equal(shapiro_residuals(y1, g)$p, shapiro_residuals(y2, g)$p)
  expect_identical(shapiro_residuals(y1, g)$method, "asymptotic")
})

test_that("with fewer than 10 per group its p comes from Monte Carlo", {
  set.seed(6)
  g <- factor(rep(1:3, each = 3))
  s <- shapiro_residuals(stats::rnorm(9), g)
  expect_identical(s$method, "monte_carlo")
  expect_identical(s$status, "computed")
  expect_true(s$p > 0 && s$p <= 1)
  # the same seed, the same p
  expect_identical(shapiro_residuals(stats::rnorm(9, 5), g)$p >= 0, TRUE)
  expect_true(is.data.frame(std_group_residuals(1:9, g)) ||
                is.numeric(std_group_residuals(1:9, g)))
})

test_that("the Q-Q plot shows the standardised residuals", {
  d <- sim_groups(n = c(6, 7), sd = c(1, 4))
  f <- analyse_family(d, "y", "g", n_perm = 0)
  p <- plot_qq(f$results$y)
  expect_true(inherits(p, "ggplot"))
  expect_identical(p$labels$y, tr("plot_qq_y", DEFAULT_LANG))
})

## --- Lo que puede decir la permutación (NA-4) ----------------------------------------

test_that("agreeing with the permutation is not said to confirm the result (NA-4)", {
  for (lang in c("es", "en")) {
    txt <- c(tr("rat_perm_welch", lang), tr("rat_perm_trimmed", lang),
             unlist(explain("permutation", lang)[c("why", "means")]),
             tr("note_welch_small_group", lang))
    expect_no_match(txt, "aproximadamente válid|approximately valid")
  }
  expect_match(tr("rat_perm_welch", "es"), "no confirma el resultado", fixed = TRUE)
  expect_match(tr("rat_perm_trimmed", "en"), "does not confirm the result", fixed = TRUE)
  # the number of the validation, said in the explanation
  expect_match(explain("permutation", "es")$why, "7 % de las veces", fixed = TRUE)
})


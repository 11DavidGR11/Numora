## N5 (Numora 2.4.0): with two groups and several responses, the interval of
## the difference (and of its effect size) carries the same adjustment as its
## p-value. Until then the p was corrected within the family (Holm, m = 3) and
## the interval was the unadjusted 95 % one: in the demonstration data,
## measurement_1 read 7.3 [1.4; 13.2], p = 0.017, corrected 0.051, and the
## sentence said that the interval excluded zero while the letters said "a a".
## Simulation: Developer/Numora/tests/simulation/n5/.

excl0 <- function(lo, hi) lo > 0 | hi < 0

demo_fam <- analyse_family(make_demo_data(), paste0("measurement_", 1:3),
                           "group", n_perm = 0)

test_that("the demonstration example: the interval goes to the Bonferroni level", {
  g <- demo_fam$global
  r <- g[g$Parameter == "measurement_1", ]
  expect_equal(r$P_value, 0.01698951, tolerance = 1e-6)
  expect_equal(r$P_adj, 0.05096853, tolerance = 1e-6)
  expect_identical(r$P_adjust_method, "holm")
  expect_identical(r$Family_size, 3L)
  expect_equal(r$Conf_level, 1 - 0.05 / 3)
  expect_identical(r$CI_type, "bonferroni")
  # The same interval as Welch at 1 - alpha / m, computed independently.
  d <- make_demo_data()
  d <- d[!is.na(d$measurement_1), ]
  tt <- t.test(d$measurement_1[d$group == "G2"], d$measurement_1[d$group == "G1"],
               conf.level = 1 - 0.05 / 3)
  expect_equal(c(r$CI_low, r$CI_high), as.numeric(tt$conf.int), tolerance = 1e-8)
  expect_false(excl0(r$CI_low, r$CI_high))
  # d_av at the same level.
  expect_equal(r$ES_conf, 1 - 0.05 / 3)
  expect_identical(r$ES_CI_type, "bonferroni")
  x1 <- d$measurement_1[d$group == "G1"]; x2 <- d$measurement_1[d$group == "G2"]
  expect_equal(c(r$ES_low, r$ES_high), d_av_ci(x1, x2, 1 - 0.05 / 3)$ci,
               tolerance = 1e-8)
  expect_false(excl0(r$ES_low, r$ES_high))
  # Every tested two-group response of the family, the same level.
  expect_true(all(abs(g$Conf_level - (1 - 0.05 / 3)) < 1e-12))
})

test_that("the demonstration example: sentence, letters and p say the same", {
  r <- demo_fam$global[demo_fam$global$Parameter == "measurement_1", ]
  for (lang in c("es", "en")) {
    txt <- interpretation_text(r, lang, alpha = 0.05)
    expect_identical(txt, tr("interp_includes_zero", lang, conf = 98.3,
                             lo = ci_lim_fmt(r$CI_low, 1, lang),
                             hi = ci_lim_fmt(r$CI_high, 1, lang)))
  }
  expect_match(interpretation_text(r, "es"), "98,3 % (-0,02 a 14,6)", fixed = TRUE)
  lt <- demo_fam$desc$Letter[demo_fam$desc$Parameter == "measurement_1"]
  expect_identical(lt, c("a", "a"))
  expect_true(r$P_adj >= 0.05)
})

test_that("the global table and the card say the level of the interval (ES/EN)", {
  es <- table_global(demo_fam, "es")
  en <- table_global(demo_fam, "en")
  expect_identical(es[[5]][1],
                   "diferencia de medias (G2 − G1): 7,3 [-0,02; 14,6] (IC 98,3 % Bonferroni)")
  expect_identical(en[[5]][1],
                   "difference in means (G2 − G1): 7.3 [-0.02, 14.6] (98.3% Bonferroni CI)")
  expect_match(es[[9]][1], "(IC 98,3 % Bonferroni)", fixed = TRUE)
  expect_match(en[[9]][1], "(98.3% Bonferroni CI)", fixed = TRUE)
  expect_match(es[[8]][1], "0,051 (Holm, m = 3)", fixed = TRUE)
  html_es <- result_cards_html(demo_fam, "es")
  html_en <- result_cards_html(demo_fam, "en")
  expect_match(html_es, "IC 98,3 % (Bonferroni)", fixed = TRUE)
  expect_match(html_en, "98.3% CI (Bonferroni)", fixed = TRUE)
  expect_match(html_es, "(IC 98,3 % Bonferroni)", fixed = TRUE)
  expect_false(grepl("[1,4; 13,2]", html_es, fixed = TRUE))
})

test_that("a limit that rounds to zero keeps its sign", {
  expect_identical(ci_lim_fmt(-0.0227, 1, "es"), "-0,02")
  expect_identical(ci_lim_fmt(c(0.0004, 3.14159, 0, NA), 2, "en"),
                   c("0.0004", "3.14", "0.00", "-"))
  expect_identical(ci_fmt(-0.0227, 14.6, 1, "en"), "[-0.02, 14.6]")
})

## The loops of seeds below check the interval against the p of the family;
## the planning of the next trial (mde_planning(), nine tenths of the time of
## each analyse_family()) is left out of them, as it changes neither.
no_planning <- function(fun) with_replaced("mde_planning", function(...) NULL, fun)

## Three responses whose raw p-values are near given targets.
three_responses <- function(p_target, n = 8, seed = 1) {
  set.seed(seed)
  d <- data.frame(g = factor(rep(c("a", "b"), each = n)))
  for (j in seq_along(p_target)) {
    x1 <- rnorm(n); x2 <- rnorm(n)
    # Shift the second group so that Welch gives exactly the target p.
    base <- x2 - mean(x2) + mean(x1)
    f <- function(s) t.test(base + s, x1)$p.value - p_target[j]
    s <- uniroot(f, c(0, 20), tol = 1e-12)$root
    d[[paste0("y", j)]] <- c(x1, base + s)
  }
  d
}

test_that("Holm significant with zero inside the Bonferroni interval: the sentence says so", {
  # Holm: 3 x 0.004, 2 x 0.02 = 0.04 < 0.05; Bonferroni 3 x 0.02 = 0.06.
  d <- three_responses(c(0.004, 0.02, 0.4))
  f <- analyse_family(d, c("y1", "y2", "y3"), "g", n_perm = 0)
  r <- f$global[f$global$Parameter == "y2", ]
  expect_equal(r$P_value, 0.02, tolerance = 1e-6)
  expect_lt(r$P_adj, 0.05)
  expect_false(excl0(r$CI_low, r$CI_high))
  expect_identical(f$desc$Letter[f$desc$Parameter == "y2"], c("b", "a"))
  es <- interpretation_text(r, "es", alpha = 0.05)
  en <- interpretation_text(r, "en", alpha = 0.05)
  expect_match(es, "Con la corrección de Holm la p corregida (p = 0,040) queda por debajo de 0,05",
               fixed = TRUE)
  expect_match(en, "With the Holm correction the corrected p (p = 0.040) is below 0.05",
               fixed = TRUE)
  # The first one: both agree, and nothing is added.
  r1 <- f$global[f$global$Parameter == "y1", ]
  expect_true(excl0(r1$CI_low, r1$CI_high))
  expect_false(grepl("Holm", interpretation_text(r1, "es"), fixed = TRUE))
  # The reverse cannot happen: an interval without zero implies Holm p < alpha.
  bad <- no_planning(function() {
    out <- integer(0)
    for (seed in 1:40) {
      dd <- three_responses(runif(3, 0.001, 0.08), seed = seed)
      ff <- analyse_family(dd, c("y1", "y2", "y3"), "g", n_perm = 0)
      ex <- excl0(ff$global$CI_low, ff$global$CI_high)
      if (!all(ff$global$P_adj[ex] < 0.05)) out <- c(out, seed)
    }
    out
  })
  expect_identical(bad, integer(0), info = "seeds where an interval without zero has p_adj >= alpha")
})

test_that("Bonferroni and Benjamini-Hochberg: the interval excludes zero exactly when p_adj < alpha", {
  run <- no_planning(function() {
    both <- c(sig = 0L, ns = 0L); bad <- character(0)
    for (seed in 1:60) {
      set.seed(seed)
      dd <- three_responses(runif(3, 0.001, 0.1), n = 4 + seed %% 5, seed = seed)
      for (meth in c("bonferroni", "BH")) {
        roles <- if (meth == "BH") c(y1 = "exploratory", y2 = "exploratory",
                                     y3 = "exploratory")
        ff <- analyse_family(dd, c("y1", "y2", "y3"), "g", n_perm = 0,
                             roles = roles,
                             adjust = c(confirmatory = meth, exploratory = "BH"))
        gg <- ff$global
        sig <- gg$P_adj < 0.05
        R <- sum(sig)
        lev <- if (meth == "BH") 1 - max(1, R) * 0.05 / 3 else 1 - 0.05 / 3
        ok <- c(ci = identical(excl0(gg$CI_low, gg$CI_high), sig),
                es = identical(excl0(gg$ES_low, gg$ES_high), sig),
                level = isTRUE(all.equal(gg$Conf_level, rep(lev, 3))),
                type = identical(unique(gg$CI_type), if (meth == "BH") "fcr" else "bonferroni"))
        if (!all(ok)) bad <- c(bad, paste(meth, "seed", seed, paste(names(ok)[!ok], collapse = "+")))
        both <- both + c(sum(sig), sum(!sig))
      }
    }
    list(both = both, bad = bad)
  })
  expect_identical(run$bad, character(0))
  expect_gt(run$both[["sig"]], 30); expect_gt(run$both[["ns"]], 30)
  # The FCR level in the table, in both languages.
  dd <- three_responses(c(0.001, 0.01, 0.5))
  ff <- analyse_family(dd, c("y1", "y2", "y3"), "g", n_perm = 0,
                       roles = c(y1 = "exploratory", y2 = "exploratory",
                                 y3 = "exploratory"))
  expect_equal(ff$global$Conf_level[1], 1 - 2 * 0.05 / 3)
  expect_match(table_global(ff, "es")[[5]][1], "(IC 96,7 % ajustado a la FCR)", fixed = TRUE)
  expect_match(table_global(ff, "en")[[5]][1], "(96.7% FCR-adjusted CI)", fixed = TRUE)
})

test_that("a family of one, and three groups, keep the 95 % interval", {
  d <- three_responses(c(0.02, 0.3))
  f1 <- analyse_family(d, "y1", "g", n_perm = 0)
  expect_equal(f1$global$Conf_level, 0.95)
  expect_true(is.na(f1$global$CI_type))
  expect_false(grepl("Bonferroni", table_global(f1, "es")[[5]], fixed = TRUE))
  # Two responses in different families: each is a family of one.
  f2 <- analyse_family(d, c("y1", "y2"), "g", n_perm = 0,
                       roles = c(y1 = "primary", y2 = "secondary"))
  expect_equal(f2$global$Conf_level, c(0.95, 0.95))
  # Three groups: the family corrects the global test; the pairs keep the
  # correction of their method within the response and, with two responses
  # in the family, are at alpha / 2 (Numora 1.2.0 and 1.2.1, NA-3).
  d3 <- sim_groups(n = c(5, 5, 5), mean = c(0, 1, 2), seed = 3)
  d3$z <- d3$y + rnorm(15)
  f3 <- analyse_family(d3, c("y", "z"), "g", n_perm = 0)
  expect_true(all(is.na(f3$global$CI_type)))
  expect_identical(unique(f3$posthoc$CI_type), "simultaneous")
  expect_equal(unique(f3$posthoc$ES_conf), 1 - 0.05 / 2)
  expect_identical(unique(f3$posthoc$Family_m), 2L)
  expect_null(f3$posthoc$Family_pairs)
})

test_that("the other estimands and the control block go to the same level", {
  d <- three_responses(c(0.01, 0.03, 0.2), n = 12)
  ft <- analyse_family(d, c("y1", "y2", "y3"), "g", n_perm = 0,
                       estimand = "trimmed")
  expect_equal(ft$global$Conf_level, rep(1 - 0.05 / 3, 3))
  x1 <- d$y1[d$g == "a"]; x2 <- d$y1[d$g == "b"]
  expect_equal(c(ft$global$CI_low[1], ft$global$CI_high[1]),
               yuen_test(x1, x2, conf = 1 - 0.05 / 3)$ci, tolerance = 1e-8)
  fr <- analyse_family(d, c("y1", "y2", "y3"), "g", n_perm = 0, estimand = "rank")
  expect_true(all(fr$global$Conf_level >= 1 - 0.05 / 3 - 1e-9))
  expect_identical(unique(fr$global$ES_CI_type), "bonferroni")
  # Two groups with a control: the percent change and the difference at the
  # level of the family, with the p of the family.
  fc <- analyse_family(d, c("y1", "y2", "y3"), "g", n_perm = 0,
                       reference = "a", comparisons = "control")
  ct <- fc$control
  expect_equal(ct$Conf_level, rep(1 - 0.05 / 3, 3))
  expect_equal(c(ct$CI_low[1], ct$CI_high[1]),
               c(fc$global$CI_low[1], fc$global$CI_high[1]), tolerance = 1e-8)
  expect_equal(ct$P_adjusted, fc$global$P_adj)
  expect_identical(ct$m, rep(3L, 3))
  expect_match(table_control(fc, "es")[[7]][1], "(Holm, m = 3)", fixed = TRUE)
  expect_equal(unname(pct_change_ci(x1, x2, 1 - 0.05 / 3)$ci),
               c(ct$Pct_low[1], ct$Pct_high[1]), tolerance = 1e-8)
  # The sensitivity analysis reads the corrected p of the two-group contrast.
  rc <- response_contrasts(fc, "y2")
  expect_equal(rc$P, fc$global$P_adj[2])
})

test_that("rationale, methods, help and record say how the interval was adjusted", {
  d <- three_responses(c(0.004, 0.02, 0.4))
  st <- run_analysis(d, one_way_vars(responses = c("y1", "y2", "y3")),
                     source_name = "t.csv")
  rat <- vapply(st$oneway$results$y1$rationale, `[[`, "", "key")
  expect_true("rat_family_ci_bonferroni" %in% rat)
  for (lang in c("es", "en")) {
    m <- methods_paragraph(st, lang)
    expect_match(m, tr("meth_family_ci_bonf", lang), fixed = TRUE)
    expect_match(m, tr("meth_family_ci_holm", lang), fixed = TRUE)
    h <- paste(unlist(explain("multiplicity", lang)), collapse = " ")
    expect_match(h, "Strassburger & Bretz, 2008", fixed = TRUE)
    expect_match(h, "Benjamini & Yekutieli, 2005", fixed = TRUE)
    expect_match(h, "1 − α/m", fixed = TRUE)
  }
  used <- report_refs_used(st)
  expect_true("strassburger2008" %in% used)
  expect_false("benjamini2005" %in% used)
})

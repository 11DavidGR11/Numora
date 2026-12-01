## Hypothesis families, the sensitivity scenarios and the rule that no
## observation leaves the primary analysis because of its value.

four_responses <- function(seed = 2) {
  set.seed(seed)
  n <- c(12, 14, 13)
  g <- factor(rep(c("a", "b", "c"), n))
  shift <- rep(c(0, 0.6, 1.2), n)
  data.frame(g = g, y1 = rnorm(sum(n)) + shift, y2 = rnorm(sum(n)) + shift / 2,
             y3 = rnorm(sum(n)), y4 = rexp(sum(n)) + shift / 3)
}

test_that("Holm is applied within the confirmatory family and BH within the exploratory one", {
  d <- four_responses()
  st <- run_analysis(d, one_way_vars(responses = c("y1", "y2", "y3", "y4")),
                     analysis_options(roles = list(y3 = "exploratory",
                                                   y4 = "exploratory")))
  g <- st$oneway$global
  prim <- g$Family == "primary"; expl <- g$Family == "exploratory"
  expect_equal(g$P_adj[prim], p.adjust(g$P_value[prim], "holm"))
  expect_equal(g$P_adj[expl], p.adjust(g$P_value[expl], "BH"))
  expect_identical(unique(g$Family_size[prim]), 2L)
  expect_identical(unique(g$P_adjust_method[expl]), "BH")
})

test_that("a family of one hypothesis is not adjusted", {
  d <- four_responses()
  st <- run_analysis(d, one_way_vars(responses = c("y1", "y2")),
                     analysis_options(roles = list(y2 = "secondary")))
  g <- st$oneway$global
  expect_equal(g$P_adj, g$P_value)
})

test_that("sensitivity scenarios are classified against the primary interval", {
  expect_identical(sens_status(1.1, 0.6, 1.6, 1, 0.5, 1.5), "sens_consistent")
  expect_identical(sens_status(2.0, 1.5, 2.5, 1, 0.5, 1.5), "sens_shifted")
  expect_identical(sens_status(-1, -1.5, -0.5, 1, 0.5, 1.5), "sens_reversed")
  expect_identical(sens_status(NA, NA, NA, 1, 0.5, 1.5), "sens_not_evaluable")
})

test_that("an extreme observation stays in the primary analysis", {
  d <- sim_groups(n = c(15, 15), mean = c(0, 0.5))
  d$y[3] <- 25
  st <- run_analysis(d, one_way_vars())
  expect_identical(st$oneway$global$N, 30L)
  expect_identical(nrow(st$data), 30L)
  expect_true("extremes_excluded" %in% st$sensitivity$scenarios)
  # the mean is sensitive to it, so a robust analysis is added and explained
  expect_true(isTRUE(st$oneway$global$Sens_flag))
  keys <- vapply(st$oneway$results$y$rationale, `[[`, "", "key")
  expect_true(all(c("rat_robust_added", "rat_robust_retained") %in% keys))
})

test_that("every scenario reports estimate, interval, p, n and the share excluded", {
  d <- sim_groups(n = c(15, 15), mean = c(0, 0.5))
  d$y[3] <- 25
  st <- run_analysis(d, one_way_vars())
  long <- st$sensitivity$long
  expect_true(all(c("Scenario", "Estimate", "CI_low", "CI_high", "P", "N",
                    "Pct_excluded", "Status") %in% names(long)))
  ex <- long[long$Scenario == "extremes_excluded", ]
  expect_identical(ex$N, 29L)
})

test_that("QC exclusions make the full data a sensitivity scenario", {
  d <- sim_groups(n = c(15, 15), mean = c(0, 0.5))
  kept <- d[-(1:2), ]
  st <- run_analysis(kept, one_way_vars(), raw = d,
                     exclusions = list(manual = 1:2,
                                       manual_reason = "instrument_failure"))
  expect_identical(st$oneway$global$N, 28L)
  expect_true("full_data" %in% st$sensitivity$scenarios)
  expect_identical(st$sensitivity$long$N[st$sensitivity$long$Scenario == "full_data"],
                   30L)
})

test_that("a sensitivity filter never changes the primary analysis", {
  d <- sim_groups(n = c(20, 20), mean = c(0, 0.7))
  d$cond <- d$g
  f <- list(enabled = TRUE, role = "sensitivity", ref = "y", by = "cond",
            method = "tail", n_tail = 10, threshold = NA, k = 3.5)
  with_f <- run_analysis(d, one_way_vars(), filter = f)
  without <- run_analysis(d, one_way_vars())
  expect_equal(with_f$oneway$global$P_value, without$oneway$global$P_value)
  expect_true("filter" %in% with_f$sensitivity$scenarios)
  expect_identical(with_f$sensitivity$long$N[with_f$sensitivity$long$Scenario == "filter"],
                   20L)
})

test_that("exclusions need a documented reason", {
  expect_true(valid_reason("instrument_failure"))
  expect_false(valid_reason(""))
  expect_false(valid_reason(NULL))
  expect_false(valid_reason("because it looked odd"))
})

## --- Los pares corregidos entre las respuestas de la familia (NA-3, NA-17, NC-3) -----
## Medias: cada respuesta a α/m con Games-Howell (decisión del 05-10-2026,
## opción B); medias recortadas y rangos: Holm sobre todos los pares.

fam_three <- function(seed = 3, k = 4, n = 5) {
  set.seed(seed)
  lv <- LETTERS[seq_len(k)]
  data.frame(g = rep(lv, each = n),
             y1 = stats::rnorm(k * n) + rep(c(0, 0, 1, 2.5)[seq_len(k)], each = n),
             y2 = stats::rnorm(k * n), y3 = stats::rnorm(k * n), stringsAsFactors = FALSE)
}

#' The unadjusted p of every pair of the three responses, each with its own
#' test, in the order of the pairwise table.
fam_raw <- function(d, estimand = "trimmed", conf = 1 - 0.05 / 18) {
  unlist(lapply(c("y1", "y2", "y3"), function(v) {
    dd <- data.frame(y = d[[v]], g = factor(d$g))
    suppressWarnings(posthoc_for(estimand, dd, conf, 1234, "all", adjust = FALSE))$P_adjusted
  }))
}

test_that("pairs of means: Games-Howell at alpha / 3 in each of three primary responses (NA-3)", {
  d <- fam_three()
  fam <- analyse_family(d, c("y1", "y2", "y3"), "g", n_perm = 0)
  ph <- fam$posthoc
  for (v in c("y1", "y2", "y3")) {
    dd <- data.frame(y = d[[v]], g = factor(d$g))
    gh1 <- posthoc_games_howell(dd, 0.95)
    gh3 <- posthoc_games_howell(dd, 1 - 0.05 / 3)
    x <- ph[ph$Parameter == v, ]
    expect_equal(x$P_adjusted, pmin(1, 3 * gh1$P_adjusted), info = v)
    # the simultaneous interval at 1 - alpha / 3: it excludes zero exactly
    # when the adjusted p is below alpha
    expect_equal(c(x$CI_low, x$CI_high), c(gh3$CI_low, gh3$CI_high), info = v)
    expect_identical(x$CI_low > 0 | x$CI_high < 0, x$P_adjusted < 0.05, info = v)
    # and wider than the interval of the response on its own
    expect_true(all(gh3$CI_high - gh3$CI_low > gh1$CI_high - gh1$CI_low), info = v)
  }
  expect_identical(unique(ph$Method), "Games-Howell")
  expect_identical(unique(ph$CI_type), "simultaneous")
  expect_equal(unique(ph$ES_conf), 1 - 0.05 / 3)
  expect_identical(unique(ph$Family_m), 3L)
  expect_null(ph$Family_pairs)
  # the same with a family corrected with Bonferroni
  fb <- analyse_family(d, c("y1", "y2", "y3"), "g", n_perm = 0,
                       adjust = c(confirmatory = "bonferroni", exploratory = "BH"))
  expect_equal(fb$posthoc$P_adjusted, ph$P_adjusted)
  # the letters follow the corrected p
  let <- stats::setNames(fam$results$y1$desc$Letter, fam$results$y1$desc$Group)
  expect_false(identical(let[["A"]], let[["D"]]))
  # what the screen, the report and the methods say
  expect_match(table_posthoc(fam, "es")$Método[1],
               "Games-Howell · α/3 (Bonferroni entre 3 respuestas)", fixed = TRUE)
  expect_match(table_posthoc(fam, "en")$Method[1],
               "Games-Howell · α/3 (Bonferroni across 3 responses)", fixed = TRUE)
  keys <- keys_in(fam$results$y1$notes)
  expect_true("note_pairs_family_mean" %in% keys)
  nt <- fam$results$y1$notes[[which(keys == "note_pairs_family_mean")]]
  expect_match(issue_text(nt, "es"), "se compara a α/3", fixed = TRUE)
  expect_match(issue_text(nt, "es"), "del 98,3 %", fixed = TRUE)
  ms <- pairwise_sentence(fam, "es")
  expect_match(ms, "con el procedimiento de Games-Howell", fixed = TRUE)
  expect_match(ms, "a α/m (Bonferroni entre las m respuestas", fixed = TRUE)
  expect_match(ms, "más potente que Holm sobre todos los pares", fixed = TRUE)
  expect_match(pairwise_sentence(fam, "en"), "at α/m (Bonferroni over the m responses", fixed = TRUE)
  # the planning of the next trial at alpha / (6 pairs x 3 responses)
  expect_identical(unique(fam$planning$m), 18)
  # a single response, or an exploratory family with BH: Games-Howell as is
  one <- analyse_family(d, "y1", "g", n_perm = 0)
  expect_null(one$posthoc$Family_m)
  fx <- analyse_family(d, c("y1", "y2", "y3"), "g", n_perm = 0,
                       roles = c(y1 = "exploratory", y2 = "exploratory", y3 = "exploratory"))
  expect_equal(fx$posthoc$P_adjusted[fx$posthoc$Parameter == "y1"], one$posthoc$P_adjusted)
  expect_match(pairwise_sentence(fx, "en"), "within each response only", fixed = TRUE)
  # a primary family corrected across its responses next to an exploratory one
  mix <- analyse_family(d, c("y1", "y2", "y3"), "g", n_perm = 0,
                        roles = c(y1 = "primary", y2 = "primary", y3 = "exploratory"))
  expect_identical(unique(mix$posthoc$Family_m[mix$posthoc$Parameter == "y1"]), 2L)
  expect_true(all(is.na(mix$posthoc$Family_m[mix$posthoc$Parameter == "y3"])))
})

test_that("trimmed means and ranks: Holm over the 18 pairs of the three responses (NA-3)", {
  d <- fam_three()
  ft <- analyse_family(d, c("y1", "y2", "y3"), "g", n_perm = 0, estimand = "trimmed")
  ph <- ft$posthoc
  raw <- fam_raw(d, "trimmed")
  expect_equal(ph$P_adjusted, stats::p.adjust(raw, "holm"))
  # each pair with Yuen's test, its interval at the Bonferroni level 1 - alpha / 18
  x1 <- d$y1[d$g == "A"]; x2 <- d$y1[d$g == "D"]
  yt <- yuen_test(x1, x2, conf = 1 - 0.05 / 18)
  da <- ph[ph$Parameter == "y1" & ph$Contrast == "D − A", ]
  expect_equal(raw[3], yt$p.value)
  expect_equal(c(da$CI_low, da$CI_high), yt$ci)
  expect_identical(unique(ph$CI_type), "bonferroni")
  expect_equal(unique(ph$ES_conf), 1 - 0.05 / 18)
  expect_identical(unique(ph$Method), "Yuen (Holm)")
  expect_identical(unique(ph$Family_pairs), 18L)
  expect_identical(unique(ph$Family_m), 3L)
  # never less powerful than Bonferroni over the same 18 pairs; an interval
  # without zero always comes with an adjusted p below alpha
  expect_true(all(ph$P_adjusted <= pmin(1, 18 * raw) + 1e-12))
  excl <- ph$CI_low > 0 | ph$CI_high < 0
  expect_true(all(ph$P_adjusted[excl] < 0.05))
  # what the screen, the report and the methods say
  expect_match(table_posthoc(ft, "es")$Método[1], "Yuen · Holm sobre 18 pares de 3 respuestas",
               fixed = TRUE)
  expect_match(table_posthoc(ft, "en")$Method[1], "Yuen · Holm over 18 pairs of 3 responses",
               fixed = TRUE)
  keys <- keys_in(ft$results$y1$notes)
  nt <- ft$results$y1$notes[[which(keys == "note_pairs_family")]]
  expect_match(issue_text(nt, "es"), "Holm sobre los 18 pares de las 3 respuestas", fixed = TRUE)
  expect_match(issue_text(nt, "es"), "del 99,7 % (1 − α/18)", fixed = TRUE)
  ms <- pairwise_sentence(ft, "es")
  expect_match(ms, "Holm sobre todos los pares de todas las respuestas de la familia", fixed = TRUE)
  expect_match(ms, "cada par con la prueba de Yuen", fixed = TRUE)
  expect_match(pairwise_sentence(ft, "en"), "Holm correction over every pair of every response",
               fixed = TRUE)
  # a family with Bonferroni: Bonferroni over the 18
  fb <- analyse_family(d, c("y1", "y2", "y3"), "g", n_perm = 0, estimand = "trimmed",
                       adjust = c(confirmatory = "bonferroni", exploratory = "BH"))
  expect_equal(fb$posthoc$P_adjusted, pmin(1, 18 * raw))
  expect_match(table_posthoc(fb, "es")$Método[1], "Yuen · Bonferroni sobre 18 pares", fixed = TRUE)
  # ranks: with five units per group no Mann-Whitney pair can reach alpha
  # after Holm over the 18 (18 x 2 / choose(10, 5) = 0.14), so since Numora
  # 2.0.0 the pairs of every response go to Dunn with its permutation p (NA-4),
  # with the same Holm over the 18
  fr <- suppressWarnings(analyse_family(d, c("y1", "y2", "y3"), "g", n_perm = 0,
                                        estimand = "rank"))
  expect_true(18 * 2 / choose(10, 5) >= 0.05)
  dunn_raw <- unlist(lapply(c("y1", "y2", "y3"), function(v) {
    dunn_pairs(d[[v]], factor(d$g), utils::combn(levels(factor(d$g)), 2), 1234)$P
  }))
  expect_equal(fr$posthoc$P_adjusted, stats::p.adjust(dunn_raw, "holm"))
  expect_identical(unique(fr$posthoc$Method), "Dunn (Holm)")
  expect_equal(rank_pairs_min_p(fr$results$y1, "rank"), 18 * dunn_min_p(20, 5, 5))
  keys_r <- keys_in(fr$results$y1$notes)
  expect_true("note_rank_pairs_dunn_family" %in% keys_r)
  expect_false("note_rank_pairs_dunn" %in% keys_r)
  # a response with two groups brings its single contrast into the count
  d2 <- d
  d2$y3[d2$g %in% c("C", "D")] <- NA
  f2 <- analyse_family(d2, c("y1", "y2", "y3"), "g", n_perm = 0, estimand = "trimmed")
  expect_identical(f2$global$k, c(4L, 4L, 2L))
  expect_identical(unique(f2$posthoc$Family_pairs), 13L)
})

test_that("pairs of means against a control and their equivalence: alpha / m per response (NA-3, NA-17)", {
  set.seed(5)
  d <- data.frame(g = rep(c("A", "B", "C"), each = 6),
                  y1 = 20 + stats::rnorm(18) + rep(c(0, 0.2, 3), each = 6),
                  y2 = 20 + stats::rnorm(18), stringsAsFactors = FALSE)
  fam <- analyse_family(d, c("y1", "y2"), "g", n_perm = 0, reference = "A",
                        comparisons = "control", tost = TRUE)
  one <- analyse_family(d, "y1", "g", n_perm = 0, reference = "A",
                        comparisons = "control", tost = TRUE)
  c2 <- fam$control[fam$control$Parameter == "y1", ]
  c1 <- one$control
  expect_equal(c2$P_adjusted, pmin(1, 2 * c1$P_adjusted))
  # the maximum |t| at alpha / 2: simultaneous intervals at 1 - alpha / 2 (NA-14)
  expect_equal(c2$Conf_level, rep(1 - 0.05 / 2, 2))
  expect_equal(c2$P_tost_adj, pmin(1, 2 * c1$P_tost_adj))
  expect_identical(c2$Equivalent, c2$P_tost_adj < 0.05)
  expect_identical(unique(fam$control$m), 2L)
  expect_identical(unique(fam$control$Family_m), 2L)
  expect_equal(fam$posthoc$P_adjusted[fam$posthoc$Parameter == "y1"], c2$P_adjusted)
  expect_match(table_control(fam, "es")[[7]][1],
               "(máx. |t| (Dunnett), m = 2) · α/2 (Bonferroni entre 2 respuestas)", fixed = TRUE)
  expect_match(table_control(fam, "en")[[7]][1],
               "(max |t| (Dunnett), m = 2) · α/2 (Bonferroni across 2 responses)", fixed = TRUE)
  st <- run_analysis(d, one_way_vars(responses = c("y1", "y2")),
                     analysis_options(comparisons = "control", reference_level = "A",
                                      tost = TRUE))
  expect_match(methods_paragraph(st, "es"),
               "las comparaciones frente al control de cada respuesta se hicieron además a α/m",
               fixed = TRUE)
  # two groups: one equivalence test per response, times the two responses
  d2 <- d[d$g != "C", ]
  f2 <- analyse_family(d2, c("y1", "y2"), "g", n_perm = 0, reference = "A",
                       comparisons = "control", tost = TRUE)
  expect_equal(f2$control$P_tost_adj, pmin(1, 2 * f2$control$P_tost))
})

test_that("under H0 the pooled Holm keeps P(some pair significant) below alpha (NA-3, small simulation)", {
  # The full study is Developer/Numora/tests/simulation/na3 (2000 replicates,
  # through analyse_family()). Here, 600 replicates of the correction of the
  # trimmed means (Yuen per pair, Holm over the 18 pairs of three responses;
  # the test above checks that analyse_family() does exactly this), with a
  # seed. The means keep Games-Howell at alpha / 3, whose error is controlled
  # by Bonferroni across the responses.
  set.seed(20261005)
  g <- rep(1:4, each = 5)
  pr <- utils::combn(4, 2)
  hits <- 0
  for (i in seq_len(600)) {
    p <- unlist(lapply(1:3, function(j) {
      y <- stats::rnorm(20)
      apply(pr, 2, function(q) yuen_test(y[g == q[1]], y[g == q[2]])$p.value)
    }))
    hits <- hits + any(stats::p.adjust(p, "holm") < 0.05)
  }
  # 0.038 in the full study; Monte Carlo error 0.009 at 0.05
  expect_lt(hits / 600, 0.05)
})

test_that("one response is pre-selected, not three (NC-3)", {
  d <- fam_three()
  d$y1 <- d$y1 + 0.123; d$y2 <- d$y2 + 0.5; d$y3 <- d$y3 + 0.7
  expect_identical(default_responses(d), "y1")
})

## --- El veredicto de los escenarios de sensibilidad (N8) -----------------------------

test_that("shifted also when the conclusion changes, as the explanation says", {
  # The example of the evaluation: 1.5 [-1; 4] against 2 [0.5; 3.5] was
  # "consistent" although the effect was no longer distinguishable from zero.
  expect_identical(sens_status(1.5, -1, 4, 2, 0.5, 3.5), "sens_shifted")
  # ... and the other way round: an interval that starts excluding zero.
  expect_identical(sens_status(2, 0.5, 3.5, 1.5, -1, 4), "sens_shifted")
  # p on the other side of alpha, the intervals agreeing (e.g. a rank
  # contrast whose interval is not the inversion of its test).
  expect_identical(sens_status(1.1, 0.6, 1.6, 1, 0.5, 1.5,
                               p = 0.07, p_p = 0.01, alpha = 0.05),
                   "sens_shifted")
  expect_identical(sens_status(1.1, 0.6, 1.6, 1, 0.5, 1.5,
                               p = 0.02, p_p = 0.01, alpha = 0.05),
                   "sens_consistent")
  # Unchanged: the estimate inside, both excluding zero; the estimate outside;
  # the sign reversed; not evaluable.
  expect_identical(sens_status(1.1, 0.6, 1.6, 1, 0.5, 1.5), "sens_consistent")
  expect_identical(sens_status(2.0, 1.5, 2.5, 1, 0.5, 1.5), "sens_shifted")
  expect_identical(sens_status(-1, -1.5, -0.5, 1, 0.5, 1.5), "sens_reversed")
  expect_identical(sens_status(NA, NA, NA, 1, 0.5, 1.5), "sens_not_evaluable")
  # Both including zero, estimate inside: consistent.
  expect_identical(sens_status(0.4, -1, 2, 0.5, -0.8, 1.8), "sens_consistent")
  # A missing interval does not count as "stops excluding zero".
  expect_identical(sens_status(1.1, NA, NA, 1, 0.5, 1.5), "sens_consistent")
})

test_that("the sensitivity analysis passes the p-values and alpha", {
  d <- data.frame(g = rep(c("A", "B"), each = 6),
                  y = c(10, 11, 12, 10.5, 11.5, 16, 13, 14, 15, 13.5, 14.5, 14),
                  stringsAsFactors = FALSE)
  fam <- analyse_family(d, "y", "g", n_perm = 0)
  full <- d
  prim <- d[-6, ]
  famp <- analyse_family(prim, "y", "g", n_perm = 0)
  s <- sensitivity_analysis(famp, prim, full_data = full)
  row <- s$long[s$long$Scenario == "full_data", ]
  pr <- s$long[s$long$Scenario == "primary", ]
  expect_identical(row$Status,
                   sens_status(row$Estimate, row$CI_low, row$CI_high,
                               pr$Estimate, pr$CI_low, pr$CI_high,
                               p = row$P, p_p = pr$P, alpha = 0.05))
  # Here the extreme value makes the difference indistinguishable from zero,
  # with the estimate still inside the primary interval (consistent in 2.3.0).
  expect_true(pr$CI_low > 0)
  expect_false(row$CI_low > 0)
  expect_identical(row$Status, "sens_shifted")
})

## --- La frase de las exclusiones por valor (N8) --------------------------------------

value_state <- function(rules = list(), manual = integer(0), manual_reason = NULL,
                        filter = NULL, scenarios = NULL) {
  list(vars = list(responses = "y", group = "g"),
       exclusions = list(manual = manual, manual_reason = manual_reason,
                         rules = rules),
       filter = filter,
       sensitivity = if (length(scenarios)) list(long = data.frame(Scenario = scenarios)))
}

test_that("the methods say an exclusion by value only when there was none", {
  for (lang in c("es", "en")) {
    expect_identical(value_exclusion_sentence(value_state(), lang),
                     tr("meth_no_value_exclusion", lang))
    # A rule on another column, a manual exclusion for contamination, a
    # sensitivity filter and a QC filter that keeps positions: still none.
    other <- value_state(
      rules = list(list(column = "lote", op = "in", value = "L3",
                        reason = "protocol_failure")),
      manual = 2L, manual_reason = "contamination",
      filter = list(enabled = TRUE, role = "sensitivity", method = "diff", ref = "y"))
    expect_identical(value_exclusion_sentence(other, lang),
                     tr("meth_no_value_exclusion", lang))
    tail_qc <- value_state(filter = list(enabled = TRUE, role = "qc",
                                         method = "tail", ref = "y"))
    expect_identical(value_exclusion_sentence(tail_qc, lang),
                     tr("meth_no_value_exclusion", lang))
    # A missing-value rule on the response removes no value.
    na_rule <- value_state(rules = list(list(column = "y", op = "is_na",
                                             reason = "instrument_failure")))
    expect_identical(value_exclusion_sentence(na_rule, lang),
                     tr("meth_no_value_exclusion", lang))
  }
  # Below the limit of detection, on the response itself.
  lod <- value_state(rules = list(list(column = "y", op = "lt", value = 5,
                                       reason = "below_lod")),
                     scenarios = c("primary", "full_data"))
  es <- value_exclusion_sentence(lod, "es")
  expect_match(es, "Se excluyeron observaciones por su valor", fixed = TRUE)
  expect_match(es, "una regla sobre la propia respuesta (y", fixed = TRUE)
  expect_match(es, tr("qc_below_lod", "es"), fixed = TRUE)
  expect_match(es, "datos completos las reincorpora", fixed = TRUE)
  en <- value_exclusion_sentence(lod, "en")
  expect_match(en, "because of their value", fixed = TRUE)
  expect_match(en, "full data restores them", fixed = TRUE)
  # The consecutive-change filter as quality control; manual below the LOD.
  qc <- value_state(filter = list(enabled = TRUE, role = "qc", method = "diff",
                                  ref = "y"),
                    manual = c(3L, 4L), manual_reason = "below_lod")
  es <- value_exclusion_sentence(qc, "es")
  expect_match(es, "filtro de estabilidad aplicado como control de calidad", fixed = TRUE)
  expect_match(es, "(n = 2)", fixed = TRUE)
  expect_false(grepl("reincorpora", es, fixed = TRUE))
})

test_that("the methods paragraph of a real run carries the right sentence", {
  d <- data.frame(g = rep(c("A", "B"), each = 5),
                  y = c(1, 10, 11, 12, 13, 20, 21, 22, 23, 24))
  v <- list(responses = "y", group = "g", factor2 = NULL, id_col = NULL,
            order_col = NULL, unit_class = NULL, censored_na = character(0))
  r0 <- run_analysis(d, v)
  expect_match(methods_paragraph(r0, "es"), tr("meth_no_value_exclusion", "es"),
               fixed = TRUE)
  rule <- list(column = "y", op = "lt", value = 5, reason = "below_lod")
  kept <- d[!apply_rules(d, list(rule))$remove, ]
  r1 <- run_analysis(kept, v, raw = d,
                     exclusions = list(manual = integer(0), rules = list(rule)))
  m <- methods_paragraph(r1, "es")
  expect_false(grepl(tr("meth_no_value_exclusion", "es"), m, fixed = TRUE))
  expect_match(m, "datos completos las reincorpora", fixed = TRUE)
  expect_false(grepl("Ninguna observación se excluyó", m, fixed = TRUE))
  expect_false(grepl("No observation was excluded", methods_paragraph(r1, "en"),
                     fixed = TRUE))
})

## --- Excluir valores bajo el límite de detección (NB-14) -----------------------------

test_that("excluding values below the limit of detection is warned against (NB-14)", {
  ex <- list(rules = list(list(column = "y", op = "lt", value = 1, reason = "below_lod")))
  expect_identical(keys_in(exclusion_issues(ex)), "val_exclusion_below_lod")
  expect_identical(keys_in(exclusion_issues(list(manual = 3L, manual_reason = "below_lod"))),
                   "val_exclusion_below_lod")
  expect_identical(exclusion_issues(list(manual = 3L, manual_reason = "contamination")), list())
  set.seed(1)
  d <- sim_groups(n = c(6, 6))
  st <- run_analysis(d, one_way_vars(), exclusions = ex)
  expect_true("val_exclusion_below_lod" %in% keys_in(st$issues))
})

## --- El bootstrap ligero de los escenarios (NB-6) ------------------------------------

test_that("the sensitivity scenarios draw the light bootstrap; the primary analysis, the whole (NB-6)", {
  shift <- function(p) mean(p[[2]]) - mean(p[[1]])
  set.seed(1)
  parts <- list(stats::rnorm(15), stats::rnorm(15) + 1)
  full <- boot_ci(parts, shift)
  expect_identical(full$type, "percentile")
  expect_equal(full$B, BOOT_B)
  old <- options(numora.bootstrap_light = TRUE)
  light <- boot_ci(parts, shift)
  options(old)
  expect_identical(light$type, "normal")
  expect_equal(light$B, BOOT_SE_B[["min"]])
  expect_true(all(is.finite(light$ci)))

  # every call of boot_ci() during an analysis, with the option it saw
  seen <- NULL
  orig <- boot_ci
  env <- environment(orig)
  assign("boot_ci", function(...) {
    r <- orig(...)
    seen <<- rbind(seen, data.frame(light = isTRUE(getOption("numora.bootstrap_light")),
                                    B = if (is.null(r)) NA else r$B,
                                    type = if (is.null(r)) NA else r$type))
    r
  }, envir = env)
  d <- sim_groups(n = c(12, 12, 12), mean = c(0, 1, 2))
  st <- tryCatch(run_analysis(d, one_way_vars()),
                 finally = assign("boot_ci", orig, envir = env))
  # means: the robust scenario (trimmed means) has its AKP d, light
  expect_true(any(seen$light))
  expect_true(all(seen$B[seen$light] == BOOT_SE_B[["min"]]))
  expect_true(all(seen$type[seen$light] == "normal"))
  expect_false(isTRUE(getOption("numora.bootstrap_light")))
  sl <- st$sensitivity$long
  rob <- sl[sl$Scenario == "robust" & sl$ES_type == "akp_d", ]
  expect_gt(nrow(rob), 0)
  expect_true(all(is.finite(rob$ES_low) & is.finite(rob$ES_high)))
  for (lang in c("es", "en")) {
    expect_match(methods_paragraph(st, lang),
                 tr("meth_sens_boot", lang, b = BOOT_SE_B[["min"]]), fixed = TRUE)
  }
  # trimmed means: the primary AKP d keeps its 1999 percentile resamples
  seen <- NULL
  assign("boot_ci", function(...) {
    r <- orig(...)
    seen <<- rbind(seen, data.frame(light = isTRUE(getOption("numora.bootstrap_light")),
                                    B = if (is.null(r)) NA else r$B,
                                    type = if (is.null(r)) NA else r$type))
    r
  }, envir = env)
  tryCatch(run_analysis(d, one_way_vars(), options = analysis_options(estimand = "trimmed")),
           finally = assign("boot_ci", orig, envir = env))
  prim <- seen[!seen$light, ]
  expect_gt(nrow(prim), 0)
  expect_true(all(prim$B == BOOT_B & prim$type == "percentile"))
})


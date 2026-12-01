## ---------------------------------------------------------------------------
## test-comparaciones.R -- the comparisons of Numora 2.0.0 (decision of
## 05-10-2026 on the audit of 04-10-2026): Dunn's test with its permutation p
## for the rank pairs that Mann-Whitney cannot make significant (NA-4), the
## maximum |t| against the control, whose interval and decision always agree
## (NA-14), Gompertz's P, Rm and lambda corrected together, and the
## permutation Peto-Peto test with small groups. The simulations that chose
## each method are in Developer/Numora/tests/simulation/{na4,na14,gompertz,peto}.
## ---------------------------------------------------------------------------

# the source of a helper of the R script, with the helpers it needs
helper_src <- function(name) {
  paste(vapply(rscript_needed_helpers(name), function(n) .rscript_env$helpers[[n]]$code,
               ""), collapse = "\n")
}

## --- NA-4: Dunn with its exact permutation p ----------------------------------------

test_that("Dunn's exact p is the enumeration of every split of the joint ranks", {
  set.seed(3)
  y <- c(stats::rnorm(3), stats::rnorm(3, 1), stats::rnorm(3, 2))
  g <- factor(rep(c("A", "B", "C"), each = 3))
  dn <- dunn_pairs(y, g, utils::combn(levels(g), 2))
  expect_identical(unique(dn$P_method), "exact")
  r <- rank(y)
  for (i in seq_len(nrow(dn))) {
    a <- dn$Group_1[i]; b <- dn$Group_2[i]
    obs <- mean(r[g == b]) - mean(r[g == a])
    expect_equal(dn$Rank_diff[i], obs)
    # brute force: every way of drawing 3 ranks for a and 3 for b out of 9
    ia <- utils::combn(9, 3)
    diffs <- unlist(lapply(seq_len(ncol(ia)), function(j) {
      rest <- setdiff(1:9, ia[, j])
      ib <- utils::combn(rest, 3)
      colMeans(matrix(r[ib], 3)) - mean(r[ia[, j]])
    }))
    expect_equal(dn$P[i], mean(abs(diffs) >= abs(obs) - 1e-9), info = i)
  }
  # the smallest attainable p: the extreme split, 2 x 3! 3! 3! / 9!
  expect_equal(dunn_min_p(9, 3, 3), 2 * 6^3 / factorial(9))
  ys <- c(1:3, 4:6, 7:9)
  expect_equal(dunn_pairs(ys, g, rbind("A", "C"))$P, dunn_min_p(9, 3, 3))
})

test_that("Dunn's Monte Carlo p is reproducible and leaves the random stream alone", {
  set.seed(4)
  y <- stats::rnorm(60); g <- factor(rep(LETTERS[1:3], each = 20))
  set.seed(99); before <- .Random.seed
  a <- dunn_pairs(y, g, rbind("A", "B"), seed = 7)
  expect_identical(.Random.seed, before)
  b <- dunn_pairs(y, g, rbind("A", "B"), seed = 7)
  if (identical(a$P_method, "monte_carlo")) expect_equal(a$P, b$P)
  expect_true(a$P > 0 && a$P <= 1)
})

test_that("ranks go to Dunn only when no Mann-Whitney pair could be significant (NA-4)", {
  # three groups of three: Holm x 3 x 2 / choose(6, 3) = 0.3, Mann-Whitney is powerless
  d3 <- data.frame(g = rep(c("A", "B", "C"), each = 3), y = c(1:3, 11:13, 21:23))
  f3 <- analyse_family(d3, "y", "g", estimand = "rank", n_perm = 0)
  expect_identical(unique(f3$posthoc$Method), "Dunn (Holm)")
  expect_true(isTRUE(f3$results$y$rank_dunn))
  expect_true("note_rank_pairs_dunn" %in% keys_in(f3$results$y$notes))
  raw <- dunn_pairs(d3$y, factor(d3$g), utils::combn(c("A", "B", "C"), 2))$P
  expect_equal(f3$posthoc$P_adjusted, stats::p.adjust(raw, "holm"))
  # the Hodges-Lehmann shift is still the estimate
  expect_equal(f3$posthoc$Estimate[f3$posthoc$Contrast == contrast_label("A", "C")], 20)
  # the methods paragraph says it, with its source
  st <- run_analysis(d3, one_way_vars("y"), analysis_options(estimand = "rank"))
  for (lang in c("es", "en")) {
    expect_match(methods_paragraph(st, lang), "Dunn, 1964", fixed = TRUE)
  }
  expect_true("dunn1964" %in% report_refs_used(st))
  # three groups of six: Mann-Whitney can reach alpha and stays
  d6 <- data.frame(g = rep(c("A", "B", "C"), each = 6), y = c(1:6, 11:16, 21:26))
  f6 <- analyse_family(d6, "y", "g", estimand = "rank", n_perm = 0)
  expect_false(any(f6$posthoc$Method == "Dunn (Holm)"))
  expect_false(isTRUE(f6$results$y$rank_dunn))
  expect_false("note_rank_pairs_dunn" %in% keys_in(f6$results$y$notes))
  # the rule depends on the sizes only, never on the values
  expect_true(rank_pairs_use_dunn(mw_pairs_min_p("A", "B", c(A = 3, B = 3), 3), 0.05))
  expect_false(rank_pairs_use_dunn(mw_pairs_min_p("A", "B", c(A = 6, B = 6), 3), 0.05))
})

test_that("the R script reproduces Dunn's p of the app", {
  d3 <- data.frame(g = rep(c("A", "B", "C"), each = 3), y = c(1, 2, 3.5, 11, 12, 3, 21, 22, 23))
  f3 <- analyse_family(d3, "y", "g", estimand = "rank", n_perm = 0)
  env <- new.env()
  eval(parse(text = helper_src("dunn_permutacion")), envir = env)
  pr <- utils::combn(c("A", "B", "C"), 2)
  out <- env$pares_dunn(split(d3$y, d3$g), pr, 1234)
  expect_equal(stats::p.adjust(out$p, "holm"), f3$posthoc$P_adjusted)
})

## --- NA-14: the maximum |t| against the control --------------------------------------

# unequal variances and sizes, so the Welch df differ between the pairs
maxt_data <- function(seed, k = 4, n = c(5, 4, 8, 5), shift = c(10, 10, 11.5, 13)) {
  set.seed(seed)
  n <- n[seq_len(k)]
  data.frame(g = factor(rep(LETTERS[1:k], n)),
             y = stats::rnorm(sum(n), rep(shift[seq_len(k)], n),
                              rep(c(1, 1.5, 0.7, 2)[seq_len(k)], n)))
}

test_that("against the control, the interval excludes zero exactly when the adjusted p is below alpha (NA-14)", {
  for (s in 1:25) {
    d <- maxt_data(s)
    ph <- posthoc_welch_maxt(d, 0.95)
    sig <- ph$P_adjusted < 0.05
    excl <- ph$CI_low > 0 | ph$CI_high < 0
    expect_identical(sig, excl, info = s)
    # and d_av, at the individual level of the same critical value
    excl_es <- ph$ES_low > 0 | ph$ES_high < 0
    expect_identical(sig, excl_es, info = s)
    expect_identical(unique(ph$Method), "Welch (Dunnett)")
    expect_identical(unique(ph$CI_type), "simultaneous")
    # the adjusted p is never below the raw Welch p
    raw <- 2 * stats::pt(-abs(ph$Statistic), ph$df)
    expect_true(all(ph$P_adjusted >= raw - 1e-3), info = s)
    # balanced: every interval is the Welch interval at the same level 1 - c,
    # and so is d_av's
    cr <- attr(ph, "crit")
    expect_true(cr > 0 && cr < 0.05, info = s)
    expect_equal(ph$CI_high - ph$Estimate,
                 stats::qt(1 - cr / 2, ph$df) * ph$Estimate / ph$Statistic)
    expect_equal(ph$ES_conf, rep(1 - cr, 3))
  }
})

test_that("the maximum |t| is reproducible, leaves the random stream alone, and is Welch with one treatment", {
  d <- maxt_data(1)
  set.seed(42); before <- .Random.seed
  a <- posthoc_welch_maxt(d, 0.95, seed = 11)
  expect_identical(.Random.seed, before)
  expect_equal(posthoc_welch_maxt(d, 0.95, seed = 11), a)
  d2 <- droplevels(d[d$g %in% c("A", "D"), ])
  one <- posthoc_welch_maxt(d2, 0.95)
  w <- stats::t.test(d2$y[d2$g == "D"], d2$y[d2$g == "A"])
  expect_equal(one$P_adjusted, w$p.value)
  expect_equal(c(one$CI_low, one$CI_high), as.numeric(w$conf.int))
})

test_that("control_comparisons carries the method, the level and the individual level (NA-14)", {
  d <- maxt_data(2)
  cc <- control_comparisons(d, 0.95)
  expect_identical(nrow(cc), 3L)
  expect_true(all(cc$Conf_level == 0.95))
  expect_identical(unique(cc$Method), "Welch (Dunnett)")
  expect_identical(unique(cc$Adjust_method), "maxt")
  expect_true(all(cc$Ind_conf > 0.95 & cc$Ind_conf <= 1 - 0.05 / 3 + 1e-3))
  # the percentage change is at the same individual level
  expect_true(all(is.finite(cc$Pct_low)))
  expect_identical(unique(cc$Pct_method), "fieller")
})

test_that("the R script reproduces the maximum |t| of the app", {
  d <- maxt_data(5)
  ph <- posthoc_welch_maxt(d, 0.95, seed = 1234)
  env <- new.env()
  eval(parse(text = helper_src("maximo_t_control")), envir = env)
  out <- env$maximo_t_control(split(d$y, d$g), 0.95, 1234)
  expect_equal(out$p_aj, ph$P_adjusted)
  expect_equal(out$ic_inf, ph$CI_low)
  expect_equal(out$ic_sup, ph$CI_high)
})

## --- Gompertz: P, Rm and lambda corrected together -----------------------------------

test_that("Gompertz's three parameters are corrected together in their family", {
  gd <- utils::read.csv(file.path(examples_dir(numora_root()), "bmp_cinetica.csv"),
                        check.names = FALSE, stringsAsFactors = FALSE, encoding = "UTF-8")
  tm <- curves_time(gd, "sustrato", "botella", time_cols = "día")
  gx <- gompertz_analysis(gd, "CH4 acumulado (mL/g SV)", "sustrato", "botella", tm)
  ct <- gx$contrasts
  ok <- !is.na(ct$P_value)
  npairs <- nrow(ct) / 3
  expect_true(all(ct$m[ok] == sum(ok)))
  expect_equal(sum(ok), 3 * npairs)
  expect_equal(ct$P_adj[ok], stats::p.adjust(ct$P_value[ok], "holm"))
  expect_true(all(ct$P_adj[ok] >= ct$P_value[ok]))
})

## --- censored values: the permutation Peto-Peto test --------------------------------

test_that("the Peto-Peto scores add up to zero and the permutation p is sound", {
  set.seed(8)
  x <- round(stats::rlnorm(12, rep(c(0, 1), each = 6)), 2)
  cen <- x < 0.8; obs <- ifelse(cen, 0.8, x)
  g <- factor(rep(c("a", "b"), each = 6))
  a <- cens_peto_scores(obs, cen)
  expect_equal(sum(a), 0, tolerance = 1e-10)
  ex <- cens_peto_perm(obs, cen, g)
  expect_identical(attr(ex, "method"), "exact")
  expect_true(ex[["p"]] > 0 && ex[["p"]] <= 1)
  # the Monte Carlo p estimates the exact one
  old <- CENS_PERM_EXACT_MAX
  assign("CENS_PERM_EXACT_MAX", 1, envir = environment(cens_peto_perm))
  on.exit(assign("CENS_PERM_EXACT_MAX", old, envir = environment(cens_peto_perm)), add = TRUE)
  mc <- cens_peto_perm(obs, cen, g, seed = 5)
  expect_identical(attr(mc, "method"), "monte_carlo")
  expect_equal(mc[["p"]], ex[["p"]], tolerance = 0.02)
  expect_equal(mc[["chisq"]], ex[["chisq"]])
  set.seed(1); before <- .Random.seed
  expect_equal(cens_peto_perm(obs, cen, g, seed = 5), mc)
  expect_identical(.Random.seed, before)
})

test_that("Peto-Peto goes to permutation with small groups only", {
  set.seed(9)
  mk <- function(n) {
    x <- round(stats::rlnorm(2 * n, rep(c(0, 0.6), each = n)), 2)
    cen <- x < 0.7
    list(obs = ifelse(cen, 0.7, x), cen = cen, g = factor(rep(c("a", "b"), each = n)))
  }
  s <- mk(6)
  expect_identical(attr(cens_peto_test(s$obs, s$cen, s$g), "method"), "exact")
  l <- mk(CENS_PERM_N_MAX)
  big <- cens_peto_test(l$obs, l$cen, l$g)
  expect_identical(attr(big, "method"), "asymptotic")
  expect_equal(unname(big[["p"]]), unname(cens_peto(l$obs, l$cen, l$g)[["p"]]))
})

test_that("the censored tables say how each p was obtained", {
  set.seed(1)
  y <- round(stats::rlnorm(30, rep(c(0, 0.5, 1), each = 10), 0.6), 2)
  d <- data.frame(g = rep(c("A", "B", "C"), each = 10),
                  yc = ifelse(y < 1, "<1", format(y, trim = TRUE)), stringsAsFactors = FALSE)
  cs <- censored_surv_analysis(d, "yc", "g")
  expect_identical(cs$global$P_method, "monte_carlo")
  expect_true(all(cs$pairs$P_method == "exact"))
  expect_equal(censored_surv_analysis(d, "yc", "g")$global$P_value, cs$global$P_value)
})

## --- texts --------------------------------------------------------------------------

test_that("the new texts are in both languages with the same placeholders", {
  keys <- c("note_rank_pairs_dunn", "note_rank_pairs_dunn_family",
            "note_rank_pairs_min_p_dunn", "meth_ph_dunn", "src_ph_dunn_holm",
            "meth_control_maxt", "meth_control_family_maxt", "meth_es_adj_maxt",
            "rat_control_mean_maxt", "rat_es_d_av_maxt", "an_padj_maxt",
            "src_control_maxt", "src_control_one", "t2_meth_gz_joint", "src_gz_joint",
            "cs_meth_perm", "cs_tbl_pmethod", "cs_pmeth_exact", "cs_pmeth_monte_carlo",
            "cs_pmeth_asymptotic", "src_cs_perm")
  expect_bilingual(keys)   # (the placeholders: test-i18n.R)
})

## --- Letras con guiones y pares sin p (NA-2, NA-6) -----------------------------------

test_that("labels with a hyphen get their own letters, not «a» for all (NA-2)", {
  for (lv in list(c("Ctrl", "Lodo-A", "Lodo-B"), c("T-1", "T-2", "T-3"))) {
    d <- data.frame(g = rep(lv, each = 5),
                    y = c(10.1, 10.3, 9.9, 10.0, 10.2, 20.1, 20.4, 19.8, 20.0, 20.2,
                          30.3, 29.9, 30.1, 30.0, 30.2), stringsAsFactors = FALSE)
    st <- run_analysis(d, one_way_vars())
    ph <- st$oneway$posthoc
    expect_true(all(ph$P_adjusted < 1e-3))
    let <- stats::setNames(st$oneway$desc$Letter, st$oneway$desc$Group)
    expect_identical(unname(let[lv]), c("c", "b", "a"), info = paste(lv, collapse = " "))
  }
  m <- c(A = 3, `B-1` = 2, `C-2` = 1)
  expect_identical(unname(compact_letters(names(m), c("A", "A", "B-1"), c("B-1", "C-2", "C-2"),
                                          c(0.01, 0.01, 0.5), means = m)),
                   c("a", "b", "b"))
})

test_that("a pair without a p-value gives no letters and a note, never «a» (NA-2, NA-6)", {
  cl <- compact_letters(c("A", "B", "C"), c("A", "A", "B"), c("B", "C", "C"),
                        c(0.01, NA, 0.3))
  expect_true(all(is.na(cl)))
  expect_identical(attr(cl, "letters_na"), "missing_p")
  # every p above alpha: one letter for all is what the comparisons say
  expect_identical(unname(compact_letters(c("A", "B", "C"), c("A", "A", "B"), c("B", "C", "C"),
                                          c(0.2, 0.4, 0.3))), c("a", "a", "a"))
})

## --- Los cálculos que fallan se dicen (NB-8) -----------------------------------------

test_that("pairs that fail leave a note and no letters (NB-8)", {
  d <- sim_groups(n = c(8, 8, 8), mean = c(0, 3, 6))
  st <- with_replaced("posthoc_for", function(...) stop("fallo de prueba"),
                      function() run_analysis(d, one_way_vars()))
  ow <- st$oneway
  expect_null(ow$posthoc)
  hit <- Filter(function(n) identical(n$key, "note_pairs_failed"), ow$notes)
  expect_length(hit, 1)
  expect_identical(hit[[1]]$args$msg, "fallo de prueba")
  expect_true(all(is.na(ow$desc$Letter)))         # not «a» for all
  for (lang in c("es", "en")) {
    txt <- paste(notes_as_text(ow$notes, lang, source = st), collapse = " ")
    expect_match(txt, tr("note_pairs_failed", lang, msg = "fallo de prueba"), fixed = TRUE)
  }
  # pairs that would not be shown (omnibus not significant) say nothing
  flat <- sim_groups(n = c(8, 8, 8), mean = 0)
  st2 <- with_replaced("posthoc_for", function(...) stop("fallo de prueba"),
                       function() run_analysis(flat, one_way_vars(),
                                               analysis_options(pairwise = "omnibus")))
  expect_false("note_pairs_failed" %in% keys_in(st2$oneway$notes))
  # and nothing changes when nothing fails
  ok <- run_analysis(d, one_way_vars())
  expect_false(any(grepl("_failed", keys_in(ok$oneway$notes))))
  expect_false(any(is.na(ok$oneway$desc$Letter)))
})

test_that("comparisons with the control, Dunn and the family that fail are said (NB-8)", {
  d <- sim_groups(n = c(8, 8, 8), mean = c(0, 3, 6))
  ctl <- with_replaced("control_comparisons", function(...) stop("sin control"),
                       function() run_analysis(d, one_way_vars(),
                                               analysis_options(comparisons = "control")))
  expect_null(ctl$oneway$control)
  expect_true("note_control_failed" %in% keys_in(ctl$oneway$notes))
  # Dunn: with four groups of four no Mann-Whitney pair can pass Holm (NA-4)
  small <- sim_groups(n = rep(4, 4), mean = c(0, 0, 3, 3))
  dn <- with_replaced("rank_pairs_to_dunn", function(...) stop("sin Dunn"),
                      function() run_analysis(small, one_way_vars(),
                                              analysis_options(estimand = "rank")))
  expect_true("note_dunn_failed" %in% keys_in(dn$oneway$notes))
  expect_false(is.null(dn$oneway$posthoc_all))     # the Mann-Whitney pairs stay
  # two primary responses: the pairs corrected across the family, which fail
  two <- d
  two$z <- two$y * 2 + 0.5 * seq_len(nrow(two)) %% 3
  orig <- posthoc_for
  fam <- with_replaced("posthoc_for", function(estimand, d, conf = 0.95, seed = 1234,
                                               comparisons = "all", adjust = TRUE) {
    if (!adjust) stop("sin familia")
    orig(estimand, d, conf, seed, comparisons, adjust)
  }, function() run_analysis(two, one_way_vars(responses = c("y", "z")),
                             analysis_options(estimand = "trimmed")))
  hit <- Filter(function(n) identical(n$key, "note_pairs_family_failed"), fam$oneway$notes)
  expect_length(hit, 2)
  expect_setequal(vapply(hit, function(n) n$parameter, character(1)), c("y", "z"))
  expect_false(is.null(fam$oneway$posthoc))        # corrected within each response
})

test_that("a sensitivity scenario that fails is named (NB-8)", {
  d <- sim_groups(n = c(12, 12, 12), mean = c(0, 1, 2))
  orig <- analyse_family
  st <- with_replaced("analyse_family", function(data, responses, group, ..., estimand = "mean") {
    if (identical(estimand, "trimmed")) stop("escenario roto")
    orig(data, responses, group, ..., estimand = estimand)
  }, function() run_analysis(d, one_way_vars()))
  sn <- st$sensitivity
  expect_false("robust" %in% sn$scenarios)
  hit <- Filter(function(n) identical(n$key, "note_sens_failed_robust"), sn$notes)
  expect_length(hit, 1)
  expect_identical(hit[[1]]$args$msg, "escenario roto")
  for (lang in c("es", "en")) {
    expect_match(paste(notes_as_text(sn$notes, lang), collapse = " "),
                 tr("scen_robust", lang), fixed = TRUE)
  }
  expect_identical(error_brief(simpleError(paste("a\n  b", strrep("x", 300)))),
                   paste0("a b ", strrep("x", 153), "..."))
})


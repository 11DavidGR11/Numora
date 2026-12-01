## The result card that leads with the effect and shows one p-value, the labels
## of the columns instead of their names (warnings, selectors, figures, the
## design table), the exact Hodges-Lehmann interval computed the same way in
## every version of R and its normal approximation from 50 units on, and a
## methods paragraph that names only what was applied. Then the labels in
## every results table and file (B7), the units written for reading on the
## screen only (B5) and the card of the factorial model (B3).

# A BMP test with labelled responses (helper-bmp.R), analysed as the
# interface would run it.
res_bmp <- function(...) list(a = labelled_bmp(), st = bmp_run(analysis_options(...)))

# The part of a card before its folded details, and the details.
card_lead <- function(card) strsplit(card, "rc-details", fixed = TRUE)[[1]][1]
card_details <- function(card) {
  parts <- strsplit(card, "rc-details", fixed = TRUE)[[1]]
  if (length(parts) < 2) "" else paste(parts[-1], collapse = "")
}

## --- B6: the exact Hodges-Lehmann interval, by brute force ------------------------

# Every way of splitting the ranks 1..N into the two groups is equally likely
# under no shift, so the share of splits whose interval contains 0 is the exact
# coverage of that interval, for any continuous distribution. Nothing here
# calls pwilcox() or wilcox.test().
hl_brute <- function(n1, n2) {
  N <- n1 + n2
  cmb <- utils::combn(N, n2)
  d <- t(apply(cmb, 2, function(ix) {
    sort(outer(ix, setdiff(seq_len(N), ix), "-"))
  }))
  mn <- n1 * n2
  # coverage[q]: the share of splits with d(q) < 0 < d(mn - q + 1).
  coverage <- vapply(seq_len(floor(mn / 2)), function(q) {
    mean(d[, q] < 0 & d[, mn - q + 1] > 0)
  }, numeric(1))
  list(coverage = coverage, mn = mn)
}

test_that("the exact interval and its level match a brute-force enumeration", {
  for (case in list(c(3, 3), c(4, 4), c(5, 4), c(5, 5), c(6, 4), c(7, 6))) {
    n1 <- case[1]; n2 <- case[2]
    b <- hl_brute(n1, n2)
    set.seed(n1 * 10 + n2)
    x1 <- stats::rnorm(n1); x2 <- stats::rnorm(n2, 1)
    d <- sort(outer(x2, x1, "-"))
    for (conf in c(0.90, 0.95, 0.99)) {
      info <- paste(n1, n2, conf)
      # The narrowest interval of this form that reaches the level asked for.
      q <- suppressWarnings(max(which(b$coverage >= conf - 1e-12)))
      hl <- hodges_lehmann(x1, x2, conf)
      expect_identical(hl$method, "exact", info = info)
      if (!is.finite(q)) {
        expect_identical(hl$ci_status, "not_estimable", info = info)
        expect_true(all(is.na(hl$ci)), info = info)
        expect_true(is.na(hl$conf_achieved), info = info)
      } else {
        expect_identical(hl$ci_status, "ok", info = info)
        expect_equal(hl$ci, c(d[q], d[b$mn - q + 1]), info = info)
        expect_equal(hl$conf_achieved, b$coverage[q], tolerance = 1e-12,
                     info = info)
        expect_true(hl$conf_achieved >= conf - 1e-12, info = info)
      }
      expect_equal(hl$estimate, stats::median(d), info = info)
    }
  }
})

test_that("3 and 3 units reach no 95% interval, 4 and 4 reach 97.1%", {
  x1 <- c(1.1, 2.3, 3.2); x2 <- c(4.1, 5.6, 6.2)
  hl <- hodges_lehmann(x1, x2, 0.95)
  expect_identical(hl$ci_status, "not_estimable")
  expect_true(all(is.na(hl$ci)))
  expect_equal(hl$p_min, 0.1)
  x1 <- c(1.1, 2.3, 3.2, 3.9); x2 <- c(2.8, 5.6, 6.2, 7.3)
  hl <- hodges_lehmann(x1, x2, 0.95)
  d <- outer(x2, x1, "-")
  expect_equal(hl$ci, c(min(d), max(d)))
  expect_equal(hl$conf_achieved, 1 - 2 / choose(8, 4))
  expect_equal(round(100 * hl$conf_achieved, 1), 97.1)
})

# The exact two-sided p-value given the ties, by enumeration of every split of
# the observed mid-ranks.
p_brute <- function(x1, x2) {
  r <- rank(c(x2, x1)); n <- length(x2)
  cmb <- utils::combn(length(r), n)
  s <- colSums(matrix(r[cmb], nrow = n))
  obs <- sum(r[seq_len(n)])
  min(1, 2 * mean(s <= obs + 1e-9), 2 * mean(s >= obs - 1e-9))
}

test_that("the exact p-value with ties matches the enumeration of every split", {
  cases <- list(list(c(1, 2, 2, 3, 3), c(2, 3, 4, 4, 6, 7)),
                list(c(5, 5, 5, 6), c(5, 6, 6, 7)),
                list(c(0, 0, 1, 1, 1, 2, 2), c(1, 2, 2, 2, 3, 3)))
  for (cs in cases) {
    x1 <- cs[[1]]; x2 <- cs[[2]]
    expect_equal(rank_sum_exact_p(rank(c(x2, x1)), length(x2)),
                 p_brute(x1, x2), tolerance = 1e-12)
    hl <- hodges_lehmann(x1, x2)
    expect_true(hl$ties)
    expect_equal(hl$p.value, p_brute(x1, x2), tolerance = 1e-12)
  }
  # Without ties the same enumeration gives the p-value of the exact test.
  x1 <- c(0.3, 1.2, 2.5, 2.9); x2 <- c(1.9, 3.3, 4.1, 5.2, 6.0)
  hl <- hodges_lehmann(x1, x2)
  expect_false(hl$ties)
  expect_equal(hl$p.value, p_brute(x1, x2), tolerance = 1e-12)
})

test_that("large groups use the normal approximation at the nominal level", {
  set.seed(7)
  # n1 n2 = 3000 > HL_EXACT_MN_MAX (N11b: the product decides, not the larger
  # group; 50 against 20 is exact since 2.6.0)
  hl <- hodges_lehmann(stats::rnorm(60), stats::rnorm(50, 0.5))
  expect_identical(hl$method, "asymptotic")
  expect_equal(hl$conf_achieved, 0.95)
  expect_true(all(is.finite(hl$ci)))
})

## --- B4: the approximate Hodges-Lehmann interval, without a root finder -----------

test_that("the approximate interval is that of wilcox.test() without its tolerance", {
  set.seed(2026)
  cases <- list(
    # every n1 n2 above HL_EXACT_MN_MAX (2500), where the approximation is used
    list(stats::rnorm(51), stats::rnorm(50, 0.5)),
    list(stats::rnorm(80), stats::rnorm(80, 0.3)),
    list(stats::rnorm(200), stats::rnorm(200, 0.2)),
    list(stats::rnorm(50), stats::rnorm(120, 0.4)),
    list(stats::rnorm(20), stats::rnorm(130, 0.8)),
    list(stats::rlnorm(80), stats::rlnorm(80, 0.3)),
    # Ties: rounded values, and a scale of six values.
    list(round(stats::rnorm(51, 10, 2), 1), round(stats::rnorm(50, 11, 2), 1)),
    list(round(stats::rnorm(80, 10, 2)), round(stats::rnorm(80, 11, 2))),
    list(sample(0:5, 200, TRUE), sample(1:6, 200, TRUE)),
    list(round(stats::rnorm(50, 5)), round(stats::rnorm(150, 5.5))))
  for (i in seq_along(cases)) {
    x1 <- cases[[i]][[1]]; x2 <- cases[[i]][[2]]
    info <- paste("case", i)
    hl <- hodges_lehmann(x1, x2)
    wt <- suppressWarnings(stats::wilcox.test(x2, x1, exact = FALSE,
                                              correct = TRUE, conf.int = TRUE))
    d <- sort(outer(x2, x1, "-"))
    expect_identical(hl$method, "asymptotic", info = info)
    expect_equal(hl$conf_achieved, 0.95, info = info)
    expect_equal(hl$statistic, unname(wt$statistic), info = info)
    # wilcox.test() takes 1 - pnorm(z), which loses the digits of a tiny p.
    expect_true(abs(hl$p.value - wt$p.value) < 1e-14 + 1e-10 * wt$p.value,
                info = info)
    # The estimate is the median of the differences; wilcox.test() gives a
    # root of the statistic, somewhere between the two central differences.
    expect_identical(hl$estimate, stats::median(d), info = info)
    mid <- d[c(floor((length(d) + 1) / 2), ceiling((length(d) + 1) / 2))]
    expect_true(wt$estimate > mid[1] - 2e-4 && wt$estimate < mid[2] + 2e-4,
                info = info)
    # The limits are pairwise differences, where uniroot() stops within 1e-4.
    expect_true(all(hl$ci %in% d), info = info)
    expect_true(all(abs(hl$ci - wt$conf.int) < 2e-4), info = info)
  }
})

test_that("the approximate interval does not depend on the units of the data", {
  set.seed(9)
  x1 <- stats::rnorm(60, 1e-3, 5e-4); x2 <- stats::rnorm(60, 1.4e-3, 5e-4)
  gl <- hodges_lehmann(x1, x2)                  # g/L
  mgl <- hodges_lehmann(1e3 * x1, 1e3 * x2)     # mg/L
  expect_equal(1e3 * gl$estimate, mgl$estimate, tolerance = 1e-12)
  expect_equal(1e3 * gl$ci, mgl$ci, tolerance = 1e-12)
  expect_equal(gl$p.value, mgl$p.value)
  # In mg/L, far from the tolerance of uniroot(), wilcox.test() agrees.
  wt <- stats::wilcox.test(1e3 * x2, 1e3 * x1, exact = FALSE, conf.int = TRUE)
  expect_true(all(abs(mgl$ci - wt$conf.int) < 2e-4))
})

test_that("above n1 n2 = 2500 the method changes, not the interval's rank", {
  set.seed(49)
  # N11b: the product of the sizes decides (HL_EXACT_MN_MAX), not the larger
  # group. 50 x 50 and 2 x 1250 are exact; 51 x 50 and 2 x 1251 are not.
  expect_identical(hodges_lehmann(stats::rnorm(50), stats::rnorm(50))$method,
                   "exact")
  expect_identical(hodges_lehmann(stats::rnorm(2), stats::rnorm(1250))$method,
                   "exact")
  expect_identical(hodges_lehmann(stats::rnorm(51), stats::rnorm(50))$method,
                   "asymptotic")
  expect_identical(hodges_lehmann(stats::rnorm(2), stats::rnorm(1251))$method,
                   "asymptotic")
  x1 <- stats::rnorm(50); x2 <- stats::rnorm(50, 0.4)
  ex <- hodges_lehmann(x1, x2)
  expect_equal(ex$conf_achieved, hl_exact_level(50, 50, 0.95)$achieved)
  expect_identical(ex$estimate, stats::median(outer(x2, x1, "-")))
  # The same statistic on both sides: the median of the differences.
  x1 <- c(x1, stats::rnorm(1))
  ap <- hodges_lehmann(x1, x2)
  expect_identical(ap$method, "asymptotic")
  expect_identical(ap$estimate, stats::median(outer(x2, x1, "-")))
  expect_equal(ap$conf_achieved, 0.95)
  # Without ties the order statistic q of the approximate interval is never
  # above that of the exact interval (never a narrower interval), and its
  # exact coverage reaches the level -- with groups of 20 or more. With a
  # group of 2 or 5 among hundreds the approximation can be narrower than
  # the exact interval (as it already was before 2.6.0 above 50
  # units); since 2.6.0 every such design up to n1 n2 = 2500 is exact.
  for (nn in list(c(51, 50), c(50, 51), c(60, 42), c(130, 20), c(510, 5),
                  c(1260, 2), c(60, 50))) {
    for (conf in c(0.90, 0.95, 0.99)) {
      info <- paste(nn[1], nn[2], conf)
      x1 <- stats::rnorm(nn[1]); x2 <- stats::rnorm(nn[2], 0.3)
      hl <- hodges_lehmann(x1, x2, conf)
      expect_identical(hl$method, "asymptotic", info = info)
      lv <- hl_exact_level(nn[1], nn[2], conf)
      if (identical(nn, c(1260, 2)) && conf == 0.99) {
        # The approximation cannot reach 99% with 2 units (exact: q = 4).
        expect_identical(hl$ci_status, "not_estimable", info = info)
        next
      }
      d <- sort(outer(x2, x1, "-"))
      q <- match(hl$ci[1], d)
      expect_equal(hl$ci[2], d[length(d) - q + 1], info = info)
      if (min(nn) >= 20) {
        expect_true(q <= lv$q, info = info)
        expect_true(1 - 2 * stats::pwilcox(q - 1, nn[1], nn[2]) >= conf,
                    info = info)
      }
    }
  }
})

test_that("the exact Hodges-Lehmann interval is that of wilcox.test(exact = TRUE) (N11b)", {
  set.seed(11)
  # Unbalanced designs that the rule "both groups below 50" sent to the
  # normal approximation, and a balanced one at the boundary.
  for (cs in list(list(2, 50, 0.99), list(3, 60, 0.95), list(10, 200, 0.95),
                  list(50, 50, 0.95), list(5, 400, 0.90), list(2, 1250, 0.95))) {
    n1 <- cs[[1]]; n2 <- cs[[2]]; conf <- cs[[3]]
    info <- paste(n1, n2, conf)
    x1 <- stats::rnorm(n1); x2 <- stats::rnorm(n2, 0.8)
    hl <- hodges_lehmann(x1, x2, conf)
    wt <- stats::wilcox.test(x2, x1, exact = TRUE, conf.int = TRUE,
                             conf.level = conf)
    expect_identical(hl$method, "exact", info = info)
    expect_equal(hl$p.value, wt$p.value, tolerance = 1e-10, info = info)
    expect_equal(hl$ci, as.numeric(wt$conf.int), tolerance = 1e-10, info = info)
    # Achieved level from the interval itself: before R 4.6, wilcox.test()
    # labels its exact interval with the nominal level instead.
    q <- match(hl$ci[1], sort(outer(x2, x1, "-")))
    expect_equal(hl$conf_achieved, 1 - 2 * stats::pwilcox(q - 1, n1, n2),
                 tolerance = 1e-10, info = info)
    if (getRversion() >= "4.6.0")
      expect_equal(hl$conf_achieved, attr(wt$conf.int, "conf.level"),
                   tolerance = 1e-10, info = info)
  }
  # 2 against 50 at 99 %: the exact interval exists (the smallest p is
  # 2 / choose(52, 2) = 0.0015); the normal approximation gave none.
  expect_true(hl_min_p(2, 50) < 0.01)
  # With ties the smaller group goes first in the exact count: 2 against 1250
  # with rounded values is quick and agrees with wilcox.test() (R >= 4.6 gives
  # the exact p given the ties).
  x1 <- c(0.4, 1.1); x2 <- round(stats::rnorm(1250, 1.5), 1)
  el <- system.time(p <- mw_p_value(x1, x2))[["elapsed"]]
  expect_lt(el, 5)
  expect_equal(p, mw_p_value(x2, x1), tolerance = 1e-12)
})

test_that("the analysis says which Hodges-Lehmann computation it used (N11b)", {
  set.seed(5)
  d <- data.frame(g = factor(rep(c("a", "b"), c(3, 60))),
                  y = c(stats::rnorm(3), stats::rnorm(60, 2)))
  f <- analyse_family(d, "y", "g", estimand = "rank", n_perm = 0)
  expect_identical(f$global$HL_method, "exact")
  keys <- vapply(f$results[[1]]$rationale, function(n) n$key, character(1))
  expect_true("rat_hl_exact" %in% keys)
  d <- data.frame(g = factor(rep(c("a", "b", "c"), c(3, 60, 900))),
                  y = stats::rnorm(963))
  f <- analyse_family(d, "y", "g", estimand = "rank", n_perm = 0)
  # 3 x 60 and 3 x 900 exact, 60 x 900 approximate
  expect_identical(f$global$HL_method, "mixed")
  f <- analyse_family(d, "y", "g", n_perm = 0)
  expect_true(is.na(f$global$HL_method))
  for (lang in c("es", "en")) {
    for (k in c("rat_hl_exact", "rat_hl_asymptotic", "rat_hl_mixed")) {
      expect_match(tr(k, lang, max = HL_EXACT_MN_MAX), "2500")
    }
  }
})

test_that("one unit against 2600 has no approximate 95% interval, and the note says why", {
  set.seed(3)
  x1 <- stats::rnorm(2600)
  hl <- hodges_lehmann(x1, 10)
  wt <- suppressWarnings(stats::wilcox.test(10, x1, exact = FALSE,
                                            conf.int = TRUE))
  # wilcox.test() returns [min, max] of the differences as a 95% interval.
  expect_equal(as.numeric(wt$conf.int), range(10 - x1), tolerance = 1e-12)
  expect_identical(hl$method, "asymptotic")
  expect_identical(hl$ci_status, "not_estimable")
  expect_true(all(is.na(hl$ci)))
  expect_true(is.na(hl$conf_achieved))
  expect_equal(hl$p.value, wt$p.value, tolerance = 1e-10)
  # The smallest p-value of the approximation, reached here: > 0.05.
  expect_equal(hl$p_min, hl_min_p(2600, 1))
  expect_equal(hl$p.value, hl$p_min)
  expect_gt(hl$p_min, 0.05)
  expect_equal(hl_min_p(3, 3), 0.1)             # the exact test, unchanged
  # One unit against 50 is exact since 2.6.0: [min, max] of the differences
  # at its real level, 1 - 2 / 51 = 96.1 %.
  e1 <- hodges_lehmann(x1[1:50], 3)
  expect_identical(e1$method, "exact")
  expect_equal(e1$ci, range(3 - x1[1:50]))
  expect_equal(e1$conf_achieved, 1 - 2 / 51)
  # The analysis drops a group of one unit; two units against 1300 reach 95%
  # but not 99%, and the note gives the smallest p-value of the approximation,
  # not that of the exact test.
  x1 <- x1[1:1300]
  d <- data.frame(g = factor(rep(c("a", "b"), c(1300, 2))), y = c(x1, 10, 10.5))
  f <- analyse_family(d, "y", "g", estimand = "rank", alpha = 0.01, n_perm = 0)
  n <- Filter(function(n) identical(n$key, "note_hl_not_estimable"), f$notes)
  expect_length(n, 1)
  expect_equal(n[[1]]$args$pmin, signif(hl_min_p(2, 1300), 3), ignore_attr = TRUE)
  expect_true(hl_min_p(2, 1300) > 0.01)
  expect_true(is.na(f$global$CI_low) && is.na(f$global$CI_high))
  f <- analyse_family(d, "y", "g", estimand = "rank", n_perm = 0)
  expect_false("note_hl_not_estimable" %in%
                 vapply(f$notes, function(n) n$key, character(1)))
  expect_true(is.finite(f$global$CI_low) && is.finite(f$global$CI_high))
})

test_that("identical values give a zero shift and p = 1, not an error", {
  hl <- hodges_lehmann(rep(1, 60), rep(1, 60))
  expect_identical(hl$method, "asymptotic")
  expect_equal(hl$estimate, 0)
  expect_equal(hl$ci, c(0, 0))
  expect_equal(hl$p.value, 1)
  expect_true(hl$ties)
})

test_that("the order statistics of the differences are selected without building them", {
  set.seed(616)
  for (i in 1:60) {
    m <- sample(1:40, 1); n <- sample(1:40, 1)
    a <- switch(i %% 3 + 1, stats::rnorm(m), sample(0:5, m, TRUE),
                round(stats::rexp(m), 1))
    b <- switch(i %% 3 + 1, stats::rnorm(n), sample(0:5, n, TRUE),
                round(stats::rexp(n), 1))
    d <- sort(as.numeric(outer(a, b, "-")))
    k <- unique(c(1, length(d), sample(length(d), 5, TRUE)))
    # max_diffs = 3 forces the selection almost to the last difference.
    expect_identical(pairwise_diff_order(a, b, k, max_diffs = 3), d[k],
                     info = paste(i, m, n))
    expect_identical(pairwise_diff_order(a, b, k), d[k], info = paste(i, m, n))
  }
  # Through hodges_lehmann(): 1.1 million differences, above HL_DIFFS_MAX.
  set.seed(3)
  x1 <- stats::rnorm(1100); x2 <- stats::rnorm(1000, 0.2)
  expect_true(length(x1) * length(x2) > HL_DIFFS_MAX)
  hl <- hodges_lehmann(x1, x2)
  d <- sort(outer(x2, x1, "-"))
  expect_identical(hl$estimate, stats::median(d))
  expect_true(all(hl$ci %in% d))
  wt <- stats::wilcox.test(x2, x1, exact = FALSE, conf.int = TRUE)
  expect_true(all(abs(hl$ci - wt$conf.int) < 2e-4))
  expect_true(abs(hl$p.value - wt$p.value) < 1e-14 + 1e-10 * wt$p.value)
})

test_that("the global row, its card and its table carry the level reached", {
  d <- sim_groups(n = c(4, 4), mean = c(0, 2))
  st <- run_analysis(d, one_way_vars(), analysis_options(estimand = "rank"))
  g <- st$oneway$global
  expect_equal(g$Conf_level, 1 - 2 / choose(8, 4))
  card <- result_cards_html(st$oneway, "es")
  expect_match(card, "IC 97,1 %", fixed = TRUE)   # the comma of Spanish
  expect_match(result_cards_html(st$oneway, "en"), "97.1% CI", fixed = TRUE)
  expect_no_match(card, "IC 95 %", fixed = TRUE)
  tab <- table_global(st$oneway, "es")
  expect_match(tab[[tr("tbl_estimate_ci", "es")]], "(IC 97,1 %)", fixed = TRUE)
  # A mean difference keeps the level asked for, and the table says nothing.
  sm <- run_analysis(sim_groups(n = c(6, 6)), one_way_vars())
  expect_equal(sm$oneway$global$Conf_level, 0.95)
  expect_no_match(table_global(sm$oneway, "es")[[tr("tbl_estimate_ci", "es")]],
                  "(IC", fixed = TRUE)
})

test_that("an interval with ties says that its level is a lower bound", {
  d <- data.frame(g = factor(rep(c("a", "b"), c(5, 5))),
                  y = c(1, 2, 2, 3, 4, 3, 4, 4, 5, 6))
  f <- analyse_family(d, "y", "g", estimand = "rank", n_perm = 0)
  keys <- vapply(f$notes, function(n) n$key, character(1))
  key <- intersect(c("note_hl_ties", "note_hl_ties_open"), keys)
  expect_length(key, 1)
  # N8: with ties the interval inverts the test with ties at the nominal
  # level (its coverage is at least that), not at the level of the
  # untied distribution.
  expect_equal(f$global$Conf_level, 0.95)
  txt <- paste(notes_as_text(f$notes, "es"), collapse = " ")
  expect_match(txt, tr(key, "es", conf = round(100 * f$global$Conf_level, 1)),
               fixed = TRUE)
  # Without ties there is nothing to say.
  d$y <- c(1, 2, 2.5, 3, 4, 3.5, 4.2, 4.4, 5, 6)
  f <- analyse_family(d, "y", "g", estimand = "rank", n_perm = 0)
  expect_false(any(c("note_hl_ties", "note_hl_ties_open") %in%
                     vapply(f$notes, function(n) n$key, character(1))))
})

## --- B7: the methods name only what was applied -----------------------------------

test_that("two groups get no sentence about pairwise comparisons", {
  for (est in c("mean", "trimmed", "rank")) {
    st <- run_analysis(sim_groups(n = c(8, 9)), one_way_vars(),
                       analysis_options(estimand = est))
    for (lang in c("es", "en")) {
      m <- methods_paragraph(st, lang)
      info <- paste(est, lang)
      expect_no_match(m, "Games-Howell", fixed = TRUE, info = info)
      expect_no_match(m, tr("meth_pairwise_never", lang), fixed = TRUE,
                      info = info)
      for (mode in c("always", "omnibus")) {
        expect_no_match(m, tr(paste0("meth_pairwise_", mode, "_m"), lang,
                              method = tr(paste0("meth_ph_", est), lang)),
                        fixed = TRUE, info = info)
      }
    }
  }
})

test_that("more groups name only the pairwise method of their estimand", {
  d <- sim_groups(n = c(6, 6, 6), mean = c(0, 1, 2), seed = 3)
  others <- list(mean = c("Yuen", "Mann-Whitney"),
                 trimmed = c("Games-Howell", "Mann-Whitney"),
                 rank = c("Games-Howell", "Yuen"))
  for (est in names(others)) {
    st <- run_analysis(d, one_way_vars(), analysis_options(estimand = est))
    for (lang in c("es", "en")) {
      m <- methods_paragraph(st, lang)
      expect_match(m, tr("meth_pairwise_always_m", lang,
                         method = tr(paste0("meth_ph_", est), lang)),
                   fixed = TRUE, info = paste(est, lang))
      for (w in others[[est]]) {
        expect_no_match(m, w, fixed = TRUE, info = paste(est, lang, w))
      }
    }
  }
  st <- run_analysis(d, one_way_vars(), analysis_options(pairwise = "omnibus"))
  expect_match(methods_paragraph(st, "en"),
               tr("meth_pairwise_omnibus_m", "en",
                  method = tr("meth_ph_mean", "en")), fixed = TRUE)
  st <- run_analysis(d, one_way_vars(), analysis_options(pairwise = "never"))
  expect_match(methods_paragraph(st, "es"), tr("meth_pairwise_never", "es"),
               fixed = TRUE)
})

test_that("the interval methods named are those of the effects reported", {
  ci_keys <- c("meth_ci_d_av", "meth_ci_omega2", "meth_ci_newcombe", "meth_ci_hl")
  two <- sim_groups(n = c(8, 9))
  three <- sim_groups(n = c(6, 6, 6), mean = c(0, 1, 2), seed = 3)
  cases <- list(
    list(d = two, est = "mean", yes = "meth_ci_d_av", boot = FALSE),
    list(d = three, est = "mean", yes = c("meth_ci_d_av", "meth_ci_omega2"),
         boot = FALSE),
    list(d = two, est = "rank", yes = c("meth_ci_newcombe", "meth_ci_hl"),
         boot = FALSE),
    list(d = three, est = "rank", yes = c("meth_ci_newcombe", "meth_ci_hl"),
         boot = TRUE),
    list(d = two, est = "trimmed", yes = character(0), boot = TRUE))
  for (cs in cases) {
    st <- run_analysis(cs$d, one_way_vars(), analysis_options(estimand = cs$est))
    for (lang in c("es", "en")) {
      m <- methods_paragraph(st, lang)
      info <- paste(cs$est, nlevels(cs$d$g), lang)
      for (k in cs$yes) expect_match(m, tr(k, lang), fixed = TRUE, info = info)
      for (k in setdiff(ci_keys, cs$yes)) {
        expect_no_match(m, tr(k, lang), fixed = TRUE, info = paste(info, k))
      }
      expect_identical(grepl("bootstrap", m, fixed = TRUE), cs$boot, info = info)
      expect_no_match(m, "[{][a-z_]+[}]", info = info)
    }
  }
})

test_that("two groups against the control are one comparison, not a family", {
  d <- sim_groups(n = c(7, 7), mean = c(0, 1))
  for (est in c("trimmed", "rank")) {
    st <- run_analysis(d, one_way_vars(),
                       analysis_options(reference_level = "a", estimand = est,
                                        comparisons = "control"))
    for (lang in c("es", "en")) {
      m <- methods_paragraph(st, lang)
      expect_match(m, tr("meth_control_pairs_sing", lang, level = "a"),
                   fixed = TRUE, info = paste(est, lang))
      expect_no_match(m, tr("meth_control_pairs", lang, level = "a"),
                      fixed = TRUE, info = paste(est, lang))
    }
  }
})

## --- A6: the card leads with the effect ---------------------------------------------

test_that("the card is titled with the label and unit of the response", {
  st <- res_bmp()$st
  expect_match(result_cards_html(st$oneway, "es", source = st),
               ">BMP neto (NmL CH4 g VS-1)<", fixed = TRUE)
  expect_match(result_cards_html(st$oneway, "en", source = st),
               ">VS removal (%)<", fixed = TRUE)
  # Without a source (a generic file) it keeps the column name.
  expect_match(result_cards_html(st$oneway, "en"), ">bmp_net<", fixed = TRUE)
})

test_that("against the control the card leads with each comparison, one p each", {
  st <- res_bmp(reference_level = "Celulosa", comparisons = "control")$st
  for (lang in c("es", "en")) {
    card <- result_cards_html(st$oneway, lang, source = st)
    lead <- card_lead(card)
    det <- card_details(card)
    expect_match(lead, html_escape(tr("rc_lead_control", lang,
                                      level = "Celulosa")), fixed = TRUE)
    expect_match(lead, "Lodo A − Celulosa", fixed = TRUE)
    expect_match(lead, html_escape(tr("tbl_pct_change", lang)), fixed = TRUE)
    # The maximum |t| (Dunnett) within the response, so that every interval
    # agrees with its decision (NA-14), and \u03b1/2 across the two primary
    # responses (NA-3)
    maxt <- if (lang == "es") "m\u00e1x. |t| (Dunnett)" else "max |t| (Dunnett)"
    expect_match(lead, paste0(tr("tbl_padj", lang), " (", maxt,
                              " \u00b7 \u03b1/2, m\u00a0=\u00a02)"),
                 fixed = TRUE)
    # The global test and its p are folded under "Details".
    expect_no_match(lead, "F(", fixed = TRUE)
    expect_no_match(lead, paste0("<dt>", tr("tbl_p", lang), "</dt>"),
                    fixed = TRUE)
    expect_match(det, html_escape(tr("rc_details", lang)), fixed = TRUE)
    expect_match(det, paste0("F(2", list_sep(lang)), fixed = TRUE)
    expect_match(det, html_escape(tr("rc_global_p", lang)), fixed = TRUE)
    # The first response: two comparisons, each with its own p.
    rows <- regmatches(lead, gregexpr("<tr><td>", lead, fixed = TRUE))[[1]]
    expect_identical(length(rows), 2L)
    expect_match(lead, html_escape(tr_n("interp_pairs_all", 2, lang, m = 2)),
                 fixed = TRUE)
  }
})

test_that("with every pair the card shows the pairs and their p, escaped", {
  # the cellulose kept in the comparisons (N10): three groups, every pair
  st <- res_bmp(validation = character(0))$st
  card <- result_cards_html(st$oneway, "es", source = st)
  lead <- card_lead(card)
  expect_match(lead, html_escape(tr("rc_lead_pairs", "es")), fixed = TRUE)
  # two primary responses: Games-Howell at \u03b1/2 (NA-3)
  expect_match(lead, "Games-Howell \u00b7 \u03b1/2, m\u00a0=\u00a03", fixed = TRUE)
  expect_match(lead, "Games-Howell \u00b7 \u03b1/2 (Bonferroni entre 2 respuestas)", fixed = TRUE)
  expect_match(lead, "<td>&lt;0,001</td>", fixed = TRUE)   # the comma of Spanish
  expect_match(lead, "Diferencia de medias", fixed = TRUE)
  expect_no_match(lead, "F(", fixed = TRUE)
  # A Greek symbol keeps its case: omega squared is not Omega squared.
  expect_match(card, "ω² (a partir de F de Welch)", fixed = TRUE)
  expect_no_match(card, "Ω²", fixed = TRUE)
})

test_that("two groups lead with the contrast and show its corrected p", {
  d <- sim_groups(n = c(8, 8), mean = c(0, 1))
  set.seed(2)
  d$y2 <- d$y * 2 + stats::rnorm(nrow(d))
  st <- run_analysis(d, one_way_vars(responses = c("y", "y2")))
  r <- st$oneway$global[1, ]
  for (lang in c("es", "en")) {
    card <- result_cards_html(st$oneway, lang)
    lead <- card_lead(card)
    est <- cap_first(tr("est_mean_diff", lang))
    expect_match(lead, paste0(est, " (b − a)"), fixed = TRUE, info = lang)
    expect_match(lead, html_escape(padj_fmt(r$P_adj, r$P_adjust_method, 2, lang)),
                 fixed = TRUE, info = lang)
    expect_match(card_details(card), html_escape(tr("rc_p_raw", lang)),
                 fixed = TRUE, info = lang)
  }
  expect_match(result_cards_html(st$oneway, "es"), "Diferencia de medias (b − a)",
               fixed = TRUE)
})

test_that("a global test that answers alone says what it can and cannot say", {
  d <- sim_groups(n = c(6, 6, 6), mean = c(0, 0, 0), seed = 11)
  st <- run_analysis(d, one_way_vars(), analysis_options(pairwise = "omnibus"))
  r <- st$oneway$global
  expect_gt(r$P_adj, 0.05)
  card <- result_cards_html(st$oneway, "es")
  expect_match(card, html_escape(tr("interp_global_gated", "es")), fixed = TRUE)
  expect_no_match(card, html_escape(tr("rc_lead_pairs", "es")), fixed = TRUE)
  st <- run_analysis(d, one_way_vars(), analysis_options(pairwise = "never"))
  card <- result_cards_html(st$oneway, "en")
  expect_match(card, html_escape(tr("interp_global_never", "en")), fixed = TRUE)
})

test_that("cap_first capitalises only Latin letters", {
  expect_identical(cap_first(c("diferencia de medias", "ω² (x)", "ε²", "", NA,
                               "índice")),
                   c("Diferencia de medias", "ω² (x)", "ε²", "", NA, "Índice"))
})

test_that("the pairs sentence counts the intervals that exclude zero", {
  expect_identical(pairs_interpretation(c(1, 2), c(3, 4), "en"),
                   tr_n("interp_pairs_all", 2, "en", m = 2))
  expect_identical(pairs_interpretation(-1, 1, "es"),
                   tr_n("interp_pairs_none", 1, "es", m = 1))
  expect_identical(pairs_interpretation(c(-1, 1), c(1, 2), "es"),
                   tr("interp_pairs_some", "es", x = 1, m = 2))
  expect_identical(pairs_interpretation(NA, NA, "es"), "")
})

## --- B3: labels instead of column names ---------------------------------------------

test_that("columns read as their labels in a package, as names elsewhere", {
  b <- res_bmp()
  st <- b$st; mf <- b$a$manifest
  expect_identical(column_label(mf, c("bmp_net", "Tratamiento"), "es"),
                   c("BMP neto", "Tratamiento"))
  expect_identical(column_label(st, c("bmp_net", "Tratamiento", "zz"), "en"),
                   c("Net BMP", "Tratamiento", "zz"))
  expect_identical(column_axis_label(st, "bmp_net", "es"),
                   "BMP neto (NmL CH4 g VS-1)")
  gen <- run_analysis(sim_groups(n = c(5, 5)), one_way_vars())
  expect_identical(column_label(gen, c("y", "g"), "es"), c("y", "g"))
  expect_identical(column_axis_label(NULL, "y", "en"), "y")
  expect_identical(column_label(NULL, character(0), "es"), character(0))
})

test_that("warnings name the column by its label", {
  st <- res_bmp()$st
  iss <- list(issue("warning", "val_small_sample", col = "bmp_net", n = 3))
  expect_match(issues_as_df(iss, "es", source = st)$text, "BMP neto", fixed = TRUE)
  expect_match(issues_as_df(iss, "es")$text, "bmp_net", fixed = TRUE)
  expect_identical(iss[[1]]$args$col, "bmp_net")        # the issue is unchanged
  html <- as.character(alert_box(iss, "en", source = st))
  expect_match(html, "Net BMP", fixed = TRUE)
  notes <- list(c(note("note_hl_ties", achieved = 97.1), parameter = "bmp_net"),
                c(note("note_hl_ties", achieved = 97.1), parameter = "vs_removal"))
  expect_match(notes_as_text(notes, "es", source = st),
               "BMP neto, Eliminación de SV", fixed = TRUE)
  expect_match(notes_as_text(notes, "es"), "bmp_net, vs_removal", fixed = TRUE)
})

test_that("figures take the labels of the factors and the response", {
  set.seed(5)
  d <- data.frame(A = rep(c("a", "b"), each = 6), B = rep(c("x", "y"), 6),
                  y = stats::rnorm(12))
  expect_identical(plot_interaction(d, "y", "A", "B")$labels$colour, "A")
  expect_identical(plot_interaction(d, "y", "A", "B",
                                    colour_lab = "Tratamiento")$labels$colour,
                   "Tratamiento")
  st <- res_bmp(reference_level = "Celulosa", comparisons = "control")$st
  expect_identical(plot_control(st$oneway, "bmp_net", "es")$labels$title,
                   "bmp_net")
  expect_identical(plot_control(st$oneway, "bmp_net", "es",
                                title = "BMP neto (NmL CH4 g VS-1)")$labels$title,
                   "BMP neto (NmL CH4 g VS-1)")
  f <- tempfile(fileext = ".html")
  render_report_html(st, f, "es", meta = list(title = "t"))
  html <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  unlink(f)
  expect_match(html, "<h3>BMP neto (NmL CH4 g VS-1)</h3>", fixed = TRUE)
  expect_match(html, ">BMP neto (NmL CH4 g VS-1)<", fixed = TRUE)
  # The figure against the control and the figure of the groups.
  alts <- gregexpr("alt='BMP neto (NmL CH4 g VS-1)'", html, fixed = TRUE)[[1]]
  expect_identical(length(alts), 2L)
  expect_no_match(html, "alt='bmp_net'", fixed = TRUE)
})

test_that("the results step labels its selector, axes and card", {
  st <- res_bmp(reference_level = "Celulosa", comparisons = "control")$st
  rv <- shiny::reactiveValues(results = st, lang = "es")
  shiny::testServer(mod_results_server, args = list(rv = rv), {
    session$flushReact()
    session$setInputs(plot_var = "vs_removal")
    p <- main_plot()
    expect_identical(p$labels$x, "Tratamiento")
    expect_identical(p$labels$y, "Eliminación de SV (%)")
    expect_identical(control_plot()$labels$title, "Eliminación de SV (%)")
    # A change of language relabels the selector and keeps the choice.
    rv$lang <- "en"
    session$flushReact()
    html <- as.character(output$plot_controls$html)
    expect_match(html, "VS removal (%)", fixed = TRUE)
    expect_match(html, "<option value=\"vs_removal\" selected>", fixed = TRUE)
  })
})

test_that("the design table and the roles name the columns by their labels", {
  a <- res_bmp()$a
  rv <- shiny::reactiveValues(raw = a$data, data = a$data, lang = "es",
                              manifest = a$manifest, vars = a$vars)
  shiny::testServer(mod_variables_server, args = list(rv = rv), {
    session$setInputs(responses = a$vars$responses, group = a$vars$group,
                      factor2 = "", order_col = "", id_col = a$vars$id_col %||% "")
    session$flushReact()
    expect_identical(names(design_table())[1], "Tratamiento")
  })
  rv <- shiny::reactiveValues(raw = a$data, data = a$data, lang = "es",
                              manifest = a$manifest, vars = a$vars)
  shiny::testServer(mod_analysis_server, args = list(rv = rv), {
    session$flushReact()
    html <- as.character(output$roles_ui$html)
    expect_match(html, "BMP neto (NmL CH4 g VS-1)", fixed = TRUE)
  })
})

## --- B7: every results table names the responses by their labels ---------------------

# A two-factor test with a labelled response (helper-bmp.R), analysed with the
# modules the interface proposes for it (no one-way model).
res_two <- function() {
  a <- labelled_two()
  run_analysis(a$data, a$vars,
               analysis_options(modules = default_modules(a$data, a$vars)),
               raw = a$data, source_name = a$source_name,
               source_hash = a$source_hash)
}

# A 3 x 3 factorial with four units per cell.
sim_factorial <- function() {
  set.seed(11)
  d <- expand.grid(A = c("a1", "a2", "a3"), B = c("b1", "b2", "b3"), rep = 1:4,
                   stringsAsFactors = FALSE)
  d$y <- stats::rnorm(nrow(d), 10 + match(d$A, c("a1", "a2", "a3")) *
                        match(d$B, c("b1", "b2", "b3")))
  d
}

test_that("the results tables and their files name the responses by their labels", {
  st <- res_bmp()$st
  for (lang in c("es", "en")) {
    labs <- column_axis_label(st, c("bmp_net", "vs_removal"), lang)
    tabs <- all_tables(st, lang)
    var <- tr("tbl_parameter", lang)
    with_var <- Filter(function(t) var %in% names(t), tabs)
    expect_gt(length(with_var), 7)
    for (nm in names(with_var)) {
      expect_true(all(with_var[[nm]][[var]] %in% labs), info = paste(lang, nm))
    }
    # No results table keeps a column name; the provenance is a record and
    # keeps them.
    tabs[[tr("res_provenance", lang)]] <- NULL
    cells <- unlist(lapply(tabs, function(t) {
      c(names(t), unlist(lapply(t, as.character)))
    }))
    expect_false(any(grepl("\\b(bmp_net|vs_removal|treatment)\\b", cells,
                           perl = TRUE)), info = lang)
    # The CSV, in both styles: the labels with the plain unit.
    ftab <- with_decimal_mark(".", tabs)[[tr("res_global", lang)]]
    for (style in c("standard", "excel_es")) {
      f <- tempfile(fileext = ".csv")
      write_table_csv(ftab, f, style)
      csv <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
      unlink(f)
      for (l in labs) expect_match(csv, l, fixed = TRUE, info = paste(lang, style))
      expect_no_match(csv, "bmp_net", fixed = TRUE)
      expect_no_match(csv, "CH₄", fixed = TRUE)
    }
  }
  expect_identical(column_axis_label(st, "bmp_net", "es"), "BMP neto (NmL CH4 g VS-1)")
  expect_identical(column_axis_label(st, "bmp_net", "en"), "Net BMP (NmL CH4 g VS-1)")
  # The methods paragraph names the responses of each family by their labels.
  expect_match(methods_paragraph(st, "es"), "BMP neto, Eliminación de SV", fixed = TRUE)
  expect_no_match(methods_paragraph(st, "en"), "bmp_net", fixed = TRUE)
  # So do the warnings that list responses in their text.
  n <- list(list(key = "note_sens_robust_na", args = list(vars = "bmp_net, vs_removal")))
  expect_match(notes_as_text(n, "en", source = st), "for Net BMP, VS removal:", fixed = TRUE)
  expect_match(notes_as_text(n, "en"), "for bmp_net, vs_removal:", fixed = TRUE)
  # The engine keeps the column names: they are identifiers (the record, the
  # selectors, the lookups).
  expect_identical(st$oneway$global$Parameter, c("bmp_net", "vs_removal"))
  expect_identical(st$oneway$results[["bmp_net"]]$label, "bmp_net")
})

test_that("the CSV of the export step carries the labels and the plain unit", {
  st <- res_bmp()$st
  shiny::testServer(mod_export_server, args = list(rv = numora_rv(results = st)), {
    session$setInputs(table = tr("res_desc", "es"), csv_style = "excel_es")
    csv <- paste(readLines(output$csv, encoding = "UTF-8", warn = FALSE),
                 collapse = "\n")
    expect_match(csv, "\"BMP neto (NmL CH4 g VS-1)\"", fixed = TRUE)
    expect_match(csv, "\"Eliminación de SV (%)\"", fixed = TRUE)
    expect_no_match(csv, "bmp_net", fixed = TRUE)
    expect_no_match(csv, "CH₄", fixed = TRUE)
  })
})

test_that("a generic file keeps its column names in every table", {
  st <- run_analysis(sim_groups(n = c(5, 6, 7), mean = c(0, 1, 2)), one_way_vars())
  tabs <- all_tables(st, "es")
  expect_identical(unique(tabs[[tr("res_global", "es")]]$Variable), "y")
  expect_identical(unique(tabs[[tr("res_desc", "es")]]$Variable), "y")
  expect_identical(with_response_units(tabs[[1]], st, "es", pretty = TRUE), tabs[[1]])
})

test_that("the factorial tables name the factors by their labels", {
  st <- res_two()
  tw <- st$twoway
  t <- table_twoway(tw, "es", source = st)
  expect_identical(t[[tr("tbl_term", "es")]],
                   c("Tratamiento", "Temperatura", "Tratamiento × Temperatura"))
  cells <- table_twoway_cells(tw, "en", source = st)
  expect_identical(names(cells)[2:3], c("Tratamiento", "Temperatura"))
  ct <- table_twoway_contrasts(tw, "es", source = st)
  expect_identical(ct[[2]][1:3], c("efecto simple de Tratamiento", "efecto simple de Tratamiento",
                                   "efecto simple de Temperatura"))
  expect_identical(ct[[3]], c("Temperatura = 35 °C", "Temperatura = 55 °C",
                              "Tratamiento = Inóculo A", "Tratamiento = Inóculo B", "-"))
  # The files of the export step, too; the numbers do not move.
  tabs <- all_tables(st, "es")
  expect_identical(tabs[[tr("res_twoway", "es")]][[1]],
                   rep("Rendimiento de metano (NmL CH4 g VS-1)", 3))
  expect_identical(tabs[[tr("res_twoway", "es")]][[2]], t[[2]])
  expect_identical(t[[tr("tbl_f", "es")]], table_twoway(tw, "es")[[tr("tbl_f", "es")]])
  # Without a source too: the factors are named by their columns.
  expect_identical(table_twoway(tw, "es")[[tr("tbl_term", "es")]],
                   c("Tratamiento", "Temperatura", "Tratamiento × Temperatura"))
  expect_identical(table_twoway_contrasts(tw, "es")[[3]][1], "Temperatura = 35 °C")
})

## --- B5: units written for reading, only on the screen ---------------------------------

test_that("the screen writes the units for reading; files and figures keep them plain", {
  st <- res_bmp(reference_level = "Celulosa", comparisons = "control")$st
  u_pretty <- "BMP neto (NmL CH₄ g VS⁻¹)"
  u_plain <- "BMP neto (NmL CH4 g VS-1)"
  expect_identical(column_axis_label(st, "bmp_net", "es", pretty = TRUE), u_pretty)
  expect_identical(column_axis_label(st, "bmp_net", "en", pretty = TRUE),
                   "Net BMP (NmL CH₄ g VS⁻¹)")
  tab <- table_desc(st$oneway, "es")
  expect_true(u_pretty %in% with_response_units(tab, st, "es", pretty = TRUE)$Variable)
  expect_true(u_plain %in% with_response_units(tab, st, "es")$Variable)
  expect_match(result_cards_html(st$oneway, "es", source = st, pretty_units = TRUE),
               paste0(">", u_pretty, "<"), fixed = TRUE)
  # Every table of the files is plain.
  cells <- unlist(lapply(all_tables(st, "es"), function(t) {
    c(names(t), unlist(lapply(t, as.character)))
  }))
  expect_true(u_plain %in% cells)
  expect_false(any(grepl("CH₄|VS⁻¹", cells)))

  shiny::testServer(mod_results_server, args = list(rv = numora_rv(results = st)), {
    session$flushReact()
    # The tables and the card of the screen.
    expect_match(as.character(output$conf_tab), u_pretty, fixed = TRUE)
    expect_match(as.character(output$body$html), paste0(">", u_pretty, "<"), fixed = TRUE)
    # The figures keep the plain unit.
    session$setInputs(plot_var = "bmp_net")
    expect_identical(main_plot()$labels$y, u_plain)
    expect_identical(control_plot()$labels$title, u_plain)
  })

  # The report is HTML: its tables and cards write the unit for reading; its
  # figures, and the headings that name them, keep it plain.
  f <- tempfile(fileext = ".html")
  render_report_html(st, f, "es", meta = list(title = "t"))
  html <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  unlink(f)
  expect_match(html, paste0("<td>", u_pretty, "</td>"), fixed = TRUE)
  expect_match(html, paste0("<span class='rc-name'>", u_pretty, "</span>"), fixed = TRUE)
  expect_match(html, paste0("<h3>", u_plain, "</h3>"), fixed = TRUE)
  expect_match(html, paste0("alt='", u_plain, "'"), fixed = TRUE)
  expect_no_match(html, paste0("<td>", u_plain, "</td>"), fixed = TRUE)
})

## --- B3: the card of the factorial model -------------------------------------------------

test_that("the factorial card leads with the interaction, then the simple effects", {
  st <- res_two()
  tw <- st$twoway
  card <- twoway_cards_html(tw, "es", source = st, pretty_units = TRUE)
  lead <- card_lead(card)
  det <- card_details(card)
  expect_match(lead, ">Rendimiento de metano (NmL CH₄ g VS⁻¹)<", fixed = TRUE)
  expect_match(lead, "Modelo factorial: Tratamiento × Temperatura", fixed = TRUE)
  expect_match(lead, tr("rc_tw_question", "es", f1 = "Tratamiento",
                        f2 = "Temperatura"), fixed = TRUE)
  # The interaction: its contrast with its interval and one p.
  expect_match(lead, "Contraste de interacción: (Inóculo B − Inóculo A) × (55 °C − 35 °C)",
               fixed = TRUE)
  expect_match(lead, "<span class='rc-value'>-22,9</span>", fixed = TRUE)
  expect_match(lead, "IC 95 % [-41,2; -4,7]", fixed = TRUE)
  expect_match(lead, "0,020 (sin ajuste, m = 1)", fixed = TRUE)
  # The simple effects of the first factor at each level of the second.
  expect_match(lead, "<th>Temperatura</th>", fixed = TRUE)
  expect_match(lead, "IC 97,5 % (Bonferroni)", fixed = TRUE)
  expect_match(lead, "p corregido (Holm, m\u00a0=\u00a02)", fixed = TRUE)
  expect_match(lead, paste0("<td>35 °C</td><td>Inóculo B − Inóculo A</td><td>-14,8</td>",
                            "<td>[-34,3; 4,6]</td><td>0,056</td>"), fixed = TRUE)
  expect_match(lead, paste0("<td>55 °C</td><td>Inóculo B − Inóculo A</td><td>-37,8</td>",
                            "<td>[-57,4; -18,1]</td><td>0,005</td>"), fixed = TRUE)
  expect_match(lead, "<dt>n por celda</dt><dd>3–3 (N = 12, 2 × 2)</dd>", fixed = TRUE)
  # The effects of the second factor stay in their table, and the F test of
  # the interaction is folded: one p for each statement.
  expect_no_match(lead, "55 °C − 35 °C</td>", fixed = TRUE)
  expect_no_match(lead, "0,046", fixed = TRUE)
  # Welch-James: a one-df term is the Welch test of its contrast, so the F
  # test of the interaction gives the p of the contrast (F = t², same df).
  expect_match(det, paste0("<td>Tratamiento × Temperatura</td><td>1; 8,0</td>",
                           "<td>8,40</td><td>0,020</td>"), fixed = TRUE)
  expect_match(det, "<th>F (Welch-James, varianzas distintas)</th>", fixed = TRUE)
  expect_match(det, "<th>p corregido (sin ajuste, m\u00a0=\u00a01)</th>", fixed = TRUE)
  expect_match(det, tr("note_twoway_eta_descriptive", "es"), fixed = TRUE)
  expect_no_match(card, "ch4_yield", fixed = TRUE)
  # The numbers are those of the engine, only formatted.
  ct <- tw$contrasts[tw$contrasts$Family == "interaction", ]
  expect_match(lead, num_fmt(ct$Estimate, auto_digits(c(ct$Estimate, ct$CI_low, ct$CI_high)),
                             "es"), fixed = TRUE)

  # In English, and without a source: the column names and the plain unit.
  en <- twoway_cards_html(tw, "en")
  expect_match(en, "<span class='rc-name'>ch4_yield</span>", fixed = TRUE)
  expect_match(en, "Factorial model: Tratamiento × Temperatura", fixed = TRUE)
  expect_match(en, "95% CI [-41.2, -4.7]", fixed = TRUE)
  expect_match(en, "0.020 (no adjustment, m = 1)", fixed = TRUE)
  expect_match(en, "<td>1, 8.0</td>", fixed = TRUE)
  expect_identical(twoway_cards_html(NULL, "es"), "")
  # The table of F tests writes its degrees of freedom as the card does:
  # «1; 8,0» in Spanish, where «1, 8» reads as the number 1,8; the
  # denominator df of Welch-James are approximate, with one decimal.
  expect_true(all(grepl("^[0-9]+; [0-9]+(,[0-9])?$", table_twoway(tw, "es")[[3]])))
  expect_true(all(grepl("^[0-9]+, [0-9]+(\\.[0-9])?$", table_twoway(tw, "en")[[3]])))
})

test_that("with many combinations the factorial card leads with the F test", {
  d <- sim_factorial()
  tw <- two_way_anova(d, "y", "A", "B")
  expect_gt(sum(tw$contrasts$Family == "interaction"), TW_CARD_MAX_INTERACTIONS)
  lead <- card_lead(twoway_cards_html(tw, "en"))
  t1 <- tw$table[tw$table$Term_key == "interaction", ]
  expect_match(lead, "F test of the interaction (Welch-James, unequal variances)", fixed = TRUE)
  expect_match(lead, paste0("F(4, ", num_fmt(t1$Df_res, 1, "en"), ") = ",
                            num_fmt(t1$F_value, 2, "en")), fixed = TRUE)
  expect_match(lead, html_escape(padj_fmt(t1$P_adj, t1$P_adjust_method, 1, "en")),
               fixed = TRUE)
  expect_match(lead, est_ci_fmt(t1$Partial_eta2, t1$PE2_low, t1$PE2_high, 3, lang = "en"),
               fixed = TRUE)
  expect_match(lead, tr("rc_tw_interp_test", "en", f1 = "A", f2 = "B"), fixed = TRUE)
  expect_no_match(lead, "Interaction contrast", fixed = TRUE)
  # The nine simple effects of A, with the Bonferroni level of their family.
  expect_match(lead, "99.4% CI (Bonferroni)", fixed = TRUE)
  expect_match(lead, "Adjusted p (Holm, m\u00a0=\u00a09)", fixed = TRUE)
  expect_identical(lengths(regmatches(lead, gregexpr("<tr><td>b[123]</td>", lead))), 9L)

  # Two or three interaction contrasts are listed, each with its interval.
  tw2 <- two_way_anova(d[d$A != "a3", ], "y", "A", "B")
  lead2 <- card_lead(twoway_cards_html(tw2, "en"))
  expect_match(lead2, "Interaction contrast</span>", fixed = TRUE)
  expect_match(lead2, "(a2 − a1) × (b3 − b1)", fixed = TRUE)
  expect_match(lead2, "98.3% CI (Bonferroni)", fixed = TRUE)
  expect_match(lead2, "Adjusted p (Holm, m\u00a0=\u00a03)", fixed = TRUE)
  expect_no_match(lead2, "F test of the interaction", fixed = TRUE)
})

test_that("a response the factorial model cannot fit gets a card with the reason", {
  d <- sim_factorial()
  d <- d[d$A != "a3", ]
  d$z <- d$y
  d$z[d$A == "a1" & d$B == "b1"] <- NA
  tw <- two_way_anova(d, c("y", "z"), "A", "B")
  cards <- twoway_cards_html(tw, "es")
  expect_identical(lengths(regmatches(cards, gregexpr("class='rc-card'", cards))), 2L)
  expect_match(cards, tr("note_twoway_empty_cell", "es", n = 1), fixed = TRUE)
  expect_identical(small_n_twoway(tw), TRUE)
  expect_identical(small_n_twoway(list()), FALSE)
})

test_that("the factorial card is shown on the screen and in both reports", {
  st <- res_two()
  expect_false("oneway" %in% st$options$modules)
  shiny::testServer(mod_results_server, args = list(rv = numora_rv(results = st)), {
    session$flushReact()
    html <- as.character(output$body$html)
    expect_match(html, ">Rendimiento de metano (NmL CH₄ g VS⁻¹)<", fixed = TRUE)
    expect_match(html, "Contraste de interacción: (Inóculo B − Inóculo A)", fixed = TRUE)
    expect_match(html, "data-i18n=\"res_summary_tw_help\"", fixed = TRUE)
    # Three units per cell: the interval leads the reading.
    expect_match(html, tr("note_small_n_ci_first", "es"), fixed = TRUE)
    # No one-way card: that model did not run.
    expect_no_match(html, "data-i18n=\"res_summary_help\"", fixed = TRUE)
  })

  f <- tempfile(fileext = ".html")
  render_report_html(st, f, "en", meta = list(title = "t"))
  html <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  unlink(f)
  expect_match(html, "<span class='rc-name'>Methane yield (NmL CH₄ g VS⁻¹)</span>",
               fixed = TRUE)
  expect_match(html, "Factorial model: Tratamiento × Temperatura", fixed = TRUE)
  expect_match(html, tr("note_small_n_ci_first", "en"), fixed = TRUE)
  expect_match(html, "<td>Tratamiento × Temperatura</td>", fixed = TRUE)
  expect_match(html, "<td>Temperatura = 35 °C</td>", fixed = TRUE)

  # The report of the export step is that same standalone report, the only
  # route since Numora 1.2.0 (NC-1), from any folder.
  f <- tempfile(fileext = ".html")
  old <- setwd(tempdir())
  tryCatch(render_report(st, f, "es", meta = list(title = "t")),
           finally = setwd(old))
  html <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  unlink(f)
  expect_match(html, "Modelo factorial: Tratamiento × Temperatura", fixed = TRUE)
  expect_match(html, ">Rendimiento de metano (NmL CH₄ g VS⁻¹)<", fixed = TRUE)
  expect_match(html, "Temperatura = 35 °C", fixed = TRUE)
})

test_that("the texts of the factorial card exist in both languages", {
  keys <- c("rc_tw_model", "rc_tw_question", "rc_tw_inter_test", "rc_tw_interp_test",
            "rc_tw_simple", "rc_tw_n", "rc_tw_anova", "rc_tw_notes",
            "res_summary_tw_help")
  expect_bilingual(keys)
  expect_false(grepl("{", I18N$res_summary_tw_help[["es"]], fixed = TRUE))
})

## --- Las unidades en tablas, figuras e informe, y la caja de las letras --------------

test_that("results tables name every response with its unit when it is known", {
  tab <- data.frame(Variable = c("bmp_net", "vs_removal", "other"), n = 1:3,
                    stringsAsFactors = FALSE)
  units <- c(bmp_net = "NmL CH4 g VS-1", vs_removal = "%")
  for (lang in c("es", "en")) {
    expect_identical(with_response_units(tab, units, lang)$Variable,
                     c("bmp_net (NmL CH4 g VS-1)", "vs_removal (%)", "other"))
  }
  # A generic dataset has no units, and a table without a Variable column is
  # not a results table: both come back as they were.
  expect_identical(with_response_units(tab, NULL, "es"), tab)
  expect_identical(with_response_units(tab, list(), "en"), tab)
  other <- data.frame(Item = "bmp_net", Value = 1)
  expect_identical(with_response_units(other, units, "es"), other)
  expect_null(with_response_units(NULL, units, "es"))
})

test_that("a package analysis shows its units in tables, figures and the report", {
  st <- bmp_run()
  # The tables name each response by its label in the language of the page
  # (B7), with its unit.
  labs <- list(es = c("BMP neto (NmL CH4 g VS-1)", "Eliminación de SV (%)"),
               en = c("Net BMP (NmL CH4 g VS-1)", "VS removal (%)"))
  for (lang in c("es", "en")) {
    tabs <- all_tables(st, lang)
    desc <- tabs[[tr("res_desc", lang)]]
    expect_true(all(desc[[tr("tbl_parameter", lang)]] %in% labs[[lang]]), info = lang)
    expect_true(all(tabs[[tr("res_global", lang)]][[1]] %in% labs[[lang]]), info = lang)
  }
  p <- plot_groups(st$oneway$results[["bmp_net"]],
                   ylab = with_unit("bmp_net", response_unit(st, "bmp_net")))
  expect_identical(p$labels$y, "bmp_net (NmL CH4 g VS-1)")

  f <- tempfile(fileext = ".html")
  render_report_html(st, f, "en", meta = list(title = "t"))
  html <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  # The tables of the report: the label, and the unit written for reading (B5).
  expect_match(html, "Net BMP (NmL CH₄ g VS⁻¹)", fixed = TRUE)
  expect_no_match(html, "bmp_net (NmL CH4 g VS-1)", fixed = TRUE)
  # The figures are titled with the label of the response and its unit.
  expect_match(html, "<h3>VS removal (%)</h3>", fixed = TRUE)

  # A generic file keeps its column names.
  gen <- run_analysis(sim_groups(n = c(8, 9)), one_way_vars())
  expect_identical(all_tables(gen, "es")[[tr("res_desc", "es")]]$Variable[1], "y")
  expect_identical(with_unit("y", response_unit(gen, "y")), "y")
})

test_that("the results step shows the units in its tables and its selector", {
  rv <- numora_rv()
  shiny::isolate(rv$results <- bmp_run())
  shiny::testServer(mod_results_server, args = list(rv = rv), {
    session$flushReact()
    # The selector names each response by its label and its unit.
    expect_match(as.character(output$plot_controls$html), "BMP neto (NmL CH4 g VS-1)",
                 fixed = TRUE)
    expect_match(as.character(output$conf_tab), "Eliminación de SV (%)", fixed = TRUE)
  })
})

test_that("the letters box is replaced by its reason when there are no letters", {
  d3 <- sim_groups(n = c(4, 4, 4), mean = c(0, 2, 3))
  ctrl <- run_analysis(d3, one_way_vars(),
                       analysis_options(reference_level = "a", comparisons = "control"))
  expect_false(has_letters(ctrl$oneway))
  expect_identical(letters_unavailable_key(ctrl$oneway), "res_letters_control")
  never <- run_analysis(d3, one_way_vars(), analysis_options(pairwise = "never"))
  expect_false(has_letters(never$oneway))
  expect_identical(letters_unavailable_key(never$oneway), "res_letters_none")
  all <- run_analysis(d3, one_way_vars(), analysis_options())
  expect_true(has_letters(all$oneway))
  # Two groups against a control are a single pair: its letters are valid.
  two <- run_analysis(sim_groups(n = c(4, 4), mean = c(0, 2)), one_way_vars(),
                      analysis_options(reference_level = "a", comparisons = "control"))
  expect_true(has_letters(two$oneway))
  expect_false(has_letters(list()))

  for (lang in c("es", "en")) {
    expect_true(nzchar(tr("res_letters_control", lang)))
    expect_true(nzchar(tr("res_letters_none", lang)))
  }

  rv <- numora_rv()
  shiny::isolate(rv$results <- ctrl)
  shiny::testServer(mod_results_server, args = list(rv = rv), {
    session$flushReact()
    html <- as.character(output$plot_controls$html)
    expect_match(html, 'data-i18n="res_letters_control"', fixed = TRUE)
    expect_no_match(html, "show_letters", fixed = TRUE)
  })
  shiny::isolate(rv$results <- all)
  shiny::testServer(mod_results_server, args = list(rv = rv), {
    session$flushReact()
    expect_match(as.character(output$plot_controls$html), "show_letters", fixed = TRUE)
  })
})

## --- La columna de los grupos lleva la etiqueta del factor (N11a) --------------------

test_that("the column of groups is headed by the label of the factor", {
  st <- bmp_run()
  for (lang in c("es", "en")) {
    tab <- table_desc(st$oneway, lang, source = st)
    expect_identical(names(tab)[2], "Tratamiento")
    expect_false(tr("tbl_group", lang) %in% names(tab))

    # without a source, the column name of the factor (the label of a
    # generic file)
    expect_identical(names(table_desc(st$oneway, lang))[2], "Tratamiento")
    at <- all_tables(st, lang)
    expect_identical(names(at[[tr("res_desc", lang)]])[2], "Tratamiento")
  }
  # a label that repeats another heading keeps "Grupo"
  expect_identical(group_header("n", NULL, "es", others = "n"), tr("tbl_group", "es"))
  expect_identical(group_header(NULL, NULL, "en"), tr("tbl_group", "en"))
})

## --- Las barras de la figura (NC-4) --------------------------------------------------

test_that("the bars follow alpha and the estimand, and the caption says what they are (NC-4)", {
  set.seed(12)
  d <- data.frame(g = rep(c("A", "B", "C"), each = 7), y = stats::rexp(21) + rep(1:3, each = 7))
  st <- run_analysis(d, one_way_vars(), analysis_options(alpha = 0.10))
  res <- st$oneway$results$y
  p <- plot_groups(res, conf = 0.90, lang = "es")
  b <- ggplot2::ggplot_build(p)
  bars <- b$data[[which(vapply(p$layers, function(l) inherits(l$geom, "GeomErrorbar"),
                               logical(1)))[1]]]
  a <- d$y[d$g == "A"]
  expect_equal(min(bars$ymin), mean(a) - stats::qt(0.95, 6) * stats::sd(a) / sqrt(7))
  expect_match(p$labels$caption, "IC del 90 %", fixed = TRUE)
  # trimmed mean and median as centres
  tb <- group_bars(d$y, d$g, c("A", "B", "C"), "trimmed", 0.95)
  ts <- trim_stats(a)
  expect_equal(tb$center[1], ts$tmean)
  expect_equal(tb$low[1], ts$tmean - stats::qt(0.975, ts$h - 1) * sqrt(ts$d))
  rb <- group_bars(d$y, d$g, c("A", "B", "C"), "rank", 0.95)
  expect_equal(rb$center[1], stats::median(a))
  expect_equal(c(rb$low[1], rb$high[1]), sort(a)[c(1, 7)])
  # five units cannot give a distribution-free 95 % interval of the median
  expect_true(is.na(group_bars(1:5, factor(rep("A", 5)), "A", "rank", 0.95)$low))
  expect_match(plot_groups(res, estimand = "rank", lang = "en")$labels$caption,
               "median of each group", fixed = TRUE)
})


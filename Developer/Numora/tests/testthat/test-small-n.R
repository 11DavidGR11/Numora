## Very small groups (n <= 4): what can and cannot be shown honestly -- the
## trimmed mean that trims nothing, the Hodges-Lehmann interval that does not
## exist, the exact permutation and its smallest attainable p, d with the
## average SD, and the labels of the factorial model.

three_and_three <- function() {
  data.frame(g = factor(rep(c("a", "b"), each = 3)),
             y = c(1.2, 3.4, 2.2, 5.1, 4.0, 6.3))
}

test_that("20% trimming applies only from five units per group", {
  expect_false(trim_applicable(3))
  expect_false(trim_applicable(4))
  expect_true(trim_applicable(5))
  expect_false(trim_applicable(NA))
  expect_true(trim_applicable(3, tr = 0.4))   # floor(0.4 * 3) = 1
})

test_that("with n <= 4 the robust analysis is 'not applicable', and says so", {
  f <- analyse_family(three_and_three(), "y", "g", n_perm = 0)
  expect_identical(f$global$Robust_test, "trim_na")
  expect_true(is.na(f$global$Robust_p))
  expect_true(has_key(f$notes, "note_small_n_ci_first"))
  keys <- vapply(f$results$y$rationale, `[[`, character(1), "key")
  expect_true("rat_robust_na" %in% keys)
  for (lang in c("es", "en")) {
    rob <- table_robust(f, lang)
    expect_true(tr("test_trim_na", lang) %in% unlist(rob))
  }
  expect_match(tr("test_trim_na", "es"), "no aplicable", fixed = TRUE)
  # When the diagnostics would have asked for the robust analysis (here an
  # extreme value in the large group), the note says that it cannot exist
  # because the smallest group has four units.
  skewed <- sim_groups(n = c(4, 20), seed = 3)
  skewed$y[24] <- 25
  fs <- analyse_family(skewed, "y", "g", n_perm = 0)
  expect_true(has_key(fs$notes, "note_robust_na"))
  expect_false(has_key(fs$notes, "note_robust_added"))
  expect_match(tr("note_small_n_ci_first", "es"),
               "el intervalo de confianza es la información principal; el p-valor apenas discrimina",
               fixed = TRUE)

  f5 <- analyse_family(sim_groups(n = c(5, 5)), "y", "g", n_perm = 0)
  expect_false(identical(f5$global$Robust_test, "trim_na"))
  expect_false(has_key(f5$notes, "note_small_n_ci_first"))
  expect_true(small_n_results(f))
  expect_false(small_n_results(f5))
})

test_that("the trimmed estimand with n <= 4 is declared equal to the mean", {
  f <- analyse_family(three_and_three(), "y", "g", estimand = "trimmed", n_perm = 0)
  expect_true(has_key(f$notes, "note_trim_equals_mean"))
  w <- t.test(y ~ g, data = three_and_three())
  expect_equal(f$global$P_value, w$p.value, tolerance = 1e-8)
})

test_that("an infinite Hodges-Lehmann interval is reported as not estimable", {
  h <- hodges_lehmann(c(1, 2, 3), c(4, 5, 6))
  expect_equal(h$estimate, 3)
  expect_true(all(is.na(h$ci)))
  expect_identical(h$ci_status, "not_estimable")
  expect_equal(h$p_min, 2 / choose(6, 3))            # 0.1
  expect_equal(h$p.value, 0.1)

  # 4 + 4: an interval exists, but at 97.1%, not at the 95% asked for.
  h4 <- hodges_lehmann(c(1, 2, 3, 4.5), c(4, 5, 6, 7.2))
  expect_identical(h4$ci_status, "ok")
  expect_true(all(is.finite(h4$ci)))
  expect_equal(h4$conf_achieved, 1 - 2 / choose(8, 4), tolerance = 1e-3)
  expect_equal(h4$p_min, 2 / choose(8, 4))

  f <- analyse_family(three_and_three(), "y", "g", estimand = "rank", n_perm = 0)
  expect_true(is.na(f$global$CI_low) && is.na(f$global$CI_high))
  expect_true(has_key(f$notes, "note_hl_not_estimable"))
  for (lang in c("es", "en")) {
    txt <- paste(unlist(table_global(f, lang)), collapse = " ")
    expect_match(txt, tr("ci_not_estimable", lang), fixed = TRUE)
  }
  expect_match(tr("ci_not_estimable", "es"), "no estimable con este n", fixed = TRUE)
})

test_that("allocations are enumerated completely and without repetition", {
  expect_equal(n_allocations(c(3, 3)), 20)
  expect_equal(n_allocations(c(3, 3, 3)), 1680)
  a <- enumerate_allocations(c(2, 2))
  expect_identical(dim(a), c(4L, 6L))
  expect_true(all(apply(a, 2, function(x) setequal(x, 1:4))))
  # As partitions (group 1 = first two rows), all six are different.
  firsts <- apply(a[1:2, ], 2, function(x) paste(sort(x), collapse = "-"))
  expect_identical(length(unique(firsts)), 6L)
  a3 <- enumerate_allocations(c(3, 3, 3))
  expect_identical(dim(a3), c(9L, 1680L))
  key <- apply(a3, 2, function(x) {
    paste(vapply(split(x, rep(1:3, each = 3)), function(v) {
      paste(sort(v), collapse = ".")
    }, character(1)), collapse = "|")
  })
  expect_identical(length(unique(key)), 1680L)
})

test_that("the exact permutation p equals a count by hand, with its minimum", {
  d <- three_and_three()
  pt <- permutation_test(d$y, d$g, "mean", n_perm = 999)
  expect_true(pt$exact)
  expect_equal(pt$n_total, 20)
  expect_identical(pt$n_valid, 20L)
  # By hand: Welch's t squared (Welch's F with two groups) for every split.
  cmb <- utils::combn(6, 3)
  t2 <- apply(cmb, 2, function(i) unname(t.test(d$y[-i], d$y[i])$statistic)^2)
  obs <- unname(t.test(d$y[4:6], d$y[1:3])$statistic)^2
  expect_equal(pt$p, mean(t2 >= obs - 1e-10))
  expect_equal(pt$p_min, 0.1)      # a split and its mirror: 2 / 20

  # Three groups of three: 1680 allocations; the most extreme is reached by
  # the 3! relabellings of one partition.
  d3 <- sim_groups(n = c(3, 3, 3), mean = c(0, 1, 2), seed = 7)
  p3 <- permutation_test(d3$y, d3$g, "mean", n_perm = 999)
  expect_true(p3$exact)
  expect_equal(p3$n_total, 1680)
  expect_equal(p3$p_min, 6 / 1680)

  # Beyond PERM_EXACT_MAX allocations the Monte Carlo test is kept.
  d10 <- sim_groups(n = c(10, 10))
  pm <- permutation_test(d10$y, d10$g, "mean", n_perm = 199)
  expect_false(pm$exact)
  expect_equal(pm$p_min, 1 / (pm$n_valid + 1))
})

## RF-25 and RF-26: with two groups every allocation counts, also those that
## leave a group without spread.
test_that("with two groups the exact permutation counts every allocation", {
  p <- function(a, b, s = "mean") permutation_test(c(a, b), rep(c("a", "b"), c(length(a), length(b))), s)
  x <- p(c(5, 5, 5), c(6, 7, 8))                  # the observed one has a constant group
  expect_equal(x$p, 0.1); expect_identical(x$n_valid, 20L)
  expect_equal(p(c(5, 5, 6), c(5, 7, 8))$p, 0.4)
  expect_equal(p(c(2, 2, 2, 3), c(2, 4, 5, 6))$p, 10 / 70)
  expect_identical(p(c(2, 2, 2, 3), c(2, 4, 5, 6))$n_valid, 70L)
  # the same with the decimals moved, and both groups constant
  expect_equal(p(c(0.5, 0.5, 0.6), c(0.5, 0.7, 0.8))$p, 0.4)
  expect_equal(p(c(1, 1, 1), c(2, 2, 2))$p, 0.1)
  expect_equal(p(c(1, 2, 2), c(1, 2, 2))$p, 1)
  expect_true(is.na(p(c(3, 3, 3), c(3, 3, 3))$p))
  # the trimmed mean too, whose winsorized variance can be 0 with one outlier
  y <- p(c(5, 5, 5, 5, 9), c(6, 7, 8, 9, 10), "trimmed")
  expect_identical(y$n_valid, 252L); expect_true(is.finite(y$p))
  # without constant groups, the same as Welch's F
  d <- three_and_three()
  z <- matrix(0, 6, 2); z[cbind(1:6, as.integer(factor(d$g)))] <- 1
  yc <- matrix(d$y - mean(d$y), ncol = 1)
  expect_equal(perm_welch_block(yc, c(3, 3), z),
               unname(oneway.test(y ~ g, d)$statistic))
})

## RF-35: three groups of two, Games-Howell without p says so and gives no warnings.
test_that("Games-Howell with fewer than 2 df gives NA, without warnings", {
  d <- data.frame(g = factor(rep(c("a", "b", "c"), each = 2)), y = c(1, 1.4, 3, 3.1, 6, 7.5))
  warned <- character(0)
  gh <- withCallingHandlers(posthoc_games_howell(d), warning = function(w) {
    warned <<- c(warned, conditionMessage(w)); invokeRestart("muffleWarning")
  })
  expect_identical(warned, character(0))
  expect_true(any(is.na(gh$P_adjusted)))
  expect_false(any(is.nan(gh$P_adjusted)))
  na <- is.na(gh$P_adjusted)
  expect_true(all(is.na(gh$CI_low[na]) & is.na(gh$ES_low[na])))
})

test_that("a permutation that cannot reach alpha is said, in the notes", {
  f <- analyse_family(three_and_three(), "y", "g", n_perm = 999)
  expect_true(isTRUE(f$global$Perm_exact))
  expect_equal(f$global$P_perm_min, 0.1)
  expect_true(has_key(f$notes, "note_perm_min_p"))
  st <- run_analysis(three_and_three(), one_way_vars(),
                     analysis_options(n_perm = 999))
  for (lang in c("es", "en")) {
    m <- methods_paragraph(st, lang)
    expect_match(m, tr("meth_perm_exact", lang, n = 20,
                       stat = tr("perm_welch", lang)), fixed = TRUE)
    expect_match(m, tr("meth_small_n", lang, n = SMALL_N_MAX), fixed = TRUE)
  }
})

test_that("d_av follows its definition and agrees with Welch's interval", {
  x1 <- c(10.2, 11.5, 9.8, 10.9); x2 <- c(12.1, 13.4, 11.2, 14.0, 12.8)
  r <- d_av_ci(x1, x2)
  w <- t.test(x2, x1)
  df <- unname(w$parameter)
  # Since 2.4.0 (N3), J is the exact one and is taken at the degrees of
  # freedom of the average of the two variances, not at Welch's df (which
  # stay those of the interval); see test-effectsize.R.
  v1 <- var(x1); v2 <- var(x2)
  nu <- (v1 + v2)^2 / (v1^2 / 5 + v2^2 / 6) - 2
  J <- gamma(nu / 2) / (sqrt(nu / 2) * gamma((nu - 1) / 2))
  s_av <- sqrt((v1 + v2) / 2)
  expect_equal(r$df, df)
  expect_equal(r$estimate, (mean(x2) - mean(x1)) / s_av * J)
  expect_true(r$ci[1] < r$estimate && r$estimate < r$ci[2])
  # The interval excludes zero exactly when Welch's interval does.
  for (seed in 1:30) {
    d <- sim_groups(n = c(3, 4), mean = c(0, 1.2), sd = c(1, 2), seed = seed)
    a <- d$y[d$g == "a"]; b <- d$y[d$g == "b"]
    ci_t <- t.test(b, a)$conf.int
    ci_d <- d_av_ci(a, b)$ci
    expect_identical(ci_t[1] > 0 || ci_t[2] < 0, ci_d[1] > 0 || ci_d[2] < 0)
  }
  f <- analyse_family(sim_groups(n = c(4, 4)), "y", "g", n_perm = 0)
  expect_identical(f$global$ES_type, "d_av")
  expect_identical(d_av_ci(1, c(2, 3))$estimate, NA_real_)
})

test_that("the factorial model labels eta squared descriptive and the cells unadjusted", {
  set.seed(11)
  d <- data.frame(A = factor(rep(c("t", "ctrl"), each = 8)),
                  B = factor(rep(rep(c("b1", "b2"), each = 4), 2)),
                  y = rnorm(16, 10))
  tw <- two_way_anova(d, "y", "A", "B", reference = "ctrl")
  keys <- vapply(tw$notes, `[[`, character(1), "key")
  expect_true("note_twoway_eta_descriptive" %in% keys)
  expect_true("note_twoway_cells_unadjusted" %in% keys)
  expect_true(tr("tbl_eta2_descriptive", "es") %in% names(table_twoway(tw, "es")))
  expect_true(tr("tbl_mean_ci_cell", "en", conf = 95) %in%
                names(table_twoway_cells(tw, "en")))
  # The control is the first level of the factor.
  expect_identical(as.character(tw$cell_means$A[1]), "ctrl")
  expect_identical(rownames(tw$results$y$cells)[1], "ctrl")
})

test_that("the sensitivity analysis leaves out a robust scenario that trims nothing", {
  d <- three_and_three()
  f <- analyse_family(d, "y", "g", n_perm = 0)
  s <- sensitivity_analysis(f, d)
  expect_false("robust" %in% s$long$Scenario)
  expect_true(has_key(s$notes, "note_sens_robust_na"))

  d6 <- sim_groups(n = c(6, 6))
  s6 <- sensitivity_analysis(analyse_family(d6, "y", "g", n_perm = 0), d6)
  expect_true("robust" %in% s6$long$Scenario)
  expect_false(has_key(s6$notes, "note_sens_robust_na"))
})

test_that("the group plot shows the units and no box below five per group", {
  geoms <- function(p) vapply(p$layers, function(l) class(l$geom)[1], character(1))
  f3 <- analyse_family(three_and_three(), "y", "g", n_perm = 0)
  p3 <- plot_groups(f3$results$y, show_points = FALSE)
  expect_false("GeomBoxplot" %in% geoms(p3))
  # The units are drawn even when the points were switched off.
  expect_identical(sum(geoms(p3) == "GeomPoint"), 2L)
  b <- ggplot2::ggplot_build(p3)
  expect_identical(nrow(b$data[[which(geoms(p3) == "GeomPoint")[1]]]), 6L)

  f25 <- analyse_family(sim_groups(n = c(25, 25)), "y", "g", n_perm = 0)
  p25 <- plot_groups(f25$results$y, show_points = FALSE)
  expect_true("GeomBoxplot" %in% geoms(p25))
  expect_identical(sum(geoms(p25) == "GeomPoint"), 1L)   # the means only
})

test_that("long group names and the caption are wrapped to the width of the figure", {
  lv <- c("Control positivo: NaCl 3 % (condición del cultivo)",
          "Control sin inóculo (NaCl 3 %)", "NaCl 1,5 %", "NaCl 6 %", "NaCl 9 %")
  set.seed(3)
  d <- data.frame(g = factor(rep(lv, each = 3), levels = lv), y = rnorm(15, 5))
  f <- analyse_family(d, "y", "g", n_perm = 0)
  p <- plot_groups(f$results$y, lang = "es")
  labels_at <- function(width_cm) {
    op <- options(numora.axis_chars = plot_chars(width_cm))
    on.exit(options(op))
    p$scales$get_scales("x")$get_labels(lv)
  }
  lines_of <- function(x) unlist(strsplit(x, "\n", fixed = TRUE))
  for (w in c(16, 8)) {
    lab <- labels_at(w)
    width <- max(8L, floor(plot_chars(w) / 5) - 2L)
    # Each line fits its share of the axis, unless it is one long word.
    ln <- lines_of(lab)
    expect_true(all(nchar(ln) <= width | !grepl(" ", ln)), info = w)
    # The text is the same, only broken at spaces, and never between a number
    # and its unit.
    expect_identical(gsub("\n", " ", lab, fixed = TRUE), lv, info = w)
    expect_false(any(grepl("[0-9]\n", lab)), info = w)
  }
  expect_identical(labels_at(16)[3:5], lv[3:5])
  expect_true(length(lines_of(labels_at(8))) > length(lines_of(labels_at(16))))

  # The caption: wrapped on the screen and again to the width of the file.
  cap <- p$labels$caption
  expect_true(all(nchar(lines_of(cap)) <= plot_chars()))
  narrow <- lines_of(wrap_caption(cap, plot_chars(8)))
  expect_true(all(nchar(narrow) <= plot_chars(8)))
  expect_identical(paste(narrow, collapse = " "), gsub("\n", " ", cap, fixed = TRUE))
  # A caption that breaks between two sentences on purpose keeps that break.
  two <- "Cada punto es una unidad; cada línea une las medias de un bloque.\nLíneas paralelas: el efecto es el mismo en cada bloque."
  expect_identical(wrap_caption(two, 90), two)
  w2 <- wrap_caption(two, 40)
  expect_true(all(nchar(lines_of(w2)) <= 40))
  expect_match(w2, "bloque.\nLíneas", fixed = TRUE)

  f8 <- tempfile(fileext = ".png")
  on.exit(unlink(f8), add = TRUE)
  save_plot(p, f8, width_cm = 8, height_cm = 8, dpi = 72)
  expect_true(file.exists(f8))
  # save_plot() leaves the width of the screen as it was.
  expect_null(getOption("numora.axis_chars"))
})

test_that("the interaction plot draws every unit behind the means", {
  set.seed(5)
  d <- data.frame(A = rep(c("x", "ctrl"), 6), B = rep(c("p", "q"), each = 6),
                  y = rnorm(12))
  p <- plot_interaction(d, "y", "A", "B", reference = "ctrl")
  b <- ggplot2::ggplot_build(p)
  expect_identical(nrow(b$data[[1]]), 12L)            # the units
  expect_identical(levels(p$data$A)[1], "ctrl")
})

## --- review: what the methods and the sensitivity say with n <= 4 ----------

test_that("with nothing to vary, the sensitivity analysis is empty and the methods do not list it", {
  d <- three_and_three()
  st <- run_analysis(d, one_way_vars())
  # Only the primary rows would remain: nothing to compare them with.
  expect_null(st$sensitivity$long)
  expect_null(st$sensitivity$summary)
  expect_true(has_key(st$sensitivity$notes, "note_sensitivity_empty"))
  expect_true(has_key(st$sensitivity$notes, "note_sens_robust_na"))
  for (lang in c("es", "en")) {
    m <- methods_paragraph(st, lang)
    expect_no_match(m, "scen_", fixed = TRUE)
    expect_no_match(m, "[{][a-z_]+[}]")
  }
  # With QC exclusions there is a scenario again, and it is named.
  raw <- rbind(d, data.frame(g = "a", y = 9))
  st2 <- run_analysis(d, one_way_vars(), raw = raw)
  expect_identical(unique(st2$sensitivity$long$Scenario),
                   c("primary", "full_data"))
  scen <- tr("scen_full_data", "en")
  substr(scen, 1, 1) <- tolower(substr(scen, 1, 1))
  expect_match(methods_paragraph(st2, "en"), scen, fixed = TRUE)
})

test_that("a family with exact and random permutations says which got which", {
  set.seed(8)
  d <- data.frame(g = factor(rep(c("a", "b"), c(3, 60))),
                  small = NA_real_, big = rnorm(63))
  # "small" has 3 + 10 units (286 allocations: exact); "big" 3 + 60 (39 711:
  # random draws).
  d$small[c(1:3, 4:13)] <- rnorm(13)
  st <- run_analysis(d, one_way_vars(responses = c("small", "big")),
                     analysis_options(n_perm = 199, seed = 7))
  g <- st$oneway$global
  expect_identical(g$Perm_exact, c(TRUE, FALSE))
  for (lang in c("es", "en")) {
    m <- methods_paragraph(st, lang)
    stat <- tr(PERM_STATISTICS[["mean"]], lang)
    expect_match(m, tr("meth_perm_mixed", lang, n = g$N_perm[1], stat = stat,
                       nperm = "199", seed = 7, vars = "small"), fixed = TRUE)
    expect_no_match(m, tr("meth_perm_exact", lang, n = g$N_perm[1],
                          stat = stat), fixed = TRUE)
  }
  # Every response exact: the exact sentence alone.
  st3 <- run_analysis(three_and_three(), one_way_vars(),
                      analysis_options(n_perm = 199))
  expect_match(methods_paragraph(st3, "en"),
               tr("meth_perm_exact", "en", n = st3$oneway$global$N_perm,
                  stat = tr(PERM_STATISTICS[["mean"]], "en")), fixed = TRUE)
})

## --- Respuestas constantes, grupos sin dispersión y rangos con cuatro unidades (NA-5, NA-6, NA-4) ---

test_that("a response constant within every group is «not applicable», and the others run (NA-5)", {
  set.seed(8)
  for (k in c(2, 3)) {
    lv <- LETTERS[seq_len(k)]
    d <- data.frame(g = rep(lv, each = 4), y = stats::rnorm(4 * k) + rep(seq_len(k), each = 4),
                    z = rep(seq_len(k), each = 4), stringsAsFactors = FALSE)
    st <- run_analysis(d, one_way_vars(responses = c("y", "z")))
    g <- st$oneway$global
    expect_identical(g$Test[g$Parameter == "z"], "not_applicable")
    expect_false(is.na(g$P_value[g$Parameter == "y"]))
    keys <- vapply(st$oneway$results$z$notes, `[[`, "", "key")
    expect_true("note_within_constant" %in% keys)
  }
})

test_that("a group without spread: a note, the m of the design and no letters (NA-6)", {
  set.seed(9)
  d <- data.frame(g = rep(c("A", "B", "C"), each = 4),
                  y = stats::rnorm(12) + rep(1:3, each = 4),
                  z = c(5, 5, 5, 5, 6, 6, 6, 6, stats::rnorm(4, 7)), stringsAsFactors = FALSE)
  fam <- analyse_family(d, c("y", "z"), "g", n_perm = 0)
  gz <- fam$global[fam$global$Parameter == "z", ]
  expect_false(is.finite(gz$P_value))
  expect_identical(fam$global$Family_size, c(2L, 2L))
  one <- analyse_family(d, "y", "g", n_perm = 0)
  expect_equal(fam$global$P_adj[1], min(1, 2 * one$global$P_value))
  keys <- vapply(fam$results$z$notes, `[[`, "", "key")
  expect_true("note_group_no_variance_p" %in% keys)
  # the pair of the two constant groups has no p: no letters, and a note
  expect_true(all(is.na(fam$results$z$desc$Letter)))
  expect_true("note_letters_na_missing_p" %in% keys)
})

test_that("ranks with four units per group: the smallest p is said and there are no letters (NA-4)", {
  set.seed(10)
  d <- data.frame(g = rep(c("A", "B", "C", "D"), each = 4),
                  y = c(1:4, 11:14, 21:24, 31:34) + stats::rnorm(16, 0, 0.1))
  fam <- analyse_family(d, "y", "g", estimand = "rank", n_perm = 0)
  # Since Numora 2.0.0 the pairs go to Dunn with its permutation p, which can
  # reach alpha with these sizes (test-comparaciones.R); with Mann-Whitney the
  # smallest adjusted p would have been 6 x 2 / choose(8, 4) = 0.17.
  expect_equal(mw_pairs_min_p(fam$posthoc$Group_1, fam$posthoc$Group_2,
                              table(d$g), 6), 6 * 2 / choose(8, 4))
  expect_identical(unique(fam$posthoc$Method), "Dunn (Holm)")
  expect_equal(rank_pairs_min_p(fam$results$y, "rank"), 6 * dunn_min_p(16, 4, 4))
  keys <- vapply(fam$results$y$notes, `[[`, "", "key")
  expect_true("note_rank_pairs_dunn" %in% keys)
  expect_false("note_rank_pairs_min_p" %in% keys)
  expect_false(anyNA(fam$results$y$desc$Letter))
  expect_true(any(fam$posthoc$P_adjusted < 0.05))
  # three groups of two: not even Dunn can reach it (3 x 2 x 2!2!2!/6! = 0.067)
  d2 <- data.frame(g = rep(c("A", "B", "C"), each = 2), y = c(1, 2, 11, 12, 21, 22))
  f2 <- analyse_family(d2, "y", "g", estimand = "rank", n_perm = 0)
  keys2 <- vapply(f2$results$y$notes, `[[`, "", "key")
  expect_true("note_rank_pairs_min_p_dunn" %in% keys2)
  expect_true(all(is.na(f2$results$y$desc$Letter)))
  expect_true(all(f2$posthoc$P_adjusted >= 0.05))
  # five units in three groups can reach it: letters as usual
  d5 <- data.frame(g = rep(c("A", "B", "C"), each = 5), y = c(1:5, 11:15, 21:25))
  f5 <- analyse_family(d5, "y", "g", estimand = "rank", n_perm = 0)
  expect_lt(rank_pairs_min_p(f5$results$y, "rank"), 0.05)
  expect_false(anyNA(f5$results$y$desc$Letter))
})

## --- Welch con un grupo de tres y Games-Howell con 2 + 2 (NA-10, NA-11, N13) ---------

test_that("Welch with a group of three: the warning reaches 3 against 9, and a noisier small group (NA-10)", {
  expect_true(welch_small_group_risk("mean", 2, 3, 9))
  expect_false(welch_small_group_risk("mean", 2, 3, 6))
  expect_true(welch_small_group_risk("mean", 2, 3, 5, small_noisier = TRUE))
  expect_false(welch_small_group_risk("mean", 2, 3, 4, small_noisier = TRUE))
  expect_true(welch_small_group_risk("mean", 3, 3, 6))          # k >= 3 as before
  expect_false(welch_small_group_risk("rank", 2, 3, 12))
  d <- data.frame(g = rep(c("A", "B"), c(3, 6)),
                  y = c(10, 16, 4, 9.8, 10.1, 10.3, 9.9, 10.2, 10))
  st <- run_analysis(d, one_way_vars())
  expect_true(isTRUE(st$oneway$global$Small_noisier))
  keys <- vapply(st$oneway$results$y$notes, `[[`, "", "key")
  expect_true("note_welch_small_group" %in% keys)
})

test_that("two groups of two have no Games-Howell p: no letters, and the note says why (NA-11)", {
  d <- data.frame(g = rep(c("A", "B", "C"), c(2, 2, 5)),
                  y = c(1.1, 1.3, 5.2, 5.0, 2.1, 3.4, 2.8, 3.9, 3.3))
  fam <- suppressWarnings(analyse_family(d, "y", "g", n_perm = 0))
  expect_true(is.na(fam$posthoc$P_adjusted[1]))
  expect_true(all(is.na(fam$results$y$desc$Letter)))
  expect_match(tr("note_letters_na_missing_p", "es"), "dos grupos de solo dos unidades", fixed = TRUE)
})

test_that("a group of three among much larger ones triggers the Welch warning", {
  expect_true(welch_small_group_risk("mean", 3, 3, 8))
  expect_true(welch_small_group_risk("mean", 4, 3, 12))
  expect_true(welch_small_group_risk("mean", 3, 2, 6))
  expect_true(welch_small_group_risk("mean", 3, 3, 6))
  expect_true(welch_small_group_risk("mean", 2, 3, 12))
  # three groups of three, 3/4/4 and 3/5/5 kept the level in the simulation;
  # so did a smallest group of four, and two groups of 3 and 6
  expect_false(welch_small_group_risk("mean", 3, 3, 3))
  expect_false(welch_small_group_risk("mean", 3, 3, 5))
  expect_false(welch_small_group_risk("mean", 3, 4, 12))
  expect_false(welch_small_group_risk("mean", 2, 3, 6))
  # only the means (Welch, Games-Howell)
  expect_false(welch_small_group_risk("rank", 3, 3, 12))
  expect_false(welch_small_group_risk("trimmed", 3, 3, 12))

  set.seed(13)
  d <- data.frame(g = rep(c("A", "B", "C", "D"), c(3, 5, 8, 12)),
                  y = stats::rnorm(28))
  f <- analyse_family(d, "y", "g", n_perm = 0)
  n <- Filter(function(x) identical(x$key, "note_welch_small_group"),
              f$results[[1]]$notes)
  expect_length(n, 1)
  expect_equal(n[[1]]$args$n, 3)
  expect_equal(n[[1]]$args$nmax, 12)
  gc <- grade_confidence(f$global[1, ])
  expect_true("conf_welch_small_group" %in% gc$reasons)
  st <- list(oneway = f, options = analysis_options())
  for (lang in c("es", "en")) {
    expect_match(methods_paragraph(st, lang), tr("meth_welch_small_group", lang),
                 fixed = TRUE)
    expect_match(tr("note_welch_small_group", lang, n = 3, nmax = 12), "5")
  }
  # a balanced design says nothing
  d2 <- data.frame(g = rep(c("A", "B", "C"), each = 6), y = stats::rnorm(18))
  f2 <- analyse_family(d2, "y", "g", n_perm = 0)
  expect_false("note_welch_small_group" %in%
                 vapply(f2$results[[1]]$notes, function(x) x$key, character(1)))
  expect_false(grepl(tr("meth_welch_small_group", "es"),
                     methods_paragraph(list(oneway = f2, options = analysis_options()),
                                       "es"), fixed = TRUE))
})

## --- Medias recortadas con cinco unidades (NA-9) -------------------------------------

test_that("trimmed means on five units are said to be approximate, in the results and the methods (NA-9)", {
  keys_in <- function(st) vapply(st$oneway$results$y$notes, `[[`, "", "key")
  run <- function(n, estimand = "trimmed") {
    d <- sim_groups(n = rep(n, 3), mean = c(0, 1, 2), seed = 11)
    run_analysis(d, one_way_vars(), analysis_options(estimand = estimand))
  }
  s5 <- run(5)
  expect_true("note_trim_few" %in% keys_in(s5))
  nt <- s5$oneway$results$y$notes[[which(keys_in(s5) == "note_trim_few")]]
  expect_match(issue_text(nt, "es"), "se apoya en 3 valores", fixed = TRUE)
  expect_match(issue_text(nt, "es"), "son aproximados con tan pocas réplicas", fixed = TRUE)
  expect_match(methods_paragraph(s5, "es"), "son aproximadas con pocas réplicas", fixed = TRUE)
  expect_match(methods_paragraph(s5, "en"), "are approximate with few replicates", fixed = TRUE)
  # six units, or four (the trimmed mean is the mean): not said
  s6 <- run(6)
  expect_false("note_trim_few" %in% keys_in(s6))
  expect_no_match(methods_paragraph(s6, "es"), "aproximadas con pocas réplicas", fixed = TRUE)
  s4 <- run(4)
  expect_false("note_trim_few" %in% keys_in(s4))
  expect_true("note_trim_equals_mean" %in% keys_in(s4))
  expect_true(trim_few(5) && !trim_few(4) && !trim_few(6))
  # nothing changes in the numbers: the same Yuen pairs and trimmed ANOVA
  d <- sim_groups(n = rep(5, 3), mean = c(0, 1, 2), seed = 11)
  expect_equal(s5$oneway$global$P_value,
               k_group_inference(d$y, factor(d$g), "trimmed")$p)
  # the means with the trimmed means as their robust scenario: in the methods
  m5 <- run(5, "mean")
  if ("robust" %in% m5$sensitivity$long$Scenario) {
    expect_match(methods_paragraph(m5, "es"), "son aproximadas con pocas réplicas", fixed = TRUE)
  }
  expect_false("note_trim_few" %in% keys_in(m5))
})


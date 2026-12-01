## The factorial model: y ~ A*B, cell means, simple effects and interaction
## contrasts.

two_by_two <- function(seed = 4, n = c(8, 10, 9, 12), mu = c(0, 1, 0.5, 2.5)) {
  set.seed(seed)
  A <- rep(c("a1", "a2", "a1", "a2"), n)
  B <- rep(c("b1", "b1", "b2", "b2"), n)
  data.frame(A = factor(A), B = factor(B),
             y = unlist(Map(function(k, m) rnorm(k, m), n, mu)))
}

test_that("the factorial model reports both main effects and the interaction", {
  d <- two_by_two()
  tw <- two_way_anova(d, "y", "A", "B")
  expect_setequal(tw$table$Term_key, c("main1", "main2", "interaction"))
  expect_true(all(tw$table$Test_type == "welch_james"))
  expect_true(all(is.finite(tw$table$P_value)))
})

## --- N2: Welch-James tests (Numora 2.4.0) ------------------------------------------

# Johansen's statistic written from the general formula, independently of
# welch_james_test(): the two traces of A with the explicit Q_j matrices, and
# the hypothesis coded with Helmert contrasts instead of differences with the
# last level (the test must not depend on the coding).
wj_reference <- function(y, cell, C) {
  m <- tapply(y, cell, mean); v <- tapply(y, cell, var); n <- tapply(y, cell, length)
  S <- diag(as.numeric(v / n))
  W <- C %*% S %*% t(C)
  stat <- as.numeric(t(C %*% m) %*% solve(W) %*% (C %*% m))
  P <- S %*% t(C) %*% solve(W) %*% C
  A <- 0
  for (j in seq_along(n)) {
    Q <- matrix(0, length(n), length(n)); Q[j, j] <- 1
    PQ <- P %*% Q
    A <- A + (sum(diag(PQ))^2 + sum(diag(PQ %*% PQ))) / (n[[j]] - 1)
  }
  A <- A / 2
  r <- nrow(C)
  F <- stat / (r + 2 * A - 6 * A / (r + 2))
  df2 <- r * (r + 2) / (3 * A)
  c(F = F, df2 = df2, p = stats::pf(F, r, df2, lower.tail = FALSE))
}

wj_data <- function(seed = 7, n = c(3, 4, 5, 3, 6, 4),
                    mu = c(0, 1, 0.5, 2, 1, 3), sd = c(1, 2, 0.5, 1.5, 1, 3)) {
  set.seed(seed)
  g <- expand.grid(A = c("a1", "a2"), B = c("b1", "b2", "b3"), stringsAsFactors = FALSE)
  data.frame(A = rep(g$A, n), B = rep(g$B, n),
             y = unlist(Map(function(k, m, s) stats::rnorm(k, m, s), n, mu, sd)),
             stringsAsFactors = FALSE)
}

test_that("with one factor, the Welch-James test is Welch's one-way F", {
  d <- sim_groups(n = c(3, 5, 4, 7), mean = c(0, 1, 0.5, 2), sd = c(1, 2, 0.5, 3), seed = 3)
  m <- tapply(d$y, d$g, mean); v <- tapply(d$y, d$g, var); n <- tapply(d$y, d$g, length)
  wj <- welch_james_test(m, v, as.numeric(n), cbind(diag(3), -1))
  ow <- stats::oneway.test(y ~ g, data = d, var.equal = FALSE)
  expect_equal(wj$F, unname(ow$statistic), tolerance = 1e-10)
  expect_equal(wj$df2, unname(ow$parameter[2]), tolerance = 1e-10)
  expect_equal(wj$p, ow$p.value, tolerance = 1e-10)
})

test_that("the Welch-James tests of a 2 x 3 match an independent computation", {
  d <- wj_data()
  tw <- two_way_anova(d, "y", "A", "B")
  tab <- tw$table
  expect_true(all(tab$Test_type == "welch_james"))
  # Cells in the order of expand.grid(A, B); Helmert codings of each factor.
  cell <- factor(paste(d$A, d$B), levels = paste(rep(c("a1", "a2"), 3),
                                                 rep(c("b1", "b2", "b3"), each = 2)))
  ha <- t(stats::contr.helmert(2)); hb <- t(stats::contr.helmert(3))
  ref <- list(main1 = wj_reference(d$y, cell, kronecker(matrix(1, 1, 3), ha)),
              main2 = wj_reference(d$y, cell, kronecker(hb, matrix(1, 1, 2))),
              interaction = wj_reference(d$y, cell, kronecker(hb, ha)))
  for (k in names(ref)) {
    row <- tab[tab$Term_key == k, ]
    expect_equal(row$F_value, unname(ref[[k]]["F"]), tolerance = 1e-8, info = k)
    expect_equal(row$Df_res, unname(ref[[k]]["df2"]), tolerance = 1e-8, info = k)
    expect_equal(row$P_value, unname(ref[[k]]["p"]), tolerance = 1e-8, info = k)
  }
  expect_identical(tab$Df, c(1, 2, 2))
  # The classical F stays in the table, for reference.
  expect_true(all(is.finite(tab$P_classical)))
})

test_that("a one-df Welch-James term is the Welch test of its contrast", {
  d <- two_by_two()
  tw <- two_way_anova(d, "y", "A", "B")
  t_int <- tw$table[tw$table$Term_key == "interaction", ]
  ic <- tw$contrasts[tw$contrasts$Family == "interaction", ]
  expect_equal(t_int$F_value, ic$t^2, tolerance = 1e-10)
  expect_equal(t_int$Df_res, ic$df, tolerance = 1e-10)
  expect_equal(t_int$P_value, ic$P_value, tolerance = 1e-10)
})

twoway_state <- function(d, responses = "y") {
  v <- one_way_vars(responses = responses, group = "A", factor2 = "B")
  run_analysis(d, v, analysis_options(modules = default_modules(d, v)))
}

test_that("by default the pipeline runs the two-way model with Welch-James", {
  d <- wj_data()
  v <- one_way_vars(group = "A", factor2 = "B")
  expect_true("twoway" %in% default_modules(d, v))
  expect_false("oneway" %in% default_modules(d, v))
  st <- twoway_state(d)
  expect_true(all(st$twoway$table$Test_type == "welch_james"))
  expect_true(all(st$twoway$table$Test_reason == ""))
  for (lang in c("es", "en")) {
    mp <- methods_paragraph(st, lang)
    expect_match(mp, tr("meth_twoway_wj", lang), fixed = TRUE)
    expect_no_match(mp, "HC3", fixed = TRUE)
    expect_no_match(mp, tr("tw_classical", lang), fixed = TRUE)
  }
  # The report cites the test it used.
  expect_true(all(c("johansen1980", "keselman2003") %in% report_refs_used(st)))
})

test_that("with every cell of 2 the classical F is used, and the methods say why", {
  d <- wj_data(n = rep(2, 6))
  st <- twoway_state(d)
  tab <- st$twoway$table
  expect_true(all(tab$Test_type == "classical"))
  expect_true(all(tab$Test_reason == "pairs"))
  expect_equal(tab$P_value, tab$P_classical)
  keys <- vapply(st$twoway$notes, `[[`, "", "key")
  expect_true("note_twoway_wj_pairs" %in% keys)
  for (lang in c("es", "en")) {
    mp <- methods_paragraph(st, lang)
    expect_match(mp, tr("meth_twoway_classical", lang,
                        why = tr("meth_twoway_why_pairs", lang)), fixed = TRUE)
    expect_no_match(mp, tr("meth_twoway_wj", lang), fixed = TRUE)
  }
  expect_false("johansen1980" %in% report_refs_used(st))
})

test_that("a cell of one observation falls back to the classical F, and says so", {
  d <- wj_data(n = c(1, 3, 3, 3, 3, 3))
  st <- twoway_state(d)
  tab <- st$twoway$table
  expect_true(all(tab$Test_type == "classical"))
  expect_true(all(tab$Test_reason == "thin_cell"))
  keys <- vapply(st$twoway$notes, `[[`, "", "key")
  expect_true("note_twoway_wj_unavailable" %in% keys)
  for (lang in c("es", "en")) {
    expect_match(methods_paragraph(st, lang),
                 tr("meth_twoway_classical", lang,
                    why = tr("meth_twoway_why_unavailable", lang)), fixed = TRUE)
  }
})

test_that("with Welch-James for one response and the classical F for another, the methods name both", {
  d <- wj_data(n = rep(3, 6))
  d$y2 <- d$y + 1
  d$y2[d$A == "a1" & d$B == "b1"][-1] <- NA   # a cell of one observation in y2
  st <- twoway_state(d, c("y", "y2"))
  tab <- st$twoway$table
  expect_true(all(tab$Test_type[tab$Parameter == "y"] == "welch_james"))
  expect_true(all(tab$Test_type[tab$Parameter == "y2"] == "classical"))
  for (lang in c("es", "en")) {
    mp <- methods_paragraph(st, lang)
    expect_match(mp, tr("meth_twoway_wj", lang), fixed = TRUE)
    expect_match(mp, tr("meth_twoway_classical_some", lang, vars = "y2",
                        why = tr("meth_twoway_why_unavailable", lang)), fixed = TRUE)
  }
})

test_that("cells of 2 among larger ones keep Welch-James, with a note", {
  d <- wj_data(n = c(2, 3, 4, 6, 2, 5))
  tw <- two_way_anova(d, "y", "A", "B")
  expect_true(all(tw$table$Test_type == "welch_james"))
  nt <- Filter(function(x) identical(x$key, "note_twoway_wj_small"), tw$notes)
  expect_identical(length(nt), 1L)
  expect_identical(nt[[1]]$args$n, 2L)
  for (lang in c("es", "en")) {
    expect_false(grepl("[{}]", tr("note_twoway_wj_small", lang, n = 2)))
  }
})

## RF-13: a contrast without p (its two cells have no spread) counts in m.
test_that("a contrast without p counts in the m of its family, and it is said", {
  d <- data.frame(A = rep(c("a1", "a2", "a1", "a2"), each = 3), B = rep(c("b1", "b2"), each = 6),
                  y = c(0, 0, 0, 1, 1, 1, 0.2, 0.5, 0.9, 1.6, 0.7, 1.1))
  tw <- two_way_anova(d, "y", "A", "B")
  x <- tw$contrasts[tw$contrasts$Family == "simple_A", ]
  expect_identical(sum(is.na(x$P_value)), 1L)
  ok <- !is.na(x$P_value)
  expect_equal(x$P_adj[ok], min(1, 2 * x$P_value[ok]))
  expect_true("note_twoway_no_p" %in% keys_in(tw$results[[1]]$notes))
})

test_that("the interaction contrast is the difference of differences of cell means", {
  d <- two_by_two()
  tw <- two_way_anova(d, "y", "A", "B")
  m <- tapply(d$y, list(d$A, d$B), mean)
  dd <- (m["a2", "b2"] - m["a1", "b2"]) - (m["a2", "b1"] - m["a1", "b1"])
  ic <- tw$contrasts[tw$contrasts$Family == "interaction", ]
  expect_identical(nrow(ic), 1L)
  expect_equal(abs(ic$Estimate), abs(unname(dd)))
})

test_that("simple effects are Welch differences of cell means", {
  d <- two_by_two()
  tw <- two_way_anova(d, "y", "A", "B")
  se <- tw$contrasts[tw$contrasts$Family == "simple_A", ]
  expect_identical(nrow(se), 2L)   # A compared within b1 and within b2
  x1 <- d$y[d$A == "a1" & d$B == "b1"]; x2 <- d$y[d$A == "a2" & d$B == "b1"]
  row <- se[grepl("b1", se$At), ]
  expect_equal(abs(row$Estimate), abs(mean(x2) - mean(x1)))
  expect_equal(row$P_value, stats::t.test(x2, x1)$p.value, tolerance = 1e-6)
})

## --- NA-5 (audit of 16-10): the contrasts, across the responses of a family ------------

three_responses <- function(seed = 11, n = 6, cells = c(3, 2)) {
  set.seed(seed)
  g <- expand.grid(A = paste0("a", seq_len(cells[1])), B = paste0("b", seq_len(cells[2])),
                   stringsAsFactors = FALSE)
  d <- g[rep(seq_len(nrow(g)), each = n), ]
  s <- rep(rep_len(c(1, 2, 0.5, 1.5, 1, 3), nrow(g)), each = n)
  for (y in c("y1", "y2", "y3")) d[[y]] <- stats::rnorm(nrow(d), sd = s)
  rownames(d) <- NULL
  d
}
ys <- c("y1", "y2", "y3")

test_that("with several responses in a family, each kind of contrast is corrected across them", {
  d <- three_responses()
  alone <- do.call(rbind, lapply(ys, function(y) two_way_anova(d, y, "A", "B")$contrasts))
  tw <- two_way_anova(d, ys, "A", "B")
  ct <- tw$contrasts
  # The same contrasts, estimates and unadjusted p-values as one by one.
  for (cl in c("Estimate", "SE", "df", "P_value")) expect_equal(ct[[cl]], alone[[cl]], info = cl)
  # 3 x 2: 6 simple effects of A (3 pairs at each level of B), 3 of B and 3
  # interaction contrasts per response; three times as many in the family.
  kinds <- c("simple_A", "simple_B", "interaction")
  expect_identical(vapply(kinds, function(k) unique(ct$Family_size[ct$Family == k]), integer(1)),
                   c(simple_A = 18L, simple_B = 9L, interaction = 9L))
  for (k in unique(ct$Family)) {
    i <- ct$Family == k
    M <- sum(i)
    expect_equal(ct$P_adj[i], stats::p.adjust(ct$P_value[i], "holm"), info = k)
    q <- stats::qt(1 - 0.05 / (2 * M), ct$df[i])
    expect_equal(ct$CI_low[i], ct$Estimate[i] - q * ct$SE[i], info = k)
    expect_equal(ct$CI_high[i], ct$Estimate[i] + q * ct$SE[i], info = k)
  }
  expect_true(all(ct$P_adjust_method == "holm"))
  expect_true(all(ct$Family_responses == 3L))
  # Never less conservative than within the response.
  expect_true(all(ct$P_adj >= alone$P_adj - 1e-12))
  # Each response keeps its own copy, the same.
  expect_equal(tw$results$y2$contrasts$P_adj, ct$P_adj[ct$Parameter == "y2"])
  # With one response, Holm within it, as before.
  one <- two_way_anova(d, "y1", "A", "B")$contrasts
  i <- one$Family == "simple_B"
  expect_equal(one$P_adj[i], stats::p.adjust(one$P_value[i], "holm"))
  expect_equal(one$CI_low[i], one$Estimate[i] - stats::qt(1 - 0.05 / 6, one$df[i]) * one$SE[i])
  expect_true(all(one$Family_responses == 1L))
  expect_identical(unique(one$P_adjust_method), "holm")
})

test_that("in a 2 x 2 the interaction of the card and of the corrected table agree", {
  d <- three_responses(seed = 5, cells = c(2, 2))
  tw <- two_way_anova(d, ys, "A", "B")
  expect_true(all(tw$table$Test_type == "welch_james"))
  ic <- tw$contrasts[tw$contrasts$Family == "interaction", ]
  ti <- tw$table[tw$table$Term_key == "interaction", ]
  expect_equal(ic$P_adj[match(ti$Parameter, ic$Parameter)], ti$P_adj, tolerance = 1e-10)
  expect_true(all(ic$Family_size == 3L))
  html <- twoway_cards_html(tw, "es")
  expect_match(html, paste0("(", adjust_label("holm", "es"), ", m = 3)"), fixed = TRUE)
  expect_no_match(html, paste0("(", tr("meth_no_adjust", "es"), ", m = 1)"), fixed = TRUE)
})

test_that("exploratory families and Bonferroni: within the response, or Bonferroni across", {
  d <- three_responses()
  alone <- do.call(rbind, lapply(ys, function(y) two_way_anova(d, y, "A", "B")$contrasts))
  # Exploratory (BH): Holm within each response, as before.
  te <- two_way_anova(d, ys, "A", "B", roles = c(y1 = "exploratory", y2 = "exploratory",
                                                 y3 = "exploratory"))
  expect_equal(te$contrasts$P_adj, alone$P_adj)
  expect_true(all(te$contrasts$Family_responses == 1L))
  # Two primary responses and one secondary: the two together, the other alone.
  tm <- two_way_anova(d, ys, "A", "B", roles = c(y3 = "secondary"))
  expect_true(all(tm$contrasts$Family_responses[tm$contrasts$Parameter != "y3"] == 2L))
  expect_equal(tm$contrasts$P_adj[tm$contrasts$Parameter == "y3"], alone$P_adj[alone$Parameter == "y3"])
  # Bonferroni as the confirmatory correction: Bonferroni across, and the table says so.
  tb <- two_way_anova(d, ys, "A", "B", adjust = c(confirmatory = "bonferroni", exploratory = "BH"))
  ct <- tb$contrasts
  i <- ct$Family == "interaction"
  expect_equal(ct$P_adj[i], pmin(1, ct$P_value[i] * sum(i)))
  expect_true(all(ct$P_adjust_method == "bonferroni"))
  th <- two_way_anova(d, ys, "A", "B")
  for (lang in c("es", "en")) {
    tab <- table_twoway_contrasts(tb, lang)
    expect_false(tr("tbl_padj_holm", lang) %in% names(tab))
    expect_true(all(grepl(adjust_label("bonferroni", lang), tab[[tr("tbl_padj", lang)]], fixed = TRUE)))
    expect_true(tr("tbl_padj_holm", lang) %in% names(table_twoway_contrasts(th, lang)))
  }
})

test_that("the methods say when the contrasts were corrected across the responses", {
  d <- three_responses()
  st <- twoway_state(d, ys)
  st1 <- twoway_state(d, "y1")
  for (lang in c("es", "en")) {
    s <- tr("meth_twoway_contrasts_family", lang,
            families = tolower(tr("role_primary", lang)), method = adjust_label("holm", lang))
    expect_match(methods_paragraph(st, lang), s, fixed = TRUE)
    expect_no_match(methods_paragraph(st1, lang),
                    substr(tr("meth_twoway_contrasts_family", lang), 1, 30), fixed = TRUE)
    expect_false(grepl("[{}]", s))
  }
})

test_that("the contrast table names the factor of each simple effect", {
  d <- two_by_two()
  tw <- two_way_anova(d, "y", "A", "B")
  for (lang in c("es", "en")) {
    fam <- table_twoway_contrasts(tw, lang)[[tr("tbl_contrast_family", lang)]]
    expect_true(tr("twc_simple_A", lang, factor = "A") %in% fam)
    expect_true(tr("twc_simple_B", lang, factor = "B") %in% fam)
    expect_false(any(grepl("[{}]", fam)))
  }
})

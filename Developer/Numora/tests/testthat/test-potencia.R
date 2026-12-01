## ---------------------------------------------------------------------------
## test-potencia.R -- tanda 3, N22: power and sample size before the
## experiment (stats_power.R and its page). The exact designs are those of
## stats::power.*.test; the simulated ones agree with the exact answer where
## there is one, and are reproducible with their seed.
## Al final, la potencia exacta de Welch en la planificación (N7).
## ---------------------------------------------------------------------------

test_that("the exact designs give the n of stats::power.*.test", {
  x <- power_plan("t2", list(d = 0.8))
  expect_identical(x$n, as.integer(ceiling(stats::power.t.test(delta = 0.8, power = 0.8)$n)))
  expect_identical(x$n, 26L)
  expect_true(x$exact)
  expect_true(x$power >= 0.8)
  expect_identical(x$n_total, 52L)
  expect_identical(power_plan("paired", list(d = 0.5))$n,
                   as.integer(ceiling(stats::power.t.test(delta = 0.5, power = 0.8,
                                                          type = "one.sample")$n)))
  a <- power_plan("anova", list(f = 0.25, k = 4))
  expect_identical(a$n, 45L)
  expect_identical(a$n_total, 180L)
  expect_identical(power_plan("prop", list(p1 = 0.5, p2 = 0.75))$n,
                   as.integer(ceiling(stats::power.prop.test(p1 = 0.5, p2 = 0.75,
                                                             power = 0.8)$n)))
  # n - 1 does not reach the target
  expect_lt(unname(power_at("t2", x$n - 1, list(d = 0.8))["power"]), 0.8)
  # a negative effect is the same as a positive one
  expect_identical(power_plan("t2", list(d = -0.8))$n, x$n)
  # the curve rises with n and passes through the answer
  expect_true(all(diff(x$curve$power) >= 0))
  expect_true(x$n %in% x$curve$n)
})

test_that("the simulated designs agree with the exact answers", {
  w <- power_plan("welch", list(delta = 0.8, sd1 = 1, sd2 = 1, ratio = 1), nsim = 2000)
  expect_false(w$exact)
  expect_true(abs(w$n - 26) <= 2)
  # the two-way design: the simulated power is the noncentral F one
  for (e in c("A", "AB")) {
    tw <- power_plan("twoway", list(f = 0.4, a = 2, b = 3, effect = e), nsim = 2000)
    df1 <- switch(e, A = 1, AB = 2)
    dfw <- 6 * (tw$n - 1)
    exact <- 1 - stats::pf(stats::qf(0.95, df1, dfw), df1, dfw, ncp = 0.4^2 * tw$n * 6)
    expect_true(abs(tw$power - exact) < 4 * tw$mcse + 0.01, info = e)
  }
  # unequal variances and sizes: more units for the noisier, larger group
  u <- power_plan("welch", list(delta = 1, sd1 = 1, sd2 = 3, ratio = 2), nsim = 1000)
  expect_identical(u$n_groups[2], as.integer(round(u$n * 2)))
})

test_that("the simulation is reproducible with its seed", {
  a <- power_at("welch", 10, list(delta = 1, sd1 = 1, sd2 = 2, ratio = 1), nsim = 500, seed = 7)
  b <- power_at("welch", 10, list(delta = 1, sd1 = 1, sd2 = 2, ratio = 1), nsim = 500, seed = 7)
  expect_identical(a, b)
  y1 <- power_at("yuen", 12, list(d = 1, dist = "t3"), nsim = 300, seed = 3)
  y2 <- power_at("yuen", 12, list(d = 1, dist = "t3"), nsim = 300, seed = 3)
  expect_identical(y1, y2)
  # the seed does not leak: the random stream of the session is left alone
  set.seed(1); r1 <- stats::runif(1)
  set.seed(1); invisible(power_at("welch", 8, list(delta = 1, sd1 = 1, sd2 = 1), nsim = 200))
  r2 <- stats::runif(1)
  expect_identical(r1, r2)
  # the type I error of the simulated tests is alpha
  z <- power_at("welch", 10, list(delta = 1e-12, sd1 = 1, sd2 = 3, ratio = 1), nsim = 4000)
  expect_lt(abs(z[["power"]] - 0.05), 0.015)
})

test_that("wrong inputs give a message, not an error", {
  expect_identical(power_plan("t2", list(d = NA))$error, "pw_err_effect")
  expect_identical(power_plan("t2", list(d = 0))$error, "pw_err_effect")
  expect_identical(power_plan("prop", list(p1 = 0.5, p2 = 0.5))$error, "pw_err_effect")
  expect_identical(power_plan("anova", list(f = 0.25, k = 1))$error, "pw_err_effect")
  expect_identical(power_plan("t2", list(d = 0.8), alpha = 0.05, power = 1)$error, "pw_err_alpha")
  expect_identical(power_plan("t2", list(d = 0.01))$error, "pw_err_too_large")
  expect_bilingual(c("pw_err_effect", "pw_err_alpha", "pw_err_too_large"))
})

test_that("the effect is taken from the results of a previous experiment", {
  d <- sim_groups(n = c(10, 12, 11), mean = c(0, 0.5, 1))
  s <- run_analysis(d, one_way_vars(), analysis_options())
  e <- power_from_results(s, "y")
  expect_false(is.null(e))
  m <- tapply(d$y, d$g, mean)
  expect_equal(as.numeric(e$means), as.numeric(m))
  expect_gt(e$d, 0)
  expect_gt(e$f, 0)
  expect_null(power_from_results(s, "nope"))
})

test_that("the planning page computes and draws, in both languages", {
  d <- sim_groups(n = c(10, 12, 11), mean = c(0, 0.5, 1))
  s <- run_analysis(d, one_way_vars(), analysis_options())
  rv <- shiny::reactiveValues(lang = "es", results = s)
  shiny::testServer(mod_power_server, args = list(rv = rv), {
    session$setInputs(design = "t2", effect_mode = "std", d = 0.8, alpha = 0.05,
                      power = 0.8, nsim = 500, seed = 1)
    session$setInputs(go = 1)
    expect_identical(plan()$n, 26L)
    expect_match(as.character(output$answer$html), "26", fixed = TRUE)
    session$setInputs(from_results = 1)
    expect_match(as.character(output$from_results_note$html), "Lakens", fixed = TRUE)
  })
  x <- power_plan("anova", list(f = 0.25, k = 3))
  expect_s3_class(plot_power_curve(x, "en"), "ggplot")
  expect_identical(names(table_power_curve(x, "es"))[2], tr("pw_axis_power", "es"))
  ui <- as.character(mod_power_ui("power"))
  expect_match(ui, "pw_design_welch", fixed = TRUE)
  expect_match(ui, "Arnold", fixed = TRUE)
  expect_match(as.character(app_topbar("es")), "nav_power", fixed = TRUE)
})

test_that("every text of tanda 3 exists in both languages with the same placeholders", {
  keys <- grep("^(pw_|cs_|pt_|hist_|val_censored_surv_|src_censored_surv|src_two_stage|nav_power)",
               names(I18N), value = TRUE)
  expect_gt(length(keys), 150)
  expect_bilingual(keys)   # (the placeholders: test-i18n.R)
  # the keys the code of tanda 3 builds are all there
  built <- c(paste0("pw_design_", POWER_DESIGNS), paste0("pw_design_", POWER_DESIGNS, "_help"),
             paste0("pw_fun_", POWER_DESIGNS), paste0("cs_method_", c("km", "turnbull")),
             paste0("cs_meth_est_", c("km", "turnbull")),
             paste0("val_censored_surv_ctx_", c("twoway", "dose", "block", "paired",
                                                "curves", "single_unit", "aggregate")),
             paste0("pt_m_", c("lme_car1", "lme", "units", "curvature", "line", "slope")),
             paste0("pt_why_", c("bent", "model", "no_car1", "no_convergence",
                                 "lof_groups_advised", "line_enough", "lof_none")),
             paste0("hist_col_", c("Kind", "Responses", "Estimand", "Alpha", "Comparisons",
                                   "Reference", "Adjust", "N_perm", "Modules", "Censored")))
  expect_true(all(built %in% names(I18N)), info = paste(setdiff(built, names(I18N)), collapse = " "))
})

## --- La potencia exacta de Welch en la planificación (N7) ----------------------------

## N7 (Numora 2.4.0): the explanation of Welch's test said that it "loses very
## little efficiency" with equal variances, and the planning table used the
## power of a t with the expected degrees of freedom -- Student's power. With
## 3 + 3, Welch's t reaches 70 % at the difference that formula gives for
## 80 %. The planning now uses the exact power of Welch's test, and with two
## groups the alpha of the family of responses (Bonferroni, 1 - alpha / m).
## Simulation: Developer/Numora/tests/simulation/n7/.

test_that("the exact power of Welch's t agrees with a simulation", {
  # Values from the simulation of n7/ (20 000 replicates each): at Student's
  # minimum difference Welch reaches 0.696 (3 + 3) and 0.620 (3 + 3,
  # alpha / 3); the formula must give the same within simulation error.
  d_st <- min_detectable_diff(3, 3, 1, 1, 0.05, method = "student")
  expect_equal(welch_power_equal(d_st, 3, 1, 0.05), 0.696, tolerance = 0.01)
  d_st3 <- min_detectable_diff(3, 3, 1, 1, 0.05 / 3, method = "student")
  expect_equal(welch_power_equal(d_st3, 3, 1, 0.05 / 3), 0.620, tolerance = 0.01)
  # A small simulation here too, with a fixed seed.
  set.seed(7)
  sim <- mean(replicate(4000, t.test(rnorm(4, d_st), rnorm(4))$p.value < 0.05))
  expect_equal(welch_power_equal(d_st, 4, 1, 0.05), sim, tolerance = 0.03)
  # Scale invariance and the edges.
  expect_equal(welch_power_equal(2, 5, 1), welch_power_equal(4, 5, 2),
               tolerance = 1e-10)
  # Without an effect, the size: Welch is slightly conservative with equal
  # variances (0.035 with 3 + 3, 0.044 with 5 + 5), part of its cost.
  expect_equal(welch_power_equal(0, 3, 1, 0.05), 0.0351, tolerance = 0.01)
  expect_equal(welch_power_equal(0, 5, 1, 0.05), 0.0442, tolerance = 0.01)
  expect_true(is.na(welch_power_equal(1, 1, 1)))
  # With many units Welch and Student are the same test.
  expect_equal(welch_power_equal(0.5, 200, 1),
               power.t.test(n = 200, delta = 0.5, strict = TRUE)$power,
               tolerance = 1e-3)
})

test_that("the minimum detectable difference is Welch's, larger than Student's with few units", {
  d_w <- min_detectable_diff(3, 3, 1, 1, 0.05)
  d_s <- min_detectable_diff(3, 3, 1, 1, 0.05, method = "student")
  expect_equal(welch_power_equal(d_w, 3, 1, 0.05), 0.8, tolerance = 1e-6)
  expect_equal(d_w, 3.51, tolerance = 0.01)
  expect_equal(d_s, 3.07, tolerance = 0.01)
  expect_gt(d_w / d_s, 1.13)
  # The gap closes as n grows.
  r10 <- min_detectable_diff(10, 10, 1, 1) /
    min_detectable_diff(10, 10, 1, 1, method = "student")
  expect_lt(r10, 1.02)
  # Unequal sizes keep the approximation with the expected Welch df.
  expect_true(is.finite(min_detectable_diff(3, 6, 1, 2)))
})

test_that("with two groups the planning uses the alpha of the family of responses", {
  fam <- analyse_family(make_demo_data(), paste0("measurement_", 1:3),
                        "group", n_perm = 0)
  pl <- fam$planning
  expect_false(is.null(pl))
  expect_true(all(pl$m == 3))
  p1 <- pl[pl$Parameter == "measurement_1", ]
  d <- make_demo_data()
  d <- d[!is.na(d$measurement_1), c("measurement_1", "group")]
  names(d) <- c("y", "g")
  d$g <- factor(d$g)
  ref <- mde_planning(d, alpha = 0.05, m = 3)
  expect_equal(p1$MDE, ref$MDE, tolerance = 1e-10)
  expect_true(all(p1$MDE > mde_planning(d, alpha = 0.05, m = 1)$MDE))
  expect_identical(names(pl)[1:2], c("Parameter", "Reference"))
  # A family of one: nothing changes.
  one <- analyse_family(make_demo_data(), "measurement_1", "group", n_perm = 0)
  expect_true(all(one$planning$m == 1))
  expect_equal(one$planning$MDE, mde_planning(d, alpha = 0.05, m = 1)$MDE,
               tolerance = 1e-10)
})

test_that("the explanation of Welch states its cost and why it stays the default (ES/EN)", {
  ex_es <- explain("global_test", "es")$why
  ex_en <- explain("global_test", "en")$why
  expect_false(grepl("muy poca eficiencia", ex_es, fixed = TRUE))
  expect_false(grepl("very little efficiency", ex_en, fixed = TRUE))
  expect_match(ex_es, "19,2 %", fixed = TRUE)
  expect_match(ex_en, "19.2%", fixed = TRUE)
  expect_match(ex_es, "25 %", fixed = TRUE)
  expect_match(ex_en, "38%", fixed = TRUE)
  expect_match(explain("planning", "es")$what, "Welch", fixed = TRUE)
  expect_match(explain("planning", "en")$what, "Welch", fixed = TRUE)
})


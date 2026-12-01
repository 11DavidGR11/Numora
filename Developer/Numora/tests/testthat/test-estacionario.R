## ---------------------------------------------------------------------------
## test-estacionario.R -- Numora 2.5.0: the stability filter with the
## steady-state criterion of BioTracker (tramos estables) and with its marks
## (Excel para Numora); the verdict of the result cards; the roles explained.
## ---------------------------------------------------------------------------

# Two reactors per treatment, 12 days: a transient, a first plateau at 5, a
# change and a second plateau at 9 (R1, R3); R2 and R4 stable from day 1.
reactors <- function() {
  a <- c(1, 2, 3, 5, 5.02, 5.05, 5.03, 7, 9, 9.05, 9.1, 9.08)
  b <- c(3, 3.01, 3.02, 3.01, 3.0, 3.02, 3.01, 3.02, 3.0, 3.01, 3.02, 3.01)
  d <- data.frame(Unidad = rep(c("R1", "R2", "R3", "R4"), each = 12),
                  Tratamiento = rep(c("A", "B"), each = 24),
                  dia = rep(1:12, 4), y = c(a, b, a + 1, b + 1),
                  stringsAsFactors = FALSE)
  d$`Estado estacionario` <- ifelse(d$dia %in% c(4:6, 9:11), "Sí", "No")
  d$`Tramo de estado estacionario` <- ifelse(d$dia %in% 4:6, "EE 1",
                                             ifelse(d$dia %in% 9:11, "EE 2", ""))
  d
}

test_that("stable_periods() is the rule of BioTracker: X over the whole period, N in a row, trend", {
  t <- 1:12
  v <- c(1, 2, 3, 5, 5.02, 5.05, 5.03, 7, 9, 9.05, 9.1, 9.08)
  p <- stable_periods(t, v, threshold = 2)
  expect_identical(p, list(4:7, 9:12))
  # X is the range over the whole period, not between neighbours: a slow
  # drift of 1 % a step is cut when the range passes 2 %.
  drift <- 100 * 1.01^(0:9)
  q <- stable_periods(1:10, drift, threshold = 2, max_trend = NA)
  expect_true(all(lengths(q) <= 3))
  # N consecutive samplings.
  expect_identical(stable_periods(1:4, c(1, 1, 5, 5), threshold = 2, n_min = 3), list())
  expect_length(stable_periods(1:4, c(1, 1, 5, 5), threshold = 2, n_min = 2), 2)
  # The trend limit (in % of the mean per unit of time).
  ramp <- c(100, 100.6, 101.2, 101.8)
  expect_length(stable_periods(1:4, ramp, threshold = 2, max_trend = 2), 1)
  expect_length(stable_periods(1:4, ramp, threshold = 2, max_trend = 0.5), 0)
  expect_length(stable_periods(1:4, ramp, threshold = 2, max_trend = NA), 1)
  # In the unit of the variable.
  expect_length(stable_periods(1:3, c(10, 10.4, 10.2), threshold = 0.5, unit = "abs"), 1)
  expect_length(stable_periods(1:3, c(10, 10.6, 10.2), threshold = 0.5, unit = "abs"), 0)
  # Unordered input: positions refer to the input.
  o <- c(3, 1, 2)
  expect_identical(stable_periods(o, c(5, 5, 5), threshold = 2), list(c(2L, 3L, 1L)))
})

test_that("pick_periods() keeps the last, all, or the n-th", {
  p <- list(1:3, 5:7, 9:10)
  expect_identical(pick_periods(p), 9:10)
  expect_identical(pick_periods(p, "all"), c(1:3, 5:7, 9:10))
  expect_identical(pick_periods(p, "n", 2), 5:7)
  expect_identical(pick_periods(p, "n", 4), integer(0))
  expect_identical(pick_periods(list()), integer(0))
})

test_that("'periods' filters each unit with the criterion of BioTracker", {
  d <- reactors()
  r <- filter_stable(d, "y", "Tratamiento", method = "periods", threshold = 2,
                     order_col = "dia", unit = "Unidad")
  r1 <- r$data$dia[r$data$Unidad == "R1"]
  expect_identical(r1, 9:12)
  # R2 is one long period: all of it.
  expect_identical(r$data$dia[r$data$Unidad == "R2"], 1:12)
  expect_identical(r$summary$n_after, c(16L, 16L))
  all <- filter_stable(d, "y", "Tratamiento", method = "periods", threshold = 2,
                       order_col = "dia", unit = "Unidad", which = "all")
  expect_identical(all$data$dia[all$data$Unidad == "R1"], c(4:7, 9:12))
  first <- filter_stable(d, "y", "Tratamiento", method = "periods", threshold = 2,
                         order_col = "dia", unit = "Unidad", which = "n", which_n = 1)
  expect_identical(first$data$dia[first$data$Unidad == "R1"], 4:7)
  expect_error(filter_stable(d, "y", "Tratamiento", method = "periods"), "positive")
})

test_that("'periods' chooses within each stage when there is a stage column", {
  d <- reactors()
  d$Etapa <- ifelse(d$dia <= 7, "E1", "E2")
  r <- filter_stable(d, "y", "Tratamiento", method = "periods", threshold = 2,
                     order_col = "dia", unit = "Unidad", stage_col = "Etapa")
  expect_identical(r$data$dia[r$data$Unidad == "R1"], c(4:7, 9:12))
  # R2: one period per stage, the whole of each.
  expect_identical(r$data$dia[r$data$Unidad == "R2"], 1:12)
})

test_that("'bt' uses the marks of the Excel for Numora, period by period", {
  d <- reactors()
  args <- list(d, "y", "Tratamiento", method = "bt", order_col = "dia", unit = "Unidad",
               steady_col = "Estado estacionario",
               period_col = "Tramo de estado estacionario")
  r <- do.call(filter_stable, args)
  expect_true(all(r$data$dia %in% 9:11))
  expect_identical(nrow(r$data), 12L)
  r <- do.call(filter_stable, c(args, which = "all"))
  expect_identical(nrow(r$data), 24L)
  r <- do.call(filter_stable, c(args, which = "n", which_n = 1))
  expect_true(all(r$data$dia %in% 4:6))
  # Without the period column, consecutive marked rows form a period.
  r <- do.call(filter_stable, modifyList(args, list(period_col = NULL)))
  expect_true(all(r$data$dia %in% 9:11))
  expect_true(all(bt_yes(c("Sí", "si", "Yes", "TRUE", "1"))))
  expect_false(any(bt_yes(c("No", "", NA, "0"))))
  expect_error(filter_stable(d, "y", "Tratamiento", method = "bt"), "steady-state column")
})

test_that("the filter as stored runs again the same in the pipeline, and the methods say it", {
  d <- reactors()
  stored <- list(enabled = TRUE, role = "sensitivity", method = "periods", ref = "y",
                 by = c("Tratamiento", "Unidad"), unit = "Unidad", threshold = 2,
                 thr_unit = "pct", n_min = 3, max_trend = 2, which = "last", which_n = 1)
  got <- filter_as_applied(d, stored, "dia")
  ref <- filter_stable(d, "y", "Tratamiento", method = "periods", threshold = 2,
                       order_col = "dia", unit = "Unidad")$data
  expect_identical(rownames(got), rownames(ref))
  s <- filter_sentence(list(filter = stored), "es")
  expect_match(s, "el último tramo estable de cada unidad experimental (Unidad)", fixed = TRUE)
  expect_match(s, "criterio de estado estacionario de BioTracker", fixed = TRUE)
  expect_match(s, "2 %", fixed = TRUE)
  bt <- modifyList(stored, list(method = "bt", which = "all",
                                steady_col = "Estado estacionario",
                                period_col = "Tramo de estado estacionario"))
  expect_identical(nrow(filter_as_applied(d, bt, "dia")), 24L)
  expect_match(filter_sentence(list(filter = bt), "en"),
               "BioTracker marked as steady state, in every period", fixed = TRUE)
})

test_that("step 3 offers the periods of BioTracker and its marks", {
  d <- reactors()
  vars <- list(responses = "y", group = "Tratamiento", factor2 = NULL, order_col = "dia",
               id_col = "Unidad", unit_class = NULL, censored_na = character(0))
  rv <- numora_rv(d, vars)
  shiny::testServer(mod_filter_server, args = list(rv = rv), {
    session$setInputs(enabled = TRUE, role = "sensitivity", method = "periods", ref = "y",
                      by = "Tratamiento", ss_x = 2, ss_unit = "pct", ss_nmin = 3,
                      ss_trend = 2, which = "last", which_n = 1, ss_reduce = FALSE, k = 2.5,
                      threshold = NA, n_tail = 5)
    expect_identical(filter_unit(), "Unidad")
    expect_identical(nrow(sensitivity_candidate()), 32L)
    expect_true("dat_filter_unit_on" %in% keys_in(issues()))
    session$setInputs(apply = 1)
    expect_identical(rv$filter$method, "periods")
    expect_identical(rv$filter$threshold, 2)
    expect_identical(rv$filter$which, "last")
    expect_identical(rv$filter$steady_col, "Estado estacionario")
    expect_identical(rv$filter$kept, 32L)
    expect_identical(nrow(filter_as_applied(d, rv$filter, "dia")), 32L)
    # No X: an error, as with the threshold of "diff".
    session$setInputs(ss_x = NA)
    expect_true("val_filter_threshold_missing" %in% keys_in(issues()))
    session$setInputs(ss_x = 2, method = "bt")
    expect_identical(nrow(sensitivity_candidate()), 12L)
    cmp <- compare_filters(d, "y", "Tratamiento", order_col = "dia", unit = "Unidad",
                           periods = filter_args())
    expect_identical(cmp$n_bt, c(6L, 6L))
  })
  # Without the columns of an Excel for Numora, the marks cannot be used.
  d2 <- d[, c("Unidad", "Tratamiento", "dia", "y")]
  rv <- numora_rv(d2, vars)
  shiny::testServer(mod_filter_server, args = list(rv = rv), {
    session$setInputs(enabled = TRUE, role = "sensitivity", method = "bt", ref = "y",
                      by = "Tratamiento", which = "last", which_n = 1, k = 2.5,
                      threshold = NA, n_tail = 5)
    expect_true("val_filter_bt_missing" %in% keys_in(issues()))
    expect_false(filter_ready())
  })
})

test_that("the result cards say whether the difference is significant, and what it means", {
  row <- function(p, family = "primary", k = 2) {
    data.frame(P_adj = p, Family = family, k = k, stringsAsFactors = FALSE)
  }
  yes <- sig_badge_html(row(0.01), 0.05, "es")
  expect_match(yes, "Diferencia significativa", fixed = TRUE)
  expect_match(yes, "rc-sig-yes", fixed = TRUE)
  no <- sig_badge_html(row(0.2), 0.05, "es")
  expect_match(no, "Sin diferencia significativa", fixed = TRUE)
  expect_match(no, "No significativo no quiere decir que no haya efecto", fixed = TRUE)
  expect_match(sig_badge_html(row(0.01, "exploratory"), 0.05, "es"),
               "Indicio (exploratorio)", fixed = TRUE)
  expect_match(sig_badge_html(row(0.01, k = 4), 0.05, "en"),
               "among the 4 groups", fixed = TRUE)
  expect_identical(sig_badge_html(row(NA), 0.05, "es"), "")
  # The same boundary as the adjusted p against alpha.
  expect_match(sig_badge_html(row(0.05), 0.05, "es"), "Sin diferencia", fixed = TRUE)
})

test_that("the roles and the new controls are explained in both languages", {
  keys <- c(paste0("role_def_", FAMILY_ROLES), paste0("role_tip_", FAMILY_ROLES),
            "role_def_title", "role_def_rule", "sig_sig_yes", "sig_sig_no",
            "sig_hint_yes", "sig_hint_no", "filt_periods", "filt_periods_sub",
            "filt_bt", "filt_bt_sub", "filt_ss_x_help", "filt_which_help",
            "val_filter_bt_missing", "data_file_bt_help",
            "dat_filter_period_stage", "dat_filter_period_no_time")
  expect_bilingual(keys)
  expect_match(tr("intro_family", "es"), "Excel para Numora", fixed = TRUE)
})

test_that("step 4 explains each role under its selectors", {
  d <- data.frame(g = rep(c("a", "b"), each = 4), y = c(1:4, 3:6), z = c(2:5, 2:5))
  vars <- list(responses = c("y", "z"), group = "g", factor2 = NULL, id_col = NULL,
               order_col = NULL, unit_class = NULL, censored_na = character(0))
  rv <- shiny::reactiveValues(data = d, raw = d, vars = vars, lang = "es", manifest = NULL)
  shiny::testServer(mod_analysis_server, args = list(rv = rv), {
    session$flushReact()
    html <- as.character(output$roles_ui$html)
    expect_match(html, "¿Qué significa cada papel?", fixed = TRUE)
    for (r in FAMILY_ROLES) expect_match(html, html_escape(tr(paste0("role_def_", r), "es")), fixed = TRUE)
  })
})

test_that("each unit is reduced to the mean of its steady state, one value per unit", {
  d <- reactors()
  d$z <- d$y * 2
  d$z[d$Unidad == "R3" & d$dia == 10] <- "< LD"
  r <- filter_stable(d, "y", "Tratamiento", method = "periods", threshold = 2,
                     order_col = "dia", unit = "Unidad", reduce = TRUE,
                     reduce_cols = c("y", "z"))
  expect_identical(nrow(r$data), 4L)
  expect_identical(r$data$Unidad, c("R1", "R2", "R3", "R4"))
  # On the row of the last sampling, with the mean of the period.
  expect_identical(r$data$dia, c(12L, 12L, 12L, 12L))
  expect_equal(r$data$y[1], mean(c(9, 9.05, 9.1, 9.08)))
  expect_equal(r$data$y[2], mean(reactors()$y[13:24]))
  expect_equal(r$data$z[1], 2 * mean(c(9, 9.05, 9.1, 9.08)))
  # A censored value leaves the mean of its unit empty, never dropped silently.
  expect_true(is.na(r$data$z[3]))
  # The summary still counts the samplings in steady state.
  expect_identical(r$summary$n_after, c(16L, 16L))
  # With a stage column: one row per unit and stage.
  d$Etapa <- ifelse(d$dia <= 7, "E1", "E2")
  r <- filter_stable(d, "y", "Tratamiento", method = "periods", threshold = 2,
                     order_col = "dia", unit = "Unidad", stage_col = "Etapa",
                     reduce = TRUE, reduce_cols = "y")
  expect_identical(nrow(r$data), 8L)
})

test_that("the steady state as the value of each unit lets the analysis run", {
  d <- reactors()
  vars <- list(responses = "y", group = "Tratamiento", factor2 = NULL, order_col = "dia",
               id_col = "Unidad", unit_class = NULL, censored_na = character(0))
  # All the samplings: a time course, blocked.
  expect_error(run_analysis(d, vars), "time")
  rv <- numora_rv(d, vars)
  shiny::testServer(mod_filter_server, args = list(rv = rv), {
    session$setInputs(enabled = TRUE, role = "endpoint", method = "bt", ref = "y",
                      by = "Tratamiento", which = "last", which_n = 1, ss_reduce = TRUE,
                      k = 2.5, threshold = NA, n_tail = 5)
    expect_true(filter_is_qc())
    expect_false(any(c("val_filter_reason_missing", "val_filter_endpoint_method") %in%
                       keys_in(issues())))
    expect_true("dat_filter_reduce_on" %in% keys_in(issues()))
    session$setInputs(apply = 1)
    expect_identical(nrow(rv$data), 4L)
    expect_equal(rv$data$y[rv$data$Unidad == "R1"], mean(c(9, 9.05, 9.1)))
    expect_identical(rv$filter$role, "endpoint")
    expect_true(rv$filter$reduce)
    s <- filter_sentence(list(filter = rv$filter), "es")
    expect_match(s, "como su estado estacionario", fixed = TRUE)
    expect_match(s, "con la media de cada respuesta", fixed = TRUE)
    # MAD is not a value of a unit.
    session$setInputs(method = "mad")
    expect_true("val_filter_endpoint_method" %in% keys_in(issues()))
    session$setInputs(method = "bt", ss_reduce = FALSE)
    expect_true("dat_filter_reduce_off" %in% keys_in(issues()))
  })
  st <- suppressWarnings(run_analysis(shiny::isolate(rv$data), vars, analysis_options(n_perm = 99), raw = d,
                     filter = shiny::isolate(rv$filter)))
  expect_identical(sum(st$oneway$desc$n), 4L)
})

## --- La tendencia de un tramo, por día también con fechas y horas (NB-8) -------------

test_that("the trend of a period is per day with date-times too (NB-8)", {
  x <- data.frame(u = "U1", t = as.POSIXct("2026-01-01", tz = "UTC") + 86400 * (0:5),
                  y = 100 * (1 + 0.05 * (0:5)))
  days <- transform(x, t = 0:5)
  run <- function(z, trend) {
    nrow(filter_stable(z, "y", "u", method = "periods", threshold = 30,
                       max_trend = trend, order_col = "t", unit = "u")$data)
  }
  # 5 %/day: out with a limit of 2 %/day, in with 10 %/day, as with days
  expect_identical(run(x, 2), 0L)
  expect_identical(run(days, 2), 0L)
  expect_identical(run(x, 10), 6L)
  expect_equal(order_in_days(x$t), 20454 + 0:5)
  expect_equal(order_in_days(as.difftime(c(12, 36), units = "hours")), c(0.5, 1.5))
})


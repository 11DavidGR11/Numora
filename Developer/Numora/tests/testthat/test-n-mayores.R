## ---------------------------------------------------------------------------
## test-n-mayores.R -- Numora 2.0.0: «los n mayores (o menores)» de cada unidad
## como criterio del paso 3 (boceto de BioTracker del 03-11-2026, decisiones
## 2a, 3a y 4a): la cuenta, por unidad y etapa, la media de cada unidad, la
## frase de métodos, el aviso como valor de cada unidad, que no sirve como
## control de calidad, la vista previa y lo que se guarda y se reabre.
## ---------------------------------------------------------------------------

# Two reactors per treatment, 8 days.
top_data <- function() {
  data.frame(Unidad = rep(c("R1", "R2", "R3", "R4"), each = 8),
             Tratamiento = rep(c("A", "B"), each = 16),
             dia = rep(1:8, 4),
             y = c(1, 7, 3, 9, 5, 8, 2, 6,   4, 4, 4, 4, 4, 4, 4, 4,
                   2, 2, 10, 1, 9, 3, 8, 2,  5, 6, 7, 8, 1, 2, 3, 4),
             stringsAsFactors = FALSE)
}

test_that("'top' keeps the n largest of each unit, or the n smallest", {
  d <- top_data()
  r <- filter_stable(d, "y", "Tratamiento", method = "top", n_top = 3,
                     order_col = "dia", unit = "Unidad")
  expect_identical(sort(r$data$y[r$data$Unidad == "R1"]), c(7, 8, 9))
  expect_identical(sort(r$data$y[r$data$Unidad == "R3"]), c(8, 9, 10))
  expect_identical(r$summary$n_after, c(6L, 6L))
  # In time order, as the rows were.
  expect_identical(r$data$dia[r$data$Unidad == "R1"], c(2L, 4L, 6L))
  # Ties keep the earlier observation.
  expect_identical(r$data$dia[r$data$Unidad == "R2"], 1:3)
  low <- filter_stable(d, "y", "Tratamiento", method = "top", n_top = 2, top_dir = "min",
                       order_col = "dia", unit = "Unidad")
  expect_identical(sort(low$data$y[low$data$Unidad == "R4"]), c(1, 2))
  # More than there are: all of them.
  expect_identical(nrow(filter_stable(d, "y", "Tratamiento", method = "top", n_top = 20,
                                      order_col = "dia", unit = "Unidad")$data), 32L)
})

test_that("'top' chooses within each stage and reduces each unit to its mean", {
  d <- top_data()
  d$Etapa <- ifelse(d$dia <= 4, "E1", "E2")
  r <- filter_stable(d, "y", "Tratamiento", method = "top", n_top = 2,
                     order_col = "dia", unit = "Unidad", stage_col = "Etapa")
  expect_identical(sort(r$data$y[r$data$Unidad == "R1"]), c(7, 8, 9, 6)[order(c(7, 8, 9, 6))])
  red <- filter_stable(d, "y", "Tratamiento", method = "top", n_top = 2,
                       order_col = "dia", unit = "Unidad", stage_col = "Etapa",
                       reduce = TRUE, reduce_cols = "y")
  expect_identical(nrow(red$data), 8L)
  r1 <- red$data[red$data$Unidad == "R1", ]
  expect_equal(r1$y, c(mean(c(7, 9)), mean(c(8, 6))))
  # "tail" is reduced too when asked (BioTracker: the mean of the last n).
  tl <- filter_stable(d, "y", "Tratamiento", method = "tail", n_tail = 2,
                      order_col = "dia", unit = "Unidad", reduce = TRUE, reduce_cols = "y")
  expect_identical(nrow(tl$data), 4L)
  expect_equal(tl$data$y[tl$data$Unidad == "R1"], mean(c(2, 6)))
})

test_that("the filter as stored runs again the same, and the methods declare the maximum", {
  d <- top_data()
  stored <- list(enabled = TRUE, role = "endpoint", method = "top", ref = "y",
                 by = c("Tratamiento", "Unidad"), unit = "Unidad", n_top = 3, top_dir = "max",
                 reduce = TRUE, reduce_cols = "y", kept = 12L, total = 32L)
  got <- filter_as_applied(d, stored, "dia")
  expect_identical(nrow(got), 4L)
  expect_equal(got$y[got$Unidad == "R1"], mean(c(7, 8, 9)))
  s <- filter_sentence(list(filter = stored), "es")
  expect_match(s, "por sus valores máximos", fixed = TRUE)
  expect_match(s, "que estaban entre las 3 mayores de cada unidad experimental (Unidad)", fixed = TRUE)
  expect_match(s, "12 filas de 32", fixed = TRUE)
  expect_match(s, "con la media de cada respuesta en esas observaciones", fixed = TRUE)
  en <- filter_sentence(list(filter = modifyList(stored, list(top_dir = "min"))), "en")
  expect_match(en, "by its minimum values", fixed = TRUE)
  expect_match(en, "among the 3 smallest", fixed = TRUE)
  # With one: «la mayor», «la última», never «las 1 mayores».
  expect_match(filter_sentence(list(filter = modifyList(stored, list(n_top = 1))), "es"), "que eran la mayor de cada unidad", fixed = TRUE)
  one_tail <- list(enabled = TRUE, role = "qc", reason = "instrument_failure", method = "tail", ref = "y",
                   by = c("Tratamiento", "Unidad"), unit = "Unidad", n_tail = 1)
  expect_match(filter_sentence(list(filter = one_tail), "es"), "que eran la última de su unidad experimental (Unidad)", fixed = TRUE)
})

test_that("step 3 offers the n largest: declared as the value, never as quality control", {
  d <- top_data()
  vars <- list(responses = "y", group = "Tratamiento", factor2 = NULL, order_col = "dia",
               id_col = "Unidad", unit_class = NULL, censored_na = character(0))
  rv <- numora_rv(d, vars)
  shiny::testServer(mod_filter_server, args = list(rv = rv), {
    session$setInputs(enabled = TRUE, role = "endpoint", method = "top", ref = "y",
                      by = "Tratamiento", n_top = 3, top_dir = "max", ss_reduce = TRUE,
                      k = 2.5, threshold = NA, n_tail = 5, which = "last", which_n = 1)
    k <- keys_in(issues())
    expect_true("val_filter_top_endpoint" %in% k)
    expect_false("val_filter_endpoint_method" %in% k)
    expect_identical(nrow(candidate()), 4L)
    cmp <- compare_filters(d, "y", "Tratamiento", order_col = "dia", unit = "Unidad", n_top = 3)
    expect_identical(cmp$n_top, c(6L, 6L))
    expect_match(paste(names(table_filter_preview(cmp, "Tratamiento", "es")), collapse = " "), "Los n mayores", fixed = TRUE)
    session$setInputs(apply = 1)
    expect_identical(rv$filter$method, "top")
    expect_identical(rv$filter$n_top, 3)
    expect_identical(rv$filter$top_dir, "max")
    expect_true(isTRUE(rv$filter$reduce))
    # Reopened, the controls come back.
    v <- filter_control_values(rv$filter, vars)
    expect_identical(v$method, "top")
    expect_identical(v$n_top, 3)
    expect_identical(v$top_dir, "max")
    sig <- filter_signature(rv$filter)
    expect_false(identical(sig, filter_signature(modifyList(rv$filter, list(n_top = 4)))))
    # As quality control: an error, like MAD.
    session$setInputs(role = "qc")
    expect_true("val_filter_top_qc" %in% keys_in(issues()))
  })
})

test_that("the n largest are explained in both languages", {
  expect_bilingual(c("filt_top", "filt_top_sub", "filt_top_n", "filt_top_dir", "filt_top_max",
                     "filt_top_min", "filt_top_short", "val_filter_top_qc", "val_filter_top_endpoint",
                     "fs_crit_top_max", "fs_crit_top_min", "fs_endpoint_top_max", "fs_endpoint_top_min",
                     "fs_crit_top_max_one", "fs_crit_top_min_one", "fs_crit_tail_unit_one"))
  expect_true("top" %in% FILTER_METHODS)
})

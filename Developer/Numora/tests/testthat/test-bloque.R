## ---------------------------------------------------------------------------
## test-bloque.R -- Numora 2.8.0, phase B of PLAN_AMPLIACION.md: treatments
## set up in blocks (stats_block.R, ui_block.R and their place in the steps
## 2 to 6).
## ---------------------------------------------------------------------------

inocula_csv <- function() {
  utils::read.csv(file.path(examples_dir(numora_root()), "bmp_tres_inoculos.csv"),
                  check.names = FALSE, stringsAsFactors = FALSE)
}
inocula_vars <- function(block = "inoculo", comparisons = NULL) {
  list(responses = "BMP (NmL CH4/g SV)", group = "sustrato", block = block,
       id_col = "botella")
}

## --- the checks ---------------------------------------------------------------------

test_that("the block is checked against the design", {
  d <- data.frame(g = rep(c("A", "B", "C"), each = 6),
                  b = rep(rep(c("I1", "I2", "I3"), each = 2), 3), id = 1:18)
  expect_identical(validate_block(d, "g", "b"), list())
  expect_identical(keys_in(validate_block(d, "g", "g")), "val_block_same_factor")
  expect_identical(keys_in(validate_block(d, "g", "b", factor2 = "x")), "val_block_with_factor2")
  expect_identical(keys_in(validate_block(d, "g", "id", id_col = "id")), "val_block_is_unit")
  expect_identical(keys_in(validate_block(transform(d, b = "I1"), "g", "b")), "val_block_one_level")
  confounded <- data.frame(g = c("A", "A", "B", "B"), b = c("x", "x", "y", "y"))
  expect_identical(keys_in(validate_block(confounded, "g", "b")), "val_block_confounded")
  incomplete <- d[!(d$g == "C" & d$b == "I3"), ]
  expect_identical(keys_in(validate_block(incomplete, "g", "b")), "val_block_incomplete")
  lonely <- rbind(d, data.frame(g = "A", b = "I4", id = 99))
  expect_true("val_block_single_treatment" %in% keys_in(validate_block(lonely, "g", "b")))
})

## --- the model ------------------------------------------------------------------------

test_that("the contrasts are those of lm(y ~ g + b), with HC2 errors and Bell-McCaffrey df", {
  d <- inocula_csv()
  bx <- block_analysis(d, "BMP (NmL CH4/g SV)", "sustrato", "inoculo")
  m <- stats::lm(`BMP (NmL CH4/g SV)` ~ sustrato + inoculo, d)
  ct <- bx$contrasts
  expect_equal(ct$Estimate[1], unname(stats::coef(m)[2]))
  # HC2 by hand: (X'X)^-1 X' diag(u^2 / (1-h)) X (X'X)^-1 (NA-8)
  X <- stats::model.matrix(m); u <- stats::residuals(m); h <- stats::hatvalues(m)
  XtXi <- solve(crossprod(X))
  V <- XtXi %*% t(X) %*% diag(u^2 / (1 - h)) %*% X %*% XtXi
  expect_equal(ct$SE[1], sqrt(V[2, 2]), tolerance = 1e-10)
  # Bell-McCaffrey df by hand: tr(DM)^2 / tr(DMDM), D = diag(a^2 / (1 - h))
  cv <- c(0, 1, rep(0, ncol(X) - 2)); a <- drop(X %*% XtXi %*% cv)
  M <- diag(nrow(X)) - X %*% XtXi %*% t(X); DM <- diag(a^2 / (1 - h)) %*% M
  expect_equal(ct$df[1], sum(diag(DM))^2 / sum(diag(DM %*% DM)), tolerance = 1e-10)
  expect_true(all(ct$df <= m$df.residual))
  # Holm across the three pairs; Bonferroni intervals that hold their estimate
  expect_identical(unique(ct$P_adjust_method), "holm")
  expect_equal(unique(ct$Conf_level), 1 - 0.05 / 3)
  expect_true(all(ct$CI_low < ct$Estimate & ct$Estimate < ct$CI_high))
  # the block gains what ignoring it loses
  expect_true(all(ct$P_adj < 0.01))
  expect_true(sum(ct$Naive_p > 0.05) >= 2)
  expect_gt(bx$model$Block_sd, bx$model$Resid_sd)
})

test_that("against the control, k - 1 contrasts with the reference first", {
  d <- inocula_csv()
  bx <- block_analysis(d, "BMP (NmL CH4/g SV)", "sustrato", "inoculo",
                       comparisons = "control", reference = "Lodo")
  expect_identical(bx$contrasts$Group_a, c("Lodo", "Lodo"))
  expect_identical(nrow(bx$contrasts), 2L)
})

test_that("one unit per cell is analysed and said; no residual df, no p-value", {
  d <- data.frame(g = rep(c("A", "B", "C"), 3), b = rep(c("x", "y", "z"), each = 3),
                  y = c(1, 2, 3, 2, 3, 5, 3, 4, 4))
  bx <- block_analysis(d, "y", "g", "b")
  expect_false(anyNA(bx$contrasts$P_adj))
  expect_true("val_block_one_per_cell" %in% keys_in(block_issues(bx)))
  tiny <- data.frame(g = c("A", "B", "A"), b = c("x", "x", "y"), y = c(1, 2, 2))   # 3 units, 3 parameters
  bt <- block_analysis(tiny, "y", "g", "b")
  expect_identical(bt$model$Status, "no_fit")
  expect_true(all(is.na(bt$contrasts$P_adj)))
  expect_true("val_block_no_fit" %in% keys_in(block_issues(bt)))
})

test_that("an effect that changes between blocks is flagged", {
  set.seed(5)
  d <- expand.grid(r = 1:3, b = c("x", "y"), g = c("A", "B"))
  d$y <- ifelse(d$b == "x" & d$g == "B", 10, 0) + stats::rnorm(nrow(d), 0, 0.5)
  bx <- block_analysis(d, "y", "g", "b")
  expect_lt(bx$model$P_interaction, 0.05)
  expect_true("val_block_interaction" %in% keys_in(block_issues(bx)))
})

## --- the whole pipeline and the outputs ---------------------------------------------

test_that("run_analysis compares within blocks, and nothing of the pooled groups", {
  d <- inocula_csv()
  s <- run_analysis(d, inocula_vars(), analysis_options())
  expect_false(is.null(s$block))
  expect_null(s$oneway); expect_null(s$sensitivity)
  tabs <- all_tables(s, "es")
  expect_true(all(c("Tratamientos", "Contrastes", "Modelo") %in% names(tabs)))
  m <- methods_paragraph(s, "en")
  expect_match(m, "HC2", fixed = TRUE)
  expect_match(m, "Bell & McCaffrey", fixed = TRUE)
  html <- block_cards_html(s$block, "es", source = s)
  expect_match(html, tr("bk_badge", "es", block = "inoculo"), fixed = TRUE)
  # the placeholders of the units line reach the text (a «k =» argument
  # would be taken by tr() for its «key»)
  expect_match(html, "27 (3 tratamientos × 3 bloques; al menos 3 por celda)", fixed = TRUE)
  expect_s3_class(plot_block(s$data, s$block, "BMP (NmL CH4/g SV)"), "ggplot")
  expect_true(all(c("bell2002", "imbens2016") %in% report_refs_used(s)))
  f <- tempfile(fileext = ".html")
  render_report_html(s, f, "es", meta = list(methods = m))
  rep <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "")
  expect_match(rep, tr("bk_rep_title", "es"), fixed = TRUE)
  # a block with a single level is ignored: the usual comparison runs
  one <- transform(d, inoculo = "A")
  s1 <- run_analysis(one, inocula_vars(), analysis_options())
  expect_null(s1$block); expect_false(is.null(s1$oneway))
  # a block confounded with the treatment stops the run
  bad <- transform(d, lote = sustrato)
  expect_error(run_analysis(bad, inocula_vars("lote"), analysis_options()))
})

test_that("steps 4 and 5 show the block", {
  d <- inocula_csv()
  rv <- shiny::reactiveValues(data = d, raw = d, vars = inocula_vars(), lang = "es",
                              manifest = NULL, filter = NULL)
  shiny::testServer(mod_analysis_server, args = list(rv = rv), {
    session$flushReact()
    expect_false(has_errors(issues()))
    expect_match(as.character(output$shape$html), tr("bk_tbl_blocks", "es"), fixed = TRUE)
    session$setInputs(modules = "oneway", estimand = "mean", comparisons = "all")
    session$setInputs(run = 1)
    expect_false(is.null(rv$results$block))
  })
  s <- run_analysis(d, inocula_vars(), analysis_options())
  rv2 <- shiny::reactiveValues(results = s, lang = "es")
  shiny::testServer(mod_results_server, args = list(rv = rv2), {
    session$flushReact()
    html <- as.character(output$body$html)
    expect_match(html, tr("bk_tab_contrasts", "es"), fixed = TRUE)
  })
})

test_that("every text of the block exists in both languages", {
  keys <- grep("^(bk_|val_block_|vars_block|an_block|src_block)", names(I18N), value = TRUE)
  expect_gt(length(keys), 40)
  expect_bilingual(keys)
})

## ---------------------------------------------------------------------------
## test-i18n.R -- el diccionario (i18n*.R): cada entrada en los dos idiomas con
## los mismos marcadores, las claves de cada tema y los avisos en el idioma de
## la página.
## ---------------------------------------------------------------------------

## --- Todo el diccionario --------------------------------------------------------------

# Una sola expectativa por comprobación, que nombra las entradas que fallan (antes,
# dos por entrada: unas 5000).
test_that("every dictionary entry exists in both languages with the same placeholders", {
  ph <- function(x) paste(sort(unique(regmatches(x, gregexpr("[{][a-z0-9_]+[}]", x))[[1]])),
                          collapse = " ")
  both <- vapply(I18N, function(e) all(c("es", "en") %in% names(e)), logical(1))
  expect_identical(names(I18N)[!both], character(0), info = "sin los dos idiomas")
  same <- vapply(I18N[both], function(e) identical(ph(e[["es"]]), ph(e[["en"]])), logical(1))
  expect_identical(names(same)[!same], character(0), info = "marcadores distintos")
  expect_false(any(duplicated(names(I18N))))
})

## --- Avisos y errores en el idioma de la página (NC-11) ------------------------------

test_that("an issue that stops the analysis is said in the language of the page (NC-11)", {
  d <- data.frame(g = rep(c("A", "B"), each = 3), y = c("1,5", "2,5", "3,5", "4,5", "5,5", "6,5"))
  e <- tryCatch(run_analysis(d, one_way_vars()), error = function(e) e)
  expect_s3_class(e, "numora_issue")
  expect_match(conditionMessage(e), "decimal mark")
  expect_match(error_text(e, "es"), "separador decimal")
  expect_identical(error_text("texto", "es"), "texto")
  expect_identical(error_text(simpleError("boom"), "es"), "boom")
})

test_that("an error of the filter is said in the language of the page (NC-11)", {
  d <- data.frame(g = rep("a", 4), y = 1:4)
  e <- tryCatch(filter_stable(d, "y", "g", method = "bt"), error = function(e) e)
  expect_s3_class(e, "numora_issue")
  expect_identical(error_text(e, "es"), tr("val_filter_bt_column", "es"))
  expect_identical(error_text(e, "en"), tr("val_filter_bt_column", "en"))
  e <- tryCatch(filter_stable(d, "y", "g", method = "diff", threshold = 0),
                error = function(e) e)
  expect_identical(error_text(e, "es"), tr("val_filter_diff_threshold", "es"))
})

test_that("the sentence of the filter is built from the dictionary (NC-11)", {
  f <- list(enabled = TRUE, method = "periods", threshold = 2.5, thr_unit = "abs",
            max_trend = 2, n_min = 3, which = "last", which_n = 1, by = "g",
            ref_var = "y", kept = 10, total = 40, role = "endpoint")
  es <- filter_sentence(list(filter = f), "es")
  en <- filter_sentence(list(filter = f), "en")
  expect_true(is.character(es) && nzchar(es))
  expect_false(identical(es, en))
  expect_match(es, "2,5", fixed = TRUE)
  expect_match(en, "2.5", fixed = TRUE)
})

## --- Las claves de cada tema existen en los dos idiomas ------------------------------

test_that("the texts of the validation control (N10) and of a small Welch group have both languages", {
  keys <- c("val_validation_out", "val_validation_in_family",
            "val_validation_too_few", "val_validation_reference",
            "prov_validation", "prov_validation_out", "prov_validation_in_family",
            "prov_validation_too_few", "an_validation", "an_validation_help",
            "an_validation_include", "res_validation", "res_validation_intro",
            "meth_validation_out", "meth_validation_out_bmp",
            "meth_validation_in_family", "src_validation",
            "rat_hl_exact", "rat_hl_asymptotic", "rat_hl_mixed",
            "note_welch_small_group", "meth_welch_small_group",
            "conf_welch_small_group")
  expect_bilingual(keys)
  # no number is given for the theoretical reference of the protocol
  for (lang in c("es", "en")) {
    expect_false(grepl("[0-9]+ ?%", tr("res_validation_intro", lang)))
  }
})

test_that("the texts of N8 are in Spanish and English", {
  keys <- c("meth_no_value_exclusion", "meth_value_exclusion",
            "meth_value_exclusion_full", "meth_value_rule",
            "meth_value_manual", "meth_value_filter", "meth_desc_ci95")
  expect_bilingual(keys)
  same <- vapply(keys, function(k) identical(tr(k, "es"), tr(k, "en")), logical(1))
  expect_identical(keys[same], character(0))
})

test_that("every text of the tanda 2a exists in both languages", {
  keys <- grep("^(t2_|val_cat_|val_nl_|val_gz_|src_cat_|src_nl_)", names(I18N), value = TRUE)
  expect_true(length(keys) > 150)
  expect_bilingual(keys)
})

test_that("every text key of Tanda 5 exists in both languages", {
  files <- file.path(numora_root(), "R", c("ui_tanda5.R", "stats_tanda5.R", "stats_agreement.R",
                                            "mod_editor.R", "references.R"))
  src <- paste(unlist(lapply(files, readLines, encoding = "UTF-8")), collapse = "\n")
  keys <- unique(regmatches(src, gregexpr("\"(t5|ed|src_t5|prov_data)_[a-z0-9_]+\"", src))[[1]])
  keys <- gsub("\"", "", keys)
  ## ids of inputs and outputs, and the stems completed with paste0()
  not_text <- grepl("_$", keys) | keys %in% c(
    "t5_agree", "t5_agree_a", "t5_agree_b", "t5_agree_scale", "t5_pcor", "t5_pcor_controls",
    "t5_np", "t5_np_posthoc", "t5_bayes", "t5_bayes_r", "t5_body", "t5_controls",
    "t5_ba_tab", "t5_ba_plot", "t5_pc_tab", "t5_pc_plot", "t5_fr_tab", "t5_fr_sum",
    "t5_fr_pairs_tab", "t5_fr_ctl", "t5_fr_plot", "t5_fr_var", "t5_r2_tab", "t5_r2_ctl",
    "t5_r2_plot", "t5_r2_var", "t5_bf_tab", "t5_bf_plot", "t5_ed_tab", "ed_table",
    "ed_reason", "ed_undo", "ed_status", "editor_card")
  missing <- setdiff(keys[!not_text], names(I18N))
  expect_identical(missing, character(0))
  expect_bilingual(c(paste0("t5_ba_ci_", c("exact", "mover")), paste0("t5_ba_axis_", BA_SCALES),
                     paste0("t5_meth_ba_", BA_SCALES), paste0("t5_meth_fr_", FRIEDMAN_POSTHOC),
                     paste0("t5_bf_cat_", c("anecdotal", "h1_moderate", "h0_extreme")),
                     "t5_fr_few_conditions", "t5_fr_too_few"))
})

## --- Ningún fichero de R/ esconde un carácter de control -----------------------------

test_that("no source file hides a control character in a string", {
  files <- list.files(file.path(numora_root(), "R"), pattern = "[.]R$", full.names = TRUE)
  hidden <- vapply(files, function(f) any(readBin(f, "raw", file.info(f)$size) == as.raw(0x1f)),
                   logical(1))
  expect_identical(basename(files[hidden]), character(0))
})


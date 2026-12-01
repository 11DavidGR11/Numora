## ---------------------------------------------------------------------------
## test-para-biotracker.R -- the export "For BioTracker" (export_biotracker.R):
## a .zip with the manifest, the record, the tables and the figures, that
## BioTracker reads back into the study the Excel came from.
## ---------------------------------------------------------------------------

bt_fixture <- function(name) file.path("..", "fixtures", "biotracker-excel", name)

test_that("For BioTracker: the .zip carries the origin, the paragraph in both languages, tables and figures", {
  path <- bt_fixture("BMP.xlsx")
  md5 <- unname(tools::md5sum(path))
  sha <- bt_remember_sha256(path, md5)
  d <- bx_load(path)
  v <- list(responses = "BMP (NmL CH4/g SV)", group = "Tratamiento", factor2 = NULL,
            order_col = NULL, id_col = "Unidad", unit_class = NULL)
  st <- run_analysis(d, v, analysis_options(n_perm = 99, validation = character(0)),
                     source_name = "BMP.xlsx", source_hash = md5)
  plots <- list(groups = ggplot2::ggplot(data.frame(x = 1:3, y = 1:3), ggplot2::aes(x, y)) + ggplot2::geom_point(),
                qq = NULL, label = "BMP")
  f <- tempfile(fileext = ".zip")
  man <- write_biotracker_bundle(st, f, plots = plots, lang = "es")
  expect_true(file.exists(f))
  files <- utils::unzip(f, list = TRUE)$Name
  expect_true(all(c("manifest.json", "analysis_record.json") %in% files))
  expect_true(any(grepl("^tables/.+[.]csv$", files)))
  expect_true("figures/groups.png" %in% files)
  expect_false(any(grepl("qq", files)))

  out <- tempfile(); utils::unzip(f, exdir = out)
  m <- jsonlite::fromJSON(file.path(out, "manifest.json"), simplifyVector = FALSE)
  expect_identical(m$format, "numora-for-biotracker")
  expect_identical(m$version, 1L)
  expect_identical(m$analysis_id, st$provenance$analysis_id)
  expect_identical(m$input$md5, md5)
  if (!is.null(sha) && !is.na(sha)) expect_identical(m$input$sha256, sha)
  expect_identical(m$source$kind, BX_KIND)
  expect_identical(m$source$experiments[[1]]$sha256, bt_source_of(d)$experiments[[1]]$sha256)
  expect_identical(m$methods$es, methods_paragraph(st, "es"))
  expect_identical(m$methods$en, methods_paragraph(st, "en"))
  expect_true(nzchar(m$methods$es) && nzchar(m$methods$en) && !identical(m$methods$es, m$methods$en))
  expect_match(m$title$es, "según Tratamiento", fixed = TRUE)
  expect_match(m$title$en, "by Tratamiento", fixed = TRUE)
  expect_true(length(m$tables) > 0)
  expect_true(all(vapply(m$tables, function(t) file.exists(file.path(out, t$file)), logical(1))))
  rec <- jsonlite::fromJSON(file.path(out, "analysis_record.json"), simplifyVector = FALSE)
  expect_identical(rec$analysis_id, st$provenance$analysis_id)
  # The tables keep the decimal point whatever the language of the screen.
  t1 <- readLines(file.path(out, m$tables[[1]]$file), encoding = "UTF-8", warn = FALSE)
  expect_false(any(grepl("[0-9],[0-9]", t1[-1])))
  unlink(c(f, out), recursive = TRUE)
})

test_that("For BioTracker: another file gives a .zip without a BioTracker origin", {
  df <- sim_groups(n = c(6, 6))
  st <- run_analysis(df, one_way_vars(), analysis_options(n_perm = 99, validation = character(0)),
                     source_name = "datos.csv", source_hash = "abc")
  f <- tempfile(fileext = ".zip")
  man <- write_biotracker_bundle(st, f, lang = "en")
  expect_null(man$source)
  expect_identical(man$input$md5, "abc")
  expect_true(is.na(man$input$sha256))
  expect_true(all(c("analysis_record.json", "manifest.json") %in% utils::unzip(f, list = TRUE)$Name))
  unlink(f)
})

## Checking R and the packages before starting (R/deps.R): what is missing or
## too old (dependencies of dependencies included), what to install, the yes/no
## question read from standard input (as in "Abrir Numora.bat"), and installing
## only after a yes. The installation runs end to end against a fake CRAN in a
## temporary folder (file://) and a temporary library: no internet, and the
## real packages are never touched.
##
## También: el entorno se puede reproducir (N16), rmarkdown no hace falta, R/ se
## lee una vez y el ejecutor mínimo cuenta las pruebas saltadas.

deps_env <- function() {
  d <- new.env()
  source(file.path(numora_root(), "R", "deps.R"), local = d, encoding = "UTF-8")
  d
}
fake_pkg <- function(lib, name, version, imports = NULL, depends = NULL) {
  dir.create(file.path(lib, name), recursive = TRUE, showWarnings = FALSE)
  f <- c(Package = name, Version = version, Title = "Test", Description = "Test.",
         License = "GPL-3", Author = "Test", Maintainer = "Test <test@example.org>",
         Imports = imports, Depends = depends)
  write.dcf(t(as.matrix(f)), file.path(lib, name, "DESCRIPTION"))
}

test_that("R and the installed packages meet the minimum versions", {
  d <- deps_env()
  # R 4.2 on every system, as DESCRIPTION and the README say (NC-13)
  expect_identical(d$min_r_version(), "4.2.0")
  desc <- read.dcf(file.path(numora_root(), "R", "DESCRIPTION"))
  dep <- d$parse_dependencies(desc[1, "Depends"])
  expect_identical(dep$version[dep$package == "R"], d$min_r_version())
  for (f in c("README.md", file.path("manuales", "README.en.md"))) {
    txt <- paste(readLines(file.path(numora_root(), f), encoding = "UTF-8", warn = FALSE),
                 collapse = " ")
    expect_match(txt, "R 4.2 ", fixed = TRUE, info = f)
    expect_false(grepl("R 4.1", txt, fixed = TRUE), info = f)
  }
  expect_true(d$r_version_ok())
  expect_true(all(names(d$MIN_VERSIONS) %in% d$REQUIRED_PACKAGES))
  expect_identical(nrow(d$dependency_problems()), 0L)
  expect_true(isTRUE(d$check_dependencies()))
  code <- sub("#.*$", "", readLines(file.path(numora_root(), "R", "deps.R"), encoding = "UTF-8", warn = FALSE))
  expect_false(any(grepl("|>", code, fixed = TRUE)))        # readable by an old R, to say it is old
  expect_false(any(grepl("\\(", code, fixed = TRUE)))
})

test_that("missing and outdated packages are found, dependencies included", {
  d <- deps_env()
  lib <- tempfile("numora_deps_lib_"); dir.create(lib)
  fake_pkg(lib, "rtA", "1.0", imports = "rtB (>= 2.0), utils")
  fake_pkg(lib, "rtB", "1.5", imports = "rtC")
  fake_pkg(lib, "rtC", "0.1")
  fake_pkg(lib, "rtD", "3.0", depends = "R (>= 3.0), rtC (>= 0.2)")
  fake_pkg(lib, "rtE", "0.9")
  fake_pkg(lib, "rtF", "1.0", imports = "rtC (>= 0.3),\n    rtD")
  p <- d$dependency_problems(c("rtA", "rtD", "rtE", "rtF", "rtZ"), min = c(rtD = "2.0", rtE = "1.0"), lib.loc = lib)
  row <- function(pkg) unlist(p[p$package == pkg, c("installed", "required", "by")], use.names = FALSE)
  expect_setequal(p$package, c("rtB", "rtC", "rtE", "rtZ"))
  expect_identical(row("rtZ"), c(NA, "", ""))
  expect_identical(row("rtE"), c("0.9", "1.0", ""))
  expect_identical(row("rtB"), c("1.5", "2.0", "rtA"))
  expect_identical(row("rtC"), c("0.1", "0.3", "rtD, rtF"))
  txt <- d$describe_problems(p)
  expect_true(any(grepl("rtB: version 1.5 installed, 2.0 or later needed / tienes la 1.5 y hace falta la 2.0 o posterior (used by / lo usa rtA)",
                        txt, fixed = TRUE)))
  expect_true(any(grepl("rtZ: not installed / no está instalado", txt, fixed = TRUE)))

  db <- rbind(
    c(Package = "rtB", Version = "2.1", Depends = NA, Imports = "rtC (>= 1.0), rtG", LinkingTo = NA),
    c(Package = "rtC", Version = "1.2", Depends = NA, Imports = NA, LinkingTo = NA),
    c(Package = "rtG", Version = "1.0", Depends = "R (>= 4.0)", Imports = "rtD (>= 2.0)", LinkingTo = NA))
  rownames(db) <- db[, "Package"]
  plan <- d$install_plan(data.frame(package = c("rtB", "rtQ"), stringsAsFactors = FALSE), db, lib.loc = lib)
  expect_setequal(plan, c("rtB", "rtQ", "rtC", "rtG"))       # rtD 3.0 already meets >= 2.0
  unlink(lib, recursive = TRUE)
})

test_that("the texts fill in every value, in English and Spanish", {
  d <- deps_env()
  expect_match(d$r_too_old_text(), paste0("R ", d$min_r_version(), " or later"), fixed = TRUE)
  expect_match(d$r_too_old_text(), paste0("R ", d$min_r_version(), " o posterior"), fixed = TRUE)
  expect_identical(sprintf(d$DEPS_TEXT$installing, 2L, "C:/lib", "a, b"),
                   "Installing 2 packages in C:/lib / Instalando 2 paquetes en C:/lib:\n  a, b\n")
  expect_match(sprintf(d$DEPS_TEXT$no_net, "https://x"), "CRAN \\(https://x\\).*CRAN \\(https://x\\)")
  expect_match(sprintf(d$DEPS_TEXT$manual, d$install_line("a")), 'install.packages(c("a"))', fixed = TRUE)
})

test_that("the launcher's answer is read from standard input; only a yes installs", {
  d <- deps_env()
  tmp <- tempfile("numora_deps_"); dir.create(tmp)
  deps_file <- normalizePath(file.path(numora_root(), "R", "deps.R"), winslash = "/")

  # A fake CRAN with two pure-R packages, and a library where the dependency is old.
  contrib <- file.path(tmp, "repo", "src", "contrib"); dir.create(contrib, recursive = TRUE)
  for (p in list(list("rtdep", "2.0", NULL), list("rtfake", "1.0", "rtdep (>= 2.0)"))) {
    src <- file.path(tmp, "src", p[[1]])
    fake_pkg(dirname(src), p[[1]], p[[2]], imports = p[[3]])
    dir.create(file.path(src, "R"))
    writeLines(paste0("export(", p[[1]], "_hi)"), file.path(src, "NAMESPACE"))
    writeLines(paste0(p[[1]], "_hi <- function() 1"), file.path(src, "R", "hi.R"))
    old <- setwd(contrib)
    system2(file.path(R.home("bin"), "R"), c("CMD", "build", "--no-manual", shQuote(src)), stdout = FALSE, stderr = FALSE)
    setwd(old)
  }
  tools::write_PACKAGES(contrib, type = "source")
  repo <- paste0("file:///", sub("^/", "", normalizePath(file.path(tmp, "repo"), winslash = "/")))
  if (.Platform$OS.type == "windows") {                       # like CRAN: a binary index (empty here)
    bin <- sub("^file:///", "", contrib.url(repo, "win.binary"))
    dir.create(bin, recursive = TRUE)
    writeLines(character(0), file.path(bin, "PACKAGES"))
  }
  expect_length(list.files(contrib, "[.]tar[.]gz$"), 2)
  lib <- file.path(tmp, "lib"); dir.create(lib)
  fake_pkg(lib, "rtdep", "1.0")
  lib <- normalizePath(lib, winslash = "/")

  script <- file.path(tmp, "e2e.R")
  writeLines(c(
    sprintf('lib <- "%s"; .libPaths(c(lib, .libPaths())); options(repos = c(CRAN = "%s"))', lib, repo),
    sprintf('d <- new.env(); source("%s", local = d, encoding = "UTF-8")', deps_file),
    'd$REQUIRED_PACKAGES <- "rtfake"; d$MIN_VERSIONS <- c(rtfake = "1.0")',
    'if (!identical(normalizePath(d$writable_library(), winslash = "/"), lib)) stop("not the temporary library")',
    'res <- d$ensure_dependencies()',
    'cat("\\n<<", res, d$installed_version("rtfake", lib), d$installed_version("rtdep", lib), ">>\\n")'), script)
  run <- function(input) suppressWarnings(system2(rscript_path(), shQuote(script), stdout = TRUE, stderr = TRUE, input = input))

  out <- run("N")
  expect_true(any(grepl("<< FALSE NA 1.0 >>", out, fixed = TRUE)))
  expect_true(any(grepl('install.packages(c("rtfake"))', out, fixed = TRUE)))
  out <- run("Y")
  expect_true(any(grepl("<< TRUE 1.0 2.0 >>", out, fixed = TRUE)), info = paste(utils::tail(out, 20), collapse = "\n"))
  expect_true(any(grepl("Installing 2 packages in", out, fixed = TRUE)))
  out <- run(character(0))
  expect_true(any(grepl("<< TRUE 1.0 2.0 >>", out, fixed = TRUE)))
  expect_false(any(grepl("Type Y (yes)", out, fixed = TRUE)))  # installed: no question

  old_lp <- .libPaths(); .libPaths(c(lib, old_lp))            # never the real library
  op <- options(repos = c(CRAN = "file:///no/such/repo"))
  msg <- utils::capture.output(res <- d$install_dependencies(data.frame(package = "rtfake", stringsAsFactors = FALSE)))
  options(op); .libPaths(old_lp)
  expect_false(res)
  expect_true(any(grepl("Could not connect to CRAN", msg, fixed = TRUE)))
  unlink(tmp, recursive = TRUE)
})

## --- El entorno se puede reproducir (N16) --------------------------------------------

## Numora tanda 4 (N16): the environment can be reproduced. Numora/R/DESCRIPTION
## and Numora/R/versiones_paquetes.tsv agree with R/deps.R, the citation file
## names the author with his ORCID, and nothing points to GitHub. The list of
## versions is rebuilt with Developer/Numora/herramientas/versiones.R.

vs_root <- function() numora_root()
vs_deps <- function() {
  d <- new.env()
  source(file.path(vs_root(), "R", "deps.R"), local = d, encoding = "UTF-8")
  d
}

test_that("DESCRIPTION: version, author with ORCID, licence and the packages of deps.R", {
  d <- vs_deps()
  desc <- read.dcf(file.path(vs_root(), "R", "DESCRIPTION"))
  field <- function(k) if (k %in% colnames(desc)) unname(desc[1, k]) else NA_character_
  expect_identical(field("Package"), "Numora")
  expect_identical(field("Version"), APP_VERSION)
  au <- eval(parse(text = field("Authors@R")))
  expect_true(inherits(au, "person"))
  expect_match(format(au), "Garrido Rodr", fixed = TRUE)
  expect_identical(unname(au$comment[["ORCID"]]), "0000-0001-5180-0006")
  expect_identical(field("License"), "GPL (>= 3)")
  lic <- readLines(file.path(vs_root(), "LICENSE"), n = 3, warn = FALSE)
  expect_true(any(grepl("GNU GENERAL PUBLIC LICENSE", lic)) && any(grepl("Version 3", lic)))
  imp <- d$parse_dependencies(field("Imports"))
  # Imports: exactly the packages of deps.R, with its minimum versions
  expect_setequal(imp$package, d$REQUIRED_PACKAGES)
  mv <- d$MIN_VERSIONS
  expect_identical(unname(imp$version[match(names(mv), imp$package)]), unname(mv))
  expect_true(all(!nzchar(imp$version[!imp$package %in% names(mv)])))
  dep <- d$parse_dependencies(field("Depends"))
  expect_identical(dep$version[dep$package == "R"], "4.2.0")
  # nlme (curves) is used and ships with R: suggested, never missing
  expect_true("nlme" %in% d$parse_dependencies(field("Suggests"))$package)
})

test_that("versiones_paquetes.tsv lists R and every package with the minimums of deps.R", {
  d <- vs_deps()
  f <- file.path(vs_root(), "R", "versiones_paquetes.tsv")
  expect_true(file.exists(f))
  v <- utils::read.delim(f, colClasses = "character", na.strings = character(0),
                         encoding = "UTF-8")
  expect_identical(names(v), c("paquete", "version_instalada", "version_minima", "tipo"))
  expect_true(all(c("R", d$REQUIRED_PACKAGES, "nlme") %in% v$paquete))
  mv <- d$MIN_VERSIONS
  expect_identical(v$version_minima[match(names(mv), v$paquete)], unname(mv))
  expect_identical(v$version_minima[v$paquete == "R"], "4.2.0")
  with_min <- nzchar(v$version_minima) & nzchar(v$version_instalada)
  expect_true(all(mapply(function(a, b) package_version(a) >= package_version(b),
                         v$version_instalada[with_min], v$version_minima[with_min])))
  # the tool writes the same table it reads
  tool <- new.env()
  tool$NUMORA_APP_DIR <- vs_root()
  tool_file <- file.path(dirname(vs_root()), "Developer", "Numora", "herramientas", "versiones.R")
  expect_true(file.exists(tool_file))
  sys.source(tool_file, envir = tool, keep.source = FALSE)
  t <- tool$tabla_versiones(d)
  expect_identical(t$paquete, v$paquete)
  expect_identical(t$version_minima, v$version_minima)
  expect_identical(t$tipo, v$tipo)
  out <- tempfile(fileext = ".tsv")
  tool$escribir_versiones(t, out)
  back <- utils::read.delim(out, colClasses = "character", na.strings = character(0),
                            encoding = "UTF-8")
  expect_identical(lapply(back, unname), lapply(t, unname))
})

test_that("the citation file: ORCID, the version and an abstract of what Numora does now", {
  cff <- readLines(file.path(vs_root(), "R", "CITATION.cff"), encoding = "UTF-8")
  expect_true(any(grepl("orcid: \"https://orcid.org/0000-0001-5180-0006\"", cff, fixed = TRUE)))
  expect_true(any(grepl(paste0("version: \"", APP_VERSION, "\""), cff, fixed = TRUE)))
  txt <- paste(cff, collapse = " ")
  for (w in c("repeated", "curves", "R script", "reopen")) expect_match(txt, w, fixed = TRUE)
  # local only: no link to GitHub in the files of the application
  for (f in c("CITATION.cff", "DESCRIPTION")) {
    expect_no_match(paste(readLines(file.path(vs_root(), "R", f), encoding = "UTF-8"), collapse = " "),
                    "github", fixed = TRUE)
  }
})

test_that("installed R and packages meet the minimums (this computer)", {
  d <- vs_deps()
  expect_true(d$r_version_ok())
  for (p in d$REQUIRED_PACKAGES) {
    have <- d$installed_version(p)
    need <- if (p %in% names(d$MIN_VERSIONS)) d$MIN_VERSIONS[[p]] else ""
    expect_true(!is.na(have) && !d$version_below(have, need), info = p)
  }
})
## --- rmarkdown no hace falta ---------------------------------------------------------

test_that("rmarkdown is not required, and starting and reporting do not load it (nor knitr)", {
  d <- new.env()
  source(file.path(numora_root(), "R", "deps.R"), local = d, encoding = "UTF-8")
  expect_false("rmarkdown" %in% d$REQUIRED_PACKAGES)
  desc <- read.dcf(file.path(numora_root(), "R", "DESCRIPTION"))
  expect_false("rmarkdown" %in% d$parse_dependencies(desc[1, "Imports"])$package)
  tsv <- utils::read.delim(file.path(numora_root(), "R", "versiones_paquetes.tsv"),
                           colClasses = "character", encoding = "UTF-8")
  expect_false(any(c("rmarkdown", "knitr") %in% tsv$paquete))
  for (f in c("README.md", file.path("manuales", "README.en.md"))) {
    txt <- readLines(file.path(numora_root(), f), encoding = "UTF-8", warn = FALSE)
    expect_false(any(grepl("rmarkdown", txt, fixed = TRUE)), info = f)
  }
  # in a fresh R: the start-up check of app.R, an analysis and its report
  script <- tempfile(fileext = ".R")
  out <- tempfile(fileext = ".html")
  writeLines(c(
    paste0("root <- ", deparse(numora_root())),
    "suppressMessages({",
    "  source(file.path(root, 'R', 'deps.R'), encoding = 'UTF-8')",
    "  check_dependencies()",
    "  load_app_sources(file.path(root, 'R'))",
    "})",
    "set.seed(1)",
    "d <- data.frame(g = rep(c('A', 'B', 'C'), each = 5), y = rnorm(15))",
    "st <- run_analysis(d, list(responses = 'y', group = 'g', factor2 = NULL, id_col = NULL,",
    "                           order_col = NULL, unit_class = NULL), analysis_options())",
    paste0("render_report(st, ", deparse(out), ", 'es', meta = list(title = 't'))"),
    "cat('LOADED', c('rmarkdown', 'knitr') %in% loadedNamespaces(), '\\n')"), script)
  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  res <- suppressWarnings(system2(rscript, c("--vanilla", shQuote(script)), stdout = TRUE,
                                  stderr = TRUE))
  expect_true(file.exists(out))
  expect_true(any(res == "LOADED FALSE FALSE "), info = paste(res, collapse = "\n"))
})

## --- R/ se lee una vez y el ejecutor cuenta las pruebas saltadas (NB-10, NB-12) ------

test_that("the app starts reading R/ once, without saying it looks like a package (NB-10)", {
  root <- normalizePath(numora_root(), winslash = "/")
  # Shiny starts the application object of R/app.R, not a folder, so it reads
  # no R/ on its own and nothing has to stop it any more.
  expect_false(file.exists(file.path(root, "R", "_disable_autoload.R")))
  # R/run.R as RStudio's "Source" runs it, from another folder: no browser (the
  # address goes to the console) and a free port; the application stops itself
  # once it is running.
  setup <- tempfile("nb10_", fileext = ".R")
  writeLines(c(
    sprintf("root <- %s", deparse(root)),
    "n_src <- 0L",
    "trace('source', quote(n_src <<- n_src + 1L), print = FALSE, where = baseenv())",
    "options(browser = function(url) cat('BROWSER', url, fill = TRUE),",
    "        shiny.port = httpuv::randomPort(), shiny.host = '127.0.0.1')",
    "check <- function() {",
    "  if (!shiny::isRunning()) return(invisible(later::later(check, 0.5)))",
    "  same <- function(a, b) identical(normalizePath(a, winslash = '/'), normalizePath(b, winslash = '/'))",
    "  cat('WD', same(getwd(), root), fill = TRUE)",
    "  cat('APP', inherits(get('app', globalenv()), 'shiny.appobj'), fill = TRUE)",
    "  www <- shiny::resourcePaths()",
    "  cat('WWW', 'www' %in% names(www) && same(www[['www']], file.path(root, 'www')), fill = TRUE)",
    "  cat('SOURCES', n_src, fill = TRUE)",
    "  cat('FILES', length(list.files('R', pattern = '[.][Rr]$')), fill = TRUE)",
    "  cat('SERVER', exists('mod_data_server', envir = globalenv(), inherits = FALSE), fill = TRUE)",
    "  shiny::stopApp()",
    "}",
    "later::later(check, 1)",
    "warns <- character(0)",
    "go <- function() {",
    "  setwd(tempdir())",
    "  withCallingHandlers(source(file.path(root, 'R', 'run.R'), encoding = 'UTF-8'),",
    "    warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart('muffleWarning') })",
    "  untrace('source', where = baseenv())",
    "  for (w in warns) cat('WARNING', w, fill = TRUE)",
    "}"), setup)
  expr <- sprintf("source('%s'); go()", normalizePath(setup, winslash = "/"))
  out <- system2(rscript_path(), c("-e", shQuote(expr)), stdout = TRUE, stderr = TRUE)
  unlink(setup)
  num <- function(tag) as.numeric(sub(paste0("^", tag, " ([0-9]+).*$"), "\\1",
                                       grep(paste0("^", tag, " "), out, value = TRUE)))
  info <- paste(out, collapse = "\n")
  expect_identical(attr(out, "status"), NULL, info = info)       # exit status 0
  expect_true(any(out == "WD TRUE"), info = info)      # the Numora folder, the one above R/
  expect_true(any(out == "APP TRUE"), info = info)
  expect_true(any(out == "WWW TRUE"), info = info)     # www/ served under www/
  expect_true(any(out == "SERVER TRUE"), info = info)
  expect_true(any(grepl("^BROWSER http://127[.]0[.]0[.]1:[0-9]+", out)), info = info)
  # every file once (deps.R twice: run.R checks the packages with it before
  # app.R loads it): run.R, deps.R, app.R, deps.R and the other 109 of 112
  # files; twice would be some 220
  expect_true(num("SOURCES") <= num("FILES") + 1, info = info)
  # Shiny's own words, in English whatever the language of R
  expect_false(any(grepl("appears to contain an R package|R/ subdirectory", out)))
  expect_false(any(grepl("^WARNING", out)), info = info)
})

test_that("the Numora folder keeps at its root only what a user needs", {
  root <- normalizePath(numora_root(), winslash = "/")
  for (f in c("Abrir Numora.bat", "README.md", "LICENSE", "desktop.ini", "www", "ejemplos"))
    expect_true(file.exists(file.path(root, f)), info = f)
  # the whole application in R/: the code, how to start it and what describes it
  for (f in c("app.R", "run.R", "deps.R", "DESCRIPTION", "CITATION.cff", "versiones_paquetes.tsv"))
    expect_true(file.exists(file.path(root, "R", f)), info = f)
  # the guide and the documents to read, in manuales/
  for (f in c("Guia rapida Numora.html", "README.en.md", "CHANGELOG.md"))
    expect_true(file.exists(file.path(root, "manuales", f)), info = f)
  for (f in c("app.R", "run.R", "DESCRIPTION", "CITATION.cff", "versiones_paquetes.tsv",
              "Guia rapida Numora.html", "README.en.md", "CHANGELOG.md"))
    expect_false(file.exists(file.path(root, f)), info = f)
  # the launcher starts R/run.R, which starts from the folder above it
  bat <- readLines(file.path(root, "Abrir Numora.bat"), warn = FALSE)
  expect_true(any(grepl('"%~dp0R\\run.R"', bat, fixed = TRUE)))
  run <- new.env()
  for (e in parse(file.path(root, "R", "run.R"), encoding = "UTF-8")) {
    if (is.call(e) && identical(e[[1]], as.name("<-")) &&
        identical(e[[2]], as.name("numora_dir"))) eval(e, run)
  }
  expect_identical(normalizePath(run$numora_dir(file.path(root, "R")), winslash = "/"), root)
  expect_identical(normalizePath(run$numora_dir(root), winslash = "/"), root)   # already there
  # the links between the two README
  readme <- paste(readLines(file.path(root, "README.md"), encoding = "UTF-8"), collapse = " ")
  for (l in c("manuales/README.en.md", "manuales/CHANGELOG.md")) expect_match(readme, l, fixed = TRUE)
  en <- paste(readLines(file.path(root, "manuales", "README.en.md"), encoding = "UTF-8"), collapse = " ")
  for (l in c("../README.md", "../www/logo.svg", "../LICENSE")) expect_match(en, l, fixed = TRUE)
})

test_that("the minimal runner counts a skipped test and says why (NB-12)", {
  dir <- tempfile("skiptest_")
  dir.create(dir)
  writeLines(c('test_that("one runs", expect_true(TRUE))',
               'test_that("one is skipped", {',
               '  skip_if_not_installed("numoraNoSuchPackage")',
               '  expect_true(TRUE)',
               '})'), file.path(dir, "test-x.R"))
  driver <- file.path(dir, "driver.R")
  writeLines(c(sprintf("source(%s)", deparse(file.path(tests_dir(), "minimal_testthat.R"))),
               sprintf("run_minimal(%s)", deparse(dir))), driver)
  out <- system2(rscript_path(), shQuote(driver), stdout = TRUE, stderr = TRUE)
  expect_match(out, "1 passed, 0 failed, 1 skipped$", all = FALSE)
  expect_match(out, "Total: 1 passed, 0 failed, 1 skipped", fixed = TRUE, all = FALSE)
  # the lines run_tests.R reads, the package named
  expect_match(out, "^  SKIP .* numoraNoSuchPackage not installed$", all = FALSE)
  unlink(dir, recursive = TRUE)
})


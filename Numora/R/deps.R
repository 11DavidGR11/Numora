## ---------------------------------------------------------------------------
## deps.R -- dependency check. (UTF-8)
##
## The application NEVER installs anything by itself. Auto-installing reaches
## out to a package repository the moment the app starts, which is exactly the
## kind of silent network access this application is built to avoid. Missing or
## outdated packages are reported, with the one line the user can run to
## install them. When started with R/run.R (or "Abrir Numora.bat"), Numora also
## offers to download them from CRAN, and does so only if the user says yes.
##
## This file is read before knowing whether R is recent enough, so it avoids R
## 4.1 syntax (|>, \(x)): that way it can say plainly that R is too old instead
## of failing with a syntax error.
##
## BioTracker carries a copy (BioTracker/R/deps.R): when changing a shared
## function, change both; BioTracker's test_deps checks they match (FA-10).
## ---------------------------------------------------------------------------

REQUIRED_PACKAGES <- c(
  "shiny",        # the application framework
  "bslib",        # layout and theming, served locally (no CDN)
  "DT",           # interactive tables
  "ggplot2",      # figures
  "car",          # Levene's test and the classical factorial F (types II and III)
  "multcompView", # compact letter display
  "readxl",       # local reading of Excel workbooks
  "openxlsx",     # local writing of Excel workbooks
  # (no rmarkdown since Numora 1.2.1: the report is the self-contained HTML of
  # report_html.R; rmarkdown and knitr only come in as dependencies of DT)
  "jsonlite",     # the translation dictionary and the analysis record
  "htmltools",    # HTML helpers
  "survival"      # Tanda 3 (N20): censored values; a recommended package that comes with R
)

#' Minimum versions, only where the code needs them. The dependencies of these
#' packages, with their own minimum versions, are checked from their
#' DESCRIPTION files (dependency_problems()).
MIN_VERSIONS <- c(
  shiny    = "1.7.0",   # Bootstrap 5: bslib::bs_theme(version = 5)
  bslib    = "0.6.0",   # input_dark_mode(); sidebar(), layout_columns() since 0.5.0
  ggplot2  = "3.4.0",   # linewidth; geom_errorbar(orientation) since 3.3.0
  DT       = "0.4",     # DTOutput() and renderDT()
  openxlsx = "4.2.3"    # accents and other non-ASCII text in sheets and cells
)

#' Messages of the check, in English and Spanish (the app's dictionary is not
#' loaded yet at this point).
DEPS_TEXT <- list(
  r_old = paste0(
    "Numora needs R %1$s or later, and this computer has R %2$s.\n",
    "Install the latest R from https://cran.r-project.org and open Numora again.\n",
    "Packages are installed separately for each R version: with the new R, Numora\n",
    "will offer to install them.\n\n",
    "Numora necesita R %1$s o posterior y este ordenador tiene R %2$s.\n",
    "Instala la última versión de R desde https://cran.r-project.org y vuelve a abrir Numora.\n",
    "Los paquetes se instalan aparte para cada versión de R: con el R nuevo, Numora\n",
    "te ofrecerá instalarlos."),
  header   = "Numora needs these R packages / Numora necesita estos paquetes de R:",
  missing  = "  %s: not installed / no está instalado",
  old      = "  %1$s: version %2$s installed, %3$s or later needed / tienes la %2$s y hace falta la %3$s o posterior",
  old_any  = "  %1$s: version %2$s cannot be used / la versión %2$s no se puede usar",
  by       = " (used by / lo usa %s)",
  broken   = "  %s: installed but cannot be loaded / instalado pero no se puede cargar",
  ask      = paste0(
    "Download and install them now from CRAN? It needs internet and may take a few minutes.\n",
    "¿Descargarlos ahora de CRAN e instalarlos? Necesita internet y puede tardar unos minutos."),
  prompt   = "\nType Y (yes) or N (no) and press Enter / Escribe S (sí) o N (no) y pulsa Intro: ",
  yes      = "^\\s*[sSyY]",
  manual   = paste0(
    "To install them yourself: open R or RStudio, paste this line into the console and\n",
    "press Enter (it needs internet once), then open Numora again:\n",
    "Para instalarlos tú: abre R o RStudio, pega esta línea en la consola y pulsa Intro\n",
    "(necesita internet una sola vez) y vuelve a abrir Numora:\n  %s"),
  no_lib   = "No R package folder can be written to / No hay ninguna carpeta de paquetes de R en la que se pueda escribir (%s).",
  no_net   = paste0(
    "Could not connect to CRAN (%1$s). Check the internet connection and try again.\n",
    "No se ha podido conectar con CRAN (%1$s). Comprueba la conexión a internet y vuelve a probar."),
  unavailable = paste0(
    "These packages are not on CRAN for R %1$s: %2$s. Install a newer R from https://cran.r-project.org.\n",
    "Estos paquetes no están en CRAN para R %1$s: %2$s. Instala una versión más reciente de R."),
  loaded   = paste0(
    "These packages are loaded in this R session and cannot be updated: %1$s.\n",
    "Restart R (in RStudio: Session > Restart R) and press Source again, or close\n",
    "RStudio and open Numora with \"Abrir Numora.bat\".\n",
    "Estos paquetes están cargados en esta sesión de R y no se pueden actualizar: %1$s.\n",
    "Reinicia R (en RStudio: Session > Restart R) y vuelve a pulsar Source, o cierra\n",
    "RStudio y abre Numora con «Abrir Numora.bat»."),
  installing = "Installing %1$d packages in %2$s / Instalando %1$d paquetes en %2$s:\n  %3$s\n",
  still    = "Something is still missing after installing / Después de instalar sigue faltando algo:",
  done     = "Packages installed. Opening Numora... / Paquetes instalados. Abriendo Numora...",
  stop_header = "Missing or outdated R packages / Faltan paquetes de R o son demasiado antiguos:",
  stop_how = paste0(
    "To install them, open Numora with \"Abrir Numora.bat\" (or R/run.R) and answer Y, or paste\n",
    "this line into the R console (it needs internet once) / Para instalarlos, abre Numora con\n",
    "«Abrir Numora.bat» (o con R/run.R) y responde S, o pega esta línea en la consola de R:\n  %s")
)

#' Packages that ship with R: never installed or updated from CRAN.
BASE_PACKAGES <- c("R", "base", "compiler", "datasets", "graphics", "grDevices",
                   "grid", "methods", "parallel", "splines", "stats", "stats4",
                   "tcltk", "tools", "utils")

#' R 4.2 on every system (Numora 1.2.1, NC-13), as DESCRIPTION says. R 4.1
#' brought the |> and \(x) syntax, and on Windows R did not work in UTF-8
#' until 4.2 (text such as the subscripts in CO₂ or CH₄ was lost); up to 1.2.0
#' macOS and Linux accepted R 4.1, while DESCRIPTION asked for 4.2 everywhere.
min_r_version <- function() "4.2.0"
r_version_ok <- function() getRversion() >= min_r_version()
r_too_old_text <- function() sprintf(DEPS_TEXT$r_old, min_r_version(), as.character(getRversion()))

#' Installed version of a package (the first in .libPaths(), the one that
#' would be loaded), read from its DESCRIPTION without loading it; NA if absent.
installed_version <- function(pkg, lib.loc = NULL) {
  v <- suppressWarnings(utils::packageDescription(pkg, lib.loc = lib.loc, fields = "Version"))
  if (length(v) != 1L || is.na(v)) NA_character_ else as.character(v)
}

#' Depends/Imports/LinkingTo field -> data.frame(package, minimum version or "").
parse_dependencies <- function(x) {
  x <- x[!is.na(x) & nzchar(x)]
  parts <- trimws(unlist(strsplit(paste(x, collapse = ","), ",", fixed = TRUE)))
  parts <- parts[nzchar(parts)]
  pkg <- sub("^([A-Za-z0-9.]+).*$", "\\1", parts)
  ver <- ifelse(grepl(">", parts, fixed = TRUE),
                sub("^[^>]*>=?\\s*([0-9][0-9.-]*).*$", "\\1", parts), "")
  data.frame(package = pkg, version = ver, stringsAsFactors = FALSE)
}

version_below <- function(have, need) nzchar(need) && package_version(have) < package_version(need)

#' Packages that are missing or below the version needed, including the
#' dependencies of the dependencies. Everything is read from DESCRIPTION files
#' without loading anything, so they can still be updated in the same session.
dependency_problems <- function(pkgs = REQUIRED_PACKAGES, min = MIN_VERSIONS, lib.loc = NULL) {
  queue <- data.frame(package = pkgs,
                      version = ifelse(pkgs %in% names(min), unname(min[pkgs]), ""),
                      by = "", stringsAsFactors = FALSE)
  expanded <- character(0)
  found <- list()
  while (nrow(queue)) {
    p <- queue$package[1]; need <- queue$version[1]; by <- queue$by[1]
    queue <- queue[-1, , drop = FALSE]
    if (p %in% BASE_PACKAGES) next
    have <- installed_version(p, lib.loc)
    if (is.na(have) || version_below(have, need)) {
      found[[length(found) + 1L]] <- data.frame(package = p, installed = have, required = need,
                                                by = by, stringsAsFactors = FALSE)
      next
    }
    if (p %in% expanded) next
    expanded <- c(expanded, p)
    d <- suppressWarnings(utils::packageDescription(p, lib.loc = lib.loc,
                                                    fields = c("Depends", "Imports", "LinkingTo")))
    deps <- parse_dependencies(unlist(d))
    if (nrow(deps)) queue <- rbind(queue, data.frame(deps, by = p, stringsAsFactors = FALSE))
  }
  out <- data.frame(package = character(0), installed = character(0), required = character(0),
                    by = character(0), stringsAsFactors = FALSE)
  if (!length(found)) return(out)
  found <- do.call(rbind, found)
  # A package can come up several times: keep the highest version asked for, and who asks.
  for (p in unique(found$package)) {
    f <- found[found$package == p, , drop = FALSE]
    req <- f$required[nzchar(f$required)]
    by <- unique(f$by[nzchar(f$by)])
    out[nrow(out) + 1L, ] <- list(p, f$installed[1],
                                  if (length(req)) as.character(max(package_version(req))) else "",
                                  paste(by, collapse = ", "))
  }
  out
}

describe_problems <- function(problems) {
  if (!nrow(problems)) return(character(0))
  line <- ifelse(is.na(problems$installed), sprintf(DEPS_TEXT$missing, problems$package),
                 ifelse(nzchar(problems$required),
                        sprintf(DEPS_TEXT$old, problems$package, problems$installed, problems$required),
                        sprintf(DEPS_TEXT$old_any, problems$package, problems$installed)))
  paste0(line, ifelse(nzchar(problems$by), sprintf(DEPS_TEXT$by, problems$by), ""))
}

install_line <- function(pkgs) sprintf("install.packages(c(%s))", paste0('"', pkgs, '"', collapse = ", "))

#' Yes/no question in the console: readline() in RStudio; with Rscript (the
#' launcher or a terminal), one line read from standard input.
ask_yes_no <- function(question) {
  prompt <- paste0(question, DEPS_TEXT$prompt)
  if (interactive()) {
    answer <- readline(prompt)
  } else {
    cat(prompt)
    utils::flush.console()
    con <- file("stdin")
    on.exit(close(con))
    answer <- tryCatch(readLines(con, n = 1L, warn = FALSE), error = function(e) character(0))
  }
  length(answer) == 1L && grepl(DEPS_TEXT$yes, answer)
}

can_write_dir <- function(dir) {
  if (!dir.exists(dir)) return(FALSE)
  # file.access() does not see Windows permissions (Program Files): try to
  # create a folder instead, as install.packages() does.
  probe <- file.path(dir, paste0("_prueba_escritura_", Sys.getpid()))
  ok <- suppressWarnings(dir.create(probe, showWarnings = FALSE))
  if (isTRUE(ok)) unlink(probe, recursive = TRUE)
  isTRUE(ok)
}

#' Where to install: the first entry of .libPaths() (the one that wins when
#' loading) or, if it cannot be written to, the personal library (R_LIBS_USER),
#' which R does not create until it is needed.
writable_library <- function() {
  lib <- .libPaths()[1]
  if (can_write_dir(lib)) return(lib)
  user <- strsplit(Sys.getenv("R_LIBS_USER"), .Platform$path.sep, fixed = TRUE)[[1]]
  user <- if (length(user)) path.expand(user[1]) else ""
  if (!nzchar(user)) return(NA_character_)
  if (!dir.exists(user)) dir.create(user, recursive = TRUE, showWarnings = FALSE)
  if (!can_write_dir(user)) return(NA_character_)
  .libPaths(c(user, .libPaths()))
  .libPaths()[1]
}

#' The CRAN mirror the user chose, or the cloud mirror when there is none.
cran_repos <- function() {
  repos <- getOption("repos")
  if (is.null(repos)) repos <- character(0)
  cran <- if ("CRAN" %in% names(repos)) repos[["CRAN"]] else ""
  if (!nzchar(cran) || identical(cran, "@CRAN@")) repos["CRAN"] <- "https://cloud.r-project.org"
  repos
}

#' What to install from the repository (db = available.packages()): the
#' packages with problems plus the dependencies their new versions need that
#' are missing or too old. install.packages() alone only adds the missing ones.
install_plan <- function(problems, db, lib.loc = NULL) {
  fields <- intersect(c("Depends", "Imports", "LinkingTo"), colnames(db))
  plan <- character(0)
  queue <- problems$package
  while (length(queue)) {
    p <- queue[1]; queue <- queue[-1]
    if (p %in% plan) next
    plan <- c(plan, p)
    if (!p %in% rownames(db)) next
    deps <- parse_dependencies(db[match(p, rownames(db)), fields])
    for (i in seq_len(nrow(deps))) {
      q <- deps$package[i]
      if (q %in% BASE_PACKAGES || q %in% plan || q %in% queue) next
      have <- installed_version(q, lib.loc)
      if (is.na(have) || version_below(have, deps$version[i])) queue <- c(queue, q)
    }
  }
  plan
}

#' Download and install from CRAN what is missing. Only called after a "yes".
install_dependencies <- function(problems) {
  say <- function(...) { cat(..., "\n", sep = ""); utils::flush.console() }
  lib <- writable_library()
  if (is.na(lib)) { say(sprintf(DEPS_TEXT$no_lib, paste(.libPaths(), collapse = "; "))); return(FALSE) }
  repos <- cran_repos()
  op <- options(timeout = max(300, getOption("timeout", 60)),
                install.packages.compile.from.source = "never")
  on.exit(options(op), add = TRUE)
  db <- tryCatch(suppressWarnings(utils::available.packages(repos = repos)), error = function(e) NULL)
  if (is.null(db) || !nrow(db)) { say(sprintf(DEPS_TEXT$no_net, repos[["CRAN"]])); return(FALSE) }
  plan <- install_plan(problems, db)
  gone <- setdiff(plan, rownames(db))
  if (length(gone)) {
    say(sprintf(DEPS_TEXT$unavailable, as.character(getRversion()), paste(gone, collapse = ", ")))
    return(FALSE)
  }
  busy <- intersect(plan, loadedNamespaces())
  if (length(busy)) { say(sprintf(DEPS_TEXT$loaded, paste(busy, collapse = ", "))); return(FALSE) }
  say(sprintf(DEPS_TEXT$installing, length(plan), lib, paste(plan, collapse = ", ")))
  # Si un paquete no se instala, install.packages() solo avisa: lo que siga
  # faltando lo dice la comprobación de después. Un error corta la instalación.
  tryCatch({
    utils::install.packages(plan, lib = lib, repos = repos, dependencies = NA)
    TRUE
  }, error = function(e) { say(conditionMessage(e)); FALSE })
}

#' For R/run.R: check R and the packages and, when something is missing, offer
#' to install it. TRUE when the application can start.
ensure_dependencies <- function(ask = TRUE) {
  say <- function(...) { cat(..., "\n", sep = ""); utils::flush.console() }
  if (!r_version_ok()) { say("\n", r_too_old_text()); return(FALSE) }
  problems <- dependency_problems()
  if (!nrow(problems)) return(TRUE)
  say("\n", DEPS_TEXT$header, "\n", paste(describe_problems(problems), collapse = "\n"), "\n")
  manual <- sprintf(DEPS_TEXT$manual, install_line(problems$package))
  if (!ask || !ask_yes_no(DEPS_TEXT$ask)) { say("\n", manual); return(FALSE) }
  if (!install_dependencies(problems)) { say("\n", manual); return(FALSE) }
  problems <- dependency_problems()
  if (nrow(problems)) {
    say("\n", DEPS_TEXT$still, "\n", paste(describe_problems(problems), collapse = "\n"), "\n\n",
        sprintf(DEPS_TEXT$manual, install_line(problems$package)))
    return(FALSE)
  }
  say("\n", DEPS_TEXT$done, "\n")
  TRUE
}

#' Which required packages are missing (or cannot be loaded)?
missing_packages <- function(pkgs = REQUIRED_PACKAGES) {
  pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
}

#' For R/app.R (also when it is read without R/run.R): stop with a message
#' that says what is missing and how to install it.
check_dependencies <- function(pkgs = REQUIRED_PACKAGES) {
  if (!r_version_ok()) stop(r_too_old_text(), call. = FALSE)
  problems <- dependency_problems(pkgs)
  broken <- setdiff(missing_packages(setdiff(pkgs, problems$package)), problems$package)
  if (!nrow(problems) && !length(broken)) return(invisible(TRUE))
  stop(
    DEPS_TEXT$stop_header, "\n",
    paste(c(describe_problems(problems), sprintf(DEPS_TEXT$broken, broken)), collapse = "\n"), "\n",
    sprintf(DEPS_TEXT$stop_how, install_line(c(problems$package, broken))),
    call. = FALSE
  )
}

#' Load every file of the statistical and interface layers, in a safe order.
#'
#' This is the only load. Shiny does not read R/ on its own: R/run.R starts the
#' application object that R/app.R returns, not a folder (NB-10 of the audit of
#' 16-10-2026). This file and the two that start the application, app.R (which
#' calls this function) and run.R, are not read here.
#'
#' @param dir directory holding the R/ sources.
load_app_sources <- function(dir = "R") {
  files <- list.files(dir, pattern = "[.][Rr]$", full.names = TRUE)
  files <- files[!basename(files) %in% c("deps.R", "app.R", "run.R")]
  # Strict byte order, whatever the system language: i18n.R must come before
  # i18n_bt_excel.R and the other dictionaries, which extend I18N. A
  # locale-aware sort (ICU on macOS and Linux) ignores punctuation and would
  # load i18n_bt_excel.R first.
  files <- sort(files, method = "radix")
  for (f in files) source(f, encoding = "UTF-8", local = FALSE)
  invisible(basename(files))
}

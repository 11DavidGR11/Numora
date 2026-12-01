## ---------------------------------------------------------------------------
## helper-numora.R -- loads the application's engine once for every test file.
##
## The tests exercise the very functions the interface runs (run_analysis() and
## everything under it), never a copy of them. Nothing here touches the network
## or installs anything.
## ---------------------------------------------------------------------------

#' The Numora folder: the one that holds R/app.R (with run.R, deps.R and the
#' rest of the application), www/ and ejemplos/.
numora_root <- function() {
  d <- normalizePath(getwd(), winslash = "/")
  for (i in 1:6) {
    if (file.exists(file.path(d, "R", "app.R"))) {
      return(d)
    }
    # The tests live in Developer/Numora/tests; the application is the sibling
    # folder Numora/ of Developer/ (My-Experiments/Numora).
    app <- file.path(d, "Numora")
    if (file.exists(file.path(app, "R", "app.R"))) {
      return(normalizePath(app, winslash = "/"))
    }
    d <- dirname(d)
  }
  stop("Cannot find the Numora root (the folder holding R/app.R).")
}

if (!exists("run_analysis", mode = "function")) {
  root <- numora_root()
  source(file.path(root, "R", "deps.R"), encoding = "UTF-8")
  load_app_sources(file.path(root, "R"))
}

#' Two or more groups with known parameters, drawn with a fixed seed.
sim_groups <- function(n = c(12, 15), mean = c(0, 1), sd = c(1, 1),
                       seed = 1, rdist = stats::rnorm) {
  set.seed(seed)
  mean <- rep_len(mean, length(n)); sd <- rep_len(sd, length(n))
  lv <- letters[seq_along(n)]
  y <- unlist(lapply(seq_along(n), function(i) {
    if (identical(rdist, stats::rnorm)) {
      stats::rnorm(n[i], mean[i], sd[i])
    } else {
      mean[i] + sd[i] * rdist(n[i])
    }
  }))
  data.frame(g = factor(rep(lv, n), levels = lv), y = y)
}

#' Every classification of repeated rows of one identifier (stats_design.R).
UNIT_CLASSES <- c("technical", "repeated", "biological", "independent",
                  "rows_independent", "single_unit", "paired", "curves")

#' The variable list run_analysis() expects, for one factor.
one_way_vars <- function(responses = "y", group = "g", id_col = NULL,
                         unit_class = NULL, factor2 = NULL) {
  list(responses = responses, group = group, factor2 = factor2,
       id_col = id_col, order_col = NULL, unit_class = unit_class)
}

## ---------------------------------------------------------------------------
## Ayudas que usaban, cada uno con su copia, varios ficheros de pruebas
## ---------------------------------------------------------------------------

#' Las claves de una lista de avisos (issue() o note()).
keys_in <- function(iss) vapply(iss, `[[`, "", "key")

#' ¿Hay una nota con esta clave?
has_key <- function(notes, key) {
  any(vapply(notes, function(n) identical(n$key, key), logical(1)))
}

#' El estado compartido de R/app.R (rv), con lo que se le pase por encima.
numora_rv <- function(df = NULL, vars = NULL, results = NULL, lang = "es", ...) {
  rv <- list(lang = lang, raw = df, data = df, source_name = NULL, source_hash = NULL,
             manifest = NULL, vars = vars, exclusions = NULL, filter = NULL,
             filter_summary = NULL, results = results, current_plots = NULL,
             run_error = NULL, goto = NULL, clean_pending = NULL, results_stale = NULL)
  extra <- list(...)
  rv[names(extra)] <- extra
  do.call(shiny::reactiveValues, rv)
}

#' Un ejemplo de Numora/ejemplos, leído como CSV en UTF-8.
example_csv <- function(f) {
  utils::read.csv(file.path(examples_dir(numora_root()), f), check.names = FALSE,
                  stringsAsFactors = FALSE, fileEncoding = "UTF-8")
}

#' Unas líneas escritas en un CSV temporal; devuelve su ruta.
csv_of <- function(lines) {
  f <- tempfile(fileext = ".csv")
  writeLines(enc2utf8(lines), f, useBytes = TRUE)
  f
}

#' Un fichero como lo entrega shiny::fileInput().
upload_df <- function(path, name = basename(path)) {
  data.frame(name = name, size = file.size(path), type = "", datapath = path,
             stringsAsFactors = FALSE)
}

#' El HTML de una salida de testServer() (renderUI o texto), o "".
html_of <- function(x) if (is.null(x)) "" else as.character(x$html %||% x)

#' La función server() de R/app.R, sin arrancar la aplicación.
app_server <- function() {
  exprs <- parse(file.path(numora_root(), "R", "app.R"), encoding = "UTF-8")
  env <- new.env(parent = globalenv())
  for (e in exprs) {
    if (is.call(e) && identical(e[[1]], as.name("<-")) &&
        identical(e[[2]], as.name("server"))) eval(e, env)
  }
  env$server
}

#' Rscript de este R, para lanzar otro proceso.
rscript_path <- function() {
  file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
}
#' La carpeta Developer/Numora/tests.
tests_dir <- function() file.path(dirname(numora_root()), "Developer", "Numora", "tests")

#' Las claves del diccionario existen y tienen texto en los dos idiomas: una
#' sola expectativa para toda la lista, que nombra las que fallan. (Que los
#' marcadores {x} coincidan entre idiomas lo comprueba test-i18n.R para todo
#' el diccionario.)
expect_bilingual <- function(keys) {
  keys <- unique(keys)
  ok <- vapply(keys, function(k) {
    e <- I18N[[k]]
    !is.null(e) && all(c("es", "en") %in% names(e)) && all(nzchar(e[c("es", "en")]))
  }, logical(1))
  expect_identical(keys[!ok], character(0),
                   info = paste("sin texto en los dos idiomas:", paste(keys[!ok], collapse = ", ")))
}

#' Tres grupos de 10 (a, b, c) con un segundo factor f2 y tres respuestas: y,
#' z (y más ruido) y w (sin efecto).
three_groups <- function() {
  set.seed(1)
  d <- data.frame(g = rep(c("a", "b", "c"), each = 10), f2 = rep(c("x", "y"), 15))
  d$y <- stats::rnorm(30, rep(c(0, 0.5, 1.5), each = 10))
  d$z <- d$y + stats::rnorm(30, 0.2, 0.3); d$w <- stats::rnorm(30)
  d
}

#' fun() con la función `name` de la aplicación sustituida por `with`, y
#' después la original otra vez.
with_replaced <- function(name, with, fun) {
  env <- environment(get(name))
  orig <- get(name, envir = env)
  assign(name, with, envir = env)
  on.exit(assign(name, orig, envir = env))
  fun()
}

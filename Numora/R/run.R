## ---------------------------------------------------------------------------
## run.R -- start Numora. (UTF-8)
##
## Several ways to use it, and none of them needs you to know where you are:
##
##   * On Windows: double-click "Abrir Numora.bat", in the Numora folder (its
##     own window, so Numora and BioTracker can be open at the same time).
##   * In RStudio: open this file (R/run.R) and press "Source" (or "Source as
##     Background Job" to keep the console free).
##   * From a terminal, inside the Numora folder:  Rscript R/run.R
##
## The application then opens in your browser. It runs entirely on this
## computer: nothing is uploaded, and no internet connection is needed.
##
## Before starting, it checks R and the packages. If one is missing or too old,
## it says which and asks whether to download it from CRAN; it only does so if
## the answer is yes (R/deps.R).
## ---------------------------------------------------------------------------

# Where this file lives, whether it was sourced or run from a terminal. The
# application reads its own files with paths relative to the Numora folder
# (R/, www/, ejemplos/), so it has to start from that folder, the one above
# this file, rather than from wherever the R session happened to be.
script_dir <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  from_cli <- sub("^--file=", "", grep("^--file=", args, value = TRUE))
  if (length(from_cli)) return(dirname(normalizePath(from_cli[1])))
  for (i in seq_len(sys.nframe())) {
    sourced <- sys.frame(i)$ofile
    if (!is.null(sourced)) return(dirname(normalizePath(sourced)))
  }
  getwd()
}

# The Numora folder: the parent of R/. When neither the terminal nor "Source"
# says where this file is, the session may already be in the Numora folder.
numora_dir <- function(here = script_dir()) {
  for (d in c(dirname(here), here)) {
    if (file.exists(file.path(d, "R", "app.R"))) return(d)
  }
  dirname(here)
}

setwd(numora_dir())

deps <- new.env()
source(file.path("R", "deps.R"), local = deps, encoding = "UTF-8")
if (!deps$ensure_dependencies()) {
  stop("Numora cannot start yet: see the messages above.", call. = FALSE)
}

# R/app.R builds the application object. It is read in an environment of its
# own, as shiny::runApp() reads an app.R, so that its ui and server stay out of
# the global environment.
app <- source(file.path("R", "app.R"), local = new.env(parent = globalenv()),
              encoding = "UTF-8")$value
# Always the same port (numora_port(), local_requests.R): the browser keeps
# the language and the dark mode by address and port.
shiny::runApp(app, launch.browser = TRUE, port = numora_port())

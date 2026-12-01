## NA-3 (Numora 1.2.1): los pares de las respuestas de una familia, corregidos
## también entre respuestas (AUDITORIA_04-10-2026, decisiones del 05-10-2026).
##
## Tres respuestas principales (familia con Holm), cuatro grupos de cinco
## unidades, datos normales con DE 1. Para cada réplica se comparan cinco
## formas de corregir los pares de las tres respuestas:
##   ahora     analyse_family() de la 1.2.1, lo elegido: con medias, Games-Howell
##             a α/3 en cada respuesta (como la 1.2.0); con medias recortadas y
##             rangos, cada par con su prueba (Yuen, Mann-Whitney) y Holm sobre
##             los 18 pares de las tres respuestas a la vez
##   v1.2.0    la corrección del método dentro de cada respuesta (Games-Howell,
##             o Yuen / Mann-Whitney con Holm) y el p multiplicado por 3
##             (Bonferroni entre las respuestas)
##   holm18    cada par con su prueba (t de Welch para medias, Yuen,
##             Mann-Whitney) y Holm sobre los 18 pares a la vez (la primera
##             propuesta, que con medias se descartó)
##   bonf18    Bonferroni sobre los 18 pares (cada p sin ajustar por 18)
##   v1.1.0    solo la corrección dentro de cada respuesta (sin corregir entre
##             respuestas)
## Los «v1.2.0», «holm18», «bonf18» y «v1.1.0» se calculan aquí con
## posthoc_for(); el «ahora» es lo que devuelve analyse_family().
##
## Escenarios (medias de los grupos A, B, C, D en cada respuesta):
##   H0   las tres respuestas sin efecto: P(algún par significativo)
##   S1   y1 = (0, 0, 0, 2), y2 e y3 sin efecto: potencia del par D − A de y1
##   S2   las tres respuestas (0, 0, 0, 2): potencia del par D − A de y1
##   S3   y1 = (0, 1, 2, 3), y2 e y3 sin efecto: proporción media de los seis
##        pares de y1 que salen significativos (todos son distintos)
## y, en cada escenario con efecto, P(algún par nulo significativo).
##
## Uso, desde la raíz del repositorio:
##   Rscript Developer/Numora/tests/simulation/na3/na3_sim.R [réplicas] [núcleos]
## (por defecto 2000 réplicas y los núcleos que haya menos uno). Cada réplica
## fija su semilla (20261005 + réplica): el resultado no depende del número de
## núcleos. Salida: na3_sim_out.txt (en esta carpeta).

suppressMessages(library(parallel))
a <- commandArgs(trailingOnly = TRUE)
REPS  <- if (length(a) >= 1) as.integer(a[1]) else 2000L
CORES <- if (length(a) >= 2) as.integer(a[2]) else max(1L, detectCores() - 1L)

args <- commandArgs(trailingOnly = FALSE)
script <- sub("^--file=", "", args[grepl("^--file=", args)])
here <- if (length(script)) dirname(normalizePath(script)) else getwd()
root <- normalizePath(file.path(here, "..", "..", "..", "..", "..", "Numora"),
                      winslash = "/")

K <- 4L; N <- 5L; ALPHA <- 0.05
scen <- list(
  list(id = "H0", mu = list(c(0, 0, 0, 0), c(0, 0, 0, 0), c(0, 0, 0, 0)),
       est = c("mean", "trimmed", "rank")),
  list(id = "S1", mu = list(c(0, 0, 0, 2), c(0, 0, 0, 0), c(0, 0, 0, 0)),
       est = c("mean", "trimmed", "rank")),
  list(id = "S2", mu = list(c(0, 0, 0, 2), c(0, 0, 0, 2), c(0, 0, 0, 2)),
       est = c("mean", "trimmed")),
  list(id = "S3", mu = list(c(0, 1, 2, 3), c(0, 0, 0, 0), c(0, 0, 0, 0)),
       est = c("mean", "trimmed"))
)

one_rep <- function(i, s, est) {
  set.seed(20261005 + i)
  lv <- LETTERS[seq_len(K)]
  d <- data.frame(g = rep(lv, each = N), stringsAsFactors = FALSE)
  resp <- paste0("y", 1:3)
  for (j in 1:3) d[[resp[j]]] <- stats::rnorm(K * N) + rep(s$mu[[j]], each = N)
  fam <- suppressWarnings(analyse_family(d, resp, "g", estimand = est, n_perm = 0))
  ph <- fam$posthoc_all
  within <- raw <- NULL
  for (j in 1:3) {
    dd <- data.frame(y = d[[resp[j]]], g = factor(d$g, levels = lv))
    w <- suppressWarnings(posthoc_for(est, dd, 1 - ALPHA, 1234, "all"))
    r <- suppressWarnings(posthoc_for(est, dd, 1 - ALPHA / 18, 1234, "all", adjust = FALSE))
    within <- c(within, w$P_adjusted)
    raw <- c(raw, r$P_adjusted)
  }
  # the true differences of each pair, in the order of ph (y1, y2, y3; combn)
  pr <- utils::combn(K, 2)
  true_diff <- unlist(lapply(s$mu, function(m) m[pr[2, ]] - m[pr[1, ]])) != 0
  p <- list(ahora = ph$P_adjusted, v1.2.0 = pmin(1, 3 * within),
            holm18 = stats::p.adjust(raw, "holm"), bonf18 = pmin(1, 18 * raw),
            v1.1.0 = within)
  # D − A of y1 is the third pair of combn(4, 2)
  vapply(p, function(x) {
    sig <- !is.na(x) & x < ALPHA
    c(any_null = any(sig & !true_diff), da = sig[3],
      y1_true = if (any(true_diff[1:6])) mean(sig[1:6][true_diff[1:6]]) else NA_real_)
  }, numeric(3))
}

cl <- makeCluster(CORES)
clusterExport(cl, c("root", "one_rep", "K", "N", "ALPHA"))
invisible(clusterEvalQ(cl, {
  suppressMessages({
    source(file.path(root, "R", "deps.R"), encoding = "UTF-8")
    load_app_sources(file.path(root, "R"))
  })
  NULL
}))
t0 <- Sys.time()
rows <- list()
for (s in scen) for (est in s$est) {
  x <- parLapplyLB(cl, seq_len(REPS), one_rep, s = s, est = est)
  m <- Reduce(`+`, x) / REPS
  for (meth in colnames(m)) {
    rows[[length(rows) + 1L]] <- data.frame(
      escenario = s$id, estimando = est, metodo = meth,
      algun_par_nulo = round(m["any_null", meth], 3),
      potencia_DA_y1 = if (s$id == "H0") NA else round(m["da", meth], 3),
      pares_y1_detectados = if (s$id == "S3") round(m["y1_true", meth], 3) else NA,
      stringsAsFactors = FALSE)
  }
}
stopCluster(cl)
tab <- do.call(rbind, rows)
out <- file.path(here, "na3_sim_out.txt")
sink(out)
version <- grep("^APP_VERSION <-", readLines(file.path(root, "R", "i18n.R"), encoding = "UTF-8"),
                value = TRUE)
cat("NA-3 (Numora ", sub('^[^"]*"([^"]*)".*$', "\\1", version[1]), "), ", REPS,
    " réplicas por escenario y estimando; ",
    "tres respuestas principales (Holm), k = 4, n = 5, DE 1; ",
    R.version.string, "; ", format(Sys.time(), "%d-%m-%Y %H:%M"), " (",
    round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), " min)\n",
    "Error de Monte Carlo: ", round(sqrt(0.05 * 0.95 / REPS), 4), " para 0,05; ",
    round(sqrt(0.25 / REPS), 4), " como máximo\n\n", sep = "")
print(tab, row.names = FALSE)
sink()
cat(readLines(out, encoding = "UTF-8"), sep = "\n")

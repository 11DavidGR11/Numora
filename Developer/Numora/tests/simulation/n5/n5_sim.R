## N5: con dos grupos y varias respuestas, el IC de la diferencia con el mismo
## ajuste que su p (Numora 2.4.0, pendiente N5).
##
## Antes (hasta N4): la p de cada respuesta se corregía dentro de su familia
## (Holm en las confirmatorias, Benjamini-Hochberg en la exploratoria), pero el
## IC de la diferencia y el de d_av eran los individuales del 95 %. Ahora:
##   Holm / Bonferroni   IC al nivel de Bonferroni 1 - α/m
##   Benjamini-Hochberg  IC ajustado a la FCR (Benjamini y Yekutieli, 2005):
##                       1 - R·α/m, con R respuestas seleccionadas (Bonferroni
##                       si no se selecciona ninguna)
## El «antes» se calcula aquí con la t de Welch y d_av_ci() al 95 %; el «ahora»
## es lo que devuelve analyse_family().
##
## Para cada escenario (tres respuestas, dos grupos, datos normales) se cuentan
## sobre todas las respuestas:
##   sig          p corregida < 0,05
##   sin0_ns      el IC de la diferencia excluye el 0 y la p corregida >= 0,05
##   con0_s       la p corregida < 0,05 y el IC incluye el 0
##   es_sin0_ns   lo mismo que sin0_ns con el IC de d_av
##   frase_ns     la frase de interpretación dice que el IC excluye el 0 y la
##                p corregida >= 0,05, sin aviso (ahora hay aviso: 0)
## y la cobertura del valor verdadero de la diferencia: simultánea (las tres
## respuestas a la vez) en las familias de Holm; en las de Benjamini-Hochberg,
## la proporción media de IC que no cubren entre las respuestas seleccionadas
## (la FCR de Benjamini y Yekutieli, que debe quedar <= 0,05).
##
## Uso, desde la raíz del repositorio:
##   Rscript Developer/Numora/tests/simulation/n5/n5_sim.R
## Salida: n5_sim_out.txt (en esta carpeta).

suppressMessages(library(parallel))
REPS  <- 2400   # 100 por núcleo
CORES <- 24L

scen <- list(
  list(n = 3,  delta = c(1.5, 1, 0),   role = "primary"),
  list(n = 3,  delta = c(0, 0, 0),     role = "primary"),
  list(n = 27, delta = c(0.6, 0.3, 0), role = "primary"),
  list(n = 27, delta = c(0, 0, 0),     role = "primary"),
  list(n = 3,  delta = c(1.5, 1, 0),   role = "exploratory"),
  list(n = 27, delta = c(0.6, 0.3, 0), role = "exploratory")
)

args <- commandArgs(trailingOnly = FALSE)
script <- sub("^--file=", "", args[grepl("^--file=", args)])
here <- if (length(script)) dirname(normalizePath(script)) else getwd()
root <- normalizePath(file.path(here, "..", "..", "..", "..", "..", "Numora"),
                      winslash = "/")

one_rep <- function(i, s) {
  set.seed(50000 + i)
  n <- s$n
  resp <- paste0("y", 1:3)
  d <- data.frame(g = factor(rep(c("A", "B"), each = n)))
  for (j in 1:3) d[[resp[j]]] <- c(rnorm(n), rnorm(n, s$delta[j]))
  roles <- stats::setNames(rep(s$role, 3), resp)
  fam <- analyse_family(d, resp, "g", n_perm = 0, roles = roles)
  g <- fam$global
  out <- NULL
  for (j in 1:3) {
    x1 <- d[[resp[j]]][1:n]; x2 <- d[[resp[j]]][n + 1:n]
    tt <- stats::t.test(x2, x1)
    es <- d_av_ci(x1, x2, 0.95)$ci
    r <- g[j, ]
    txt <- interpretation_text(r, "es", alpha = 0.05)
    out <- rbind(out, data.frame(
      rep = i, resp = j, delta = s$delta[j], padj = r$P_adj,
      b_lo = tt$conf.int[1], b_hi = tt$conf.int[2],
      be_lo = es[1], be_hi = es[2],
      a_lo = r$CI_low, a_hi = r$CI_high, ae_lo = r$ES_low, ae_hi = r$ES_high,
      conf = r$Conf_level,
      warned = grepl("p corregida", txt, fixed = TRUE),
      letters_differ = length(unique(fam$desc$Letter[fam$desc$Parameter == resp[j]])) > 1
    ))
  }
  out
}

excl0 <- function(lo, hi) lo > 0 | hi < 0
summarise <- function(x, s) {
  sig <- x$padj < 0.05
  b_ex <- excl0(x$b_lo, x$b_hi); a_ex <- excl0(x$a_lo, x$a_hi)
  be_ex <- excl0(x$be_lo, x$be_hi); ae_ex <- excl0(x$ae_lo, x$ae_hi)
  cov_b <- x$b_lo <= x$delta & x$b_hi >= x$delta
  cov_a <- x$a_lo <= x$delta & x$a_hi >= x$delta
  sim <- function(cv) mean(tapply(cv, x$rep, all))
  fcr <- function(cv, sel) {
    v <- tapply(!cv & sel, x$rep, sum); r <- tapply(sel, x$rep, sum)
    mean(ifelse(r > 0, v / pmax(r, 1), 0))
  }
  data.frame(
    n = s$n, delta = paste(s$delta, collapse = "/"), familia = s$role,
    respuestas = nrow(x), sig = sum(sig),
    b_sin0 = sum(b_ex), b_sin0_ns = sum(b_ex & !sig), b_con0_s = sum(!b_ex & sig),
    a_sin0 = sum(a_ex), a_sin0_ns = sum(a_ex & !sig), a_con0_s = sum(!a_ex & sig),
    b_es_sin0_ns = sum(be_ex & !sig), a_es_sin0_ns = sum(ae_ex & !sig),
    a_es_con0_s = sum(!ae_ex & sig),
    b_frase_ns = sum(b_ex & !sig),
    a_frase_ns = sum(a_ex & !sig & !x$warned),
    a_frase_con0_s_sin_aviso = sum(!a_ex & sig & !x$warned),
    letras_vs_p = sum(x$letters_differ != sig),
    cob_sim_b = round(sim(cov_b), 3), cob_sim_a = round(sim(cov_a), 3),
    fcr_b = round(fcr(cov_b, b_ex), 3), fcr_a = round(fcr(cov_a, a_ex), 3),
    nivel = paste(sprintf("%.4f", range(x$conf)), collapse = "-")
  )
}

cl <- makeCluster(CORES)
clusterExport(cl, c("root", "one_rep"))
invisible(clusterEvalQ(cl, {
  source(file.path(root, "R", "deps.R"), encoding = "UTF-8")
  load_app_sources(file.path(root, "R"))
  NULL
}))
t0 <- Sys.time()
res <- lapply(scen, function(s) {
  x <- do.call(rbind, parLapply(cl, seq_len(REPS), one_rep, s = s))
  summarise(x, s)
})
stopCluster(cl)
tab <- do.call(rbind, res)
out <- file.path(here, "n5_sim_out.txt")
sink(out)
cat("N5, ", REPS, " réplicas por escenario, ", format(Sys.time()), " (",
    round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), " min)\n\n",
    sep = "")
print(tab, row.names = FALSE)
sink()
cat(readLines(out, encoding = "UTF-8"), sep = "\n")

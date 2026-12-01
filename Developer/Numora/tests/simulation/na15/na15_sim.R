## ---------------------------------------------------------------------------
## na15_sim.R -- NA-15 / NA-16 (auditoría del 04-10-2026): la hipótesis de
## las pruebas de dos factores con celdas desiguales.
##
## Parte A. Dos factores (two_way_anova(), stats_twoway.R) cuando no se puede
##   usar Welch-James (alguna celda con una sola unidad) y se usa la F
##   clásica: tipo II (Numora 1.2) frente a tipo III con contr.sum (ahora).
##   Escenarios: celdas desiguales, sin efectos (H0 completa) y con
##   interacción pero SIN efecto principal de A sobre las medias de celda sin
##   ponderar (la hipótesis de Welch-James y de las medias marginales).
##   También, con tres respuestas principales sin ningún efecto, cuántas
##   veces sale la nota de «interacción significativa» con el p sin ajustar
##   (Numora 1.2) y con el p ajustado (ahora).
##
## Parte B. ATS (ats_anova(), stats_friedman.R): rangos entre las N
##   observaciones (Numora 1.2, ats_anova_ranks()) frente a pseudo-rangos
##   (ahora). Escenarios: H0 completa con celdas desiguales, varianzas
##   distintas (simétricas, la nula no paramétrica se cumple), y un caso en el
##   que los efectos relativos SIN ponderar de A son iguales pero los
##   ponderados por el tamaño de las celdas no (a1: N(0,1) y N(0,1); a2:
##   N(-1,1) y N(1,1), con la celda a2b2 cuatro veces mayor; y lo mismo con
##   N(-3,1) y N(3,1) y a2b2 seis veces mayor, y con celdas iguales); y
##   potencia.
##
## Uso: Rscript Developer/Numora/tests/simulation/na15/na15_sim.R [réplicas] [núcleos]
## Por defecto 3000 réplicas y 6 núcleos. Salida: na15_sim_out.txt.
## ---------------------------------------------------------------------------

suppressMessages(library(parallel))
args <- commandArgs(trailingOnly = TRUE)
REPS <- if (length(args) >= 1) as.integer(args[1]) else 3000L
CORES <- if (length(args) >= 2) as.integer(args[2]) else 6L
here <- "Developer/Numora/tests/simulation/na15"

## --- Parte A ----------------------------------------------------------------
## Celdas en el orden expand.grid(A, B): a1b1, a2b1, a1b2, a2b2 (2 x 2) o
## a1b1, a2b1, a1b2, a2b2, a1b3, a2b3 (2 x 3).
scenA <- list(
  list(id = "2x2 n(1,3,3,3) H0", a = 2, b = 2, n = c(1, 3, 3, 3), mu = c(0, 0, 0, 0)),
  list(id = "2x2 n(1,4,4,2) H0", a = 2, b = 2, n = c(1, 4, 4, 2), mu = c(0, 0, 0, 0)),
  list(id = "2x2 n(1,4,4,2) interacción, A nulo", a = 2, b = 2, n = c(1, 4, 4, 2),
       mu = c(1.5, -1.5, -1.5, 1.5)),
  list(id = "2x2 n(1,5,5,1) B y A×B, A nulo", a = 2, b = 2, n = c(1, 5, 5, 1),
       mu = c(2, 0, 0, 2) - 1),
  list(id = "2x3 n(1,3,3,3,3,1) H0", a = 2, b = 3, n = c(1, 3, 3, 3, 3, 1), mu = rep(0, 6)),
  list(id = "2x3 n(1,3,3,3,3,1) A×B, A nulo", a = 2, b = 3, n = c(1, 3, 3, 3, 3, 1),
       mu = c(1, -1, -1, 1, 0, 0) * 1.5),
  list(id = "2x2 n(1,4,4,2) efecto A 1,5 DE", a = 2, b = 2, n = c(1, 4, 4, 2),
       mu = c(0, 1.5, 0, 1.5))
)

runA <- function(i) {
  s <- scenA[[i]]
  set.seed(20261005 + 101 * i)
  A <- factor(rep(rep(paste0("a", 1:s$a), s$b), s$n))
  B <- factor(rep(rep(paste0("b", 1:s$b), each = s$a), s$n))
  mu <- rep(s$mu, s$n)
  acc <- c(II = 0, III = 0, n = 0)
  for (j in seq_len(REPS)) {
    d <- data.frame(y = mu + stats::rnorm(length(mu)), A = A, B = B)
    tw <- two_way_anova(d, "y", "A", "B")
    t <- tw$table
    if (is.null(t) || t$Test_type[1] != "classical") next
    old <- car::Anova(stats::lm(y ~ A * B, d), type = "II")["A", "Pr(>F)"]
    acc["II"] <- acc["II"] + (old < 0.05)
    acc["III"] <- acc["III"] + (t$P_value[t$Term_key == "main1"] < 0.05)
    acc["n"] <- acc["n"] + 1
  }
  c(acc[1:2] / acc["n"], n = acc[["n"]])
}

## La nota de interacción con tres respuestas sin efecto (celdas de 4).
runNote <- function(seed) {
  set.seed(seed)
  A <- factor(rep(c("a1", "a2", "a3"), each = 8)); B <- factor(rep(c("b1", "b2"), 12))
  acc <- c(unadj = 0, adj = 0)
  for (j in seq_len(REPS)) {
    d <- data.frame(A = A, B = B, y1 = stats::rnorm(24), y2 = stats::rnorm(24), y3 = stats::rnorm(24))
    tw <- two_way_anova(d, c("y1", "y2", "y3"), "A", "B")
    t <- tw$table[tw$table$Term_key == "interaction", ]
    acc["unadj"] <- acc["unadj"] + any(t$P_value < 0.05)
    acc["adj"] <- acc["adj"] + any(vapply(tw$notes, function(x) identical(x$key, "note_twoway_interaction_adj"), TRUE))
  }
  acc / REPS
}

## --- Parte B ----------------------------------------------------------------
## Celdas en el orden de interaction(A, B, lex.order = TRUE): a1b1, a1b2, a2b1, a2b2.
scenB <- list(
  list(id = "H0 n(3,6,6,12)", n = c(3, 6, 6, 12), mu = c(0, 0, 0, 0), sd = c(1, 1, 1, 1)),
  list(id = "H0 n(4,4,4,4)", n = c(4, 4, 4, 4), mu = c(0, 0, 0, 0), sd = c(1, 1, 1, 1)),
  list(id = "H0 n(3,6,6,12) DE 3 en a1b1", n = c(3, 6, 6, 12), mu = c(0, 0, 0, 0), sd = c(3, 1, 1, 1)),
  list(id = "H0 n(3,6,6,12) DE 3 en a2b2", n = c(3, 6, 6, 12), mu = c(0, 0, 0, 0), sd = c(1, 1, 1, 3)),
  list(id = "A nulo sin ponderar n(3,3,3,12)", n = c(3, 3, 3, 12), mu = c(0, 0, -1, 1), sd = c(1, 1, 1, 1)),
  list(id = "A nulo sin ponderar n(5,5,5,20)", n = c(5, 5, 5, 20), mu = c(0, 0, -1, 1), sd = c(1, 1, 1, 1)),
  list(id = "A nulo sin ponderar n(5,5,5,30) +-3", n = c(5, 5, 5, 30), mu = c(0, 0, -3, 3), sd = c(1, 1, 1, 1)),
  list(id = "lo mismo, celdas iguales n(5,5,5,5)", n = c(5, 5, 5, 5), mu = c(0, 0, -3, 3), sd = c(1, 1, 1, 1)),
  list(id = "pot A 1 DE n(3,6,6,12)", n = c(3, 6, 6, 12), mu = c(0, 0, 1, 1), sd = c(1, 1, 1, 1)),
  list(id = "pot A 1 DE n(6,6,6,6)", n = c(6, 6, 6, 6), mu = c(0, 0, 1, 1), sd = c(1, 1, 1, 1))
)

runB <- function(i) {
  s <- scenB[[i]]
  set.seed(20261005 + 211 * i)
  A <- factor(rep(c("a1", "a1", "a2", "a2"), s$n)); B <- factor(rep(c("b1", "b2", "b1", "b2"), s$n))
  acc <- matrix(0, 2, 3, dimnames = list(c("rangos", "pseudo"), c("A", "B", "AB")))
  for (j in seq_len(REPS)) {
    d <- data.frame(y = rep(s$mu, s$n) + stats::rnorm(sum(s$n), 0, rep(s$sd, s$n)), A = A, B = B)
    o <- ats_anova_ranks(d); p <- ats_anova(d)
    acc["rangos", ] <- acc["rangos", ] + (o$P_value < 0.05)
    acc["pseudo", ] <- acc["pseudo", ] + (p$P_value < 0.05)
  }
  acc / REPS
}

cl <- makeCluster(CORES)
invisible(clusterEvalQ(cl, {
  source("Numora/R/deps.R", encoding = "UTF-8")
  suppressMessages(load_app_sources("Numora/R"))
}))
clusterExport(cl, c("scenA", "scenB", "runA", "runB", "runNote", "REPS"))
t0 <- Sys.time()
jobs <- c(lapply(seq_along(scenA), function(i) list("A", i)), list(list("N", 1)),
          lapply(seq_along(scenB), function(i) list("B", i)))
res <- parLapplyLB(cl, jobs, function(j) switch(j[[1]], A = runA(j[[2]]),
                                                N = runNote(20261005), B = runB(j[[2]])))
stopCluster(cl)
rA <- res[seq_along(scenA)]; rN <- res[[length(scenA) + 1]]; rB <- res[-(1:(length(scenA) + 1))]

lines <- c("NA-15 / NA-16: hipótesis de las pruebas de dos factores (na15_sim.R)",
           sprintf("%d réplicas por escenario; alfa = 0,05 (de 0,042 a 0,058 es compatible con 0,05).", REPS), "",
           "## A. F clásica de respaldo (alguna celda de 1): rechazo del efecto de A",
           sprintf("%-40s %8s %8s %6s", "Escenario", "tipo II", "tipo III", "n"))
for (i in seq_along(scenA)) lines <- c(lines, sprintf("%-40s %8.3f %8.3f %6d", scenA[[i]]$id,
                                                     rA[[i]][1], rA[[i]][2], as.integer(rA[[i]][3])))
lines <- c(lines, "", "## Nota de interacción con tres respuestas sin efecto (Holm entre las tres)",
           sprintf("con el p sin ajustar (Numora 1.2): %.3f; con el p ajustado (ahora): %.3f", rN[1], rN[2]),
           "", "## B. ATS: rechazo de A, B y A×B con rangos (Numora 1.2) y con pseudo-rangos (ahora)",
           sprintf("%-36s %8s %8s %8s | %8s %8s %8s", "Escenario", "A rang", "B rang", "AB rang",
                   "A pseud", "B pseud", "AB pseud"))
for (i in seq_along(scenB)) {
  m <- rB[[i]]
  lines <- c(lines, sprintf("%-36s %8.3f %8.3f %8.3f | %8.3f %8.3f %8.3f", scenB[[i]]$id,
                            m[1, 1], m[1, 2], m[1, 3], m[2, 1], m[2, 2], m[2, 3]))
}
lines <- c(lines, "", sprintf("Tiempo: %.1f min", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
writeLines(lines, file.path(here, "na15_sim_out.txt"), useBytes = TRUE)
cat(lines, sep = "\n")

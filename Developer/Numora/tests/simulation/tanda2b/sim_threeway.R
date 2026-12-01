## Tanda 2b (N19): calibración del modelo de tres factores de Numora
## (threeway_anova(), tal cual lo llama la app). Datos normales SIN ningún
## efecto. Mide el error de tipo I de cada uno de los siete términos con la
## prueba de la app (Welch-James o, cuando no sirve, la F clásica) y con la F
## clásica de tipo II al lado; el error de familia de las comparaciones de
## medias marginales (Holm dentro de cada factor; se cuenta el factor A) y la
## cobertura simultánea de sus intervalos (Bonferroni).
##
## Uso, desde la raíz:
##   Rscript Developer/Numora/tests/simulation/tanda2b/sim_threeway.R
## Salida: sim_threeway_out.txt.

suppressMessages(library(parallel))
REPS <- 4000
here <- "Developer/Numora/tests/simulation/tanda2b"

scen <- list(
  list(id = "2x2x2, 3 por celda", lv = c(2, 2, 2), n = 3),
  list(id = "2x2x2, 5", lv = c(2, 2, 2), n = 5),
  list(id = "3x2x2, 3", lv = c(3, 2, 2), n = 3),
  list(id = "3x3x2, 3", lv = c(3, 3, 2), n = 3),
  list(id = "2x2x2, 2 (F clásica)", lv = c(2, 2, 2), n = 2),
  list(id = "2x2x2, 1 (sin la triple)", lv = c(2, 2, 2), n = 1),
  list(id = "3x2x2, 1 (sin la triple)", lv = c(3, 2, 2), n = 1),
  list(id = "2x2x2, 2-5 desequilibrado", lv = c(2, 2, 2), n = c(2, 3, 4, 5, 5, 4, 3, 2)),
  list(id = "2x2x2, 3, DE3 en una celda", lv = c(2, 2, 2), n = 3, sd3 = TRUE),
  list(id = "2x2x2, 6, DE3 en una celda", lv = c(2, 2, 2), n = 6, sd3 = TRUE),
  list(id = "3x2x2, 3, DE3 en una celda", lv = c(3, 2, 2), n = 3, sd3 = TRUE)
)
TERMS <- c("A", "B", "C", "A:B", "A:C", "B:C", "A:B:C")

one_scen <- function(s, reps, seed) {
  set.seed(seed)
  g <- expand.grid(A = paste0("a", 1:s$lv[1]), B = paste0("b", 1:s$lv[2]),
                   C = paste0("c", 1:s$lv[3]), stringsAsFactors = FALSE)
  n <- rep_len(s$n, nrow(g))
  sd <- rep(1, nrow(g)); if (isTRUE(s$sd3)) sd[nrow(g)] <- 3
  d0 <- g[rep(seq_len(nrow(g)), n), ]
  sdv <- rep(sd, n)
  rej <- matrix(0, 2, 7, dimnames = list(c("app", "clasica"), TERMS))
  fw <- cover <- tot <- 0
  wj <- 0
  for (r in seq_len(reps)) {
    d <- d0; d$y <- stats::rnorm(nrow(d), 0, sdv)
    a <- threeway_anova(d, "y", c("A", "B", "C"))
    t <- a$table
    if (is.null(t)) next
    i <- match(TERMS, t$Term_key)
    rej[1, ] <- rej[1, ] + ifelse(is.na(i), 0, t$P_value[i] < 0.05)
    rej[2, ] <- rej[2, ] + ifelse(is.na(i), 0, t$P_classical[i] < 0.05)
    ct <- a$contrasts[a$contrasts$Term_key == "A", ]
    fw <- fw + any(ct$P_adj < 0.05)
    cover <- cover + all(ct$CI_low <= 0 & ct$CI_high >= 0)
    wj <- wj + (t$Test_type[1] == "welch_james")
    tot <- tot + 1
  }
  list(rej = rej, fw = fw, cover = cover, wj = wj, n = tot)
}

tasks <- list()
for (i in seq_along(scen)) for (ch in 1:8) tasks[[length(tasks) + 1]] <- c(i, ch)
cl <- makeCluster(min(24, detectCores()))
invisible(clusterEvalQ(cl, {
  source("Numora/R/deps.R", encoding = "UTF-8")
  load_app_sources("Numora/R")
}))
clusterExport(cl, c("scen", "one_scen", "REPS", "TERMS"))
t0 <- Sys.time()
res <- parLapply(cl, tasks, function(tk) one_scen(scen[[tk[1]]], REPS / 8, 3000 * tk[1] + tk[2]))
stopCluster(cl)

lines <- c("Tanda 2b - tres factores (threeway_anova), datos normales sin efectos, alfa = 0,05",
           sprintf("%d réplicas por escenario; de 0,043 a 0,057 es compatible con 0,05.", REPS),
           "Cada fila: error de tipo I de A, B, C, AxB, AxC, BxC, AxBxC con la prueba de la",
           "app (WJ = Welch-James en la fracción indicada) y con la F clásica de tipo II;",
           "FWER y cobertura: comparaciones por pares de las medias marginales de A.", "")
for (i in seq_along(scen)) {
  rr <- res[vapply(tasks, `[`, 0, 1) == i]
  rej <- Reduce(`+`, lapply(rr, `[[`, "rej")); n <- sum(vapply(rr, `[[`, 0, "n"))
  fw <- sum(vapply(rr, `[[`, 0, "fw")); cv <- sum(vapply(rr, `[[`, 0, "cover"))
  wj <- sum(vapply(rr, `[[`, 0, "wj"))
  lines <- c(lines, sprintf("%s  (WJ en %.0f %%; FWER A %.3f; cobertura A %.3f)",
                            scen[[i]]$id, 100 * wj / n, fw / n, cv / n),
             sprintf("   app     %s", paste(sprintf("%.3f", rej[1, ] / n), collapse = " ")),
             sprintf("   clásica %s", paste(sprintf("%.3f", rej[2, ] / n), collapse = " ")))
}
lines <- c(lines, "", sprintf("Tiempo: %.1f min", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
writeLines(lines, file.path(here, "sim_threeway_out.txt"), useBytes = TRUE)
cat(lines, sep = "\n")

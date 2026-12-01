## ---------------------------------------------------------------------------
## make_examples_t2a.R -- rehace los tres ejemplos sintéticos de la tanda 2a
## (Numora/ejemplos/), con semilla fija. Todos los valores son inventados.
##
##   Rscript Developer/Numora/herramientas/make_examples_t2a.R
##
##   placas_fitotoxicidad.csv  germinación (éxitos de 20 semillas), recuento de
##                             colonias de hongos y contaminación sí/no por placa
##   ensayo_inhibicion.csv     producción de CH4 frente al amonio en dos inóculos
##                             (curva log-logística de 4 parámetros, EC50)
##   bmp_cinetica.csv          CH4 acumulado de 8 botellas en 10 muestreos
##                             (Gompertz modificado: P, Rm, λ)
## ---------------------------------------------------------------------------

HERE <- {
  a <- commandArgs(FALSE); f <- sub("^--file=", "", a[grepl("^--file=", a)])
  if (length(f)) dirname(normalizePath(f)) else getwd()
}
OUT <- normalizePath(file.path(HERE, "..", "..", "..", "Numora", "ejemplos"))
write_ex <- function(d, name) {
  utils::write.csv(d, file.path(OUT, name), row.names = FALSE, fileEncoding = "UTF-8")
  cat(name, nrow(d), "filas\n")
}

## --- placas_fitotoxicidad.csv -------------------------------------------------------
set.seed(2026)
trt <- c("agua", "digestato 10 %", "digestato 25 %", "digestato 50 %")
pg <- c(0.90, 0.86, 0.72, 0.45)            # germinación esperada
mu <- c(3, 4, 6, 12)                        # colonias esperadas por placa
pc <- c(0.10, 0.15, 0.30, 0.60)             # placas contaminadas
k <- 8
d <- do.call(rbind, lapply(seq_along(trt), function(j) {
  p <- stats::rbeta(k, pg[j] * 30, (1 - pg[j]) * 30)   # beta-binomial: placas que varían
  data.frame(placa = sprintf("P%02d", (j - 1) * k + seq_len(k)), tratamiento = trt[j],
             semillas = 20L, germinadas = stats::rbinom(k, 20, p),
             `colonias de hongos` = stats::rnbinom(k, size = 6, mu = mu[j]),
             contaminación = ifelse(stats::runif(k) < pc[j], "sí", "no"),
             check.names = FALSE, stringsAsFactors = FALSE)
}))
write_ex(d, "placas_fitotoxicidad.csv")

## --- ensayo_inhibicion.csv ----------------------------------------------------------
set.seed(2036)
f4 <- function(x, c, d, b, e) ifelse(x <= 0, d, c + (d - c) / (1 + (x / e)^b))
doses <- c(0, 0.5, 1, 2, 3, 4, 6, 8)
ino <- c("inóculo A", "inóculo B")
e50 <- c(2.2, 4.0)
d <- do.call(rbind, lapply(seq_along(ino), function(j) {
  x <- rep(doses, each = 3)
  data.frame(botella = sprintf("%s%02d", c("A", "B")[j], seq_along(x)), inóculo = ino[j],
             `amonio (g N/L)` = x,
             `CH4 producido (mL)` = round(f4(x, 15, 180, 2.2, e50[j]) + stats::rnorm(length(x), 0, 8), 1),
             check.names = FALSE, stringsAsFactors = FALSE)
}))
write_ex(d, "ensayo_inhibicion.csv")

## --- bmp_cinetica.csv ---------------------------------------------------------------
set.seed(2028)
fg <- function(t, P, Rm, lam) P * exp(-exp(Rm * exp(1) / P * (lam - t) + 1))
days <- c(0, 1, 2, 3, 5, 7, 10, 14, 21, 28)
sus <- c("lodo", "lodo + grasa")
P <- c(310, 430); Rm <- c(42, 38); lam <- c(0.8, 3.0)
d <- do.call(rbind, lapply(seq_along(sus), function(j) {
  do.call(rbind, lapply(1:4, function(i) {
    Pi <- P[j] * exp(stats::rnorm(1, 0, 0.04)); Ri <- Rm[j] * exp(stats::rnorm(1, 0, 0.08))
    li <- max(0, lam[j] + stats::rnorm(1, 0, 0.4))
    y <- fg(days, Pi, Ri, li) + stats::rnorm(length(days), 0, 4)
    y[1] <- 0
    data.frame(botella = paste0(c("L", "G")[j], i), sustrato = sus[j], día = days,
               `CH4 acumulado (mL/g SV)` = round(pmax(cummax(y), 0), 1),
               check.names = FALSE, stringsAsFactors = FALSE)
  }))
}))
write_ex(d, "bmp_cinetica.csv")

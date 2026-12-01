## N2: la prueba de dos factores de Numora 2.4.0, tal como la calcula la app
## (two_way_anova(): Welch-James, o la F clásica con todas las celdas de 2 o
## una celda de 1). Mismos escenarios que n2_candidatas.R, 4000 réplicas.
##
## Uso, desde la raíz del repositorio:
##   Rscript Developer/Numora/tests/simulation/n2/n2_app.R
## Salida: n2_app_out.txt (en esta carpeta).

suppressMessages(library(parallel))
REPS <- 4000

src <- readLines("Developer/Numora/tests/simulation/n2/n2_candidatas.R",
                 encoding = "UTF-8")
i1 <- grep("^scen <- list\\(", src); i2 <- grep("^## ---- las pruebas", src) - 1
eval(parse(text = src[i1:i2], encoding = "UTF-8"))

run_app <- function(s, reps, seed) {
  set.seed(seed)
  g <- expand.grid(A = paste0("a", 1:s$a), B = paste0("b", 1:s$b),
                   stringsAsFactors = FALSE)
  A <- rep(g$A, s$n); B <- rep(g$B, s$n)
  mu <- rep(0, nrow(g))
  if (!is.null(s$eff)) {
    mu <- ifelse(g$A == "a2", s$eff, 0); mu[nrow(g)] <- mu[nrow(g)] + s$eff
  }
  if (!is.null(s$cross)) {
    mu <- rep(0, nrow(g))
    k <- function(i, j) which(g$A == paste0("a", i) & g$B == paste0("b", j))
    mu[k(1, 1)] <- s$cross / 2; mu[k(2, 2)] <- s$cross / 2
    mu[k(2, 1)] <- -s$cross / 2; mu[k(1, 2)] <- -s$cross / 2
  }
  rej <- matrix(0, 2, 3, dimnames = list(c("app 2.4.0", "clasica"),
                                         c("A", "B", "A:B")))
  used <- c(welch_james = 0, classical = 0)
  for (r in seq_len(reps)) {
    d <- data.frame(A = A, B = B,
                    y = stats::rnorm(sum(s$n), rep(mu, s$n), rep(s$sd, s$n)))
    t <- two_way_anova(d, "y", "A", "B")$table
    t <- t[match(c("main1", "main2", "interaction"), t$Term_key), ]
    rej[1, ] <- rej[1, ] + (t$P_value < 0.05)
    rej[2, ] <- rej[2, ] + (t$P_classical < 0.05)
    used[t$Test_type[1]] <- used[t$Test_type[1]] + 1
  }
  list(rej = rej, used = used)
}

tasks <- list()
for (i in seq_along(scen)) for (ch in 1:4) tasks[[length(tasks) + 1]] <- c(i, ch)
cl <- makeCluster(24)
invisible(clusterEvalQ(cl, {
  suppressMessages({
    source("Numora/R/deps.R", encoding = "UTF-8")
    load_app_sources("Numora/R")
  })
  NULL
}))
clusterExport(cl, c("scen", "run_app", "REPS"))
t0 <- Sys.time()
res <- parLapply(cl, tasks, function(t) {
  run_app(scen[[t[1]]], REPS / 4, 20260929 + 100 * t[1] + t[2])
})
stopCluster(cl)

sink("Developer/Numora/tests/simulation/n2/n2_app_out.txt", split = TRUE)
cat("N2: Numora 2.4.0 (two_way_anova), tasa de rechazo con alfa = 0,05,",
    REPS, "réplicas por escenario\n")
cat("(sin efecto: error de tipo I, de 0,043 a 0,057 es compatible con 0,05;",
    "POT: potencia)\n\n")
for (i in seq_along(scen)) {
  k <- which(vapply(tasks, `[`, numeric(1), 1) == i)
  rej <- Reduce(`+`, lapply(res[k], `[[`, "rej")) / REPS
  used <- Reduce(`+`, lapply(res[k], `[[`, "used"))
  cat("--", scen[[i]]$id, "-- prueba usada:",
      paste(names(used), used, collapse = ", "), "\n")
  print(round(rej, 3))
}
cat("\nTiempo:", format(round(Sys.time() - t0, 1)), "\n")
sink()

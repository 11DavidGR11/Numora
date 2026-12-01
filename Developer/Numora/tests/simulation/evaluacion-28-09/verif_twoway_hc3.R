# Comprobación independiente (mía) del hallazgo C1 de Numora: tasa de rechazo
# con H0 cierta de car::Anova(type = "II", white.adjust = "hc3") en un 2x2
# con pocas unidades por celda, frente al tipo II clásico. Datos normales,
# varianzas iguales, sin ningún efecto. No usa código de Numora.
suppressPackageStartupMessages(library(car))
sim <- function(n, reps, seed) {
  set.seed(seed)
  d <- expand.grid(r = seq_len(n), A = factor(1:2), B = factor(1:2))
  rej <- matrix(0, 2, 3, dimnames = list(c("hc3", "clasico"), c("A", "B", "A:B")))
  for (i in seq_len(reps)) {
    d$y <- rnorm(nrow(d))
    fit <- lm(y ~ A * B, data = d)
    cl <- Anova(fit, type = "II")
    # Como Numora (stats_twoway.R:186-194): si HC3 falla, se publica el clásico.
    rb <- tryCatch(suppressMessages(suppressWarnings(Anova(fit, type = "II", white.adjust = "hc3"))),
                   error = function(e) NULL)
    p_cl <- cl[c("A", "B", "A:B"), "Pr(>F)"]
    p_rb <- if (is.null(rb)) { fallos <<- fallos + 1; p_cl } else rb[c("A", "B", "A:B"), "Pr(>F)"]
    rej["clasico", ] <- rej["clasico", ] + (p_cl < 0.05)
    rej["hc3", ] <- rej["hc3", ] + (p_rb < 0.05)
  }
  cat("  HC3 no calculable (se usa el clásico):", fallos, "de", reps, "\n")
  rej / reps
}
fallos <- 0
for (n in c(2, 3, 10)) {
  fallos <- 0
  cat("2x2, n =", n, "por celda, 2000 replicas\n")
  print(round(sim(n, 2000, 20260928 + n), 3))
}

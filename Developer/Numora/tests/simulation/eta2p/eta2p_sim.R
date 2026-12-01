## ---------------------------------------------------------------------------
## eta2p_sim.R -- el IC de la η² parcial de un término (partial_eta2_ci(),
## stats_effectsize.R): con qué N se pasan los límites de la no centralidad
## a límites de la η² parcial, lambda / (lambda + N).
##
## Numora 2.0.0 usaba N = gl1 + gl2 + 1, que es el N de un solo factor; con
## dos factores los demás términos se llevan grados de libertad y ese N es
## menor que el total. MBESS::ci.pvaf() y Steiger (2004) usan el N total:
## en un diseño de efectos fijos con celdas iguales, lambda = N f^2 para cada
## término, y la η² parcial de la población es f^2 / (1 + f^2).
##
## Diseños a x b con n por celda, sigma = 1, efectos de A y de B sin
## interacción; la η² parcial verdadera de cada factor es
## mean(efectos^2) / (1 + mean(efectos^2)). Para cada réplica, la F de la
## tabla de anova(), el IC de la no centralidad de Numora (ncp_f_ci) y las
## dos conversiones. Se cuenta la cobertura y la anchura media.
##
## Uso: Rscript Developer/Numora/tests/simulation/eta2p/eta2p_sim.R [réplicas]
## Por defecto 4000 réplicas (con 4000, de 0,943 a 0,957 es compatible con
## 0,95). Salida: eta2p_sim_out.txt, junto a este fichero.
## ---------------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
reps <- if (length(args)) as.integer(args[1]) else 4000L
here <- tryCatch(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))),
                 error = function(e) getwd())
root <- normalizePath(file.path(here, "..", "..", "..", "..", "..", "Numora"))
source(file.path(root, "R", "deps.R"), encoding = "UTF-8")
load_app_sources(file.path(root, "R"))

sim <- function(a, b, n, dA, dB, reps, seed = 1) {
  set.seed(seed)
  efecto <- function(k, d) { e <- seq(-1, 1, length.out = k); if (d == 0) 0 * e else e / sqrt(mean(e^2)) * d }
  alpha <- efecto(a, dA); beta <- efecto(b, dB)
  A <- factor(rep(rep(seq_len(a), each = b), each = n))
  B <- factor(rep(rep(seq_len(b), times = a), each = n))
  N <- length(A)
  mu <- alpha[as.integer(A)] + beta[as.integer(B)]
  verdad <- c(A = mean(alpha^2) / (1 + mean(alpha^2)), B = mean(beta^2) / (1 + mean(beta^2)))
  out <- matrix(0, 2, 4, dimnames = list(c("A", "B"), c("cob_N_total", "cob_gl1+gl2+1", "anch_N_total", "anch_gl1+gl2+1")))
  for (r in seq_len(reps)) {
    tab <- stats::anova(stats::lm(mu + stats::rnorm(N) ~ A * B))
    df2 <- tab["Residuals", "Df"]
    for (t in c("A", "B")) {
      df1 <- tab[t, "Df"]
      lam <- ncp_f_ci(tab[t, "F value"], df1, df2, 0.95)
      ciN <- lam / (lam + N); ciD <- lam / (lam + df1 + df2 + 1)
      out[t, ] <- out[t, ] + c(ciN[1] <= verdad[[t]] && verdad[[t]] <= ciN[2],
                               ciD[1] <= verdad[[t]] && verdad[[t]] <= ciD[2], diff(ciN), diff(ciD))
    }
  }
  out <- out / reps
  cat(sprintf("\n%dx%d, n = %d (N = %d, gl del error = %d); η² parcial verdadera: A = %.3f, B = %.3f\n",
              a, b, n, N, N - a * b, verdad[["A"]], verdad[["B"]]))
  print(round(out, 4))
}

sink(file.path(here, "eta2p_sim_out.txt"), split = TRUE)
cat("Réplicas:", reps, "\n")
sim(2, 3, 4, 0.5, 0.5, reps)
sim(2, 3, 4, 1.0, 0.0, reps)
sim(3, 4, 3, 0.4, 0.8, reps)
sim(2, 2, 3, 0.8, 0.8, reps)
sim(3, 3, 5, 0.3, 0.3, reps)
sink()

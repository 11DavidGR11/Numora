## Dos factores: tipo II a mano, tipo III con contr.sum, HC3 a mano, contrastes; simulación HC3
suppressMessages({
  source("Numora/R/deps.R", encoding = "UTF-8")
  load_app_sources("Numora/R")
})
options(width = 170, digits = 6)

set.seed(21)
nc <- matrix(c(3, 4, 2, 5, 3, 3), 2, byrow = TRUE)   # A x B cell sizes
cells <- expand.grid(A = c("a1", "a2"), B = c("b1", "b2", "b3"), stringsAsFactors = FALSE)
mu <- c(a1b1 = 10, a2b1 = 11, a1b2 = 10.5, a2b2 = 13, a1b3 = 9.8, a2b3 = 11.2)
d <- do.call(rbind, lapply(seq_len(nrow(cells)), function(i) {
  a <- cells$A[i]; b <- cells$B[i]; n <- nc[match(a, c("a1", "a2")), match(b, c("b1", "b2", "b3"))]
  data.frame(A = a, B = b, y = rnorm(n, mu[paste0(a, b)], 1))
}))
tw <- two_way_anova(d, "y", "A", "B")
cat("== app ==\n"); print(tw$table[, c("Term", "Df", "Df_res", "F_value", "P_value", "Test_type", "F_classical", "P_classical", "Partial_eta2", "PE2_low", "PE2_high")])

## tipo II a mano
d$A <- factor(d$A); d$B <- factor(d$B)
rss <- function(f) sum(resid(lm(f, data = d))^2)
full <- lm(y ~ A * B, data = d); dfr <- df.residual(full); mse <- sum(resid(full)^2) / dfr
ssA <- rss(y ~ B) - rss(y ~ A + B); ssB <- rss(y ~ A) - rss(y ~ A + B); ssAB <- rss(y ~ A + B) - rss(y ~ A * B)
cat("\ntipo II a mano: F_A =", ssA/1/mse, " F_B =", ssB/2/mse, " F_AB =", ssAB/2/mse, "\n")
cat("eta2 parcial a mano:", ssA/(ssA+mse*dfr), ssB/(ssB+mse*dfr), ssAB/(ssAB+mse*dfr), "\n")
## tipo III (contr.sum)
full3 <- lm(y ~ A * B, data = d, contrasts = list(A = "contr.sum", B = "contr.sum"))
t3 <- drop1(full3, . ~ ., test = "F")
cat("tipo III (contr.sum, drop1):\n"); print(t3)
## HC3 a mano para la interacción (Wald con V_HC3)
X <- model.matrix(full); e <- resid(full); h <- hatvalues(full)
XtXi <- solve(crossprod(X)); V3 <- XtXi %*% t(X) %*% diag(e^2/(1-h)^2) %*% X %*% XtXi
ii <- grep(":", colnames(X)); b <- coef(full)[ii]
Fw <- as.numeric(t(b) %*% solve(V3[ii, ii]) %*% b) / length(ii)
cat("HC3 a mano, interacción: F =", Fw, " p =", pf(Fw, length(ii), dfr, lower.tail = FALSE), "\n")
print(car::Anova(full, type = "II", white.adjust = "hc3"))
## contrastes simples: primera fila a mano
ct <- tw$contrasts
cat("\ncontrastes app (primeras filas):\n"); print(head(ct[, c("Family", "At", "Contrast", "Estimate", "SE", "df", "P_value", "CI_low", "CI_high", "P_adj", "Family_size")], 4))
x1 <- d$y[d$A == "a1" & d$B == "b1"]; x2 <- d$y[d$A == "a2" & d$B == "b1"]
se <- sqrt(var(x1)/length(x1) + var(x2)/length(x2)); dfw <- se^4/((var(x1)/length(x1))^2/(length(x1)-1) + (var(x2)/length(x2))^2/(length(x2)-1))
m <- 3; est <- mean(x2) - mean(x1)
cat("a mano a2-a1 | b1: est =", est, " se =", se, " df =", dfw, " IC Bonf =", est + c(-1, 1)*qt(1-0.05/(2*m), dfw)*se, " p =", 2*pt(-abs(est/se), dfw), "\n")

## ---- simulación: error de tipo I y potencia, clásico frente a HC3 (lo que hace la app) ----
library(parallel)
scen <- list(
  list(id = "2x2 n=2",          a = 2, b = 2, n = c(2, 2, 2, 2),       sd = c(1, 1, 1, 1), eff = 0),
  list(id = "2x2 n=3",          a = 2, b = 2, n = c(3, 3, 3, 3),       sd = c(1, 1, 1, 1), eff = 0),
  list(id = "2x3 n=3",          a = 2, b = 3, n = rep(3, 6),           sd = rep(1, 6),     eff = 0),
  list(id = "2x2 n=5",          a = 2, b = 2, n = c(5, 5, 5, 5),       sd = c(1, 1, 1, 1), eff = 0),
  list(id = "2x2 n=10",         a = 2, b = 2, n = rep(10, 4),          sd = rep(1, 4),     eff = 0),
  list(id = "2x2 desq homo",    a = 2, b = 2, n = c(2, 3, 4, 6),       sd = c(1, 1, 1, 1), eff = 0),
  list(id = "2x2 desq hetero",  a = 2, b = 2, n = c(2, 3, 4, 6),       sd = c(3, 1, 1, 1), eff = 0),
  list(id = "2x2 n=3 hetero",   a = 2, b = 2, n = c(3, 3, 3, 3),       sd = c(3, 1, 1, 1), eff = 0),
  list(id = "2x2 n=3 POT",      a = 2, b = 2, n = c(3, 3, 3, 3),       sd = c(1, 1, 1, 1), eff = 1.5),
  list(id = "2x3 n=3 POT",      a = 2, b = 3, n = rep(3, 6),           sd = rep(1, 6),     eff = 1.5)
)
run_scen <- function(s, reps = 2000) {
  suppressMessages(library(car))
  set.seed(1)
  g <- expand.grid(A = paste0("a", 1:s$a), B = paste0("b", 1:s$b))
  A <- factor(rep(g$A, s$n)); B <- factor(rep(g$B, s$n))
  # efecto: A con efecto principal 'eff' y una interacción de tamaño 'eff' en la última celda
  mu <- rep(0, nrow(g))
  if (s$eff > 0) { mu <- ifelse(g$A == "a2", s$eff, 0); mu[nrow(g)] <- mu[nrow(g)] + s$eff }
  rej <- matrix(0, 2, 3, dimnames = list(c("clasico", "HC3"), c("A", "B", "A:B")))
  for (r in seq_len(reps)) {
    y <- rnorm(sum(s$n), rep(mu, s$n), rep(s$sd, s$n))
    fit <- lm(y ~ A * B)
    cl <- car::Anova(fit, type = "II")
    hc <- suppressWarnings(car::Anova(fit, type = "II", white.adjust = "hc3"))
    rej[1, ] <- rej[1, ] + (cl[c("A", "B", "A:B"), "Pr(>F)"] < 0.05)
    rej[2, ] <- rej[2, ] + (hc[c("A", "B", "A:B"), "Pr(>F)"] < 0.05)
  }
  list(id = s$id, rate = rej / reps)
}
cl <- makeCluster(10)
res <- parLapply(cl, scen, run_scen)
stopCluster(cl)
cat("\n== tasa de rechazo (alfa 0.05, 2000 réplicas; bajo H0 salvo 'POT') ==\n")
for (r in res) { cat("--", r$id, "--\n"); print(round(r$rate, 3)) }

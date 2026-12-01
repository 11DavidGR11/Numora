## Diagnóstico: ¿por qué el tipo II con HC3 de car es liberal en los efectos principales?
library(parallel)
scen <- list(
  list(id = "2x2 n=2", a = 2, b = 2, n = rep(2, 4)),
  list(id = "2x2 n=3", a = 2, b = 2, n = rep(3, 4)),
  list(id = "2x3 n=3", a = 2, b = 3, n = rep(3, 6)),
  list(id = "2x3 n=4", a = 2, b = 3, n = rep(4, 6)),
  list(id = "2x2 desq", a = 2, b = 2, n = c(2, 3, 4, 6)),
  list(id = "3x3 n=3", a = 3, b = 3, n = rep(3, 9))
)
run <- function(s, reps = 2000) {
  suppressMessages(library(car))
  set.seed(2)
  g <- expand.grid(A = paste0("a", 1:s$a), B = paste0("b", 1:s$b))
  A <- factor(rep(g$A, s$n)); B <- factor(rep(g$B, s$n))
  out <- matrix(0, 5, 3, dimnames = list(c("II clasico", "II HC3 (app)", "III HC3 contr.sum", "III HC2 contr.sum", "II HC2"), c("A", "B", "A:B")))
  for (r in 1:reps) {
    y <- rnorm(sum(s$n))
    f1 <- lm(y ~ A * B)
    f3 <- lm(y ~ A * B, contrasts = list(A = "contr.sum", B = "contr.sum"))
    safe <- function(expr) tryCatch(suppressMessages(suppressWarnings(expr)), error = function(e) NULL)
    tabs <- list(safe(car::Anova(f1, type = "II")),
                 safe(car::Anova(f1, type = "II", white.adjust = "hc3")),
                 safe(car::Anova(f3, type = "III", white.adjust = "hc3")),
                 safe(car::Anova(f3, type = "III", white.adjust = "hc2")),
                 safe(car::Anova(f1, type = "II", white.adjust = "hc2")))
    for (i in seq_along(tabs)) if (!is.null(tabs[[i]])) out[i, ] <- out[i, ] + (tabs[[i]][c("A", "B", "A:B"), "Pr(>F)"] < 0.05)
  }
  list(id = s$id, rate = out / reps)
}
cl <- makeCluster(6)
res <- parLapply(cl, scen, run)
stopCluster(cl)
for (r in res) { cat("--", r$id, "--\n"); print(round(r$rate, 3)) }

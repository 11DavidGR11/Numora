## Hodges-Lehmann frente a wilcox.test(conf.int = TRUE)
suppressMessages({
  source("Numora/R/deps.R", encoding = "UTF-8")
  load_app_sources("Numora/R")
})
options(width = 160, digits = 7)

cmp <- function(x1, x2, conf = 0.95, exact = NULL, label = "") {
  a <- hodges_lehmann(x1, x2, conf)
  w <- suppressWarnings(wilcox.test(x2, x1, conf.int = TRUE, conf.level = conf, exact = exact, correct = TRUE))
  cat(sprintf("%-28s app: est=%9.5f CI=[%9.5f, %9.5f] p=%.6f conf_ach=%s %s | wilcox: est=%9.5f CI=[%9.5f, %9.5f] p=%.6f lvl=%s\n",
              label, a$estimate, a$ci[1], a$ci[2], a$p.value, format(a$conf_achieved, digits = 4), a$method,
              unname(w$estimate), w$conf.int[1], w$conf.int[2], w$p.value, format(attr(w$conf.int, "conf.level"), digits = 4)))
  invisible(list(a = a, w = w))
}

cat("== exacto, sin empates ==\n")
set.seed(3)
for (nn in list(c(3, 3), c(4, 4), c(3, 5), c(5, 6), c(8, 10), c(20, 25), c(49, 40))) {
  x1 <- rnorm(nn[1]); x2 <- rnorm(nn[2], 1)
  cmp(x1, x2, label = paste0("n=", nn[1], "+", nn[2]))
}
cat("\n== exacto, con empates (redondeo) ==\n")
set.seed(4)
for (nn in list(c(4, 4), c(6, 7), c(10, 12), c(30, 30))) {
  x1 <- round(rnorm(nn[1], 10, 2)); x2 <- round(rnorm(nn[2], 11, 2))
  cmp(x1, x2, label = paste0("ties n=", nn[1], "+", nn[2]))
}
cat("\n== asintótico (n >= 50), sin empates ==\n")
set.seed(5)
for (nn in list(c(50, 50), c(60, 55), c(120, 80), c(50, 3))) {
  x1 <- rnorm(nn[1]); x2 <- rnorm(nn[2], 0.4)
  cmp(x1, x2, exact = FALSE, label = paste0("n=", nn[1], "+", nn[2]))
}
cat("\n== asintótico, con muchos empates ==\n")
set.seed(6)
for (nn in list(c(50, 50), c(60, 55), c(200, 150))) {
  x1 <- round(rnorm(nn[1], 10, 2)); x2 <- round(rnorm(nn[2], 10.6, 2))
  cmp(x1, x2, exact = FALSE, label = paste0("ties n=", nn[1], "+", nn[2]))
  x1 <- round(rnorm(nn[1], 10, 2), 1); x2 <- round(rnorm(nn[2], 10.6, 2), 1)
  cmp(x1, x2, exact = FALSE, label = paste0("ties0.1 n=", nn[1], "+", nn[2]))
}

## Cobertura del IC asintótico con empates fuertes (app frente a wilcox.test)
cat("\n== cobertura 95 % con empates fuertes (enteros 0-6), n=60+60, desplazamiento verdadero 1 ==\n")
set.seed(8)
cov_a <- cov_w <- 0; R <- 1000
for (r in 1:R) {
  base <- function(n) sample(0:6, n, replace = TRUE, prob = c(.05, .1, .2, .3, .2, .1, .05))
  x1 <- base(60); x2 <- base(60) + 1
  a <- hodges_lehmann(x1, x2)
  w <- suppressWarnings(wilcox.test(x2, x1, conf.int = TRUE, exact = FALSE))
  cov_a <- cov_a + (a$ci[1] <= 1 & a$ci[2] >= 1)
  cov_w <- cov_w + (w$conf.int[1] <= 1 & w$conf.int[2] >= 1)
}
cat("cobertura app =", cov_a/R, " wilcox.test =", cov_w/R, "\n")

## Nivel alcanzado para n pequeños
cat("\n== niveles exactos alcanzables (95 % pedido) ==\n")
for (nn in list(c(3, 3), c(3, 4), c(4, 4), c(3, 5), c(5, 5))) {
  lv <- hl_exact_level(nn[1], nn[2], 0.95)
  cat(sprintf("n=%d+%d q=%d nivel=%s  p_min=%.4f\n", nn[1], nn[2], lv$q, format(lv$achieved, digits = 4), hl_min_p(nn[1], nn[2])))
}
# Bonferroni con 3 pares (k=3): nivel pedido 1-0.05/3
for (nn in list(c(3, 3), c(4, 4), c(5, 5), c(6, 6))) {
  lv <- hl_exact_level(nn[1], nn[2], 1 - 0.05/3)
  cat(sprintf("Bonf m=3 n=%d+%d q=%d nivel=%s\n", nn[1], nn[2], lv$q, format(lv$achieved, digits = 4)))
}

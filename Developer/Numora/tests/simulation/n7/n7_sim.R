## N7: does the plug-in minimum detectable difference reach 80 % power with
## Welch's t (random degrees of freedom)?  Compare with an exact formula.
library(parallel)
plugin_mde <- function(n, alpha, power = 0.8) {
  se <- sqrt(2 / n); df <- 2 * (n - 1)
  q <- qt(1 - alpha / 2, df)
  pw <- function(d) pt(q, df, d / se, lower.tail = FALSE) + pt(-q, df, d / se)
  uniroot(function(x) pw(x) - power, c(0, 50), tol = 1e-10)$root
}
welch_power_eq <- function(delta, n, alpha) {
  nu <- n - 1; ncp <- delta / sqrt(2 / n)
  f <- function(b) {
    df <- nu / (b^2 + (1 - b)^2)
    q <- qt(1 - alpha / 2, df)
    (pt(q, 2 * nu, ncp, lower.tail = FALSE) + pt(-q, 2 * nu, ncp)) *
      dbeta(b, nu / 2, nu / 2)
  }
  2 * integrate(f, 0, 0.5, rel.tol = 1e-8)$value
}
exact_mde <- function(n, alpha, power = 0.8) {
  uniroot(function(x) welch_power_eq(x, n, alpha) - power, c(0, 50),
          tol = 1e-8)$root
}
grid <- expand.grid(n = c(3, 4, 5, 6, 8, 10), m = c(1, 3))
cl <- makeCluster(12)
clusterExport(cl, c("grid", "plugin_mde", "exact_mde", "welch_power_eq"))
res <- parLapply(cl, seq_len(nrow(grid)), function(i) {
  n <- grid$n[i]; a <- 0.05 / grid$m[i]
  d_pl <- plugin_mde(n, a); d_ex <- exact_mde(n, a)
  set.seed(1000 + i); R <- 20000
  sim <- function(d) mean(replicate(R, t.test(rnorm(n, d), rnorm(n))$p.value < a))
  simS <- function(d) mean(replicate(R, t.test(rnorm(n, d), rnorm(n), var.equal = TRUE)$p.value < a))
  data.frame(n = n, m = grid$m[i], mde_plugin = d_pl, mde_exact = d_ex,
             pow_welch_at_plugin = sim(d_pl), pow_student_at_plugin = simS(d_pl),
             pow_exact_formula_at_plugin = welch_power_eq(d_pl, n, a),
             pow_welch_at_exact = sim(d_ex))
})
stopCluster(cl)
out <- do.call(rbind, res)
print(format(out, digits = 3), row.names = FALSE)

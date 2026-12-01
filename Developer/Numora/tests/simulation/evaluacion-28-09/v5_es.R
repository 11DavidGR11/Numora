## Tamaños del efecto: g de Hedges, d_av (J a gl de Welch), PS/Newcombe, Fieller, % cambio, TOST
suppressMessages({
  source("Numora/R/deps.R", encoding = "UTF-8")
  load_app_sources("Numora/R")
})
options(width = 160, digits = 6)

ncp_ci_hand <- function(t, df, conf = 0.95) {
  a <- (1 - conf)/2
  f <- function(ncp, target) pt(t, df, ncp) - target
  lo <- uniroot(f, c(t - 50, t + 50), target = 1 - a, tol = 1e-12)$root
  hi <- uniroot(f, c(t - 50, t + 50), target = a, tol = 1e-12)$root
  c(lo, hi)
}
set.seed(31)
x1 <- rnorm(5, 10, 1); x2 <- rnorm(7, 11.2, 1.5)
n1 <- 5; n2 <- 7
sp <- sqrt(((n1-1)*var(x1) + (n2-1)*var(x2))/(n1+n2-2)); J <- 1 - 3/(4*(n1+n2-2) - 1)
dd <- (mean(x2) - mean(x1))/sp; sc <- sqrt(1/n1 + 1/n2)
cat("Hedges g a mano: g =", dd*J, " IC =", ncp_ci_hand(dd/sc, n1+n2-2)*sc*J, " (IC sin J:", ncp_ci_hand(dd/sc, n1+n2-2)*sc, ")\n")
h <- hedges_g_ci(x1, x2); cat("hedges_g_ci    : g =", h$estimate, " IC =", h$ci, "\n")
sav <- sqrt((var(x1)+var(x2))/2); se <- sqrt(var(x1)/n1 + var(x2)/n2)
dfw <- se^4/((var(x1)/n1)^2/(n1-1) + (var(x2)/n2)^2/(n2-1)); Jw <- 1 - 3/(4*dfw - 1); t <- (mean(x2)-mean(x1))/se
cat("d_av a mano: d =", t*se/sav, " J_welch =", Jw, " d*J =", t*se/sav*Jw, " IC*J =", ncp_ci_hand(t, dfw)*se/sav*Jw, "\n")
da <- d_av_ci(x1, x2); cat("d_av_ci    : d =", da$estimate, " IC =", da$ci, " df =", da$df, "\n")
cat("Welch t.test p =", t.test(x2, x1)$p.value, "\n")

## ---- sesgo y cobertura de d_av (app) ----
sim_dav <- function(n1, n2, s1, s2, dav, reps = 4000, seed = 1) {
  set.seed(seed)
  mu2 <- dav * sqrt((s1^2 + s2^2)/2)
  out <- matrix(NA, reps, 8)
  for (r in 1:reps) {
    a <- rnorm(n1, 0, s1); b <- rnorm(n2, mu2, s2)
    v1 <- var(a); v2 <- var(b); sav <- sqrt((v1+v2)/2); se <- sqrt(v1/n1 + v2/n2)
    df <- se^4/((v1/n1)^2/(n1-1) + (v2/n2)^2/(n2-1)); t <- (mean(b)-mean(a))/se
    raw <- t*se/sav
    app <- d_av_ci(a, b)
    ci_noJ <- app$ci / (1 - 3/(4*app$df - 1))
    sp <- sqrt(((n1-1)*v1 + (n2-1)*v2)/(n1+n2-2))
    g <- (mean(b)-mean(a))/sp * (1 - 3/(4*(n1+n2-2) - 1))
    out[r, ] <- c(app$estimate, raw, raw*(1 - 3/(4*(n1+n2-2) - 1)), g,
                  app$ci[1] <= dav & app$ci[2] >= dav, ci_noJ[1] <= dav & ci_noJ[2] >= dav,
                  1 - 3/(4*app$df - 1), app$ci[2] - app$ci[1])
  }
  c(n1 = n1, n2 = n2, s1 = s1, s2 = s2, dav = dav,
    mean_app = mean(out[, 1]), mean_raw = mean(out[, 2]), mean_Jpool = mean(out[, 3]), mean_g = mean(out[, 4]),
    cov_app = mean(out[, 5]), cov_noJ = mean(out[, 6]), J_min = min(out[, 7]), J_med = median(out[, 7]))
}
cat("\n== sesgo y cobertura (4000 réplicas) ==\n")
sc <- list(c(3,3,1,1,0.5), c(3,3,1,1,1), c(3,3,1,1,2), c(3,3,1,1,3), c(4,4,1,1,1), c(4,4,1,1,2), c(3,6,1,2,1), c(6,3,1,2,1), c(10,10,1,1,1))
res <- t(sapply(sc, function(s) sim_dav(s[1], s[2], s[3], s[4], s[5])))
print(round(res, 3))

## ---- PS, correlación biserial por rangos, Newcombe ----
cat("\n== PS a mano ==\n")
set.seed(32); a <- round(rnorm(6, 10, 2)); b <- round(rnorm(5, 11, 2))
ps_hand <- mean(outer(b, a, ">")) + 0.5*mean(outer(b, a, "=="))
V <- function(th, n1, n2) { ns <- (n1+n2)/2; th*(1-th)/(n1*n2)*(1 + (ns-1)*((1-th)/(2-th) + th/(1+th))) }
grid <- seq(1e-6, 1-1e-6, by = 1e-6)
inside <- grid[(ps_hand - grid)^2 <= qnorm(0.975)^2 * V(grid, 6, 5)]
ps <- prob_superiority(a, b)
cat("PS a mano =", ps_hand, " r = 2PS-1 =", 2*ps_hand-1, " Newcombe (rejilla) =", range(inside), "\n")
cat("app       =", ps$estimate, " r =", ps$r, " IC =", ps$ci, " r_ci =", ps$r_ci, "\n")
# cobertura PS
cov_ps <- function(n, delta, reps = 4000) {
  set.seed(2); th <- pnorm(delta/sqrt(2)); hit <- 0
  for (r in 1:reps) { ci <- prob_superiority(rnorm(n), rnorm(n, delta))$ci; hit <- hit + (ci[1] <= th & ci[2] >= th) }
  hit/reps
}
for (n in c(3, 5, 10)) for (dl in c(0, 1)) cat(sprintf("cobertura PS n=%d+%d delta=%g: %.3f\n", n, n, dl, cov_ps(n, dl)))

## ---- Fieller, % de cambio y TOST a mano ----
cat("\n== Fieller y % de cambio ==\n")
set.seed(33); xc <- rnorm(4, 100, 8); xt <- rnorm(4, 118, 12)
a <- mean(xt); b <- mean(xc); va <- var(xt)/4; vb <- var(xc)/4
dfr <- function(th) (va + th^2*vb)^2/(va^2/3 + th^4*vb^2/3)
q <- qt(0.975, dfr(a/b))
tfun <- function(th) (a - th*b)/sqrt(va + th^2*vb)
grid <- seq(0.5, 2, by = 1e-6); ok <- grid[abs(tfun(grid)) <= q]
cat("Fieller rejilla: [", range(ok), "]  -> % =", 100*(range(ok) - 1), "\n")
pc <- pct_change_ci(xc, xt, 0.95); cat("app pct_change_ci:", pc$estimate, pc$ci, pc$method, "\n")
# TOST de razón a mano con margen 10 %
p_lo <- pt(tfun(0.9), dfr(0.9), lower.tail = FALSE); p_hi <- pt(tfun(1.1), dfr(1.1))
tr <- tost_ratio(xc, xt, 10)
cat("TOST a mano p =", max(p_lo, p_hi), " app =", tr$p, "\n")
# conmutación a media geométrica
cat("\n== conmutación silenciosa de estimando ==\n")
xc <- c(2, 10, 30); xt <- c(20, 25, 30)
pc <- pct_change_ci(xc, xt, 1 - 0.05/1)
cat("control muy variable: app =", pc$estimate, " IC =", pc$ci, " método =", pc$method,
    " | cambio aritmético =", 100*(mean(xt)/mean(xc) - 1), " geométrico =", 100*(exp(mean(log(xt)) - mean(log(xc))) - 1), "\n")
xc2 <- c(8, 10, 12); pc2 <- pct_change_ci(xc2, xt, 0.95)
cat("control preciso    : app =", pc2$estimate, " IC =", pc2$ci, " método =", pc2$method, "\n")

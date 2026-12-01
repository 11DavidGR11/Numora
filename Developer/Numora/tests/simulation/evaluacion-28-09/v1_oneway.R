## Verificación independiente: Welch ANOVA, omega2, Games-Howell, Welch t, KW, eps2, Yuen, MW/HL
suppressMessages({
  source("Numora/R/deps.R", encoding = "UTF-8")
  load_app_sources("Numora/R")
})
options(width = 160, digits = 7)
cat("R", R.version.string, " car", as.character(packageVersion("car")), "\n")

set.seed(11)
n <- c(5, 7, 6)
d <- data.frame(g = factor(rep(c("a", "b", "c"), n)),
                y = c(rnorm(5, 10, 1), rnorm(7, 11.5, 2.5), rnorm(6, 12, 0.7)))

fam <- analyse_family(d, "y", "g", estimand = "mean", n_perm = 0)
gl <- fam$global
cat("\n== columnas global ==\n"); print(names(gl))
print(gl[, intersect(names(gl), c("Test", "Statistic", "df1", "df2", "df", "P_value", "ES_type", "Effect_size", "ES_low", "ES_high"))])

ow <- oneway.test(y ~ g, data = d, var.equal = FALSE)
cat("\noneway.test: F =", ow$statistic, " df =", ow$parameter, " p =", ow$p.value, "\n")
# omega2 a mano desde F de Welch
F <- unname(ow$statistic); df1 <- unname(ow$parameter[1]); df2 <- unname(ow$parameter[2]); N <- nrow(d)
om <- max(df1 * (F - 1) / (df1 * (F - 1) + N), 0)
# IC por inversión de la F no central, a mano
lam_for <- function(target) {
  f <- function(l) pf(F, df1, df2, ncp = l) - target
  if (f(0) < 0) return(0)
  uniroot(f, c(0, 1000), tol = 1e-10)$root
}
lamL <- lam_for(0.975); lamU <- lam_for(0.025)
cat("omega2 a mano =", om, " IC =", lamL / (lamL + N), lamU / (lamU + N), "\n")

## Games-Howell a mano
ph <- fam$posthoc
cat("\n== posthoc app ==\n")
print(ph[, c("Contrast", "Estimate", "CI_low", "CI_high", "P_adjusted", "Effect_size", "ES_low", "ES_high", "Method")])
parts <- split(d$y, d$g); k <- 3
gh <- do.call(rbind, combn(levels(d$g), 2, function(pr) {
  x1 <- parts[[pr[1]]]; x2 <- parts[[pr[2]]]
  n1 <- length(x1); n2 <- length(x2)
  se <- sqrt(var(x1)/n1 + var(x2)/n2)
  dfw <- (var(x1)/n1 + var(x2)/n2)^2 / ((var(x1)/n1)^2/(n1-1) + (var(x2)/n2)^2/(n2-1))
  est <- mean(x2) - mean(x1); t <- est/se
  qq <- qtukey(0.95, k, dfw)/sqrt(2)
  # d_av a mano: diferencia / sqrt((v1+v2)/2); J a df de Welch (lo que dice el código) y J a n1+n2-2
  sav <- sqrt((var(x1)+var(x2))/2)
  data.frame(pair = paste(pr, collapse = "-"), est = est, lo = est - qq*se, hi = est + qq*se,
             p_gh = ptukey(abs(t)*sqrt(2), k, dfw, lower.tail = FALSE),
             p_welch_unadj = 2*pt(-abs(t), dfw),
             d_raw = est/sav, J_welch = 1 - 3/(4*dfw - 1), J_pooled = 1 - 3/(4*(n1+n2-2) - 1))
}, simplify = FALSE))
cat("\n== Games-Howell a mano ==\n"); print(gh)

## Welch t, k = 2
d2 <- droplevels(d[d$g %in% c("a", "b"), ])
f2 <- analyse_family(d2, "y", "g", n_perm = 0)$global
tt <- t.test(y ~ g, data = d2, var.equal = FALSE)
cat("\nWelch t app: stat =", f2$Statistic, " p =", f2$P_value, " est =", f2$Estimate, " CI =", f2$CI_low, f2$CI_high, "\n")
cat("t.test       : stat =", -tt$statistic, " p =", tt$p.value, " est =", -diff(tt$estimate)*-1, " CI =", -rev(tt$conf.int), "\n")

## Kruskal-Wallis y epsilon2
fk <- analyse_family(d, "y", "g", estimand = "rank", n_perm = 0)
kt <- kruskal.test(y ~ g, data = d)
cat("\nKW app: H =", fk$global$Statistic, " p =", fk$global$P_value, " eps2 =", fk$global$Effect_size,
    " IC =", fk$global$ES_low, fk$global$ES_high, "\n")
cat("kruskal.test: H =", kt$statistic, " p =", kt$p.value, " H/(N-1) =", kt$statistic/(N-1),
    " E[eps2|H0]~(k-1)/(N-1) =", 2/(N-1), "\n")
cat("posthoc rank:\n"); print(fk$posthoc[, c("Contrast", "Estimate", "CI_low", "CI_high", "P_adjusted", "Effect_size", "ES_low", "ES_high")])
# MW por pares + Holm a mano (exacto sin empates)
pm <- combn(levels(d$g), 2, function(pr) wilcox.test(parts[[pr[2]]], parts[[pr[1]]], exact = TRUE)$p.value)
cat("MW exacto + Holm a mano:", p.adjust(pm, "holm"), "\n")

## Yuen a mano (recorte 20 %)
yuen_hand <- function(x1, x2, tr = 0.2) {
  f <- function(x) {
    n <- length(x); g <- floor(tr*n); xs <- sort(x); h <- n - 2*g
    w <- pmin(pmax(x, xs[g+1]), xs[n-g])
    list(tm = mean(xs[(g+1):(n-g)]), d = (n-1)*var(w)/(h*(h-1)), h = h)
  }
  a <- f(x1); b <- f(x2)
  t <- (b$tm - a$tm)/sqrt(a$d + b$d)
  df <- (a$d + b$d)^2/(a$d^2/(a$h-1) + b$d^2/(b$h-1))
  c(t = t, df = df, p = 2*pt(-abs(t), df))
}
fy <- analyse_family(d2, "y", "g", estimand = "trimmed", n_perm = 0)$global
cat("\nYuen app: stat =", fy$Statistic, " p =", fy$P_value, "\n"); print(yuen_hand(parts$a, parts$b))

## Levene (mediana) y Shapiro sobre residuos
fit <- lm(y ~ g, data = d)
cat("\nShapiro residuos a mano p =", shapiro.test(resid(fit))$p.value, "\n")
z <- abs(d$y - ave(d$y, d$g, FUN = median))
cat("Brown-Forsythe a mano p =", anova(lm(z ~ d$g))[1, "Pr(>F)"], "\n")
print(fam$results$y$assumptions)

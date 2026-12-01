## ---------------------------------------------------------------------------
## fase_c_sim.R -- Fase C del plan de ampliación (PLAN_AMPLIACION.md):
## dosis–respuesta y correlación entre dos respuestas, con pocas unidades.
##
##   Rscript Developer/Numora/tests/simulation/fase_c/fase_c_sim.R
##       [--reps=2000] [--cores=N] [--out=fase_c_out.csv]
##
## A. Pendiente frente a la dosis. Dosis (0, 1, 2, 4) o (0, 0,5, 1, 2, 4), con
##    2, 3 o 5 unidades por dosis. La DE puede ser constante, crecer con la
##    dosis (×5 en la mayor) o triplicarse solo en la dosis 0. La relación es
##    nula, lineal o saturante (y = 1 - exp(-dosis)).
##    Métodos de la pendiente: MCO, MCO con errores HC2 y HC3, y la recta de
##    las medias por dosis (MCO sobre k medias, k - 2 gl).
##    Falta de ajuste (¿basta una recta?): la F clásica con error puro y una
##    F de Wald con errores HC3 sobre las desviaciones de la recta.
## B. Correlación entre dos respuestas, n = 5 a 20, ρ = 0 o 0,5, datos
##    normales o lognormales: IC de Pearson (z de Fisher) y de Spearman (z de
##    Fisher con la varianza de Fieller, 1,06 / (n - 3)), y la prueba de cada
##    uno.
##
## Mide: error de tipo I (objetivo 0,05), cobertura del IC del 95 % y
## potencia. Semilla fija por escenario.
## ---------------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
opt <- function(name, default) {
  hit <- grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[1]) else default
}
REPS <- as.integer(opt("reps", "2000"))
CORES <- as.integer(opt("cores", as.character(max(1L, parallel::detectCores() - 1L))))
here <- {
  a <- commandArgs(FALSE); f <- sub("^--file=", "", a[grepl("^--file=", a)])
  if (length(f)) dirname(normalizePath(f)) else getwd()
}
OUT <- opt("out", file.path(here, "fase_c_out.csv"))

gridA <- expand.grid(part = "A", doses = c("4", "5"), r = c(2L, 3L, 5L),
                     het = c("none", "grow", "zero"), shape = c("null", "linear", "sat"),
                     n = NA_integer_, rho = NA_real_, dist = NA_character_,
                     stringsAsFactors = FALSE)
gridB <- expand.grid(part = "B", doses = NA_character_, r = NA_integer_, het = NA_character_,
                     shape = NA_character_, n = c(5L, 8L, 12L, 20L), rho = c(0, 0.5),
                     dist = c("normal", "lognormal"), stringsAsFactors = FALSE)
grid <- rbind(gridA, gridB)
grid$id <- sprintf("C%03d", seq_len(nrow(grid)))

DOSES <- list("4" = c(0, 1, 2, 4), "5" = c(0, 0.5, 1, 2, 4))

## --- A: dose ------------------------------------------------------------------
sim_dose <- function(s) {
  dz <- DOSES[[s$doses]]
  x <- rep(dz, each = s$r)
  mu <- switch(s$shape, null = 0, linear = 0.5 * x, sat = 2 * (1 - exp(-x)))
  sd <- switch(s$het, none = 1, grow = 1 + x, zero = ifelse(x == 0, 3, 1))
  data.frame(x = x, y = mu + stats::rnorm(length(x), 0, sd))
}
true_slope <- function(s) {
  dz <- DOSES[[s$doses]]
  if (s$shape == "null") return(0)
  if (s$shape == "linear") return(0.5)
  # the slope the least-squares line converges to on these doses
  mu <- 2 * (1 - exp(-dz)); unname(stats::coef(stats::lm(mu ~ dz))[2])
}
hc_cov <- function(m, type) {
  X <- stats::model.matrix(m)[, !is.na(stats::coef(m)), drop = FALSE]
  u <- stats::residuals(m); h <- stats::hatvalues(m)
  w <- switch(type, HC2 = u^2 / (1 - h), HC3 = u^2 / (1 - h)^2)
  XtXi <- solve(crossprod(X))
  XtXi %*% crossprod(X * sqrt(w)) %*% XtXi
}
one_dose <- function(s) {
  d <- sim_dose(s)
  m <- stats::lm(y ~ x, d); df <- m$df.residual
  b <- unname(stats::coef(m)[2])
  se <- c(ols = sqrt(stats::vcov(m)[2, 2]),
          hc2 = sqrt(hc_cov(m, "HC2")[2, 2]),
          hc3 = sqrt(hc_cov(m, "HC3")[2, 2]))
  out <- data.frame(method = names(se), est = b, se = unname(se), df = df)
  mm <- stats::aggregate(y ~ x, d, mean)
  mg <- stats::lm(y ~ x, mm)
  out <- rbind(out, data.frame(method = "means", est = unname(stats::coef(mg)[2]),
                               se = sqrt(stats::vcov(mg)[2, 2]), df = mg$df.residual))
  # lack of fit: classical F against the cell means, and an HC3 Wald F on the
  # deviations from the line (y ~ x + factor(x), dropping the aliased terms)
  full <- stats::lm(y ~ factor(x), d)
  lof_f <- stats::anova(m, full)[["Pr(>F)"]][2]
  d$f <- factor(d$x)
  aug <- stats::lm(y ~ x + f, d)
  keep <- !is.na(stats::coef(aug))
  cf <- stats::coef(aug)[keep]
  dev <- grep("^f", names(cf))
  V <- hc_cov(aug, "HC3")
  dimnames(V) <- list(names(cf), names(cf))
  W <- tryCatch(drop(t(cf[dev]) %*% solve(V[dev, dev, drop = FALSE]) %*% cf[dev]),
                error = function(e) NA_real_)
  lof_w <- stats::pf(W / length(dev), length(dev), aug$df.residual, lower.tail = FALSE)
  # Welch: the slope of the unweighted dose means as a linear contrast, with
  # each dose's own variance and Satterthwaite df (welch_james_test() with one
  # row); the deviations from the line as k - 2 contrasts orthogonal to it
  st <- stats::aggregate(y ~ x, d, function(z) c(m = mean(z), v = stats::var(z), n = length(z)))
  mm2 <- st$y[, "m"]; vv <- st$y[, "v"]; nn <- st$y[, "n"]; xx <- st$x
  cvec <- (xx - mean(xx)) / sum((xx - mean(xx))^2)
  wj1 <- welch_james_test(mm2, vv, nn, matrix(cvec, nrow = 1))
  sev <- sqrt(sum(cvec^2 * vv / nn))
  out <- rbind(out, data.frame(method = "welch", est = sum(cvec * mm2), se = sev, df = wj1$df2))
  Q <- qr.Q(qr(cbind(1, xx)), complete = TRUE)[, -(1:2), drop = FALSE]
  lof_wj <- welch_james_test(mm2, vv, nn, t(Q))$p
  list(slope = out, lof = c(classic = lof_f, hc3 = lof_w, wj = lof_wj))
}

## --- B: correlation -------------------------------------------------------------
sim_cor <- function(s) {
  z1 <- stats::rnorm(s$n); z2 <- s$rho * z1 + sqrt(1 - s$rho^2) * stats::rnorm(s$n)
  if (s$dist == "lognormal") { z1 <- exp(z1); z2 <- exp(z2) }
  data.frame(a = z1, b = z2)
}
one_cor <- function(s) {
  d <- sim_cor(s); n <- nrow(d)
  r <- stats::cor(d$a, d$b); rs <- stats::cor(d$a, d$b, method = "spearman")
  z <- atanh(r); zs <- atanh(min(max(rs, -0.9999), 0.9999))
  q <- stats::qnorm(0.975)
  ci_p <- tanh(z + c(-1, 1) * q / sqrt(n - 3))
  ci_s <- tanh(zs + c(-1, 1) * q * sqrt(1.06 / (n - 3)))
  p_p <- stats::cor.test(d$a, d$b)$p.value
  p_s <- suppressWarnings(stats::cor.test(d$a, d$b, method = "spearman", exact = n < 10)$p.value)
  list(pearson = c(est = r, lo = ci_p[1], hi = ci_p[2], p = p_p),
       spearman = c(est = rs, lo = ci_s[1], hi = ci_s[2], p = p_s))
}
# the population Spearman correlation of these data, by a large sample
true_spearman <- function(s) {
  set.seed(1); big <- s; big$n <- 200000L; d <- sim_cor(big)
  stats::cor(d$a, d$b, method = "spearman")
}
true_pearson <- function(s) {
  if (s$dist == "normal") return(s$rho)
  set.seed(1); big <- s; big$n <- 200000L; d <- sim_cor(big); stats::cor(d$a, d$b)
}

run_scenario <- function(i, grid, reps) {
  s <- grid[i, ]
  set.seed(20261003 + 7919 * i)
  if (s$part == "A") {
    tb <- true_slope(s)
    res <- lapply(seq_len(reps), function(j) one_dose(s))
    sl <- do.call(rbind, lapply(res, `[[`, "slope"))
    q <- stats::qt(0.975, sl$df)
    sl$reject <- 2 * stats::pt(-abs(sl$est / sl$se), sl$df) < 0.05
    sl$cover <- abs(sl$est - tb) <= q * sl$se
    agg <- do.call(rbind, lapply(split(sl, sl$method), function(x) {
      data.frame(method = x$method[1], reject = mean(x$reject), cover = mean(x$cover))
    }))
    lof <- do.call(rbind, lapply(res, `[[`, "lof"))
    agg <- rbind(agg, data.frame(method = c("lof_classic", "lof_hc3", "lof_wj"),
                                 reject = colMeans(lof < 0.05, na.rm = TRUE), cover = NA))
  } else {
    tp <- true_pearson(s); ts <- true_spearman(s)
    set.seed(20261003 + 7919 * i)
    res <- lapply(seq_len(reps), function(j) one_cor(s))
    agg <- do.call(rbind, lapply(c("pearson", "spearman"), function(m) {
      x <- do.call(rbind, lapply(res, `[[`, m)); tr <- if (m == "pearson") tp else ts
      data.frame(method = m, reject = mean(x[, "p"] < 0.05),
                 cover = mean(x[, "lo"] <= tr & tr <= x[, "hi"]))
    }))
  }
  cbind(s[rep(1, nrow(agg)), ], agg, row.names = NULL)
}

# The Welch-James test of the application, as it is (Numora/R/stats_twoway.R).
local({
  src <- readLines(file.path(here, "..", "..", "..", "..", "..", "Numora", "R", "stats_twoway.R"),
                   encoding = "UTF-8")
  a <- grep("^welch_james_test <- function", src)
  b <- a + which(src[(a + 1):length(src)] == "}")[1]
  eval(parse(text = src[a:b]), envir = globalenv())
})
ONLY_A <- identical(opt("part", ""), "A")
if (ONLY_A) grid <- grid[grid$part == "A", ]

t0 <- Sys.time()
cl <- parallel::makePSOCKcluster(CORES)
parallel::clusterExport(cl, c("welch_james_test", "sim_dose", "true_slope", "hc_cov", "one_dose", "DOSES",
                              "sim_cor", "one_cor", "true_spearman", "true_pearson"))
res <- parallel::parLapplyLB(cl, seq_len(nrow(grid)), run_scenario, grid = grid, reps = REPS)
parallel::stopCluster(cl)
res <- do.call(rbind, res)
utils::write.csv(res, OUT, row.names = FALSE)
cat(sprintf("%d escenarios x %d réplicas, %.1f min -> %s\n", nrow(grid), REPS,
            as.numeric(difftime(Sys.time(), t0, units = "mins")), OUT))
wide <- function(x, value, key, meths) {
  x$key <- do.call(paste, x[key])
  w <- stats::reshape(x[c("key", "method", value)], idvar = "key", timevar = "method",
                      direction = "wide")
  names(w) <- sub(paste0("^", value, "\\."), "", names(w))
  w <- w[c("key", intersect(meths, names(w)))]
  w[-1] <- lapply(w[-1], function(v) sprintf("%.3f", v)); w
}
A <- res[res$part == "A", ]; B <- res[res$part == "B", ]
cat("\n## A. Pendiente: error de tipo I (dosis r het)\n")
print(wide(A[A$shape == "null", ], "reject", c("doses", "r", "het"), c("ols", "hc2", "hc3", "means", "welch")), row.names = FALSE)
cat("\n## A. Pendiente: cobertura (dosis r het forma)\n")
print(wide(A, "cover", c("doses", "r", "het", "shape"), c("ols", "hc2", "hc3", "means", "welch")), row.names = FALSE)
cat("\n## A. Pendiente: potencia con relación lineal\n")
print(wide(A[A$shape == "linear", ], "reject", c("doses", "r", "het"), c("ols", "hc2", "hc3", "means", "welch")), row.names = FALSE)
cat("\n## A. Falta de ajuste: tipo I (lineal) y potencia (saturante)\n")
print(wide(A[A$shape %in% c("linear", "sat"), ], "reject", c("doses", "r", "het", "shape"), c("lof_classic", "lof_hc3", "lof_wj")), row.names = FALSE)
if (!ONLY_A) {
cat("\n## B. Correlación: rechazo (n rho dist)\n")
print(wide(B, "reject", c("n", "rho", "dist"), c("pearson", "spearman")), row.names = FALSE)
cat("\n## B. Correlación: cobertura del IC 95 %\n")
print(wide(B, "cover", c("n", "rho", "dist"), c("pearson", "spearman")), row.names = FALSE)
}

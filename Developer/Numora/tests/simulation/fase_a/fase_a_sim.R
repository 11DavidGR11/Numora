## ---------------------------------------------------------------------------
## fase_a_sim.R -- Fase A del plan de ampliación (PLAN_AMPLIACION.md): ¿qué
## método compara las etapas de UN reactor sin dar p demasiado pequeñas?
##
##   Rscript Developer/Numora/tests/simulation/fase_a/fase_a_sim.R
##       [--reps=1000] [--cores=N] [--out=fase_a_out.csv]
##
## Un reactor, etapas seguidas, muestreos en estado estacionario. El proceso
## es continuo en el tiempo (el ruido de un día se parece al del anterior):
## autocorrelación de tiempo continuo, con ρ = la correlación entre dos
## muestreos separados 3 días (el intervalo típico). Entre etapas hay 10 días
## sin muestrear (la transición). Bajo la hipótesis nula, las etapas tienen la
## misma media.
##
## Métodos (todos sobre las mismas series):
##   naive     t de Welch sobre los muestreos, como si fueran independientes
##   gls       GLS, corCAR1(~ tiempo) y una varianza por etapa (varIdent),
##             REML, t con N - p grados de libertad (lo que da nlme)
##   gls_eq    el mismo GLS con una sola varianza
##   gls_neff  la estimación y el error de gls, con grados de libertad
##             sum(n_eff) - k, n_eff = n (1 - r) / (1 + r) y r la
##             correlación estimada entre muestreos consecutivos
##   gls_up    GLS con la correlación fijada en el extremo superior de su
##             intervalo del 90 % (intervals() de nlme): la varianza que
##             daría la autocorrelación más alta compatible con los datos;
##             t con N - p grados de libertad
##   gls_up_neff  gls_up con los grados de libertad del n efectivo de esa
##             correlación
##   batch     medias por lotes: cada etapa en 2 lotes (3 si n >= 12) de
##             muestreos seguidos; t de Welch sobre las medias de los lotes
##   nw        MCO con errores de Newey-West (Bartlett, retardo
##             floor(4 (N/100)^(2/9)) + 1), t con N - p grados de libertad
##
## Con tres etapas, todos los pares con Holm (error por familia) en gls,
## gls_neff y naive.
##
## Lo que mide: error de tipo I (objetivo 0,05), cobertura del IC del 95 % de
## la diferencia (objetivo 0,95), potencia con una diferencia de 1 DE
## marginal, anchura media del IC y la proporción de ajustes que fallan o dan
## una correlación en el límite (r > 0,95). Semilla fija por escenario: el
## resultado no depende del número de núcleos.
## ---------------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
opt <- function(name, default) {
  hit <- grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[1]) else default
}
REPS <- as.integer(opt("reps", "1000"))
CORES <- as.integer(opt("cores", as.character(max(1L, parallel::detectCores() - 1L))))
here <- {
  a <- commandArgs(FALSE); f <- sub("^--file=", "", a[grepl("^--file=", a)])
  if (length(f)) dirname(normalizePath(f)) else getwd()
}
OUT <- opt("out", file.path(here, "fase_a_out.csv"))

## --- Escenarios -------------------------------------------------------------
grid2 <- expand.grid(k = 2L, n = c(4L, 6L, 8L, 12L, 20L),
                     rho = c(0, 0.3, 0.6, 0.8), spacing = c("reg", "irr"),
                     sdr = c(1, 2), delta = 0, drift = 0,
                     stringsAsFactors = FALSE)
grid3 <- expand.grid(k = 3L, n = c(6L, 12L), rho = c(0.3, 0.6),
                     spacing = "irr", sdr = c(1, 2), delta = 0, drift = 0,
                     stringsAsFactors = FALSE)
gridp <- expand.grid(k = 2L, n = c(6L, 8L, 12L), rho = c(0.3, 0.6),
                     spacing = "irr", sdr = 1, delta = 1, drift = 0,
                     stringsAsFactors = FALSE)
# A slow drift and no stage effect: every method "finds" the drift, which is
# what the confounding warning of the application is for.
gridd <- expand.grid(k = 2L, n = 8L, rho = 0.6, spacing = "irr", sdr = 1,
                     delta = 0, drift = c(0.01, 0.03), stringsAsFactors = FALSE)
grid <- rbind(grid2, grid3, gridp, gridd)
grid$id <- sprintf("A%03d", seq_len(nrow(grid)))

## --- Una serie --------------------------------------------------------------
sim_series <- function(s) {
  k <- s$k; n <- s$n
  times <- numeric(0); stage <- integer(0); t0 <- 0
  for (j in seq_len(k)) {
    gaps <- if (s$spacing == "reg") rep(3, n - 1) else stats::runif(n - 1, 1, 5)
    tt <- t0 + c(0, cumsum(gaps))
    times <- c(times, tt); stage <- c(stage, rep(j, n))
    t0 <- max(tt) + 10
  }
  # Continuous-time AR(1): correlation rho per 3 days, unit marginal variance.
  phi_day <- if (s$rho > 0) s$rho^(1 / 3) else 0
  e <- numeric(length(times)); e[1] <- stats::rnorm(1)
  for (i in seq_along(times)[-1]) {
    a <- phi_day^(times[i] - times[i - 1])
    e[i] <- a * e[i - 1] + sqrt(1 - a^2) * stats::rnorm(1)
  }
  sd_stage <- c(1, s$sdr, 1)[stage]                 # stage 2 more variable
  mu <- c(0, s$delta, 0)[stage]
  data.frame(y = mu + sd_stage * e + s$drift * times,
             stage = factor(stage), t = times)
}

## --- Métodos ----------------------------------------------------------------
pair_names <- function(k) {
  cb <- utils::combn(k, 2); paste0(cb[2, ], "-", cb[1, ])
}

# Estimate, SE and df of every pairwise difference from a fitted GLS.
gls_pairs <- function(m, k, df_fun) {
  b <- stats::coef(m); V <- stats::vcov(m)
  cb <- utils::combn(k, 2)
  out <- lapply(seq_len(ncol(cb)), function(j) {
    L <- numeric(k); a <- cb[1, j]; z <- cb[2, j]
    if (z > 1) L[z] <- 1
    if (a > 1) L[a] <- -1
    c(est = sum(L * b), se = sqrt(drop(t(L) %*% V %*% L)))
  })
  r <- do.call(rbind, out); data.frame(r, df = df_fun)
}

fit_gls <- function(d, vary, phi = NULL) {
  cs <- if (is.null(phi)) nlme::corCAR1(form = ~ t) else
    nlme::corCAR1(value = phi, form = ~ t, fixed = TRUE)
  tryCatch(suppressWarnings(nlme::gls(
    y ~ stage, data = d,
    correlation = cs,
    weights = if (vary) nlme::varIdent(form = ~ 1 | stage) else NULL,
    method = "REML", control = nlme::glsControl(maxIter = 100, msMaxIter = 100))),
    error = function(e) NULL)
}

# Correlation between consecutive samplings implied by the fitted CAR(1).
r_consecutive <- function(m, d) {
  phi <- stats::coef(m$modelStruct$corStruct, unconstrained = FALSE)
  gap <- stats::median(diff(d$t)[diff(as.integer(d$stage)) == 0])
  unname(phi^gap)
}

welch_pairs <- function(y, g) {
  k <- nlevels(g); cb <- utils::combn(k, 2)
  r <- lapply(seq_len(ncol(cb)), function(j) {
    a <- y[g == levels(g)[cb[1, j]]]; z <- y[g == levels(g)[cb[2, j]]]
    va <- stats::var(a) / length(a); vz <- stats::var(z) / length(z)
    se <- sqrt(va + vz)
    df <- (va + vz)^2 / (va^2 / (length(a) - 1) + vz^2 / (length(z) - 1))
    c(est = mean(z) - mean(a), se = se, df = df)
  })
  as.data.frame(do.call(rbind, r))
}

batch_means <- function(d) {
  b <- if (min(table(d$stage)) >= 12) 3L else 2L
  out <- lapply(split(d, d$stage), function(x) {
    lot <- cut(seq_len(nrow(x)), b, labels = FALSE)
    data.frame(y = tapply(x$y, lot, mean), stage = x$stage[1])
  })
  out <- do.call(rbind, out); out$stage <- factor(out$stage, levels = levels(d$stage))
  welch_pairs(out$y, out$stage)
}

newey_west <- function(d) {
  X <- stats::model.matrix(~ stage, d); y <- d$y
  N <- nrow(X); p <- ncol(X)
  XtXi <- solve(crossprod(X)); b <- drop(XtXi %*% crossprod(X, y))
  u <- drop(y - X %*% b); L <- floor(4 * (N / 100)^(2 / 9)) + 1
  S <- crossprod(X * u)
  for (l in seq_len(L)) {
    w <- 1 - l / (L + 1)
    G <- crossprod(X[(l + 1):N, , drop = FALSE] * u[(l + 1):N],
                   X[1:(N - l), , drop = FALSE] * u[1:(N - l)])
    S <- S + w * (G + t(G))
  }
  V <- XtXi %*% S %*% XtXi * N / (N - p)
  k <- nlevels(d$stage); cb <- utils::combn(k, 2)
  r <- lapply(seq_len(ncol(cb)), function(j) {
    Lv <- numeric(k); a <- cb[1, j]; z <- cb[2, j]
    if (z > 1) Lv[z] <- 1
    if (a > 1) Lv[a] <- -1
    c(est = sum(Lv * b), se = sqrt(drop(t(Lv) %*% V %*% Lv)), df = N - p)
  })
  as.data.frame(do.call(rbind, r))
}

one_rep <- function(s) {
  d <- sim_series(s); k <- s$k
  truth <- c(0, s$delta, 0)[utils::combn(k, 2)[2, ]] - c(0, s$delta, 0)[utils::combn(k, 2)[1, ]]
  res <- list()
  res$naive <- welch_pairs(d$y, d$stage)
  m <- fit_gls(d, TRUE)
  fail <- is.null(m); rb <- NA_real_
  if (!fail) {
    N <- nrow(d)
    res$gls <- gls_pairs(m, k, N - k)
    rb <- r_consecutive(m, d)
    neff <- sum(table(d$stage) * (1 - rb) / (1 + rb))
    res$gls_neff <- gls_pairs(m, k, max(1, neff - k))
    up <- tryCatch(nlme::intervals(m, which = "var-cov", level = 0.90)$corStruct["Phi", "upper"],
                   error = function(e) NA_real_)
    phi_hat <- stats::coef(m$modelStruct$corStruct, unconstrained = FALSE)
    up <- if (is.na(up)) NA_real_ else min(max(up, phi_hat), 0.9999)
    mu <- if (!is.na(up)) fit_gls(d, TRUE, phi = up)
    if (!is.null(mu)) {
      res$gls_up <- gls_pairs(mu, k, N - k)
      r_up <- r_consecutive(mu, d)
      neff_up <- sum(table(d$stage) * (1 - r_up) / (1 + r_up))
      res$gls_up_neff <- gls_pairs(mu, k, max(1, neff_up - k))
    }
  }
  m2 <- fit_gls(d, FALSE)
  if (!is.null(m2)) res$gls_eq <- gls_pairs(m2, k, nrow(d) - k)
  res$batch <- batch_means(d)
  res$nw <- newey_west(d)
  out <- lapply(names(res), function(meth) {
    r <- res[[meth]]
    p <- 2 * stats::pt(-abs(r$est / r$se), r$df)
    q <- stats::qt(0.975, r$df)
    padj <- stats::p.adjust(p, "holm")
    data.frame(method = meth, pair = seq_len(nrow(r)),
               reject = p < 0.05, reject_holm = padj < 0.05,
               cover = abs(r$est - truth) <= q * r$se,
               width = 2 * q * r$se, truth = truth)
  })
  out <- do.call(rbind, out)
  out$gls_fail <- fail; out$r_boundary <- !is.na(rb) && rb > 0.95
  out
}

run_scenario <- function(i, grid, reps) {
  s <- grid[i, ]
  set.seed(20261001 + 7919 * i)
  r <- do.call(rbind, lapply(seq_len(reps), function(j) cbind(rep = j, one_rep(s))))
  agg <- do.call(rbind, lapply(split(r, r$method), function(x) {
    fam <- tapply(x$reject_holm, x$rep, any)
    data.frame(method = x$method[1],
               reject = mean(x$reject[x$pair == 1]),
               fwer = if (s$k > 2) mean(fam) else NA_real_,
               cover = mean(x$cover[x$pair == 1]),
               width = stats::median(x$width[x$pair == 1], na.rm = TRUE),
               n_reps = length(unique(x$rep)))
  }))
  cbind(s[rep(1, nrow(agg)), ], agg,
        gls_fail = mean(tapply(r$gls_fail, r$rep, `[`, 1)),
        r_boundary = mean(tapply(r$r_boundary, r$rep, `[`, 1)),
        row.names = NULL)
}

t0 <- Sys.time()
cl <- parallel::makePSOCKcluster(CORES)
parallel::clusterExport(cl, setdiff(ls(), "cl"))
res <- parallel::parLapplyLB(cl, seq_len(nrow(grid)), run_scenario, grid = grid, reps = REPS)
parallel::stopCluster(cl)
res <- do.call(rbind, res)
utils::write.csv(res, OUT, row.names = FALSE)
cat(sprintf("%d escenarios x %d réplicas, %.1f min, %d núcleos -> %s\n",
            nrow(grid), REPS, as.numeric(difftime(Sys.time(), t0, units = "mins")),
            CORES, OUT))

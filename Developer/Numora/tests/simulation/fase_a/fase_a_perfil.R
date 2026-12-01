## ---------------------------------------------------------------------------
## fase_a_perfil.R -- tercera ronda de la fase A: la autocorrelación fijada en
## el extremo superior de su intervalo de verosimilitud perfilada, a varios
## niveles, con las funciones de la app (reactor_fit(), reactor_rho(),
## reactor_contrasts() de Numora/R/stats_reactor.R).
##
##   Rscript Developer/Numora/tests/simulation/fase_a/fase_a_perfil.R
##       [--reps=500] [--cores=N] [--out=fase_a_perfil.csv]
##
## La correlación entre muestreos seguidos, estimada con pocos muestreos, sale
## baja (la REML la subestima) y el GLS con la estimada da p demasiado
## pequeños (rondas 1 y 2). Aquí se prueba a fijarla en el límite superior del
## intervalo de perfil al 50, 75 y 90 % (la verosimilitud se evalúa una vez en
## una rejilla de correlaciones y los tres límites salen de la misma
## rejilla). t con N - k grados de libertad. Mismas series que fase_a_sim.R.
## ---------------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
opt <- function(name, default) {
  hit <- grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[1]) else default
}
REPS <- as.integer(opt("reps", "500"))
CORES <- as.integer(opt("cores", as.character(max(1L, parallel::detectCores() - 1L))))
here <- {
  a <- commandArgs(FALSE); f <- sub("^--file=", "", a[grepl("^--file=", a)])
  if (length(f)) dirname(normalizePath(f)) else getwd()
}
OUT <- opt("out", file.path(here, "fase_a_perfil.csv"))
ROOT <- normalizePath(file.path(here, "..", "..", "..", "..", "..", "Numora"), winslash = "/")
LEVELS <- c(p50 = 0.50, p75 = 0.75, p90 = 0.90)
GRID <- c(seq(0.02, 0.9, by = 0.04), 0.93, 0.96, 0.99)

grid <- rbind(
  expand.grid(k = 2L, n = c(6L, 8L, 12L, 20L), rho = c(0, 0.3, 0.6, 0.8),
              spacing = c("reg", "irr"), sdr = 1, delta = 0, drift = 0,
              stringsAsFactors = FALSE),
  expand.grid(k = 2L, n = c(8L, 12L), rho = c(0.3, 0.6), spacing = "irr",
              sdr = 2, delta = 0, drift = 0, stringsAsFactors = FALSE),
  expand.grid(k = 3L, n = c(6L, 12L), rho = c(0.3, 0.6), spacing = "irr",
              sdr = 1, delta = 0, drift = 0, stringsAsFactors = FALSE),
  expand.grid(k = 2L, n = c(6L, 8L, 12L, 20L), rho = c(0.3, 0.6), spacing = "irr",
              sdr = 1, delta = 1, drift = 0, stringsAsFactors = FALSE))
grid$id <- sprintf("F%03d", seq_len(nrow(grid)))

sim_series <- function(s) {
  k <- s$k; n <- s$n
  times <- numeric(0); stage <- integer(0); t0 <- 0
  for (j in seq_len(k)) {
    gaps <- if (s$spacing == "reg") rep(3, n - 1) else stats::runif(n - 1, 1, 5)
    tt <- t0 + c(0, cumsum(gaps))
    times <- c(times, tt); stage <- c(stage, rep(j, n))
    t0 <- max(tt) + 10
  }
  phi_day <- if (s$rho > 0) s$rho^(1 / 3) else 0
  e <- numeric(length(times)); e[1] <- stats::rnorm(1)
  for (i in seq_along(times)[-1]) {
    a <- phi_day^(times[i] - times[i - 1])
    e[i] <- a * e[i - 1] + sqrt(1 - a^2) * stats::rnorm(1)
  }
  sd_stage <- c(1, s$sdr, 1)[stage]
  mu <- c(0, s$delta, 0)[stage]
  data.frame(y = mu + sd_stage * e + s$drift * times,
             stage = factor(paste("E", stage)), t = times)
}

one_rep <- function(s) {
  d <- sim_series(s); k <- s$k
  lv <- levels(d$stage)
  cb <- utils::combn(k, 2)
  pairs <- data.frame(a = lv[cb[1, ]], b = lv[cb[2, ]], stringsAsFactors = FALSE)
  truth <- c(0, s$delta, 0)[cb[2, ]] - c(0, s$delta, 0)[cb[1, ]]
  N <- nrow(d); df <- N - k
  out <- list()
  add <- function(meth, fit) {
    if (is.null(fit)) return()
    cc <- reactor_contrasts(fit, lv, pairs)
    p <- 2 * stats::pt(-abs(cc$est / cc$se), df)
    q <- stats::qt(0.975, df)
    out[[meth]] <<- data.frame(method = meth, pair = seq_len(nrow(cc)),
                               p = p, cover = abs(cc$est - truth) <= q * cc$se,
                               width = 2 * q * cc$se)
  }
  fit <- reactor_fit(d$y, d$stage, d$t)
  # As in the app: no fit, or a correlation above REACTOR_RHO_MAX, gives no
  # p-value (counted as "not rejected", left out of the coverage).
  r <- if (!is.null(fit)) reactor_rho(fit, d$stage, d$t)
  if (is.null(fit) || r$rho > REACTOR_RHO_MAX) {
    return(do.call(rbind, lapply(c("gls", names(LEVELS)), function(m) {
      data.frame(method = m, pair = seq_len(nrow(pairs)), p = 1, cover = NA,
                 width = NA_real_, rho_hat = if (is.null(r)) NA_real_ else r$rho)
    })))
  }
  add("gls", fit)
  ll_hat <- as.numeric(stats::logLik(fit))
  g <- GRID[GRID > r$rho]
  ll <- vapply(g, function(rr) {
    m <- reactor_fit(d$y, d$stage, d$t, phi = rr^(1 / r$gap))
    if (is.null(m)) NA_real_ else as.numeric(stats::logLik(m))
  }, numeric(1))
  for (nm in names(LEVELS)) {
    crit <- stats::qchisq(LEVELS[[nm]], 1) / 2
    ok <- !is.na(ll) & (ll_hat - ll) <= crit
    # the largest grid correlation still inside, or the estimate itself
    up <- if (any(ok)) max(g[ok]) else max(r$rho, 1e-4)
    add(nm, reactor_fit(d$y, d$stage, d$t, phi = up^(1 / r$gap)))
  }
  res <- do.call(rbind, out)
  res$rho_hat <- r$rho
  res
}

run_scenario <- function(i, grid, reps, root) {
  if (!exists("reactor_fit", mode = "function")) {
    owd <- setwd(root); on.exit(setwd(owd))
    source(file.path("R", "deps.R"), encoding = "UTF-8")
    suppressMessages(load_app_sources("R"))
  }
  s <- grid[i, ]
  set.seed(20261001 + 7919 * i)
  r <- do.call(rbind, lapply(seq_len(reps), function(j) {
    x <- one_rep(s); if (is.null(x)) NULL else cbind(rep = j, x)
  }))
  agg <- do.call(rbind, lapply(split(r, r$method), function(x) {
    padj <- stats::ave(x$p, x$rep, FUN = function(p) stats::p.adjust(p, "holm"))
    data.frame(method = x$method[1],
               reject = mean(x$p[x$pair == 1] < 0.05),
               fwer = if (s$k > 2) mean(tapply(padj < 0.05, x$rep, any)) else NA_real_,
               cover = mean(x$cover[x$pair == 1], na.rm = TRUE),
               width = stats::median(x$width[x$pair == 1], na.rm = TRUE),
               no_p = mean(is.na(x$cover[x$pair == 1])),
               n_ok = length(unique(x$rep)))
  }))
  cbind(s[rep(1, nrow(agg)), ], agg,
        rho_hat_median = stats::median(tapply(r$rho_hat, r$rep, `[`, 1)),
        row.names = NULL)
}

t0 <- Sys.time()
cl <- parallel::makePSOCKcluster(CORES)
parallel::clusterExport(cl, c("sim_series", "one_rep", "LEVELS", "GRID"))
res <- parallel::parLapplyLB(cl, seq_len(nrow(grid)), run_scenario, grid = grid,
                             reps = REPS, root = ROOT)
parallel::stopCluster(cl)
res <- do.call(rbind, res)
utils::write.csv(res, OUT, row.names = FALSE)
cat(sprintf("%d escenarios x %d réplicas, %.1f min -> %s\n", nrow(grid), REPS,
            as.numeric(difftime(Sys.time(), t0, units = "mins")), OUT))
wide <- function(x, value) {
  x$key <- paste(x$k, x$n, x$rho, x$spacing, x$sdr, x$delta)
  w <- stats::reshape(x[c("key", "method", value)], idvar = "key", timevar = "method",
                      direction = "wide")
  names(w) <- sub(paste0("^", value, "\\."), "", names(w))
  w[c("key", intersect(c("gls", names(LEVELS)), names(w)))]
}
fmt <- function(w) { w[-1] <- lapply(w[-1], function(v) sprintf("%.3f", v)); w }
cat("\n## Error de tipo I (k n rho spacing sdr delta)\n")
print(fmt(wide(res[res$delta == 0 & res$k == 2, ], "reject")), row.names = FALSE)
cat("\n## Cobertura\n")
print(fmt(wide(res[res$delta == 0 & res$k == 2, ], "cover")), row.names = FALSE)
cat("\n## Tres etapas: error por familia\n")
print(fmt(wide(res[res$k == 3, ], "fwer")), row.names = FALSE)
cat("\n## Potencia con 1 DE\n")
print(fmt(wide(res[res$delta == 1, ], "reject")), row.names = FALSE)
cat("\n## Anchura mediana del IC con 1 DE\n")
print(fmt(wide(res[res$delta == 1, ], "width")), row.names = FALSE)

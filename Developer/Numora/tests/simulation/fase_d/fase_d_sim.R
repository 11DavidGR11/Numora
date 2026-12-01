## ---------------------------------------------------------------------------
## fase_d_sim.R -- fase D, entrega 1: la misma unidad en dos o más
## condiciones (antes y después). Compara los métodos candidatos antes de
## escribir el motor (Developer/Numora/PLAN_AMPLIACION.md).
##
##   Rscript Developer/Numora/tests/simulation/fase_d/fase_d_sim.R
##       [--reps=10000] [--cores=N] [--out=fase_d_out.csv]
##
## Los datos: n unidades, k condiciones (2 o 3). Cada unidad tiene su nivel
## (correlación rho entre condiciones) y, en cada condición distinta de la
## primera, un cambio propio d_i con media delta. La distribución del cambio:
##   normal     d ~ N(delta, 1)
##   t3         d ~ delta + t con 3 gl, escalada a DE 1
##   asim       d ~ delta + lognormal(0, 1) centrada en su media, DE 1
##   contam     d ~ delta + N(0, 1) y, con prob. 0,1, N(0, 5)
## Métodos, sobre el par de condiciones 1 y 2:
##   t          t pareado sobre las diferencias
##   wil        Wilcoxon de rangos con signo, exacto, IC de Hodges-Lehmann
##   tr         media recortada al 20 % de las diferencias (Tukey-McLaughlin)
##   ing        Welch de dos grupos, como si las unidades fueran distintas
## Con k = 3, además, el error por familia de los tres pares con Holm (t).
## La verdad de cada estimando (media, pseudomediana, media recortada) se
## calcula una vez con 2e6 valores.
## ---------------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
opt <- function(name, default) {
  hit <- grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[1]) else default
}
REPS <- as.integer(opt("reps", "10000"))
CORES <- as.integer(opt("cores", as.character(max(1L, parallel::detectCores() - 1L))))
here <- {
  a <- commandArgs(FALSE); f <- sub("^--file=", "", a[grepl("^--file=", a)])
  if (length(f)) dirname(normalizePath(f)) else getwd()
}
OUT <- opt("out", file.path(here, "fase_d_out.csv"))

grid <- rbind(
  expand.grid(n = c(3L, 4L, 5L, 6L, 8L, 10L, 15L), k = c(2L, 3L),
              dist = c("normal", "t3", "asim", "contam"), rho = c(0.2, 0.8),
              delta = 0, stringsAsFactors = FALSE),
  expand.grid(n = c(3L, 4L, 5L, 6L, 8L, 10L, 15L), k = 2L, dist = "normal",
              rho = c(0.2, 0.8), delta = 1, stringsAsFactors = FALSE))
grid$id <- sprintf("D%03d", seq_len(nrow(grid)))

rchange <- function(m, dist) {
  switch(dist,
    normal = stats::rnorm(m),
    t3     = stats::rt(m, 3) / sqrt(3),
    asim   = (stats::rlnorm(m) - exp(0.5)) / sqrt((exp(1) - 1) * exp(1)),
    contam = stats::rnorm(m, 0, ifelse(stats::runif(m) < 0.1, 5, 1)))
}

TR <- 0.2
trim_one <- function(d, conf = 0.95) {
  n <- length(d); g <- floor(TR * n); h <- n - 2 * g
  if (h < 2) return(c(NA, NA, NA))
  s <- sort(d); tm <- mean(s[(g + 1):(n - g)])
  w <- pmin(pmax(s, s[g + 1]), s[n - g])
  se <- stats::sd(w) / ((1 - 2 * TR) * sqrt(n))
  q <- stats::qt(1 - (1 - conf) / 2, h - 1)
  c(tm - q * se, tm + q * se, 2 * stats::pt(-abs(tm / se), h - 1))
}

truths <- function() {
  set.seed(1)
  out <- lapply(c("normal", "t3", "asim", "contam"), function(ds) {
    x <- rchange(2e6, ds)
    s <- sort(x); n <- length(s); g <- floor(TR * n)
    # pseudomediana: mediana de (X + X') / 2
    hl <- stats::median((x[1:1e6] + x[1e6 + 1:1e6]) / 2)
    c(mean = 0, hl = hl, tr = mean(s[(g + 1):(n - g)]))
  })
  names(out) <- c("normal", "t3", "asim", "contam")
  out
}

run_scenario <- function(i, grid, reps, truth) {
  s <- grid[i, ]
  set.seed(20261001 + 7919 * i)
  tv <- unlist(truth[[s$dist]]) + s$delta
  r <- t(vapply(seq_len(reps), function(j) {
    u <- stats::rnorm(s$n, 0, sqrt(s$rho))
    y1 <- u + stats::rnorm(s$n, 0, sqrt(1 - s$rho))
    y2 <- y1 + s$delta + rchange(s$n, s$dist)
    y3 <- y1 + rchange(s$n, s$dist)
    d <- y2 - y1
    tt <- stats::t.test(d)
    wl <- suppressWarnings(stats::wilcox.test(d, exact = TRUE, conf.int = TRUE))
    wl_conf <- attr(wl$conf.int, "conf.level")
    tr <- trim_one(d)
    ing <- stats::t.test(y2, y1)
    fw <- if (s$k == 3) {
      p <- c(stats::t.test(y2 - y1)$p.value, stats::t.test(y3 - y1)$p.value,
             stats::t.test(y3 - y2)$p.value)
      # verdad: solo 2 - 1 tiene efecto (delta); con delta = 0 ninguno
      any(stats::p.adjust(p, "holm")[if (s$delta == 0) 1:3 else 2] < 0.05)
    } else NA
    c(t_rej = tt$p.value < 0.05,
      t_cov = tt$conf.int[1] <= s$delta & s$delta <= tt$conf.int[2],
      w_rej = wl$p.value < 0.05,
      w_cov = unname(wl$conf.int[1] <= tv["hl"] & tv["hl"] <= wl$conf.int[2]),
      w_conf = wl_conf,
      tr_rej = isTRUE(tr[3] < 0.05),
      tr_cov = isTRUE(unname(tr[1] <= tv["tr"] & tv["tr"] <= tr[2])),
      ing_rej = ing$p.value < 0.05,
      ing_cov = ing$conf.int[1] <= s$delta & s$delta <= ing$conf.int[2],
      fwer = fw)
  }, numeric(10)))
  cbind(s, as.data.frame(t(colMeans(r, na.rm = TRUE))),
        truth_hl = unname(tv["hl"]), truth_tr = unname(tv["tr"]), row.names = NULL)
}

t0 <- Sys.time()
truth <- truths()
cl <- parallel::makePSOCKcluster(CORES)
parallel::clusterExport(cl, c("rchange", "trim_one", "TR"))
res <- parallel::parLapplyLB(cl, seq_len(nrow(grid)), run_scenario, grid = grid,
                             reps = REPS, truth = truth)
parallel::stopCluster(cl)
res <- do.call(rbind, res)
utils::write.csv(res, OUT, row.names = FALSE)
cat(sprintf("%d escenarios x %d réplicas, %.1f min -> %s\n", nrow(grid), REPS,
            as.numeric(difftime(Sys.time(), t0, units = "mins")), OUT))
num <- c("t_rej", "t_cov", "w_rej", "w_cov", "w_conf", "tr_rej", "tr_cov",
         "ing_rej", "ing_cov", "fwer")
show <- res[c("n", "k", "dist", "rho", "delta", num)]
show[num] <- lapply(show[num], function(v) sprintf("%.3f", v))
print(show, row.names = FALSE)

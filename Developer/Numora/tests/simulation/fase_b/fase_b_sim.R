## ---------------------------------------------------------------------------
## fase_b_sim.R -- Fase B del plan de ampliación (PLAN_AMPLIACION.md): ¿cómo
## comparar tratamientos montados en bloques (inóculos, tandas, días) sin dar
## p demasiado pequeños ni tirar la precisión que da el bloque?
##
##   Rscript Developer/Numora/tests/simulation/fase_b/fase_b_sim.R
##       [--reps=1000] [--cores=N] [--out=fase_b_out.csv]
##
## Diseño: 3 tratamientos (el primero, control) en b bloques, r unidades por
## tratamiento y bloque. y = tratamiento + bloque + error. El efecto de
## bloque es aleatorio con DE `sb` (en unidades de la DE del error). El error
## puede tener la misma DE en todo, el triple en un tratamiento o el triple
## en un bloque. Bajo la nula los tratamientos no difieren.
##
## Métodos (sobre los mismos datos), contraste T2 - T1 y los tres pares:
##   welch     t de Welch ignorando el bloque (lo que hace hoy Numora)
##   ols       MCO aditivo y ~ trt + bloque, t con los gl residuales
##   ols_hc3   el mismo MCO con errores HC3 (robustos a varianzas distintas)
##   gls_vi    GLS aditivo con una varianza por tratamiento (varIdent), REML
##   gls_vi2   GLS aditivo con una varianza por tratamiento y bloque
##   lme       bloque aleatorio (nlme::lme), t con los gl de nlme
##
## Mide: error de tipo I del contraste T2 - T1 (objetivo 0,05), error por
## familia de los tres pares con Holm (≤ 0,05), cobertura del IC 95 % y
## potencia con 1 DE de diferencia en T2 y T3. Semilla fija por escenario.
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
OUT <- opt("out", file.path(here, "fase_b_out.csv"))

grid <- rbind(
  expand.grid(b = c(2L, 3L, 4L), r = c(1L, 2L, 3L), sb = c(0, 1, 3),
              het = c("none", "trt", "block"), delta = 0,
              stringsAsFactors = FALSE),
  expand.grid(b = c(2L, 3L, 4L), r = c(1L, 2L, 3L), sb = c(1, 3), het = "none",
              delta = 1, stringsAsFactors = FALSE))
grid$id <- sprintf("B%03d", seq_len(nrow(grid)))

sim_data <- function(s) {
  trt <- factor(rep(c("T1", "T2", "T3"), each = s$b * s$r))
  blk <- factor(rep(rep(paste0("B", seq_len(s$b)), each = s$r), 3))
  be <- stats::rnorm(s$b, 0, s$sb)[as.integer(blk)]
  sd <- switch(s$het, none = 1,
               trt = c(1, 1, 3)[as.integer(trt)],
               block = ifelse(as.integer(blk) == s$b, 3, 1))
  mu <- c(0, s$delta, s$delta)[as.integer(trt)]
  data.frame(y = mu + be + stats::rnorm(length(trt), 0, sd), trt = trt, blk = blk)
}

pairs3 <- list(c("T1", "T2"), c("T1", "T3"), c("T2", "T3"))

contr <- function(b, V, df, a, z, lv) {
  L <- setNames(numeric(length(b)), names(b))
  if (z != lv[1]) L[paste0("trt", z)] <- 1
  if (a != lv[1]) L[paste0("trt", a)] <- L[paste0("trt", a)] - 1
  est <- sum(L * b); se <- sqrt(drop(t(L) %*% V %*% L))
  c(est = est, se = se, df = df)
}

fit_methods <- function(d) {
  lv <- levels(d$trt); out <- list()
  # Welch on the treatments, ignoring the block
  out$welch <- t(vapply(pairs3, function(p) {
    a <- d$y[d$trt == p[1]]; z <- d$y[d$trt == p[2]]
    va <- stats::var(a) / length(a); vz <- stats::var(z) / length(z)
    c(est = mean(z) - mean(a), se = sqrt(va + vz),
      df = (va + vz)^2 / (va^2 / (length(a) - 1) + vz^2 / (length(z) - 1)))
  }, numeric(3)))
  m <- stats::lm(y ~ trt + blk, d)
  b <- stats::coef(m); dfr <- m$df.residual
  if (dfr > 0) {
    out$ols <- t(vapply(pairs3, function(p) contr(b, stats::vcov(m), dfr, p[1], p[2], lv), numeric(3)))
    X <- stats::model.matrix(m); u <- stats::residuals(m)
    h <- stats::hatvalues(m); XtXi <- solve(crossprod(X))
    ok <- h < 1 - 1e-8
    if (all(ok)) {
      Vh <- XtXi %*% crossprod(X * (u / (1 - h))) %*% XtXi
      out$ols_hc3 <- t(vapply(pairs3, function(p) contr(b, Vh, dfr, p[1], p[2], lv), numeric(3)))
    }
  }
  fit_gls <- function(w) tryCatch(suppressWarnings(nlme::gls(y ~ trt + blk, d, weights = w,
                                                             method = "REML")),
                                  error = function(e) NULL)
  g1 <- fit_gls(nlme::varIdent(form = ~ 1 | trt))
  if (!is.null(g1)) {
    out$gls_vi <- t(vapply(pairs3, function(p) contr(stats::coef(g1), stats::vcov(g1),
                                                     nrow(d) - length(stats::coef(g1)),
                                                     p[1], p[2], lv), numeric(3)))
  }
  if (s_r(d) >= 2) {
    g2 <- fit_gls(nlme::varIdent(form = ~ 1 | trt * blk))
    if (!is.null(g2)) {
      out$gls_vi2 <- t(vapply(pairs3, function(p) contr(stats::coef(g2), stats::vcov(g2),
                                                        nrow(d) - length(stats::coef(g2)),
                                                        p[1], p[2], lv), numeric(3)))
    }
  }
  if (nlevels(d$blk) >= 3) {
    l <- tryCatch(suppressWarnings(nlme::lme(y ~ trt, random = ~ 1 | blk, data = d,
                                             method = "REML")), error = function(e) NULL)
    if (!is.null(l)) {
      bf <- nlme::fixef(l); dfl <- unname(l$fixDF$X[2])
      out$lme <- t(vapply(pairs3, function(p) contr(bf, stats::vcov(l), dfl, p[1], p[2], lv),
                          numeric(3)))
    }
  }
  out
}
s_r <- function(d) min(table(d$trt, d$blk))

run_scenario <- function(i, grid, reps) {
  s <- grid[i, ]
  set.seed(20261002 + 7919 * i)
  truth <- c(s$delta, s$delta, 0)          # T2-T1, T3-T1, T3-T2
  rows <- lapply(seq_len(reps), function(j) {
    d <- sim_data(s)
    ms <- fit_methods(d)
    do.call(rbind, lapply(names(ms), function(nm) {
      x <- ms[[nm]]
      p <- 2 * stats::pt(-abs(x[, "est"] / x[, "se"]), x[, "df"])
      q <- stats::qt(0.975, x[, "df"])
      data.frame(rep = j, method = nm, pair = 1:3, p = p,
                 padj = stats::p.adjust(p, "holm"),
                 cover = abs(x[, "est"] - truth) <= q * x[, "se"],
                 width = 2 * q * x[, "se"])
    }))
  })
  r <- do.call(rbind, rows)
  agg <- do.call(rbind, lapply(split(r, r$method), function(x) {
    first <- x[x$pair == 1, ]
    data.frame(method = x$method[1], reject = mean(first$p < 0.05),
               fwer = mean(tapply(x$padj < 0.05, x$rep, any)),
               cover = mean(first$cover), width = stats::median(first$width),
               n_ok = nrow(first))
  }))
  cbind(s[rep(1, nrow(agg)), ], agg, row.names = NULL)
}

t0 <- Sys.time()
cl <- parallel::makePSOCKcluster(CORES)
parallel::clusterExport(cl, c("sim_data", "fit_methods", "contr", "pairs3", "s_r"))
res <- parallel::parLapplyLB(cl, seq_len(nrow(grid)), run_scenario, grid = grid, reps = REPS)
parallel::stopCluster(cl)
res <- do.call(rbind, res)
utils::write.csv(res, OUT, row.names = FALSE)
cat(sprintf("%d escenarios x %d réplicas, %.1f min -> %s\n", nrow(grid), REPS,
            as.numeric(difftime(Sys.time(), t0, units = "mins")), OUT))
meths <- c("welch", "ols", "ols_hc3", "gls_vi", "gls_vi2", "lme")
wide <- function(x, value) {
  x$key <- paste(x$b, x$r, x$sb, x$het, x$delta)
  w <- stats::reshape(x[c("key", "method", value)], idvar = "key", timevar = "method",
                      direction = "wide")
  names(w) <- sub(paste0("^", value, "\\."), "", names(w))
  w <- w[c("key", intersect(meths, names(w)))]
  w[-1] <- lapply(w[-1], function(v) sprintf("%.3f", v)); w
}
cat("\n## Error de tipo I T2 - T1 (b r sb het delta)\n"); print(wide(res[res$delta == 0, ], "reject"), row.names = FALSE)
cat("\n## Error por familia (Holm, 3 pares)\n"); print(wide(res[res$delta == 0, ], "fwer"), row.names = FALSE)
cat("\n## Cobertura T2 - T1\n"); print(wide(res[res$delta == 0, ], "cover"), row.names = FALSE)
cat("\n## Potencia con 1 DE\n"); print(wide(res[res$delta == 1, ], "reject"), row.names = FALSE)
cat("\n## Anchura mediana del IC con 1 DE\n"); print(wide(res[res$delta == 1, ], "width"), row.names = FALSE)
